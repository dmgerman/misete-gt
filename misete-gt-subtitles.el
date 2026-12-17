;;; misete-gt-subtitles.el --- Transcripts made from subtitle files  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; Author: Daniel M. German <dmg@uvic.ca>
;; URL: https://github.com/dmgerman/misete-gt
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A subtitle file (SRT, WebVTT, or TTML as Netflix serves it) gives
;; cues: a start, an end and a text, nothing finer.  This file reads
;; them and makes a transcript of them: each cue is a sentence, and
;; every character of a cue has the cue's start and end.  Such a
;; transcript is "timed by cue": the reader plays and follows whole
;; cues, and does not play or follow single words.
;;
;; Furigana (TTML ruby) is left out of the text, which keeps only the
;; base text (髑髏, not 髑髏どくろ): Emacs cannot show ruby, and the
;; reading inline would be read as more text.

;;; Code:

(require 'dom)
(require 'seq)
(require 'subr-x)
(require 'misete-gt-library)
(require 'misete-gt-transcribe)
(require 'misete-gt-transcript)

(defcustom misete-gt-prefer-subtitles nil
  "Non-nil means read a video's subtitles even when it has a transcript.
By default a video transcribed with speech recognition is read from
its transcript, which has a time for every character, and a video
with only subtitles from its subtitles."
  :type 'boolean
  :group 'misete-gt)

(defcustom misete-gt-subtitles-hide-descriptions nil
  "Non-nil means leave out cues that only describe sounds or music.
Closed captions have cues such as （犬の鳴き声） or ♪～ for viewers who
cannot hear them."
  :type 'boolean
  :group 'misete-gt)

;;;; Reading cues

(defun misete-gt-subtitles--ms (string)
  "Return the milliseconds of an SRT or WebVTT time STRING.
HH:MM:SS,mmm, HH:MM:SS.mmm or MM:SS.mmm."
  (let* ((parts (mapcar #'string-to-number
                        (split-string (string-replace "," "." string) ":")))
         (parts (if (= (length parts) 2) (cons 0 parts) parts)))
    (round (* 1000 (+ (* 3600 (nth 0 parts)) (* 60 (nth 1 parts)) (nth 2 parts))))))

(defconst misete-gt-subtitles--time-line
  (rx bol (group (+ (any digit ":.,"))) (+ blank) "-->" (+ blank)
      (group (+ (any digit ":.,"))) (* nonl) eol)
  "Regexp matching the time line of an SRT or WebVTT cue.")

(defun misete-gt-subtitles--clean (text)
  "Return TEXT without WebVTT tags and timestamps, lines trimmed."
  (string-join
   (seq-remove #'string-empty-p
               (mapcar #'string-trim
                       (split-string (replace-regexp-in-string "<[^>]*>" "" text) "\n")))
   "\n"))

(defun misete-gt-subtitles--read-timed-text (text)
  "Return the cues of TEXT, an SRT or WebVTT file's contents."
  (seq-keep
   (lambda (block)
     (when (string-match misete-gt-subtitles--time-line block)
       ;; Take the matches first: parsing a time changes the match data.
       (let* ((start (match-string 1 block))
              (end (match-string 2 block))
              (body (misete-gt-subtitles--clean (substring block (match-end 0)))))
         (unless (string-empty-p body)
           (list :start (misete-gt-subtitles--ms start) :end (misete-gt-subtitles--ms end)
                 :text body)))))
   (split-string (string-replace "\r" "" text) "\n[ \t]*\n" t)))

(defun misete-gt-subtitles--ttml-ms (value tick-rate)
  "Return the milliseconds of a TTML time VALUE, with TICK-RATE ticks a second."
  (cond ((string-suffix-p "t" value)
         (round (/ (* 1000.0 (string-to-number (substring value 0 -1))) tick-rate)))
        ((string-suffix-p "ms" value) (round (string-to-number value)))
        ((string-suffix-p "s" value) (round (* 1000 (string-to-number value))))
        (t (misete-gt-subtitles--ms value))))

(defun misete-gt-subtitles--attribute (node name)
  "Return the attribute of NODE whose local name is NAME."
  (cdr (seq-find (lambda (attribute)
                   (equal (replace-regexp-in-string "\\`.*:" "" (symbol-name (car attribute)))
                          name))
                 (dom-attributes node))))

(defun misete-gt-subtitles--ttml-text (node rubies)
  "Return the text of the TTML NODE, ruby left out.
RUBIES is an alist of style ids and their ruby roles (container,
base, text)."
  (let ((role (or (misete-gt-subtitles--attribute node "ruby")
                  (cdr (assoc (misete-gt-subtitles--attribute node "style") rubies)))))
    (cond ((equal role "text") "")
          (t (mapconcat (lambda (child)
                          (cond ((stringp child) child)
                                ((eq (dom-tag child) 'br) "\n")
                                ((memq (intern (replace-regexp-in-string
                                                "\\`.*:" "" (symbol-name (dom-tag child))))
                                       '(span p))
                                 (misete-gt-subtitles--ttml-text child rubies))
                                (t "")))
                        (dom-children node) "")))))

(defun misete-gt-subtitles--ttml-dom (text)
  "Return the DOM of TEXT, a TTML file's contents, or nil."
  (with-temp-buffer
    (insert text)
    (libxml-parse-xml-region (point-min) (point-max))))

(defun misete-gt-subtitles--read-ttml (text)
  "Return the cues of TEXT, a TTML file's contents."
  (let* ((dom (misete-gt-subtitles--ttml-dom text))
         (tick-rate (string-to-number
                     (or (misete-gt-subtitles--attribute dom "tickRate") "10000000")))
         (rubies (seq-keep (lambda (style)
                             (when-let* ((ruby (misete-gt-subtitles--attribute style "ruby")))
                               (cons (misete-gt-subtitles--attribute style "id") ruby)))
                           (dom-by-tag dom 'style))))
    (seq-keep
     (lambda (p)
       (let ((body (misete-gt-subtitles--clean
                    (replace-regexp-in-string "[ \t]+" " " (misete-gt-subtitles--ttml-text p rubies)))))
         (unless (string-empty-p body)
           (list :start (misete-gt-subtitles--ttml-ms (misete-gt-subtitles--attribute p "begin") tick-rate)
                 :end (misete-gt-subtitles--ttml-ms (misete-gt-subtitles--attribute p "end") tick-rate)
                 :text body))))
     (dom-by-tag dom 'p))))

(defun misete-gt-subtitles--ttml-p (text name)
  "Return non-nil if TEXT, the contents of the file NAME, is TTML."
  (or (member (file-name-extension name) '("ttml" "xml" "dfxp"))
      (string-match-p "\\`\\(<\\?xml\\|\\s-*<tt\\)" text)))

(defun misete-gt-subtitles-parse (text name)
  "Return the cues of TEXT, the contents of the subtitle file NAME.
NAME's extension tells the format, as in `misete-gt-subtitles-read'."
  (sort (if (misete-gt-subtitles--ttml-p text name)
            (misete-gt-subtitles--read-ttml text)
          (misete-gt-subtitles--read-timed-text text))
        (lambda (a b) (< (plist-get a :start) (plist-get b :start)))))

(defun misete-gt-subtitles-read (file)
  "Return the cues of the subtitle FILE, in order of start.
Each cue is a plist with :start and :end (milliseconds) and :text.
SRT, WebVTT and TTML (also .xml and .dfxp) are read."
  (misete-gt-subtitles-parse (with-temp-buffer
                               (let ((coding-system-for-read 'utf-8))
                                 (insert-file-contents file))
                               (buffer-string))
                             file))

(defun misete-gt-subtitles-language (text)
  "Return the language of TEXT, a TTML file's contents, or nil.
It is the xml:lang of the root element; SRT and WebVTT files do not
tell their language."
  (when (misete-gt-subtitles--ttml-p text "")
    (when-let* ((dom (misete-gt-subtitles--ttml-dom text)))
      (misete-gt-subtitles--attribute dom "lang"))))

(defun misete-gt-subtitles-description-p (cue)
  "Return non-nil if CUE only describes a sound or music."
  (string-match-p "\\`[（(][^）)]*[）)]\\'\\|\\`[♪～〜 ]+\\'" (plist-get cue :text)))

;;;; A transcript of cues

(defun misete-gt-subtitles-transcript (cues)
  "Return a transcript of CUES, timed by cue.
Each cue is a sentence; the lines of a cue are joined with a space.
Every character has its cue's start and end."
  (let* ((cues (if misete-gt-subtitles-hide-descriptions
                   (seq-remove #'misete-gt-subtitles-description-p cues)
                 cues))
         (texts (mapcar (lambda (cue) (string-replace "\n" " " (plist-get cue :text))) cues))
         (starts (seq-reduce (lambda (acc text) (cons (+ (car acc) (length text)) acc))
                             texts (list 0)))
         ;; STARTS ends with the total length, which begins no cue.
         (begins (reverse (cdr starts))))
    (misete-gt-transcript--make
     :text (apply #'concat texts)
     :start (apply #'vconcat (seq-mapn (lambda (cue text)
                                         (make-vector (length text) (plist-get cue :start)))
                                       cues texts))
     :end (apply #'vconcat (seq-mapn (lambda (cue text)
                                       (make-vector (length text) (plist-get cue :end)))
                                     cues texts))
     :units (seq-mapn (lambda (beg text) (cons beg (+ beg (length text)))) begins texts)
     :cue-timed t)))

;;;; Subtitles of a video in the library

(defun misete-gt-video-subtitle-file (id)
  "Return the subtitle file of the video ID to use as a transcript, or nil.
The file of `misete-gt-video-subtitle-entry', if it exists."
  (when-let* ((entry (misete-gt-video-subtitle-entry id)))
    (let ((file (expand-file-name (alist-get 'file entry) (misete-gt-video-directory id))))
      (and (file-exists-p file) file))))

(defun misete-gt-video-subtitle-entry (id)
  "Return the source record entry of the subtitles of the video ID to use, or nil.
The first subtitle file of its source record in a language of
`misete-gt-subtitle-languages'; files the user added (see
`misete-gt-add-subtitles') come before the others."
  (when-let* ((entries (alist-get 'subtitles (misete-gt-read-source id)))
              (user-p (lambda (s) (equal (alist-get 'origin s) "user")))
              (entry (seq-find (lambda (s)
                                 (and (alist-get 'file s)
                                      (or (null (alist-get 'language s))
                                          (seq-some (lambda (l) (string-prefix-p l (alist-get 'language s)))
                                                    misete-gt-subtitle-languages))))
                               (append (seq-filter user-p entries)
                                       (seq-remove user-p entries)))))
    entry))

;;;; Timing corrections

(defun misete-gt-subtitles-shift (cues ms)
  "Return CUES with MS milliseconds added to their starts and ends.
Times are not clamped at 0, so a shift can be undone exactly."
  (mapcar (lambda (cue)
            (plist-put (plist-put (copy-sequence cue) :start (+ (plist-get cue :start) ms))
                       :end (+ (plist-get cue :end) ms)))
          cues))

(defun misete-gt-video-subtitle-offset (id)
  "Return the offset, in milliseconds, of the subtitles of the video ID.
It is added to every cue's times when the transcript is read from
them; 0 if none was set (see `misete-gt-sync-subtitles')."
  (or (alist-get 'offset (misete-gt-video-subtitle-entry id)) 0))

(defun misete-gt-subtitles-set-offset (id ms)
  "Set the offset of the subtitles of the video ID to MS milliseconds.
It is kept in their entry of the source record; the subtitle file is
not changed."
  (let* ((record (misete-gt-read-source id))
         (entry (or (misete-gt-video-subtitle-entry id)
                    (user-error "%s has no subtitles" id)))
         (new (cons (cons 'offset ms) (seq-remove (lambda (pair) (eq (car pair) 'offset)) entry))))
    (misete-gt-write-source
     id (cons (cons 'subtitles
                    (vconcat (mapcar (lambda (s) (if (equal (alist-get 'file s) (alist-get 'file entry))
                                                     new
                                                   s))
                                     (alist-get 'subtitles record))))
              (seq-remove (lambda (pair) (eq (car pair) 'subtitles)) record)))))

;;;; Subtitles the user provides

(defconst misete-gt-subtitles-language-aliases '(("jp" . "ja"))
  "Language codes found in subtitle files, and the standard codes they stand for.")

(defconst misete-gt-subtitles--japanese-codings
  '(utf-8 japanese-shift-jis euc-jp utf-16)
  "Coding systems tried, in order, when the detected one gives no Japanese.")

(defun misete-gt-subtitles--japanese-p (text)
  "Return non-nil if TEXT has kana and no byte that could not be decoded."
  (and (string-match-p "[[:nonascii:]]" text)
       (string-match-p "\\cH\\|\\cK" text)
       (not (seq-some (lambda (char) (>= char #x3fff80)) text))))

(defun misete-gt-subtitles--read-any (file)
  "Return the contents of FILE and the coding system it was decoded with.
Japanese subtitle files are often in Shift_JIS, EUC-JP or UTF-16, not
UTF-8.  The coding system Emacs detects is used if the text then has
kana (hiragana or katakana) and no undecodable byte; otherwise the
first of `misete-gt-subtitles--japanese-codings' that gives such a
text.  Detection alone takes EUC-JP for Latin-1.  If none gives
Japanese (the subtitles are in another language), the detected one is
used."
  (let* ((bytes (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally file)
                  (buffer-string)))
         (detected (car (detect-coding-string bytes)))
         (decodings (mapcar (lambda (coding)
                              ;; A byte order mark is not text.
                              (cons (string-remove-prefix "\ufeff" (decode-coding-string bytes coding))
                                    coding))
                            (cons detected misete-gt-subtitles--japanese-codings))))
    (or (seq-find (lambda (decoding) (misete-gt-subtitles--japanese-p (car decoding))) decodings)
        (car decodings))))

(defun misete-gt-subtitles--file-language (text)
  "Return the language of the subtitles TEXT, or nil if they do not tell.
A known nonstandard code (see `misete-gt-subtitles-language-aliases')
is returned as the standard one."
  (when-let* ((language (misete-gt-subtitles-language text)))
    (or (cdr (assoc language misete-gt-subtitles-language-aliases)) language)))

(defun misete-gt-subtitles--source-entries (id entry)
  "Return the subtitle entries of the video ID with ENTRY first.
An entry for the same file is replaced."
  (vconcat (list entry)
           (seq-remove (lambda (s) (equal (alist-get 'file s) (alist-get 'file entry)))
                       (alist-get 'subtitles (misete-gt-read-source id)))))

(defun misete-gt-subtitles-add-file (id file language)
  "Copy the subtitle FILE into the directory of the video ID, as UTF-8.
LANGUAGE is the subtitles' language.  List the copy first in the
video's source record, with origin \"user\".  FILE itself is not
changed.  Signal a `user-error' if FILE holds no subtitles misete-gt
can read.  Return the entry."
  (unless (misete-gt-in-library-p id)
    (user-error "Not in the library: %s" id))
  (let* ((read (misete-gt-subtitles--read-any file))
         (text (car read))
         (name (file-name-nondirectory file))
         (cues (condition-case err
                   (misete-gt-subtitles-parse text name)
                 (error (user-error "%s cannot be read as subtitles: %s"
                                    name (error-message-string err)))))
         (extension (if (misete-gt-subtitles--ttml-p text name)
                        "ttml"
                      (downcase (or (file-name-extension name) "srt"))))
         (copy (format "%s.user.%s.%s" id language extension))
         (target (expand-file-name copy (misete-gt-video-directory id))))
    (unless cues
      (user-error "%s holds no subtitles misete-gt can read (SRT, WebVTT or TTML)" name))
    (when (and (file-exists-p target)
               (not (y-or-n-p (format "%s has subtitles %s already; replace them? " id copy))))
      (user-error "%s left as it was" id))
    (with-temp-file target
      (set-buffer-file-coding-system 'utf-8)
      (insert text))
    (let ((entry `((file . ,copy)
                   (language . ,language)
                   (origin . "user")
                   (original . ,(abbreviate-file-name (expand-file-name file)))
                   (encoding . ,(symbol-name (cdr read)))
                   (cues . ,(length cues))
                   (added . ,(format-time-string "%Y-%m-%dT%H:%M:%S%z")))))
      (misete-gt-write-source
       id (cons (cons 'subtitles (misete-gt-subtitles--source-entries id entry))
                (seq-remove (lambda (pair) (eq (car pair) 'subtitles))
                            (misete-gt-read-source id))))
      entry)))

;;;###autoload
(defun misete-gt-add-subtitles (id file language)
  "Add the subtitle FILE to the video ID of the library.
LANGUAGE is the subtitles' language; interactively it is taken from
the file when it tells (TTML), and read otherwise.  The file is copied,
as UTF-8, into the video's directory, and is used before the video's
other subtitles; FILE itself is not changed.  SRT, WebVTT and TTML
files are read, in any encoding Emacs detects.  Return the entry."
  (interactive
   (let* ((id (misete-gt-read-library-id "Add subtitles to: "))
          (file (read-file-name "Subtitle file: " nil nil t)))
     (list id file
           (or (misete-gt-subtitles--file-language (car (misete-gt-subtitles--read-any file)))
               (read-string (format "Language of %s (default %s): "
                                    (file-name-nondirectory file)
                                    (car misete-gt-subtitle-languages))
                            nil nil (car misete-gt-subtitle-languages))))))
  (let ((entry (misete-gt-subtitles-add-file id file language)))
    (message "misete-gt: added %s to %s as %s (%d cues, %s, read as %s); M-x misete-gt-open to read it"
             (file-name-nondirectory file) id (alist-get 'file entry) (alist-get 'cues entry)
             language (alist-get 'encoding entry))
    entry))

(provide 'misete-gt-subtitles)

;;; misete-gt-subtitles.el ends here
