;;; misete-gt-reader.el --- Read a transcript and play its sentences  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; Author: Daniel M. German <dmg@uvic.ca>
;; URL: https://github.com/dmgerman/misete-gt
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; `misete-gt-open' shows the transcript of a video in the library in
;; a read-only buffer, with its punctuation restored if
;; `misete-gt-punctuate' has been run on it: one sentence per line, with an empty line between
;; sentences, as subtitles are laid out.  Every character has its start
;; and end time (text properties `misete-gt-start' and `misete-gt-end',
;; in milliseconds), every character of a sentence its number
;; (`misete-gt-sentence'), and every character of a phrase its number
;; (`misete-gt-phrase').  The text is not changed after it is inserted,
;; so the times stay on the right characters.
;;
;; Playing a sentence or a phrase starts an mpv for the buffer, if it
;; has none, and plays the range from its first character's start to
;; its last character's end, highlighted while it plays.  SPC plays on
;; without stopping, and while the video plays, whoever started it, the
;; sentence being played is highlighted and kept in view, and so is the
;; word being heard inside it (`misete-gt-follow-words'); point follows
;; the word being heard (`misete-gt-follow-point').
;;
;; When yomikun-gt is installed, `yomikun-gt-minor-mode' is turned on
;; in the buffer, so everything yomikun-gt offers is available as it
;; is in any buffer, including what it gains later: words split by
;; MeCab and coloured, marking them as known, definitions, kanji, the
;; vocabulary report.  Each word's range is on its characters (text
;; properties `begin' and `end'), so a single word can be played.
;; yomikun-gt only adds text properties and overlays, so the text and
;; its times are unchanged; its keys and the reader's do not overlap.

;;; Code:

(require 'cl-lib)
(require 'misete-gt-library)
(require 'misete-gt-transcribe)
(require 'misete-gt-transcript)
(require 'misete-gt-punctuate)
(require 'misete-gt-mpv)
(require 'misete-gt-player)
(require 'misete-gt-browser)
(require 'misete-gt-annotate)

(defcustom misete-gt-play-padding-before 50
  "Milliseconds of sound played before a sentence, phrase or word.
A negative value starts that many milliseconds into it."
  :type 'integer
  :group 'misete-gt)

(defcustom misete-gt-play-padding-after -30
  "Milliseconds of sound played after a sentence, phrase or word.
A negative value stops that many milliseconds before its end.  The
default is negative because playback already runs past the end by the
time mpv reports its position and pauses: with no padding, single words
were heard ending late; -30 sounded right to the user."
  :type 'integer
  :group 'misete-gt)

(defcustom misete-gt-use-yomikun t
  "Non-nil means turn on `yomikun-gt-minor-mode' in transcript buffers.
Only when yomikun-gt is installed.  yomikun-gt splits the text into
words, which can then be played one by one, and brings its own
commands."
  :type 'boolean
  :group 'misete-gt)

(declare-function yomikun-gt-minor-mode "ext:yomikun-gt")
(defvar yomikun-gt-auto-help)

(defcustom misete-gt-define-command 'yomikun-gt-dict-define-at-point
  "Command that shows the definition of the word at point.
The default is yomikun-gt's, which needs the transcript to have been
processed by yomikun-gt."
  :type 'function
  :group 'misete-gt)

(defcustom misete-gt-translate-command 'immersive-translate-paragraph
  "Command that translates the sentence at point.
The default is immersive-translate's: it translates the paragraph at
point, and each sentence is a paragraph, and shows the translation
after it without changing the text."
  :type 'function
  :group 'misete-gt)

(defcustom misete-gt-translate-clear-command 'immersive-translate-clear
  "Command that removes the translations shown in the buffer."
  :type 'function
  :group 'misete-gt)

(defface misete-gt-current
  '((t :inherit secondary-selection))
  "Face of the sentence being followed while the video plays."
  :group 'misete-gt)

(defface misete-gt-current-word
  '((t :inherit highlight :weight bold))
  "Face of the word being heard while the video plays."
  :group 'misete-gt)

(defcustom misete-gt-follow-words t
  "Non-nil means highlight the word being heard while the video plays.
The sentence being played is highlighted either way.  Words come from
yomikun-gt; without it only the sentence is followed.  The command
`misete-gt-toggle-follow-words' turns this on or off in one buffer."
  :type 'boolean
  :group 'misete-gt)

(defface misete-gt-playing
  '((t :inherit highlight))
  "Face of the sentence or phrase being played."
  :group 'misete-gt)

(defvar-local misete-gt-reader-id nil
  "Id of the video whose transcript the buffer shows.")

(defvar-local misete-gt-reader--sources nil
  "Modification times of the files the buffer was made from.
The buffer is made again when they change: when the video is
transcribed again or its punctuation restored.")

(defvar-local misete-gt-reader--player nil
  "The mpv player of the buffer, or nil before anything is played.")

(defvar-local misete-gt-reader--playing nil
  "Overlay on the range being played, or nil.")

(defvar-local misete-gt-reader--current nil
  "Overlay on the sentence being followed, or nil.")

(defcustom misete-gt-follow-point t
  "Non-nil means move point to the word being heard while the video plays.
To the start of the sentence when no word is highlighted.  When nil,
point moves only to keep the sentence being played in view.  The
command `misete-gt-toggle-follow-point' turns this on or off in one
buffer."
  :type 'boolean
  :group 'misete-gt)

(defcustom misete-gt-show-times t
  "Non-nil means show each sentence's start time at the beginning of its line.
The time is shown, not inserted: it is not part of the buffer's text.
`misete-gt-toggle-times' shows or hides the times in one buffer."
  :type 'boolean
  :group 'misete-gt)

(defcustom misete-gt-time-centiseconds t
  "Non-nil means show the start times with hundredths of a second.
As [00:27.16]; nil shows [00:27]."
  :type 'boolean
  :group 'misete-gt)

(defface misete-gt-time
  '((t :inherit shadow))
  "Face of the start time shown at the beginning of a sentence's line."
  :group 'misete-gt)

(defvar-local misete-gt-reader--current-word nil
  "Overlay on the word being heard, or nil.")

(defvar-local misete-gt-reader--cue-timed nil
  "Non-nil when the buffer's transcript is timed by cue (subtitles).
Words and phrases then have no times of their own.")

(defvar-local misete-gt-reader--follow-from nil
  "Time, in milliseconds, where the last play started, before padding; or nil.
Until playback reaches it, a position up to a second before it is
followed as this time: playing starts a little before a sentence (see
`misete-gt-play-padding-before'), in the silence that belongs to the
sentence before it.")

(defvar-local misete-gt-reader--word-times nil
  "Vector of the words as (START-MS END-MS BEG . END), in order.
Built from yomikun-gt's word ranges, after it processes the buffer.")

(defvar-local misete-gt-reader--sentence-times nil
  "Vector of the sentences as (START-MS BEG . END), in order.
Used to find the sentence being played from the playback position.")

(defvar-local misete-gt-reader--last-range nil
  "The last range played, (BEG . END) buffer positions, for replaying.")

(defvar-keymap misete-gt-reader-mode-map
  :doc "Keymap of `misete-gt-reader-mode'."
  :parent special-mode-map
  "n" #'misete-gt-next-sentence
  "p" #'misete-gt-previous-sentence
  "f" #'misete-gt-next-phrase
  "b" #'misete-gt-previous-phrase
  "SPC" #'misete-gt-play-toggle
  "S-SPC" #'misete-gt-play-from-point
  "S-<return>" #'misete-gt-play-sentence
  "." #'misete-gt-play-phrase
  "w" #'misete-gt-play-word
  "r" #'misete-gt-replay
  "W" #'misete-gt-toggle-follow-words
  "F" #'misete-gt-toggle-follow-point
  "#" #'misete-gt-toggle-times
  "S" #'misete-gt-sync-subtitles
  "@" #'misete-gt-adjust-subtitles
  "q" #'misete-gt-quit
  ;; Annotations, kept in the video's sidecar file.
  "a" #'misete-gt-annotate
  "A" #'misete-gt-annotate-progress
  "e" #'misete-gt-annotation-edit
  "D" #'misete-gt-annotation-delete
  ;; Same keys and commands as yomikun-gt's minor mode (in the author's
  ;; configuration for t and c), so its mode can be on in this buffer
  ;; without a key meaning two things.
  "d" #'misete-gt-define
  "RET" #'misete-gt-define
  "t" #'misete-gt-translate
  "c" #'misete-gt-translate-clear
  ;; special-mode's revert-buffer would rebuild the buffer; g is
  ;; yomikun-gt's in the author's configuration.
  "g" #'undefined)

(define-derived-mode misete-gt-reader-mode special-mode "Misete"
  "Mode of a buffer showing the transcript of a video.
\\{misete-gt-reader-mode-map}"
  (setq-local truncate-lines nil)
  (visual-line-mode 1)
  (add-hook 'kill-buffer-hook #'misete-gt-reader--quit-player nil t))

;;;; Inserting a transcript

(defun misete-gt-reader-insert (transcript)
  "Insert TRANSCRIPT at point, one sentence per line, sentences apart.
Each character gets its times, its sentence number and its phrase
number as text properties.  Return the vector of the sentences as
\(START-MS BEG . END), in order."
  (let ((text (misete-gt-transcript-text transcript))
        (starts (misete-gt-transcript-start transcript))
        (ends (misete-gt-transcript-end transcript)))
    (prog1
        (vconcat
         (seq-map-indexed
          (lambda (sentence n)
            (unless (zerop n) (insert "\n\n"))
            (let ((offset (- (point) (car sentence))))
              (insert (substring text (car sentence) (cdr sentence)))
              (seq-do (lambda (i)
                        (add-text-properties (+ offset i) (+ offset i 1)
                                             (list 'misete-gt-start (aref starts i)
                                                   'misete-gt-end (aref ends i))))
                      (number-sequence (car sentence) (1- (cdr sentence))))
              (put-text-property (+ offset (car sentence)) (+ offset (cdr sentence))
                                 'misete-gt-sentence n)
              (seq-do (lambda (phrase)
                        (put-text-property (+ offset (car phrase)) (+ offset (cdr phrase))
                                           'misete-gt-phrase (cons n (car phrase))))
                      (misete-gt-transcript-phrases transcript sentence))
              (cons (aref starts (car sentence))
                    (cons (+ offset (car sentence)) (+ offset (cdr sentence))))))
          (misete-gt-transcript-sentences transcript)))
      (insert "\n"))))

;;;###autoload
(defun misete-gt-open (id)
  "Show the transcript of the video ID of the library.
Its punctuated text is shown if it has one (see `misete-gt-punctuate')."
  (interactive (list (misete-gt-read-library-id "Open: ")))
  (unless (misete-gt-video-has-transcript-p id)
    (if (equal (alist-get 'kind (misete-gt-read-source id)) "browser")
        (user-error "%s has no subtitles yet: play it in the browser (or reload its page) \
with %s subtitles on (see *Warnings* if they do not arrive), or add a subtitle file \
\(M-x misete-gt-add-subtitles)"
                    id (car misete-gt-subtitle-languages))
      (user-error "%s has no transcript or subtitles: transcribe it (M-x misete-gt-transcribe) \
or add a subtitle file (M-x misete-gt-add-subtitles)" id)))
  (let ((buffer (get-buffer-create
                 (format "*misete-gt: %s*"
                         (or (alist-get 'title (misete-gt-read-source id)) id)))))
    (with-current-buffer buffer
      (let ((sources (misete-gt-reader--sources-key id)))
        (unless (and (equal misete-gt-reader-id id)
                     (equal misete-gt-reader--sources sources))
          (let ((inhibit-read-only t))
            ;; The mode resets buffer-local variables, the player among
            ;; them: stop its mpv first, or it would keep running.
            (when (derived-mode-p 'misete-gt-reader-mode)
              (misete-gt-reader--quit-player))
            (erase-buffer)
            (misete-gt-reader-mode)
            (setq misete-gt-reader-id id
                  misete-gt-reader--sources sources)
            (let ((transcript (misete-gt-video-transcript id)))
              (setq misete-gt-reader--cue-timed (misete-gt-transcript-cue-timed transcript)
                    misete-gt-reader--sentence-times (misete-gt-reader-insert transcript)))
            (misete-gt-reader--yomikun)
            ;; Subtitles have no word times: no word following.
            (setq misete-gt-reader--word-times
                  (if misete-gt-reader--cue-timed [] (misete-gt-reader--index-words)))
            (misete-gt-annotate-show)
            (misete-gt-reader--show-times)
            (goto-char (point-min))
            (set-buffer-modified-p nil)))))
    (pop-to-buffer-same-window buffer)
    buffer))

(defun misete-gt-reader--source-times (id)
  "Return the modification times of the transcript files of the video ID.
Its transcript, its punctuated text and its subtitle file, nil for any
it does not have."
  (mapcar (lambda (file)
            (and file (file-exists-p file)
                 (file-attribute-modification-time (file-attributes file))))
          (list (misete-gt-transcript-file id) (misete-gt-punctuation-file id)
                (misete-gt-video-subtitle-file id))))

(defun misete-gt-reader--sources-key (id)
  "Return what the transcript buffer of the video ID is made from.
The modification times of its files (see `misete-gt-reader--source-times')
and the offset of its subtitles: the buffer is made again when one
changes."
  (append (misete-gt-reader--source-times id)
          (list (misete-gt-video-subtitle-offset id))))

(defun misete-gt-reader--yomikun ()
  "Turn on `yomikun-gt-minor-mode', if it is used and installed.
The mode parses the buffer, finds compounds and brings yomikun-gt's
keys.  Its auto-help, a quick definition whenever point lands on an
unknown word, is turned off: point follows the audio here and would
land on every unknown word heard (A turns it back on).  A failure
\(MeCab not configured, for example) is reported, and the buffer stays
usable without words."
  (when (and misete-gt-use-yomikun (require 'yomikun-gt nil t))
    (setq-local yomikun-gt-auto-help nil)
    (condition-case err
        (yomikun-gt-minor-mode 1)
      (error (message "misete-gt: yomikun-gt could not process the transcript: %s"
                      (error-message-string err))))))

;;;; Ranges

(defun misete-gt-reader-range (property &optional pos)
  "Return the range (BEG . END) of the PROPERTY value at POS, or nil.
PROPERTY is `misete-gt-sentence' or `misete-gt-phrase'; POS defaults to
point.  On an empty line, the range is that of the next sentence."
  (let* ((pos (or pos (point)))
         (pos (if (get-text-property pos property) pos
                (next-single-property-change pos property nil (point-max))))
         (value (and (< pos (point-max)) (get-text-property pos property))))
    (when value
      (cons (if (and (> pos (point-min)) (equal (get-text-property (1- pos) property) value))
                (previous-single-property-change pos property nil (point-min))
              pos)
            (next-single-property-change pos property nil (point-max))))))

(defun misete-gt-reader-word-range (&optional pos)
  "Return the range (BEG . END) of the word at POS (default point), or nil.
The word is yomikun-gt's word (morph) at POS if there is one; otherwise
the word around POS, for words yomikun-gt leaves alone (Latin letters,
numbers)."
  (let ((pos (or pos (point))))
    (if (get-text-property pos 'yomikun-gt-morph)
        (cons (get-text-property pos 'begin) (get-text-property pos 'end))
      (save-excursion
        (goto-char pos)
        (when-let* ((bounds (bounds-of-thing-at-point 'word))
                    ((get-text-property (car bounds) 'misete-gt-start)))
          bounds)))))

(defun misete-gt-reader-range-time (range)
  "Return (START . END), in milliseconds, of RANGE of buffer positions."
  (cons (get-text-property (car range) 'misete-gt-start)
        (get-text-property (1- (cdr range)) 'misete-gt-end)))

(defun misete-gt-reader--move (property direction)
  "Move point to the start of the next PROPERTY range in DIRECTION (1 or -1)."
  (let* ((here (misete-gt-reader-range property))
         (target (if (> direction 0)
                     (and here (misete-gt-reader-range
                                property (next-single-property-change
                                          (car here) property nil (point-max))))
                   (let ((before (and here (> (car here) (point-min))
                                      (previous-single-property-change
                                       (car here) property nil (point-min)))))
                     (and before
                          (misete-gt-reader-range
                           property (if (get-text-property before property) before
                                      (max (point-min)
                                           (1- (previous-single-property-change
                                                before property nil (point-min)))))))))))
    (if (and target (not (equal target here)))
        (goto-char (car target))
      (message "No %s %s" (if (> direction 0) "next" "previous")
               (if (eq property 'misete-gt-sentence) "sentence" "phrase")))))

(defun misete-gt-next-sentence ()
  "Move to the start of the next sentence."
  (interactive)
  (misete-gt-reader--move 'misete-gt-sentence 1))

(defun misete-gt-previous-sentence ()
  "Move to the start of the previous sentence."
  (interactive)
  (misete-gt-reader--move 'misete-gt-sentence -1))

(defun misete-gt-next-phrase ()
  "Move to the start of the next phrase."
  (interactive)
  (misete-gt-reader--move 'misete-gt-phrase 1))

(defun misete-gt-previous-phrase ()
  "Move to the start of the previous phrase."
  (interactive)
  (misete-gt-reader--move 'misete-gt-phrase -1))

(defun misete-gt-reader-sentence-at-time (ms)
  "Return the (BEG . END) of the sentence being played at MS milliseconds.
It is the last sentence starting at or before MS, so during a silence
the sentence before it; nil before the first sentence."
  (let ((times misete-gt-reader--sentence-times))
    (when (and times (> (length times) 0) (<= (car (aref times 0)) ms))
      (cdr (aref times (misete-gt-reader--last-at-or-before times ms 0 (1- (length times))))))))

(defun misete-gt-reader--last-at-or-before (times ms low high)
  "Return the index of the last element of TIMES that starts by MS.
Only the elements LOW to HIGH are searched.  TIMES is sorted by start,
and its element LOW starts at or before MS."
  (if (= low high)
      low
    (let ((middle (/ (+ low high 1) 2)))
      (if (<= (car (aref times middle)) ms)
          (misete-gt-reader--last-at-or-before times ms middle high)
        (misete-gt-reader--last-at-or-before times ms low (1- middle))))))

(defun misete-gt-reader--index-words ()
  "Return the vector of the buffer's words as (START-MS END-MS BEG . END).
The words are yomikun-gt's: a word starts where its `begin' property
equals its position.  Words without times (none in a transcript) are
left out."
  (vconcat
   (seq-keep (lambda (pos)
               (when (and (eq (get-text-property pos 'begin) pos)
                          (get-text-property pos 'yomikun-gt-morph)
                          (get-text-property pos 'misete-gt-start))
                 (let ((end (get-text-property pos 'end)))
                   (cons (get-text-property pos 'misete-gt-start)
                         (cons (get-text-property (1- end) 'misete-gt-end)
                               (cons pos end))))))
             (number-sequence (point-min) (1- (point-max))))))

(defun misete-gt-reader-word-at-time (ms)
  "Return the (BEG . END) of the word being heard at MS milliseconds.
It is the last word starting at or before MS, unless MS is past its
end: in a gap between words there is none."
  (let ((times misete-gt-reader--word-times))
    (when (and times (> (length times) 0) (<= (car (aref times 0)) ms))
      (let ((word (aref times (misete-gt-reader--last-at-or-before
                               times ms 0 (1- (length times))))))
        (when (<= ms (cadr word))
          (cddr word))))))

(defun misete-gt-reader--follow-word (ms)
  "Highlight the word being heard at MS milliseconds, or none in a gap.
Return its (BEG . END), or nil."
  (let ((range (and misete-gt-follow-words (misete-gt-reader-word-at-time ms))))
    (cond ((null range)
           (when misete-gt-reader--current-word
             (delete-overlay misete-gt-reader--current-word)))
          ((null misete-gt-reader--current-word)
           (setq misete-gt-reader--current-word (make-overlay (car range) (cdr range)))
           (overlay-put misete-gt-reader--current-word 'face 'misete-gt-current-word)
           (overlay-put misete-gt-reader--current-word 'priority 1))
          ((not (and (overlay-buffer misete-gt-reader--current-word)
                     (= (overlay-start misete-gt-reader--current-word) (car range))))
           (move-overlay misete-gt-reader--current-word (car range) (cdr range)
                         (current-buffer))))
    range))

(defun misete-gt-toggle-follow-words ()
  "Turn highlighting the word being heard on or off in this buffer."
  (interactive)
  (setq-local misete-gt-follow-words (not misete-gt-follow-words))
  (unless misete-gt-follow-words
    (when misete-gt-reader--current-word
      (delete-overlay misete-gt-reader--current-word)))
  (message "misete-gt: following words %s" (if misete-gt-follow-words "on" "off")))

(defun misete-gt-toggle-follow-point ()
  "Turn moving point with the audio on or off in this buffer."
  (interactive)
  (setq-local misete-gt-follow-point (not misete-gt-follow-point))
  (message "misete-gt: point follows the audio %s" (if misete-gt-follow-point "on" "off")))

(defun misete-gt-reader-format-time (ms hours)
  "Return MS milliseconds as a start time: [MM:SS.CC], or [H:MM:SS.CC] if HOURS.
The hundredths are left out unless `misete-gt-time-centiseconds'."
  (concat "["
          (if hours
              (format "%d:%02d:%02d" (/ ms 3600000) (% (/ ms 60000) 60) (% (/ ms 1000) 60))
            (format "%02d:%02d" (/ ms 60000) (% (/ ms 1000) 60)))
          (if misete-gt-time-centiseconds (format ".%02d" (% (/ ms 10) 100)) "")
          "]"))

(defun misete-gt-reader--show-times ()
  "Show the start times of the buffer's sentences, or hide them.
As `misete-gt-show-times' says.  Each sentence's overlay shows its time
as a line prefix, and indents its continuation lines as much."
  (remove-overlays (point-min) (point-max) 'misete-gt-time t)
  (when misete-gt-show-times
    (let* ((times misete-gt-reader--sentence-times)
           (hours (and (> (length times) 0)
                       (>= (car (aref times (1- (length times)))) 3600000))))
      (seq-doseq (entry times)
        (let ((prefix (concat (propertize (misete-gt-reader-format-time (car entry) hours)
                                          'face 'misete-gt-time)
                              " "))
              (overlay (make-overlay (cadr entry) (cddr entry))))
          (overlay-put overlay 'misete-gt-time t)
          (overlay-put overlay 'line-prefix prefix)
          (overlay-put overlay 'wrap-prefix (make-string (string-width prefix) ?\s)))))))

(defun misete-gt-reader--time-runs ()
  "Return the buffer's runs of characters with the same times.
Each is (BEG END START-MS END-MS); characters without times are left out."
  (cl-loop for pos = (point-min) then next
           while (< pos (point-max))
           for next = (min (next-single-property-change pos 'misete-gt-start nil (point-max))
                           (next-single-property-change pos 'misete-gt-end nil (point-max)))
           when (get-text-property pos 'misete-gt-start)
           collect (list pos next (get-text-property pos 'misete-gt-start)
                         (get-text-property pos 'misete-gt-end))))

(defun misete-gt-reader--shift-times (ms)
  "Add MS milliseconds to every time in the buffer, in place.
The characters' times, the sentences' times and the start times shown
change; the text, point and the player do not."
  (with-silent-modifications
    (dolist (run (misete-gt-reader--time-runs))
      (put-text-property (nth 0 run) (nth 1 run) 'misete-gt-start (+ (nth 2 run) ms))
      (put-text-property (nth 0 run) (nth 1 run) 'misete-gt-end (+ (nth 3 run) ms))))
  (setq misete-gt-reader--sentence-times
        (vconcat (mapcar (lambda (entry) (cons (+ (car entry) ms) (cdr entry)))
                         misete-gt-reader--sentence-times))
        misete-gt-reader--follow-from nil)
  (misete-gt-reader--show-times))

(defun misete-gt-reader--check-subtitles ()
  "Signal a `user-error' unless the buffer's transcript is read from subtitles."
  (unless misete-gt-reader--cue-timed
    (user-error "This transcript's times come from its audio; only subtitles are moved")))

(defun misete-gt-reader--move-subtitles (ms)
  "Move the buffer's subtitles MS milliseconds later (earlier if negative).
Add MS to the offset of the video's subtitles, kept in the source
record, and re-time the buffer in place."
  (let ((offset (+ (misete-gt-video-subtitle-offset misete-gt-reader-id) ms)))
    (misete-gt-subtitles-set-offset misete-gt-reader-id offset)
    (misete-gt-reader--shift-times ms)
    (setq misete-gt-reader--sources (misete-gt-reader--sources-key misete-gt-reader-id))
    (message "misete-gt: subtitles moved %+.2f s; their offset is now %+.2f s"
             (/ ms 1000.0) (/ offset 1000.0))))

(defun misete-gt-adjust-subtitles (seconds)
  "Move the subtitles SECONDS later, or earlier if SECONDS is negative.
Interactively SECONDS is read, as a number that may have decimals:
-0.3 moves every line 0.3 seconds earlier, 0.5 half a second later.
For small corrections after `misete-gt-sync-subtitles'."
  (interactive (progn (misete-gt-reader--check-subtitles)
                      (list (read-number "Move subtitles by seconds (- earlier, + later): "))))
  (misete-gt-reader--check-subtitles)
  (misete-gt-reader--move-subtitles (round (* 1000 seconds))))

(defun misete-gt-sync-subtitles ()
  "Make the line at point start where the video is now.
The difference becomes the offset of the subtitles: every line moves by
it.  Pause the video where the line begins and press this, or press it
when the line is heard to begin.  The offset is kept in the source
record (the subtitle file is not changed); syncing again replaces it.
Only a transcript read from subtitles is synchronized: a transcript's
times come from its audio."
  (interactive)
  (misete-gt-reader--check-subtitles)
  (let* ((sentence (or (misete-gt-reader-range 'misete-gt-sentence) (user-error "No line here")))
         (start (car (misete-gt-reader-range-time sentence)))
         (position (or (misete-gt-player-position (misete-gt-reader--player))
                       (user-error "The player has no position yet: play the video first"))))
    (misete-gt-reader--move-subtitles (- (round (* 1000 position)) start))))

(defun misete-gt-toggle-times ()
  "Show or hide the sentences' start times in this buffer."
  (interactive)
  (setq-local misete-gt-show-times (not misete-gt-show-times))
  (misete-gt-reader--show-times)
  (message "misete-gt: start times %s" (if misete-gt-show-times "shown" "hidden")))

(defun misete-gt-reader--move-point (pos)
  "Move point to POS in every window showing the buffer."
  (dolist (window (get-buffer-window-list (current-buffer) nil t))
    (set-window-point window pos))
  (goto-char pos))

(defun misete-gt-reader--follow-ms (ms)
  "Return the time to follow for the position MS, in milliseconds.
A position up to a second before `misete-gt-reader--follow-from' is
taken as it; once playback reaches it, it is forgotten."
  (let ((from misete-gt-reader--follow-from))
    (cond ((null from) ms)
          ((>= ms from) (setq misete-gt-reader--follow-from nil) ms)
          ((>= ms (- from 1000)) from)
          (t ms))))

(defun misete-gt-reader--follow (seconds)
  "Highlight the sentence being played at SECONDS and keep it in view.
The word being heard is highlighted too, if `misete-gt-follow-words'.
If `misete-gt-follow-point', point moves to that word, or to the
sentence's start when the sentence changes and no word is highlighted;
otherwise point moves only in a window where the sentence would not be
visible."
  (let* ((ms (misete-gt-reader--follow-ms (round (* seconds 1000))))
         (word (misete-gt-reader--follow-word ms))
         (range (misete-gt-reader-sentence-at-time ms))
         (changed (and range
                       (not (and misete-gt-reader--current
                                 (overlay-buffer misete-gt-reader--current)
                                 (= (overlay-start misete-gt-reader--current) (car range)))))))
    (when changed
      (if (and misete-gt-reader--current (overlay-buffer misete-gt-reader--current))
          (move-overlay misete-gt-reader--current (car range) (cdr range))
        (setq misete-gt-reader--current (make-overlay (car range) (cdr range)))
        (overlay-put misete-gt-reader--current 'face 'misete-gt-current)))
    (if misete-gt-follow-point
        (let ((target (cond (word (car word))
                            (changed (car range)))))
          (when (and target (/= target (point)))
            (misete-gt-reader--move-point target)))
      (when changed
        (dolist (window (get-buffer-window-list (current-buffer) nil t))
          (unless (pos-visible-in-window-p (car range) window)
            (set-window-point window (car range))))))))

;;;; Playing

(defun misete-gt-reader--start-player (id)
  "Return a new player for the video ID.
mpv on its video file, or the browser tab showing it for a video that
plays in the browser."
  (if (misete-gt-browser-video-p id)
      (misete-gt-browser-player-start id)
    (misete-gt-mpv-start
     (expand-file-name (alist-get 'video (misete-gt-read-source id))
                       (misete-gt-video-directory id)))))

(defun misete-gt-reader--player ()
  "Return the buffer's player, starting one for the video if needed."
  (unless (misete-gt-player-live-p misete-gt-reader--player)
    (misete-gt-reader--quit-player)
    (setq misete-gt-reader--player (misete-gt-reader--start-player misete-gt-reader-id))
    (let ((buffer (current-buffer)))
      (misete-gt-player-set-on-position
       misete-gt-reader--player
       (lambda (seconds)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer (misete-gt-reader--follow seconds)))))))
  misete-gt-reader--player)

(defun misete-gt-reader--quit-player ()
  "Stop the buffer's player, if any: terminate mpv, or pause the browser's video."
  (misete-gt-player-quit misete-gt-reader--player)
  (setq misete-gt-reader--player nil))

(defun misete-gt-reader-play-time (time)
  "Return the (START . END) to play, in milliseconds, for TIME.
TIME is the (START . END) of a range.  The padding options widen it,
or narrow it when they are negative.  The result starts at 0 or later,
and ends at least 10 milliseconds after it starts."
  (let ((start (max 0 (- (car time) misete-gt-play-padding-before))))
    (cons start (max (+ start 10) (+ (cdr time) misete-gt-play-padding-after)))))

(defun misete-gt-reader-play-range (range)
  "Play RANGE, (BEG . END) buffer positions, and highlight it while it plays."
  (let* ((time (misete-gt-reader-range-time range))
         (play (misete-gt-reader-play-time time))
         (buffer (current-buffer))
         (player (misete-gt-reader--player)))
    (misete-gt-player-stop player)
    (setq misete-gt-reader--last-range range
          misete-gt-reader--follow-from (car time)
          misete-gt-reader--playing (make-overlay (car range) (cdr range)))
    (overlay-put misete-gt-reader--playing 'face 'misete-gt-playing)
    (let ((overlay misete-gt-reader--playing))
      (misete-gt-player-play player
                             (/ (car play) 1000.0)
                             (/ (cdr play) 1000.0)
                             (lambda ()
                               (delete-overlay overlay)
                               (when (buffer-live-p buffer)
                                 (with-current-buffer buffer
                                   (when (eq misete-gt-reader--playing overlay)
                                     (setq misete-gt-reader--playing nil)))))))))

(defun misete-gt-play-toggle ()
  "Pause if the video plays; otherwise play on without stopping.
Playing starts at the sentence at point, or resumes where playback
paused when point is still in the sentence being followed."
  (interactive)
  (let ((player (misete-gt-reader--player)))
    (if (not (misete-gt-player-paused-p player))
        (misete-gt-player-stop player)
      (let ((sentence (or (misete-gt-reader-range 'misete-gt-sentence)
                          (user-error "No sentence here"))))
        (if (and misete-gt-reader--current
                 (overlay-buffer misete-gt-reader--current)
                 (= (overlay-start misete-gt-reader--current) (car sentence)))
            (misete-gt-player-resume player)
          (let ((time (misete-gt-reader-range-time sentence)))
            (setq misete-gt-reader--follow-from (car time))
            (misete-gt-player-play-from
             player (/ (car (misete-gt-reader-play-time time)) 1000.0))))))))

(defun misete-gt-reader-time-at-point ()
  "Return the time, in milliseconds, where playing from point starts.
It is the start of the word at point, or of the character at point if
it has no word; on an empty line, the start of the next sentence."
  (let* ((word (misete-gt-reader-word-range))
         (pos (cond (word (car word))
                    ((get-text-property (point) 'misete-gt-start) (point))
                    (t (car (misete-gt-reader-range 'misete-gt-sentence))))))
    (and pos (get-text-property pos 'misete-gt-start))))

(defun misete-gt-play-from-point ()
  "Play the video on, without stopping, from the word at point."
  (interactive)
  (let ((ms (or (misete-gt-reader-time-at-point) (user-error "Nothing to play here"))))
    (setq misete-gt-reader--follow-from ms)
    (misete-gt-player-play-from (misete-gt-reader--player)
                                (/ (max 0 (- ms misete-gt-play-padding-before)) 1000.0))))

(defun misete-gt-play-sentence ()
  "Play the sentence at point."
  (interactive)
  (misete-gt-reader-play-range (or (misete-gt-reader-range 'misete-gt-sentence)
                                   (user-error "No sentence here"))))

(defun misete-gt-play-phrase ()
  "Play the phrase at point."
  (interactive)
  (misete-gt-reader-play-range (or (misete-gt-reader-range 'misete-gt-phrase)
                                   (user-error "No phrase here"))))

(defun misete-gt-reader--call (command what)
  "Call COMMAND interactively, or report that WHAT is not available."
  (if (commandp command)
      (call-interactively command)
    (user-error "No command for %s: `%s' is not available" what command)))

(defun misete-gt-define ()
  "Show the definition of the word at point (`misete-gt-define-command')."
  (interactive)
  (misete-gt-reader--call misete-gt-define-command "definitions"))

(defun misete-gt-translate ()
  "Translate the sentence at point (`misete-gt-translate-command')."
  (interactive)
  (misete-gt-reader--call misete-gt-translate-command "translation"))

(defun misete-gt-translate-clear ()
  "Remove the translations (`misete-gt-translate-clear-command')."
  (interactive)
  (misete-gt-reader--call misete-gt-translate-clear-command "removing translations"))

(defun misete-gt-play-word ()
  "Play the word at point."
  (interactive)
  (when misete-gt-reader--cue-timed
    (user-error "Subtitles have no word times: S-RET plays the sentence"))
  (misete-gt-reader-play-range (or (misete-gt-reader-word-range)
                                   (user-error "No word here"))))

(defun misete-gt-replay ()
  "Play again the last sentence, phrase or word played."
  (interactive)
  (misete-gt-reader-play-range (or misete-gt-reader--last-range
                                   (user-error "Nothing played yet"))))

(defun misete-gt-quit ()
  "After confirmation, close the transcript and its video.
The connection to mpv is closed, mpv is terminated, which closes the
video window, and the transcript buffer is killed.  A video playing in
the browser is paused; its tab stays open."
  (interactive)
  (when (y-or-n-p "Quit this transcript and close its video? ")
    (misete-gt-reader--quit-player)
    (quit-window t)))

(defun misete-gt-stop ()
  "Stop playing."
  (interactive)
  (when misete-gt-reader--player
    (misete-gt-player-stop misete-gt-reader--player)))

(provide 'misete-gt-reader)

;;; misete-gt-reader.el ends here
