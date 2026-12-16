;;; misete-gt-library.el --- Media library of misete-gt  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; Author: Daniel M. German <dmg@uvic.ca>
;; URL: https://github.com/dmgerman/misete-gt
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; The media library holds one directory per video under
;; `misete-gt-media-directory'.  This file names those directories,
;; reads and writes the source record of each one, and classifies
;; subtitle files and subtitle streams.  It runs no external program,
;; so everything here can be tested without yt-dlp or ffmpeg.

;;; Code:

(require 'json)
(require 'seq)
(require 'subr-x)

(defgroup misete-gt nil
  "Study videos in Emacs."
  :group 'multimedia
  :prefix "misete-gt-")

(defcustom misete-gt-media-directory
  (expand-file-name "misete-gt/media"
                    (or (getenv "XDG_DATA_HOME") "~/.local/share"))
  "Directory holding one subdirectory per video in the library."
  :type 'directory)

(defcustom misete-gt-hash-length 6
  "Number of hexadecimal digits of the content hash in a local video's id."
  :type 'natnum)

(defcustom misete-gt-subtitle-languages '("ja" "jpn")
  "Language codes of the subtitles kept with a video.
Subtitle streams inside a local video whose language is not tagged
are kept too."
  :type '(repeat string))

(defconst misete-gt-source-file "source.json"
  "Name of the source record in each video's directory.")

(defconst misete-gt-subtitle-extensions '("srt" "vtt" "ass" "ssa")
  "Extensions of subtitle files copied with a local video.")

(defconst misete-gt-text-subtitle-codecs
  '("subrip" "srt" "ass" "ssa" "webvtt" "mov_text" "text")
  "Codecs of subtitle streams that hold text.")

;;;; Ids and directories

(defconst misete-gt--youtube-id-regexp
  (rx string-start
      (? (or "http" "https") "://")
      (? (or "www." "m." "music."))
      (or (seq "youtube.com/"
               (or (seq "watch?" (? (* (not (any "#"))) "&") "v=")
                   "shorts/" "embed/" "live/" "v/"))
          "youtu.be/")
      (group (= 11 (any alnum "_-"))))
  "Regexp matching a YouTube video URL; group 1 is the video id.")

(defun misete-gt-youtube-id (url)
  "Return the YouTube video id in URL, or nil if URL is not a YouTube video."
  (let ((url (string-trim url)))
    (when (string-match misete-gt--youtube-id-regexp url)
      (match-string 1 url))))

(defun misete-gt-slug (name)
  "Return NAME made safe for a directory name.
Letters (Japanese included), digits, `_' and `-' are kept; every other
run of characters becomes one `-'.  Signal an error if nothing is left."
  (let ((slug (string-trim
               (replace-regexp-in-string "[^[:alnum:]_-]+" "-" (string-trim name))
               "-+" "-+")))
    (if (string-empty-p slug)
        (error "No usable characters in the name %S" name)
      slug)))

(defun misete-gt-local-id (name hash)
  "Return the id of a local video named NAME whose content hash is HASH.
HASH is a hexadecimal string; only its first `misete-gt-hash-length'
digits are used."
  (format "%s-%s" (misete-gt-slug name)
          (substring (downcase hash) 0 (min misete-gt-hash-length (length hash)))))

(defun misete-gt-video-directory (id)
  "Return the directory of the video ID in the library."
  (file-name-as-directory (expand-file-name id misete-gt-media-directory)))

(defun misete-gt-in-library-p (id)
  "Return non-nil if the video ID is in the library.
A video is in the library once its source record is written, which is
the last step of adding it."
  (file-exists-p (expand-file-name misete-gt-source-file
                                   (misete-gt-video-directory id))))

(defun misete-gt-library-ids ()
  "Return the ids of the videos in the library, sorted."
  (when (file-directory-p misete-gt-media-directory)
    (seq-filter #'misete-gt-in-library-p
                (directory-files misete-gt-media-directory nil "\\`[^.]"))))

(defun misete-gt-find-by-hash (hash)
  "Return the id of the local video in the library whose hash is HASH, or nil.
The same file added under another name has the same hash."
  (let ((suffix (concat "-" (substring (downcase hash) 0
                                       (min misete-gt-hash-length (length hash))))))
    (when (file-directory-p misete-gt-media-directory)
      (seq-find (lambda (id)
                  (and (string-suffix-p suffix id)
                       (misete-gt-in-library-p id)))
                (directory-files misete-gt-media-directory nil "\\`[^.]")))))

;;;; Source record

(defun misete-gt-read-source (id)
  "Return the source record of the video ID as an alist, or nil."
  (let ((file (expand-file-name misete-gt-source-file (misete-gt-video-directory id))))
    (misete-gt-read-json-file file)))

(defun misete-gt-read-json-file (file)
  "Return the JSON in FILE, as alists and lists, or nil if FILE is absent.
FILE is read as UTF-8; JSON null and false are read as nil."
  (when (file-exists-p file)
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8))
        (insert-file-contents file))
      (json-parse-buffer :object-type 'alist :array-type 'list
                         :null-object nil :false-object nil))))

(defun misete-gt-write-json (file value)
  "Write VALUE as pretty-printed UTF-8 JSON into FILE; return FILE.
An alist is written as an object; lists and vectors as arrays (a value
that must be an array even when empty is given as a vector); nil as
null."
  (with-temp-file file
    (setq buffer-file-coding-system 'utf-8-unix)
    (insert (decode-coding-string (json-serialize (misete-gt--json-value value)) 'utf-8))
    (json-pretty-print-buffer)
    (goto-char (point-max))
    (insert "\n"))
  file)

(defun misete-gt-write-source (id record)
  "Write RECORD, an alist, as the source record of the video ID.
See `misete-gt-write-json' for how values are written."
  (misete-gt-write-json
   (expand-file-name misete-gt-source-file (misete-gt-video-directory id)) record))

(defun misete-gt--json-value (value)
  "Return VALUE ready for `json-serialize'.
An alist stays an object; any other list, and a vector, becomes a
vector (a JSON array); nil becomes JSON null."
  (cond ((and (consp value) (consp (car value)) (symbolp (caar value)))
         (mapcar (lambda (pair) (cons (car pair) (misete-gt--json-value (cdr pair))))
                 value))
        ((or (consp value) (vectorp value))
         (vconcat (mapcar #'misete-gt--json-value value)))
        ((null value) :null)
        (t value)))

;;;; Subtitles

(defun misete-gt-subtitle-language (file id)
  "Return the language code in the name of subtitle FILE of video ID, or nil.
For a file named ID.LANG.EXT it is LANG."
  (let ((name (file-name-nondirectory file)))
    (when (string-match (rx-to-string `(seq string-start ,id "." (group (+ (not "."))) "."
                                            (+ (not ".")) string-end))
                        name)
      (match-string 1 name))))

(defun misete-gt-sidecar-subtitles (video-file)
  "Return the subtitle files next to VIDEO-FILE, as a list of absolute names.
They are the files in the same directory named BASE.EXT or
BASE.ANYTHING.EXT, where BASE is VIDEO-FILE's name without its
extension and EXT is in `misete-gt-subtitle-extensions'."
  (let* ((dir (file-name-directory (expand-file-name video-file)))
         (base (file-name-base video-file))
         (regexp (rx-to-string `(seq string-start ,base (? "." (+ anything)) "."
                                     (or ,@misete-gt-subtitle-extensions) string-end))))
    (directory-files dir t regexp)))

(defun misete-gt-sidecar-target (subtitle-file video-file id)
  "Return the name in the library of SUBTITLE-FILE, which is next to VIDEO-FILE.
The video's base name is replaced by ID, so BASE.ja.srt becomes
ID.ja.srt."
  (concat id (substring (file-name-nondirectory subtitle-file)
                        (length (file-name-base video-file)))))

(defun misete-gt-wanted-language-p (language)
  "Return non-nil if subtitles in LANGUAGE are kept.
LANGUAGE nil or \"und\" (not tagged) is kept."
  (or (null language)
      (equal language "und")
      (member language misete-gt-subtitle-languages)))

(defun misete-gt-subtitle-streams (ffprobe)
  "Return the subtitle streams of FFPROBE, the parsed output of ffprobe.
Each is an alist with `index', `codec', `language' and `kind', which
is `text' or `image'.  Only streams whose language is wanted (see
`misete-gt-wanted-language-p') are returned."
  (seq-keep
   (lambda (stream)
     (when (equal (alist-get 'codec_type stream) "subtitle")
       (let ((codec (alist-get 'codec_name stream))
             (language (alist-get 'language (alist-get 'tags stream))))
         (when (misete-gt-wanted-language-p language)
           `((index . ,(alist-get 'index stream))
             (codec . ,codec)
             (language . ,language)
             (kind . ,(if (member codec misete-gt-text-subtitle-codecs) 'text 'image)))))))
   (alist-get 'streams ffprobe)))

(defun misete-gt-extracted-subtitle-name (id stream)
  "Return the file name for the text subtitle STREAM of video ID.
STREAM is an element of `misete-gt-subtitle-streams'.  The stream is
written as SubRip: ID.trackN.LANG.srt."
  (format "%s.track%d.%s.srt" id (alist-get 'index stream)
          (or (alist-get 'language stream) "und")))

(provide 'misete-gt-library)

;;; misete-gt-library.el ends here
