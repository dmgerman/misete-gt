;;; misete-gt.el --- Study videos with their transcripts  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; Author: Daniel M. German <dmg@uvic.ca>
;; Maintainer: Daniel M. German <dmg@uvic.ca>
;; URL: https://github.com/dmgerman/misete-gt
;; Version: 0.1.0
;; Package-Requires: ((emacs "31.1"))
;; Keywords: multimedia, languages
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; misete-gt makes it possible to study a video in Emacs: read its
;; transcript, move through it sentence by sentence and play any part
;; of it.  The first language is Japanese.
;;
;; This version adds videos to the media library:
;;
;; - `misete-gt-add-youtube' downloads a video from YouTube (or another
;;   site yt-dlp supports), its metadata, and the uploader's subtitles
;;   if there are any.  Automatic captions are never downloaded.
;; - `misete-gt-add-file' copies a local video into the library, with
;;   its metadata (from ffprobe) and its subtitles: subtitle files next
;;   to it, and text subtitle streams inside it.
;;
;; Both run in the background.  Each video gets a directory under
;; `misete-gt-media-directory' with a source record, source.json.
;; See readme.org for the details.

;;; Code:

(require 'misete-gt-library)
(require 'misete-gt-process)

(defcustom misete-gt-yt-dlp-program "yt-dlp"
  "The yt-dlp program."
  :type 'string
  :group 'misete-gt)

(defcustom misete-gt-ffmpeg-program "ffmpeg"
  "The ffmpeg program."
  :type 'string
  :group 'misete-gt)

(defcustom misete-gt-ffprobe-program "ffprobe"
  "The ffprobe program."
  :type 'string
  :group 'misete-gt)

(defcustom misete-gt-hash-command '("shasum" "-a" "256")
  "Command printing the SHA-256 hash of the file given as its last argument.
The hash is the first word of its output."
  :type '(repeat string)
  :group 'misete-gt)

(defcustom misete-gt-youtube-format
  "bv*[height<=720][vcodec^=avc1]+ba[ext=m4a]/b[height<=720]/b"
  "The yt-dlp format of the videos downloaded.
The default is H.264 video of at most 720 lines with AAC audio, which
every player reads, and anything else when that is not available."
  :type 'string
  :group 'misete-gt)

;;;; Common

(defun misete-gt--check-programs (programs)
  "Signal a `user-error' if a program in PROGRAMS is not installed."
  (when-let* ((missing (misete-gt-process-missing programs)))
    (user-error "Not installed, needed by misete-gt: %s" (string-join missing ", "))))

(defun misete-gt--fail (on-error format-string &rest args)
  "Report a failure: FORMAT-STRING formatted with ARGS.
The message is shown and logged, and passed to ON-ERROR if it is
non-nil."
  (let ((text (apply #'format format-string args)))
    (misete-gt-process-log "error: %s" text)
    (message "misete-gt: %s (see buffer %s)" text misete-gt-process-log-buffer)
    (when on-error (funcall on-error text))))

(defun misete-gt--done (id on-done)
  "Report that the video ID is in the library, and call ON-DONE with its record."
  (let ((record (misete-gt-read-source id)))
    (message "misete-gt: %s is in the library: %s" id
             (or (alist-get 'title record) ""))
    (when on-done (funcall on-done record))))

(defun misete-gt--now ()
  "Return the current time as an ISO 8601 string."
  (format-time-string "%FT%T%z"))

;;;; YouTube

(defun misete-gt-yt-dlp-arguments (id url)
  "Return the yt-dlp arguments that download the video at URL as ID.
They download the video, its info JSON and the uploader's subtitles in
`misete-gt-subtitle-languages'; never automatic captions."
  (list "--no-progress" "--no-playlist"
        "-f" misete-gt-youtube-format
        "--merge-output-format" "mp4"
        "--write-info-json"
        "--write-subs"
        "--sub-langs" (mapconcat (lambda (language) (concat language "(-.*)?"))
                                 misete-gt-subtitle-languages ",")
        "--sub-format" "vtt"
        "-o" (concat id ".%(ext)s")
        "--" url))

;;;###autoload
(defun misete-gt-add-youtube (url &optional on-done on-error)
  "Add the video at URL to the library, in the background.
URL is a YouTube video, or a video on another site yt-dlp supports.
The video, its metadata and the uploader's subtitles are downloaded
into the video's directory.  When it is in the library, ON-DONE, if
non-nil, is called with its source record; if something fails,
ON-ERROR, if non-nil, is called with the message."
  (interactive "sVideo URL: ")
  (misete-gt--check-programs (list misete-gt-yt-dlp-program misete-gt-ffmpeg-program))
  (if-let* ((id (misete-gt-youtube-id url)))
      (misete-gt--youtube-start id url on-done on-error)
    (misete-gt-process-run
     "id" (list misete-gt-yt-dlp-program "--no-playlist" "--skip-download"
                "--print" "%(extractor_key)s-%(id)s" "--" url)
     (lambda (status out err)
       (if (zerop status)
           (misete-gt--youtube-start (misete-gt-slug (downcase (string-trim out)))
                                     url on-done on-error)
         (misete-gt--fail on-error "yt-dlp cannot read %s: %s" url
                          (misete-gt-process-tail err 1)))))))

(defun misete-gt--youtube-start (id url on-done on-error)
  "Download the video at URL as ID, unless it is in the library.
ON-DONE and ON-ERROR are as in `misete-gt-add-youtube'."
  (if (misete-gt-in-library-p id)
      (misete-gt--done id on-done)
    (let ((dir (misete-gt-video-directory id)))
      (make-directory dir t)
      (message "misete-gt: downloading %s..." id)
      (misete-gt-process-run
       "yt-dlp" (cons misete-gt-yt-dlp-program (misete-gt-yt-dlp-arguments id url))
       (lambda (status _out err)
         (if (zerop status)
             (misete-gt--youtube-finish id url on-done on-error)
           (misete-gt--fail on-error "yt-dlp could not download %s: %s%s" url
                            (misete-gt-process-tail err 1)
                            (if (string-match-p "HTTP Error 403" err)
                                " (yt-dlp may be out of date; upgrade it)"
                              ""))))
       dir))))

(defun misete-gt--youtube-finish (id url on-done on-error)
  "Write the source record of ID, downloaded from URL.
ON-DONE and ON-ERROR are as in `misete-gt-add-youtube'."
  (let* ((dir (misete-gt-video-directory id))
         (video (concat id ".mp4"))
         (info-file (concat id ".info.json"))
         (info (misete-gt-read-json-file (expand-file-name info-file dir))))
    (if (not (file-exists-p (expand-file-name video dir)))
        (misete-gt--fail on-error "yt-dlp did not write %s" video)
      (misete-gt-write-source
       id
       `((id . ,id)
         (kind . "youtube")
         (url . ,url)
         (added . ,(misete-gt--now))
         (title . ,(alist-get 'title info))
         (channel . ,(alist-get 'channel info))
         (duration . ,(alist-get 'duration info))
         (language . ,(alist-get 'language info))
         (video . ,video)
         (info . ,(and info info-file))
         (subtitles
          . ,(vconcat
              (mapcar (lambda (file)
                        `((file . ,file)
                          (language . ,(misete-gt-subtitle-language file id))
                          (origin . "uploader")))
                      (directory-files dir nil (rx-to-string
                                                `(seq string-start ,id "." (+ any)
                                                      ".vtt" string-end))))))))
      (misete-gt--done id on-done))))

;;;; Local files

;;;###autoload
(defun misete-gt-add-file (file name &optional title on-done on-error)
  "Copy the video FILE into the library as NAME, in the background.
The video's id is NAME followed by a short hash of FILE's content, so
the same file is not added twice.  TITLE is recorded as its title (NAME
if nil).  Subtitle files next to FILE and text subtitle streams inside
it are kept.  ON-DONE and ON-ERROR are as in `misete-gt-add-youtube'."
  (interactive
   (let* ((file (read-file-name "Video file: " nil nil t))
          (name (read-string "Name in the library: " (file-name-base file))))
     (list file name (read-string "Title: " name))))
  (misete-gt--check-programs (list (car misete-gt-hash-command) "cp"
                                   misete-gt-ffprobe-program misete-gt-ffmpeg-program))
  (let ((file (expand-file-name file)))
    (unless (file-regular-p file)
      (user-error "Not a file: %s" file))
    (misete-gt-slug name)               ; signal an error early on a bad name
    (message "misete-gt: hashing %s..." (file-name-nondirectory file))
    (misete-gt-process-run
     "hash" (append misete-gt-hash-command (list file))
     (lambda (status out err)
       (if (not (zerop status))
           (misete-gt--fail on-error "cannot hash %s: %s" file (misete-gt-process-tail err 1))
         (let* ((hash (car (split-string out)))
                (existing (misete-gt-find-by-hash hash)))
           (if existing
               (misete-gt--done existing on-done)
             (misete-gt--file-copy (list :file file :id (misete-gt-local-id name hash)
                                         :title (or title name)
                                         :on-done on-done :on-error on-error)))))))))

(defun misete-gt--file-copy (job)
  "Copy the video of JOB into its directory, then probe it.
JOB is a plist with :file, :id, :title, :on-done and :on-error."
  (let* ((id (plist-get job :id))
         (dir (misete-gt-video-directory id))
         (video (concat id "." (downcase (or (file-name-extension (plist-get job :file)) "video")))))
    (make-directory dir t)
    (message "misete-gt: copying %s..." id)
    (misete-gt-process-run
     "cp" (list "cp" (plist-get job :file) (expand-file-name video dir))
     (lambda (status _out err)
       (if (zerop status)
           (misete-gt--file-probe (append (list :video video :dir dir) job))
         (misete-gt--fail (plist-get job :on-error) "cannot copy %s: %s"
                          (plist-get job :file) (misete-gt-process-tail err 1)))))))

(defun misete-gt--file-probe (job)
  "Run ffprobe on the copied video of JOB and save its output.
JOB is the plist of `misete-gt--file-copy' with :video and :dir."
  (misete-gt-process-run
   "ffprobe" (list misete-gt-ffprobe-program "-v" "error" "-print_format" "json"
                   "-show_format" "-show_streams" (plist-get job :video))
   (lambda (status out err)
     (if (not (zerop status))
         (misete-gt--fail (plist-get job :on-error) "ffprobe cannot read %s: %s"
                          (plist-get job :video) (misete-gt-process-tail err 1))
       (with-temp-file (expand-file-name "ffprobe.json" (plist-get job :dir))
         (setq buffer-file-coding-system 'utf-8-unix)
         (insert out))
       (misete-gt--file-subtitles
        (append (list :ffprobe (json-parse-string out :object-type 'alist :array-type 'list
                                                  :null-object nil :false-object nil))
                job))))
   (plist-get job :dir)))

(defun misete-gt--file-subtitles (job)
  "Copy the subtitle files next to the video of JOB; extract its text streams.
JOB is the plist of `misete-gt--file-probe' with :ffprobe."
  (let* ((id (plist-get job :id))
         (dir (plist-get job :dir))
         (sidecars (mapcar (lambda (subtitle)
                             (let ((target (misete-gt-sidecar-target
                                            subtitle (plist-get job :file) id)))
                               (copy-file subtitle (expand-file-name target dir) t)
                               target))
                           (misete-gt-sidecar-subtitles (plist-get job :file))))
         (streams (misete-gt-subtitle-streams (plist-get job :ffprobe)))
         (text (seq-filter (lambda (s) (eq (alist-get 'kind s) 'text)) streams))
         (job (append (list :sidecars sidecars :streams streams) job)))
    (if (null text)
        (misete-gt--file-finish job)
      (misete-gt-process-run
       "ffmpeg" (append (list misete-gt-ffmpeg-program "-nostdin" "-v" "error" "-y"
                              "-i" (plist-get job :video))
                        (mapcan (lambda (s)
                                  (list "-map" (format "0:%d" (alist-get 'index s))
                                        (misete-gt-extracted-subtitle-name id s)))
                                text))
       (lambda (status _out err)
         (if (zerop status)
             (misete-gt--file-finish job)
           (misete-gt--fail (plist-get job :on-error)
                            "ffmpeg cannot extract the subtitles of %s: %s"
                            (plist-get job :video) (misete-gt-process-tail err 1))))
       dir))))

(defun misete-gt--file-finish (job)
  "Write the source record of the local video of JOB.
JOB is the plist of `misete-gt--file-subtitles'."
  (let* ((id (plist-get job :id))
         (ffprobe (plist-get job :ffprobe))
         (duration (alist-get 'duration (alist-get 'format ffprobe))))
    (misete-gt-write-source
     id
     `((id . ,id)
       (kind . "local")
       (path . ,(plist-get job :file))
       (added . ,(misete-gt--now))
       (title . ,(plist-get job :title))
       (duration . ,(and duration (string-to-number duration)))
       (video . ,(plist-get job :video))
       (ffprobe . "ffprobe.json")
       (subtitles
        . ,(vconcat
            (mapcar (lambda (file)
                      `((file . ,file)
                        (language . ,(misete-gt-subtitle-language file id))
                        (origin . "sidecar")))
                    (plist-get job :sidecars))
            (seq-keep (lambda (s)
                        (when (eq (alist-get 'kind s) 'text)
                          `((file . ,(misete-gt-extracted-subtitle-name id s))
                            (language . ,(alist-get 'language s))
                            (origin . "embedded")
                            (stream . ,(alist-get 'index s)))))
                      (plist-get job :streams))))
       (image_subtitles
        . ,(vconcat
            (seq-keep (lambda (s)
                        (when (eq (alist-get 'kind s) 'image)
                          `((stream . ,(alist-get 'index s))
                            (codec . ,(alist-get 'codec s))
                            (language . ,(alist-get 'language s)))))
                      (plist-get job :streams))))))
    (misete-gt--done id (plist-get job :on-done))))

(provide 'misete-gt)

;;; misete-gt.el ends here
