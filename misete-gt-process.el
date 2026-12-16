;;; misete-gt-process.el --- Run external programs for misete-gt  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; Author: Daniel M. German <dmg@uvic.ca>
;; URL: https://github.com/dmgerman/misete-gt
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; misete-gt runs yt-dlp, ffprobe, ffmpeg and others in the
;; background, so Emacs stays usable while a video is downloaded or
;; copied.  `misete-gt-process-run' starts one program and calls a
;; function with its exit status and output when it finishes.  Every
;; command and every failure is written to the buffer named by
;; `misete-gt-process-log-buffer'.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'misete-gt-library)

(defconst misete-gt-process-log-buffer "*misete-gt*"
  "Name of the buffer logging the programs misete-gt runs.")

(defun misete-gt-process-log (format-string &rest args)
  "Append FORMAT-STRING formatted with ARGS to the log buffer, with the time."
  (with-current-buffer (get-buffer-create misete-gt-process-log-buffer)
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (insert (format-time-string "%H:%M:%S ")
              (apply #'format format-string args)
              "\n"))))

(defun misete-gt-process-missing (programs)
  "Return the programs in PROGRAMS not found in the variable `exec-path'.
Each element of PROGRAMS is a program name or an absolute file name."
  (seq-remove #'executable-find programs))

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

(defun misete-gt-process-check (programs)
  "Signal a `user-error' if a program in PROGRAMS is not installed."
  (when-let* ((missing (misete-gt-process-missing programs)))
    (user-error "Not installed, needed by misete-gt: %s" (string-join missing ", "))))

(defun misete-gt-process-fail (on-error format-string &rest args)
  "Report a failure: FORMAT-STRING formatted with ARGS.
The message is shown and logged, and passed to ON-ERROR if it is
non-nil."
  (let ((text (apply #'format format-string args)))
    (misete-gt-process-log "error: %s" text)
    (message "misete-gt: %s (see buffer %s)" text misete-gt-process-log-buffer)
    (when on-error (funcall on-error text))))

(defun misete-gt-process--drain (pipe)
  "Read the output still pending in PIPE, then delete it."
  (while (accept-process-output pipe 0.05))
  (delete-process pipe))

(defun misete-gt-process-tail (text lines)
  "Return the last LINES lines of TEXT."
  (string-join (last (split-string (string-trim-right text) "\n") lines) "\n"))

(defun misete-gt-process-run (label command callback &optional directory)
  "Run COMMAND in the background and call CALLBACK when it finishes.
COMMAND is a list: the program and its arguments.  LABEL names the
process in the log.  CALLBACK is called with three arguments: the
exit status (0 for success), the standard output and the standard
error, both strings.  The program runs in DIRECTORY, or in
`default-directory' if DIRECTORY is nil.  Return the process."
  (let* ((stdout (generate-new-buffer (format " *misete-gt %s*" label)))
         (stderr (generate-new-buffer (format " *misete-gt %s stderr*" label)))
         ;; A pipe of our own, so that no "Process ... finished" line is
         ;; added to the standard error.
         (stderr-pipe (make-pipe-process :name (format "misete-gt-%s-stderr" label)
                                         :buffer stderr :coding 'utf-8 :noquery t
                                         :sentinel #'ignore))
         (default-directory (or directory default-directory)))
    (misete-gt-process-log "%s: %s" label
                           (mapconcat #'shell-quote-argument command " "))
    (make-process
     :name (format "misete-gt-%s" label)
     :buffer stdout
     :stderr stderr-pipe
     :command command
     :coding 'utf-8
     :connection-type 'pipe
     :noquery t
     :sentinel
     (lambda (process _event)
       (unless (process-live-p process)
         (misete-gt-process--drain stderr-pipe)
         (let ((status (process-exit-status process))
               (out (with-current-buffer stdout (buffer-string)))
               (err (with-current-buffer stderr (buffer-string))))
           (kill-buffer stdout)
           (kill-buffer stderr)
           (if (zerop status)
               (misete-gt-process-log "%s: done" label)
             (misete-gt-process-log "%s: failed with status %d\n%s" label status
                                    (misete-gt-process-tail err 20)))
           (funcall callback status out err)))))))

(provide 'misete-gt-process)

;;; misete-gt-process.el ends here
