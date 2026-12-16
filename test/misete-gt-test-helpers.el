;;; misete-gt-test-helpers.el --- Scaffolding for the misete-gt suite  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Shared helpers for the ERT suite.  Every test that touches the media
;; library gets a temporary one.  No test uses the network: the YouTube
;; tests run test/fixtures/fake-yt-dlp in place of yt-dlp.  Tests that
;; need ffmpeg, ffprobe or shasum skip themselves when the program is
;; missing.

;;; Code:

;; Prefer .el over .elc when the source is newer.  Without this a stale
;; .elc left by an earlier `make compile' shadows the current source.
(setq load-prefer-newer t)

(require 'ert)
(require 'misete-gt)

(defconst misete-gt-test-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory of the test files.")

(defun misete-gt-test-fixture (name)
  "Return the absolute name of the fixture NAME."
  (expand-file-name (concat "fixtures/" name) misete-gt-test-directory))

(defun misete-gt-test--program-version (program)
  "Return the first line PROGRAM prints for its version, or \"missing\"."
  (if (executable-find program)
      (car (process-lines-ignore-status program
                                        (if (string-prefix-p "ff" program) "-version" "--version")))
    "missing"))

;; Print what the run uses, so environment drift is visible in the log.
(message "test-env: emacs %s" emacs-version)
(dolist (program '("ffmpeg" "ffprobe" "shasum"))
  (message "test-env: %s: %s" program (misete-gt-test--program-version program)))

(defmacro misete-gt-test-with-library (&rest body)
  "Run BODY with `misete-gt-media-directory' bound to a new empty directory.
The directory is deleted afterwards."
  (declare (indent 0) (debug t))
  (let ((dir (make-symbol "dir")))
    `(let* ((,dir (make-temp-file "misete-gt-test-" t))
            (misete-gt-media-directory ,dir))
       (unwind-protect (progn ,@body)
         (delete-directory ,dir t)))))

(defun misete-gt-test-wait (predicate &optional seconds)
  "Process events until PREDICATE returns non-nil or SECONDS pass.
SECONDS defaults to 30.  Return PREDICATE's last value."
  (let ((deadline (+ (float-time) (or seconds 30))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (funcall predicate)))

(defmacro misete-gt-test-run (form)
  "Evaluate FORM, which takes ON-DONE and ON-ERROR as its last arguments.
FORM is a call missing those two arguments; they are appended.  Wait
for one of them to be called and return (done . RECORD) or
\(error . MESSAGE)."
  (let ((result (make-symbol "result")))
    `(let ((,result nil))
       (,@form (lambda (record) (setq ,result (cons 'done record)))
               (lambda (text) (setq ,result (cons 'error text))))
       (misete-gt-test-wait (lambda () ,result))
       ,result)))

(defun misete-gt-test-skip-unless-programs (&rest programs)
  "Skip the current test unless every program in PROGRAMS is installed."
  (dolist (program programs)
    (unless (executable-find program)
      (ert-skip (format "%s is not installed" program)))))

(defvar misete-gt-test-video-seconds 1
  "Length of the videos made by `misete-gt-test-make-video'.")

(defun misete-gt-test-make-video (file &rest streams)
  "Make a video FILE of `misete-gt-test-video-seconds' with ffmpeg.
STREAMS are subtitle files added as subtitle streams, each a cons
\(SRT-FILE . LANGUAGE), LANGUAGE nil for none."
  (apply #'call-process "ffmpeg" nil nil nil
         (append
          (list "-nostdin" "-v" "error" "-y"
                "-f" "lavfi" "-i" (format "color=c=black:s=64x48:d=%s"
                                          misete-gt-test-video-seconds)
                "-f" "lavfi" "-i" (format "sine=f=440:d=%s" misete-gt-test-video-seconds))
          (mapcan (lambda (s) (list "-i" (car s))) streams)
          (list "-map" "0" "-map" "1")
          (seq-mapcat (lambda (i) (list "-map" (number-to-string (+ 2 i))))
                      (number-sequence 0 (1- (length streams))))
          (list "-c:v" "libx264" "-c:a" "aac" "-c:s" "srt")
          (seq-mapcat (lambda (i)
                        (when-let* ((language (cdr (nth i streams))))
                          (list (format "-metadata:s:s:%d" i)
                                (concat "language=" language))))
                      (number-sequence 0 (1- (length streams))))
          (list "-shortest" file)))
  file)

(defun misete-gt-test-write (file text)
  "Write TEXT into FILE and return FILE."
  (with-temp-file file (insert text))
  file)

(provide 'misete-gt-test-helpers)

;;; misete-gt-test-helpers.el ends here
