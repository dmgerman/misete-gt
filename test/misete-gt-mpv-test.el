;;; misete-gt-mpv-test.el --- Tests for misete-gt-mpv  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Playing ranges with a real mpv, without a window or sound
;; (--no-video, --ao=null), on a 2-second video made with ffmpeg.
;; Skipped when mpv or ffmpeg is missing.

;;; Code:

(require 'misete-gt-test-helpers)

(defmacro misete-gt-test-with-player (player &rest body)
  "Run BODY with PLAYER bound to an mpv playing a 2-second video."
  (declare (indent 1) (debug t))
  `(progn
     (misete-gt-test-skip-unless-programs "mpv" "ffmpeg")
     (let* ((dir (make-temp-file "misete-gt-mpv-" t))
            (video (let ((misete-gt-test-video-seconds 2))
                     (misete-gt-test-make-video (expand-file-name "v.mp4" dir))))
            (misete-gt-mpv-arguments '("--no-video" "--ao=null"))
            (,player (misete-gt-mpv-start video)))
       (unwind-protect (progn ,@body)
         (misete-gt-mpv-quit ,player)
         (delete-directory dir t)))))

(defun misete-gt-test-mpv-property (player name)
  "Return the property NAME of PLAYER's mpv, waiting for the reply."
  (let ((reply nil))
    (misete-gt-mpv-command player `("get_property" ,name) (lambda (r) (setq reply r)))
    (misete-gt-test-wait (lambda () reply) 5)
    (alist-get 'data reply)))

(ert-deftest misete-gt-test-mpv-start-paused ()
  "mpv starts paused with its socket open, and quits cleanly."
  (misete-gt-test-with-player player
                              (should (misete-gt-mpv-live-p player))
                              (should (eq (misete-gt-test-mpv-property player "pause") t))
                              (misete-gt-mpv-quit player)
                              (should-not (file-exists-p (misete-gt-mpv-socket player)))
                              (should (misete-gt-test-wait (lambda () (not (misete-gt-mpv-live-p player))) 5))))

(ert-deftest misete-gt-test-mpv-play-range ()
  "A range plays from its start and pauses at its end."
  (misete-gt-test-with-player player
                              (let ((stopped nil))
                                (misete-gt-mpv-play player 0.5 1.0 (lambda () (setq stopped t)))
                                (should (misete-gt-test-wait (lambda () stopped) 5))
                                (should (eq (misete-gt-test-mpv-property player "pause") t))
                                (let ((position (misete-gt-test-mpv-property player "time-pos")))
                                  (should (<= 1.0 position 1.25))))))

(ert-deftest misete-gt-test-mpv-loaded-when-started ()
  "mpv has loaded the file when the player is returned, so a seek works."
  (misete-gt-test-with-player player
                              (should (< 1.9 (misete-gt-test-mpv-property player "duration") 2.1))))

(ert-deftest misete-gt-test-mpv-play-seeks ()
  "A range late in the video starts there, not at the beginning.
Playing 1.2 to 1.5 from the start would take 1.5 s; from 1.2 it takes
0.3 s."
  (misete-gt-test-with-player player
                              (let ((stopped nil)
                                    (started (float-time)))
                                (misete-gt-mpv-play player 1.2 1.5 (lambda () (setq stopped (float-time))))
                                (should (misete-gt-test-wait (lambda () stopped) 5))
                                (should (< (- stopped started) 1.0)))))

(ert-deftest misete-gt-test-mpv-stop ()
  "Stopping pauses at once and ends the range."
  (misete-gt-test-with-player player
                              (let ((stopped nil))
                                (misete-gt-mpv-play player 0.0 1.9 (lambda () (setq stopped t)))
                                (misete-gt-test-wait (lambda () (> (or (misete-gt-mpv-position player) 0) 0.2)) 5)
                                (misete-gt-mpv-stop player)
                                (should stopped)
                                (should (eq (misete-gt-test-mpv-property player "pause") t))
                                (should (< (misete-gt-test-mpv-property player "time-pos") 1.5)))))

(ert-deftest misete-gt-test-mpv-missing ()
  "A missing mpv is reported before anything starts."
  (let ((misete-gt-mpv-program "misete-gt-no-such-mpv"))
    (should-error (misete-gt-mpv-start "/tmp/none.mp4") :type 'user-error)))

(provide 'misete-gt-mpv-test)

;;; misete-gt-mpv-test.el ends here
