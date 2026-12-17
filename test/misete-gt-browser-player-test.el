;;; misete-gt-browser-player-test.el --- Tests for the browser player  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The browser tab as the player.  browser-gt is stubbed: the tabs are
;; literal plists, and a stand-in page answers each operation the
;; player's script asks for.  Timers are not started; the tests call
;; the reading of the page themselves.

;;; Code:

(require 'misete-gt-test-helpers)

(defvar misete-gt-test-page nil
  "Function of the operation and its arguments, returning the page's answer.
The answer is an alist, encoded as the page would; nil means no answer.")

(defvar misete-gt-test-tabs nil
  "The tabs the stubbed browser has.")

(defun misete-gt-test--page-answer (code)
  "Return the stand-in page's answer to the player script CODE.
Record the operation in `misete-gt-test-ops'."
  (string-match "(\\(\"[a-z-]+\"\\), \\(.*\\))\\'" code)
  (let ((op (json-parse-string (match-string 1 code)))
        (args (json-parse-string (match-string 2 code) :object-type 'alist)))
    (push (cons op args) misete-gt-test-ops)
    (when-let* ((answer (funcall misete-gt-test-page op args)))
      (list :result (list (list :result (json-encode answer)))))))

(defvar misete-gt-test-ops nil
  "The operations the stand-in page received, the last first.")

(defmacro misete-gt-test-with-page (&rest body)
  "Run BODY with browser-gt stubbed by the stand-in page and tabs."
  (declare (indent 0) (debug t))
  `(let ((misete-gt-test-ops nil)
         (requests nil))
     (cl-letf (((symbol-function 'browser-gt-browser-tabs) (lambda (&rest _) misete-gt-test-tabs))
               ((symbol-function 'browser-gt-request)
                (lambda (name &optional payload &rest _)
                  (push (cons name payload) requests)
                  (pcase name
                    ("EVAL_IN_ACTIVE_TAB"
                     (should (equal (plist-get payload :world) "MAIN"))
                     (should (equal (plist-get payload :tabId) 42))
                     (misete-gt-test--page-answer (plist-get payload :code)))
                    (_ '(:status "ok")))))
               ((symbol-function 'browser-gt-request-async)
                (lambda (_name payload callback &rest _)
                  (funcall callback (misete-gt-test--page-answer (plist-get payload :code)))))
               ((symbol-function 'run-at-time) (lambda (&rest _) nil))
               ((symbol-function 'y-or-n-p)
                (lambda (prompt) (error "Unexpected prompt: %s" prompt))))
       ,@body)))

(defun misete-gt-test--netflix-tab (&optional active)
  "Return the tab showing Netflix's video 70171896; ACTIVE if non-nil."
  (list :id 42 :url "https://www.netflix.com/watch/70171896?trackId=1" :active active
        :browser-gt-browser "chrome"))

(defun misete-gt-test--write-browser-video ()
  "Add the browser video netflix-70171896, with the TTML fixture as subtitles."
  (let ((dir (misete-gt-video-directory "netflix-70171896")))
    (make-directory dir t)
    (copy-file (misete-gt-test-fixture "subtitles.ttml")
               (expand-file-name "netflix-70171896.ja.ttml" dir))
    (misete-gt-write-source "netflix-70171896"
                            '((id . "netflix-70171896") (kind . "browser") (site . "netflix")
                              (site-id . "70171896")
                              (url . "https://www.netflix.com/watch/70171896")
                              (title . "テスト")
                              (subtitles . (((file . "netflix-70171896.ja.ttml")
                                             (language . "ja"))))))))

(defun misete-gt-test--simple-page (state)
  "Return a page function answering from the alist in the cell STATE.
play-range, play-from and resume start playing, pause pauses."
  (lambda (op args)
    (pcase op
      ("play-range" (setcar state `((time . ,(alist-get 'start args)) (paused . nil) (ranging . t))))
      ("play-from" (setcar state `((time . ,(alist-get 'start args)) (paused . nil))))
      ("resume" (setcar state (cons '(paused . nil) (car state))))
      ("pause" (setcar state `((time . ,(alist-get 'time (car state))) (paused . t)))))
    (car state)))

(ert-deftest misete-gt-test-browser-player-finds-tab ()
  "The tab showing the video is found among the tabs, the active one first."
  (misete-gt-test-with-library
    (misete-gt-test--write-browser-video)
    (let ((misete-gt-test-tabs
           (list (list :id 1 :url "https://www.netflix.com/watch/111")
                 (list :id 2 :url "https://www.netflix.com/watch/70171896?trackId=9")
                 (list :id 3 :url "https://www.netflix.com/watch/70171896" :active t)
                 (list :id 4 :url "https://example.com/"))))
      (misete-gt-test-with-page
        (should (equal (plist-get (misete-gt-browser-video-tab "netflix-70171896") :id) 3))
        (let ((misete-gt-test-tabs (seq-take misete-gt-test-tabs 2)))
          (should (equal (plist-get (misete-gt-browser-video-tab "netflix-70171896") :id) 2)))))))

(ert-deftest misete-gt-test-browser-player-no-tab ()
  "Without a tab showing the video, the user is asked whether to open it."
  (misete-gt-test-with-library
    (misete-gt-test--write-browser-video)
    (let ((misete-gt-test-tabs nil))
      (misete-gt-test-with-page
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
          (should-error (misete-gt-browser-player-start "netflix-70171896") :type 'user-error)
          (should (equal (car requests)
                         '("OPEN_TAB" :url "https://www.netflix.com/watch/70171896"))))
        (setq requests nil)
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
          (let ((err (should-error (misete-gt-browser-player-start "netflix-70171896")
                                   :type 'user-error)))
            (should (string-match-p "Open https://www.netflix.com/watch/70171896" (cadr err)))
            (should-not requests)))))))

(ert-deftest misete-gt-test-browser-player-start-fails ()
  "A page whose player cannot be reached refuses with the likely cause."
  (misete-gt-test-with-library
    (misete-gt-test--write-browser-video)
    (let ((misete-gt-test-tabs (list (misete-gt-test--netflix-tab)))
          (misete-gt-test-page (lambda (&rest _) '((error . "player.seek() not found")))))
      (misete-gt-test-with-page
        (let ((err (should-error (misete-gt-browser-player-start "netflix-70171896")
                                 :type 'user-error)))
          (should (string-match-p "player.seek() not found.*netflix may have changed its player"
                                  (cadr err))))))))

(ert-deftest misete-gt-test-browser-player-range ()
  "A range is sent in milliseconds; its on-stop runs when the page has stopped it."
  (misete-gt-test-with-library
    (misete-gt-test--write-browser-video)
    (let* ((state (list '((time . 0) (paused . t))))
           (misete-gt-test-tabs (list (misete-gt-test--netflix-tab)))
           (misete-gt-test-page (misete-gt-test--simple-page state))
           (stopped 0))
      (misete-gt-test-with-page
        (let ((player (misete-gt-browser-player-start "netflix-70171896")))
          (misete-gt-player-play player 2.95 5.22 (lambda () (setq stopped (1+ stopped))))
          (should (equal (car misete-gt-test-ops) '("play-range" (start . 2950) (end . 5220))))
          (should-not (misete-gt-player-paused-p player))
          ;; Still playing: no on-stop.
          (misete-gt-browser-player--poll player)
          (should (= stopped 0))
          ;; An answer to a reading sent before the range is not its end.
          (misete-gt-browser-player--take
           player '((time . 2000) (paused . t))
           (1- (misete-gt-browser-player--get player :generation)))
          (should (= stopped 0))
          (should-not (misete-gt-player-paused-p player))
          ;; The page stopped the range.
          (setcar state '((time . 5225) (paused . t)))
          (misete-gt-browser-player--poll player)
          (should (= stopped 1))
          (should (misete-gt-player-paused-p player))
          (misete-gt-browser-player--poll player)
          (should (= stopped 1)))))))

(ert-deftest misete-gt-test-browser-player-stop-and-other-range ()
  "Stopping, or starting another range, runs the range's on-stop once."
  (misete-gt-test-with-library
    (misete-gt-test--write-browser-video)
    (let* ((state (list '((time . 0) (paused . t))))
           (misete-gt-test-tabs (list (misete-gt-test--netflix-tab)))
           (misete-gt-test-page (misete-gt-test--simple-page state))
           (stops nil))
      (misete-gt-test-with-page
        (let ((player (misete-gt-browser-player-start "netflix-70171896")))
          (misete-gt-player-play player 1 2 (lambda () (push 'first stops)))
          (misete-gt-player-play player 3 4 (lambda () (push 'second stops)))
          (should (equal stops '(first)))
          (misete-gt-player-stop player)
          (should (equal stops '(second first)))
          (should (equal (caar misete-gt-test-ops) "pause")))))))

(ert-deftest misete-gt-test-browser-player-failed-seek ()
  "A range the page reports as failed is shown as a warning."
  (misete-gt-test-with-library
    (misete-gt-test--write-browser-video)
    (let ((misete-gt-test-tabs (list (misete-gt-test--netflix-tab)))
          (misete-gt-test-page
           (lambda (&rest _)
             '((time . 9000) (paused . t)
               (failed . "the seek to 2950 ms did not land (at 9000 ms)"))))
          (warnings nil))
      (misete-gt-test-with-page
        (cl-letf (((symbol-function 'display-warning)
                   (lambda (_type text &rest _) (push text warnings))))
          (misete-gt-browser-player-start "netflix-70171896")
          (should (string-match-p "did not land.*netflix may have changed its player"
                                  (car warnings))))))))

(ert-deftest misete-gt-test-browser-player-lost ()
  "Three failed readings in a row stop the player, with a warning."
  (misete-gt-test-with-library
    (misete-gt-test--write-browser-video)
    (let* ((answers (list '((time . 0) (paused . nil))))
           (misete-gt-test-tabs (list (misete-gt-test--netflix-tab)))
           (misete-gt-test-page (lambda (&rest _) (car answers)))
           (warnings nil))
      (misete-gt-test-with-page
        (cl-letf (((symbol-function 'display-warning)
                   (lambda (_type text &rest _) (push text warnings))))
          (let ((player (misete-gt-browser-player-start "netflix-70171896")))
            (setcar answers nil)
            (misete-gt-browser-player--poll player)
            (misete-gt-browser-player--poll player)
            (should (misete-gt-player-live-p player))
            (should-not warnings)
            (misete-gt-browser-player--poll player)
            (should-not (misete-gt-player-live-p player))
            (should (string-match-p "lost the player in the browser" (car warnings)))))))))

(ert-deftest misete-gt-test-browser-player-paused-reads-less ()
  "While paused, the page is read once every four ticks."
  (misete-gt-test-with-library
    (misete-gt-test--write-browser-video)
    (let ((misete-gt-test-tabs (list (misete-gt-test--netflix-tab)))
          (misete-gt-test-page (lambda (&rest _) '((time . 0) (paused . t)))))
      (misete-gt-test-with-page
        (let ((player (misete-gt-browser-player-start "netflix-70171896")))
          (setq misete-gt-test-ops nil)
          (dotimes (_ 8) (misete-gt-browser-player--poll player))
          (should (= (length misete-gt-test-ops) 2)))))))

(ert-deftest misete-gt-test-browser-player-no-position-after-seek ()
  "A play command's answer has no position, so following waits for a reading."
  (misete-gt-test-with-library
    (misete-gt-test--write-browser-video)
    (let* ((state (list '((time . 700000) (paused . t))))
           (misete-gt-test-tabs (list (misete-gt-test--netflix-tab)))
           (page (misete-gt-test--simple-page state))
           ;; The page reports the old position right after the seek.
           (misete-gt-test-page (lambda (op args)
                                  (let ((answer (funcall page op args)))
                                    (if (member op '("play-range" "play-from"))
                                        (cons '(time . nil) answer)
                                      answer))))
           (positions nil))
      (misete-gt-test-with-page
        (let ((player (misete-gt-browser-player-start "netflix-70171896")))
          (misete-gt-player-set-on-position player (lambda (p) (push p positions)))
          (misete-gt-player-play player 2.95 5.22)
          (should-not positions)
          (misete-gt-browser-player--poll player)
          (should (equal positions '(2.95))))))))

(ert-deftest misete-gt-test-browser-player-reader ()
  "The reader plays a cue in the browser, follows it, and pauses on quit."
  (misete-gt-test-with-library
    (misete-gt-test--write-browser-video)
    (let* ((state (list '((time . 0) (paused . t))))
           (misete-gt-test-tabs (list (misete-gt-test--netflix-tab t)))
           (misete-gt-test-page (misete-gt-test--simple-page state))
           (misete-gt-use-yomikun nil))
      (misete-gt-test-with-page
        (let ((buffer (misete-gt-open "netflix-70171896")))
          (unwind-protect
              (with-current-buffer buffer
                (goto-char (point-min))
                (search-forward "山田")
                (misete-gt-play-sentence)
                ;; The cue 3.0-5.25 s, with the padding (50 ms before, -30 ms after).
                (should (equal (car misete-gt-test-ops) '("play-range" (start . 2950) (end . 5220))))
                ;; Following: the cue being heard is highlighted.
                (setcar state '((time . 4000) (paused . nil) (ranging . t)))
                (misete-gt-browser-player--poll misete-gt-reader--player)
                (should (string-search "山田さん"
                                       (buffer-substring (overlay-start misete-gt-reader--current)
                                                         (overlay-end misete-gt-reader--current))))
                ;; SPC while playing pauses.
                (misete-gt-play-toggle)
                (should (equal (caar misete-gt-test-ops) "pause"))
                ;; Quit pauses the video and stops reading the page.
                (let ((player misete-gt-reader--player))
                  (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
                    (misete-gt-quit))
                  (should-not (misete-gt-player-live-p player))))
            (when (buffer-live-p buffer) (kill-buffer buffer))))))))

(provide 'misete-gt-browser-player-test)

;;; misete-gt-browser-player-test.el ends here
