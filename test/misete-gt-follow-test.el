;;; misete-gt-follow-test.el --- Tests for following playback  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Finding the sentence being played, highlighting it, and SPC as a
;; play toggle.  The playing tests use a real mpv without window or
;; sound on a 2-second video, and are skipped when mpv or ffmpeg is
;; missing.

;;; Code:

(require 'misete-gt-test-helpers)

(defmacro misete-gt-test-with-two-sentences (video &rest body)
  "Run BODY in a reader of two sentences: 0.1-0.4 s and 0.9-1.3 s.
If VIDEO is non-nil, the library video is a real 2-second video."
  (declare (indent 1) (debug t))
  `(misete-gt-test-with-library
     (let ((dir (misete-gt-video-directory "v1"))
           (misete-gt-use-yomikun nil)
           (misete-gt-mpv-arguments '("--no-video" "--ao=null")))
       (make-directory (expand-file-name "cohere" dir) t)
       (when ,video
         (let ((misete-gt-test-video-seconds 2))
           (misete-gt-test-make-video (expand-file-name "v1.mp4" dir))))
       (misete-gt-write-json
        (misete-gt-transcript-file "v1")
        '((transcription . [((text . "あい。うえ。")
                             (words . [((text . "あい。") (offsets (from . 100) (to . 400)))
                                       ((text . "うえ。") (offsets (from . 900) (to . 1300)))]))])))
       (misete-gt-write-source "v1" '((id . "v1") (video . "v1.mp4")))
       (let ((buffer (misete-gt-open "v1")))
         (unwind-protect (with-current-buffer buffer ,@body)
           (kill-buffer buffer))))))

(defun misete-gt-test--sentence-text (range)
  "Return the text of RANGE, a (BEG . END), or nil."
  (and range (buffer-substring-no-properties (car range) (cdr range))))

(ert-deftest misete-gt-test-sentence-at-time ()
  "The sentence played at a time is the last one started by then."
  (misete-gt-test-with-two-sentences nil
    (should-not (misete-gt-reader-sentence-at-time 50))
    (should (equal (misete-gt-test--sentence-text (misete-gt-reader-sentence-at-time 100)) "あい。"))
    (should (equal (misete-gt-test--sentence-text (misete-gt-reader-sentence-at-time 300)) "あい。"))
    ;; During the silence between them, still the first.
    (should (equal (misete-gt-test--sentence-text (misete-gt-reader-sentence-at-time 600)) "あい。"))
    (should (equal (misete-gt-test--sentence-text (misete-gt-reader-sentence-at-time 900)) "うえ。"))
    (should (equal (misete-gt-test--sentence-text (misete-gt-reader-sentence-at-time 9000)) "うえ。"))))

(ert-deftest misete-gt-test-sentence-at-time-many ()
  "The search finds the right sentence among many."
  (misete-gt-test-with-library
    (let ((misete-gt-use-yomikun nil))
      (make-directory (expand-file-name "cohere" (misete-gt-video-directory "v1")) t)
      (copy-file (misete-gt-test-fixture "plain-40s.json") (misete-gt-transcript-file "v1"))
      (misete-gt-write-source "v1" '((id . "v1") (video . "v1.mp4")))
      (with-current-buffer (misete-gt-open "v1")
        (unwind-protect
            (seq-do (lambda (entry)
                      (should (equal (misete-gt-reader-sentence-at-time (car entry)) (cdr entry)))
                      (should (equal (misete-gt-reader-sentence-at-time (1+ (car entry))) (cdr entry))))
                    misete-gt-reader--sentence-times)
          (kill-buffer))))))

(ert-deftest misete-gt-test-follow-highlight ()
  "Following moves one highlight to the sentence being played."
  (misete-gt-test-with-two-sentences nil
    (misete-gt-reader--follow 0.05)
    (should-not misete-gt-reader--current)
    (misete-gt-reader--follow 0.2)
    (should (equal (misete-gt-test--sentence-text
                    (cons (overlay-start misete-gt-reader--current)
                          (overlay-end misete-gt-reader--current)))
                   "あい。"))
    (let ((overlay misete-gt-reader--current))
      (misete-gt-reader--follow 1.0)
      (should (eq misete-gt-reader--current overlay))
      (should (equal (misete-gt-test--sentence-text
                      (cons (overlay-start overlay) (overlay-end overlay)))
                     "うえ。")))))

(ert-deftest misete-gt-test-follow-padding ()
  "Playing from a sentence follows it, not the one before, during the padding."
  (misete-gt-test-with-two-sentences nil
    (let ((current (lambda ()
                     (misete-gt-test--sentence-text
                      (cons (overlay-start misete-gt-reader--current)
                            (overlay-end misete-gt-reader--current))))))
      ;; Playing started at the second sentence, 0.9 s, 50 ms early.
      (setq misete-gt-reader--follow-from 900)
      (misete-gt-reader--follow 0.85)
      (should (equal (funcall current) "うえ。"))
      (should (equal (point) (car (misete-gt-reader-sentence-at-time 900))))
      ;; Once playback reaches it, positions are followed as they are.
      (misete-gt-reader--follow 0.95)
      (should-not misete-gt-reader--follow-from)
      (misete-gt-reader--follow 0.85)
      (should (equal (funcall current) "あい。")))))

(ert-deftest misete-gt-test-follow-from-set-by-play ()
  "Each way of playing from a sentence records where it starts."
  (misete-gt-test-with-two-sentences nil
    (cl-letf (((symbol-function 'misete-gt-reader--player) (lambda () 'player))
              ((symbol-function 'misete-gt-player-stop) #'ignore)
              ((symbol-function 'misete-gt-player-play) #'ignore)
              ((symbol-function 'misete-gt-player-play-from) #'ignore)
              ((symbol-function 'misete-gt-player-paused-p) (lambda (_) t)))
      (goto-char (point-max))
      (search-backward "う")
      (misete-gt-play-sentence)
      (should (equal misete-gt-reader--follow-from 900))
      (setq misete-gt-reader--follow-from nil)
      (misete-gt-play-from-point)
      (should (equal misete-gt-reader--follow-from 900))
      (setq misete-gt-reader--follow-from nil)
      (misete-gt-play-toggle)
      (should (equal misete-gt-reader--follow-from 900)))))

(defun misete-gt-test--time-prefixes ()
  "Return the start times shown in the buffer, in order, as plain strings."
  (mapcar (lambda (o) (substring-no-properties (overlay-get o 'line-prefix)))
          (sort (seq-filter (lambda (o) (overlay-get o 'misete-gt-time))
                            (overlays-in (point-min) (point-max)))
                (lambda (a b) (< (overlay-start a) (overlay-start b))))))

(ert-deftest misete-gt-test-times-shown ()
  "Each sentence's start time is shown before its line, outside the text."
  (let ((misete-gt-show-times t))
    (misete-gt-test-with-two-sentences nil
      (should (equal (misete-gt-test--time-prefixes) '("[00:00.10] " "[00:00.90] ")))
      (should-not (string-search "[00:" (buffer-string)))
      (let ((overlay (car (seq-filter (lambda (o) (overlay-get o 'misete-gt-time))
                                      (overlays-at (point-min))))))
        (should (equal (overlay-get overlay 'wrap-prefix) (make-string 11 ?\s)))
        (should (eq (get-text-property 1 'face (overlay-get overlay 'line-prefix))
                    'misete-gt-time))))))

(ert-deftest misete-gt-test-times-toggle ()
  "# hides and shows the times in the buffer; the text does not change."
  (let ((misete-gt-show-times t))
    (misete-gt-test-with-two-sentences nil
      (let ((text (buffer-string)))
        (misete-gt-toggle-times)
        (should-not (misete-gt-test--time-prefixes))
        (should (equal (buffer-string) text))
        (misete-gt-toggle-times)
        (should (= (length (misete-gt-test--time-prefixes)) 2))
        (should (equal (buffer-string) text)))))
  (should (eq (keymap-lookup misete-gt-reader-mode-map "#") #'misete-gt-toggle-times)))

(ert-deftest misete-gt-test-times-off ()
  "With `misete-gt-show-times' nil, no times are shown."
  (let ((misete-gt-show-times nil))
    (misete-gt-test-with-two-sentences nil
      (should-not (misete-gt-test--time-prefixes)))))

(ert-deftest misete-gt-test-format-time ()
  "Times are minutes, seconds and hundredths; hours when asked; hundredths optional."
  (should (equal (misete-gt-reader-format-time 27160 nil) "[00:27.16]"))
  (should (equal (misete-gt-reader-format-time 754321 nil) "[12:34.32]"))
  (should (equal (misete-gt-reader-format-time 3723456 t) "[1:02:03.45]"))
  (should (equal (misete-gt-reader-format-time 27160 t) "[0:00:27.16]"))
  (let ((misete-gt-time-centiseconds nil))
    (should (equal (misete-gt-reader-format-time 27160 nil) "[00:27]"))))

(ert-deftest misete-gt-test-play-keys ()
  "SPC toggles playing; S-SPC plays on from point; S-RET plays the sentence."
  (should (eq (keymap-lookup misete-gt-reader-mode-map "SPC") #'misete-gt-play-toggle))
  (should (eq (keymap-lookup misete-gt-reader-mode-map "S-SPC") #'misete-gt-play-from-point))
  (should (eq (keymap-lookup misete-gt-reader-mode-map "S-<return>") #'misete-gt-play-sentence)))

(ert-deftest misete-gt-test-time-at-point ()
  "Playing from point starts at the word, the character, or the next sentence."
  (misete-gt-test-with-two-sentences nil
    ;; Without yomikun-gt, Emacs takes あい as one word: 0.1 s.
    (goto-char (1+ (point-min)))
    (should (equal (misete-gt-reader-time-at-point) 100))
    ;; As yomikun-gt's word い (2-3) alone, it starts at 0.2 s.
    (misete-gt-test--fake-words '(2 . 3))
    (should (equal (misete-gt-reader-time-at-point) 200))
    ;; On 。, which is in no word, the word just before it: 0.1 s.
    (goto-char (+ (point-min) 2))
    (should (equal (misete-gt-reader-time-at-point) 100))
    ;; On the empty line, the next sentence: 0.9 s.
    (goto-char (point-min)) (end-of-line) (forward-char 1)
    (should (equal (misete-gt-reader-time-at-point) 900))))

(ert-deftest misete-gt-test-play-from-point ()
  "S-SPC plays on from the word at point, past the end of its sentence."
  (misete-gt-test-skip-unless-programs "mpv" "ffmpeg")
  (misete-gt-test-with-two-sentences t
    (goto-char (1+ (point-min)))
    (misete-gt-play-from-point)
    (let ((player misete-gt-reader--player))
      ;; Starts near 0.2 s (0.15 with the padding) and runs on into the
      ;; second sentence.
      (should (misete-gt-test-wait (lambda () (let ((p (misete-gt-mpv-position player)))
                                                (and p (> p 1.0))))
                                   5))
      (should-not (misete-gt-mpv-paused-p player))
      (misete-gt-play-toggle))))

(ert-deftest misete-gt-test-play-toggle ()
  "SPC plays on and the highlight follows; SPC pauses; SPC elsewhere restarts there."
  (misete-gt-test-skip-unless-programs "mpv" "ffmpeg")
  (misete-gt-test-with-two-sentences t
    (goto-char (point-min))
    (misete-gt-play-toggle)
    (let ((player misete-gt-reader--player))
      (should (misete-gt-test-wait (lambda () (not (misete-gt-mpv-paused-p player))) 5))
      ;; It plays past the end of the first sentence into the second.
      (should (misete-gt-test-wait
               (lambda () (and misete-gt-reader--current
                               (equal (misete-gt-test--sentence-text
                                       (cons (overlay-start misete-gt-reader--current)
                                             (overlay-end misete-gt-reader--current)))
                                      "うえ。")))
               5))
      (misete-gt-play-toggle)
      (should (misete-gt-test-wait (lambda () (misete-gt-mpv-paused-p player)) 5))
      ;; Point is still at the first sentence, not the one followed:
      ;; SPC restarts there.
      (goto-char (point-min))
      (misete-gt-play-toggle)
      (should (misete-gt-test-wait
               (lambda () (let ((position (misete-gt-mpv-position player)))
                            (and position (< position 0.5))))
               5))
      (misete-gt-play-toggle))))

(defun misete-gt-test--fake-words (&rest ranges)
  "Mark RANGES, (BEG . END) pairs, as yomikun-gt words; rebuild the index."
  (let ((inhibit-read-only t))
    (dolist (range ranges)
      (add-text-properties (car range) (cdr range)
                           (list 'yomikun-gt-morph t 'begin (car range) 'end (cdr range)))))
  (setq misete-gt-reader--word-times (misete-gt-reader--index-words)))

(ert-deftest misete-gt-test-word-at-time ()
  "The word heard is the last one started, except in a gap between words."
  (misete-gt-test-with-two-sentences nil
    ;; あい。 is 1-4 (0.1-0.4 s: あ 0.1-0.2, い 0.2-0.3, 。0.3-0.4);
    ;; うえ。 starts after the empty line.
    (let ((second (+ (point-min) 5)))
      (misete-gt-test--fake-words '(1 . 2) '(2 . 3) (cons second (+ second 2)))
      (should (equal (length misete-gt-reader--word-times) 3))
      (should-not (misete-gt-reader-word-at-time 50))
      (should (equal (misete-gt-test--sentence-text (misete-gt-reader-word-at-time 150)) "あ"))
      (should (equal (misete-gt-test--sentence-text (misete-gt-reader-word-at-time 250)) "い"))
      ;; In the gap after い (0.3 s on), no word.
      (should-not (misete-gt-reader-word-at-time 600))
      (should (equal (misete-gt-test--sentence-text (misete-gt-reader-word-at-time 1000)) "うえ")))))

(ert-deftest misete-gt-test-follow-word ()
  "Following highlights the word inside the sentence; W turns it off and on."
  (misete-gt-test-with-two-sentences nil
    (misete-gt-test--fake-words '(1 . 2) '(2 . 3))
    (let ((word-overlay (lambda ()
                          (and misete-gt-reader--current-word
                               (overlay-buffer misete-gt-reader--current-word)
                               (misete-gt-test--sentence-text
                                (cons (overlay-start misete-gt-reader--current-word)
                                      (overlay-end misete-gt-reader--current-word)))))))
      (misete-gt-reader--follow 0.15)
      (should (equal (funcall word-overlay) "あ"))
      (should misete-gt-reader--current)
      (misete-gt-reader--follow 0.25)
      (should (equal (funcall word-overlay) "い"))
      ;; A gap: no word, the sentence stays.
      (misete-gt-reader--follow 0.6)
      (should-not (funcall word-overlay))
      (should (overlay-buffer misete-gt-reader--current))
      ;; Off: no word highlighted; on again: back.
      (misete-gt-toggle-follow-words)
      (should-not misete-gt-follow-words)
      (misete-gt-reader--follow 0.15)
      (should-not (funcall word-overlay))
      (misete-gt-toggle-follow-words)
      (misete-gt-reader--follow 0.15)
      (should (equal (funcall word-overlay) "あ"))
      (should (eq (keymap-lookup misete-gt-reader-mode-map "W") #'misete-gt-toggle-follow-words)))))

(ert-deftest misete-gt-test-follow-point ()
  "Point follows the word heard and stays put in a gap."
  (misete-gt-test-with-two-sentences nil
    (let ((second (+ (point-min) 5))
          (misete-gt-follow-point t))
      (misete-gt-test--fake-words '(1 . 2) '(2 . 3) (cons second (+ second 2)))
      (goto-char (point-max))
      (misete-gt-reader--follow 0.25)
      (should (= (point) 2))
      ;; In the gap after い the sentence does not change: point stays.
      (misete-gt-reader--follow 0.6)
      (should (= (point) 2))
      (misete-gt-reader--follow 1.0)
      (should (= (point) second)))))

(ert-deftest misete-gt-test-follow-point-off ()
  "With point following off, point stays where the user left it."
  (misete-gt-test-with-two-sentences nil
    (misete-gt-test--fake-words '(1 . 2) '(2 . 3))
    ;; No window shows the buffer: in batch mode nothing counts as
    ;; visible, which would move point to keep the sentence in view.
    (set-window-buffer (selected-window) (get-buffer-create "*misete-gt-test-other*"))
    (goto-char (point-max))
    (misete-gt-toggle-follow-point)
    (should-not misete-gt-follow-point)
    (misete-gt-reader--follow 0.25)
    (should (= (point) (point-max)))
    (should (eq (keymap-lookup misete-gt-reader-mode-map "F") #'misete-gt-toggle-follow-point))))

(ert-deftest misete-gt-test-quit-confirms ()
  "q asks first; no keeps everything, yes closes the video and the buffer."
  (misete-gt-test-skip-unless-programs "mpv" "ffmpeg")
  (misete-gt-test-with-two-sentences t
    (should (eq (keymap-lookup misete-gt-reader-mode-map "q") #'misete-gt-quit))
    (goto-char (point-min))
    (misete-gt-play-sentence)
    (let ((buffer (current-buffer))
          (process (misete-gt-mpv-process misete-gt-reader--player))
          (connection (misete-gt-mpv-connection misete-gt-reader--player)))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
        (misete-gt-quit))
      (should (buffer-live-p buffer))
      (should (process-live-p process))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (misete-gt-quit))
      (should-not (buffer-live-p buffer))
      (should-not (process-live-p connection))
      (should (misete-gt-test-wait (lambda () (not (process-live-p process))) 5)))))

(ert-deftest misete-gt-test-rebuild-stops-player ()
  "Rebuilding a buffer whose transcript changed stops its mpv first."
  (misete-gt-test-skip-unless-programs "mpv" "ffmpeg")
  (misete-gt-test-with-two-sentences t
    (goto-char (point-min))
    (misete-gt-play-sentence)
    (let ((process (misete-gt-mpv-process misete-gt-reader--player)))
      (should (process-live-p process))
      ;; A new transcript: the buffer is rebuilt when opened again.
      (set-file-times (misete-gt-transcript-file "v1") (time-add nil 10))
      (misete-gt-open "v1")
      (should-not misete-gt-reader--player)
      (should (misete-gt-test-wait (lambda () (not (process-live-p process))) 5)))))

(provide 'misete-gt-follow-test)

;;; misete-gt-follow-test.el ends here
