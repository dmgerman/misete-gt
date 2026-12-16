;;; misete-gt-reader-test.el --- Tests for misete-gt-reader  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The transcript buffer: layout, text properties, moving between
;; sentences and phrases.  The playing test uses a real mpv without
;; window or sound and is skipped when mpv or ffmpeg is missing.

;;; Code:

(require 'misete-gt-test-helpers)

(defmacro misete-gt-test-with-reader (&rest body)
  "Run BODY in the reader buffer of a library video with the 40 s fixture."
  (declare (indent 0) (debug t))
  `(misete-gt-test-with-library
    (let ((dir (misete-gt-video-directory "v1")))
      (make-directory (expand-file-name "cohere" dir) t)
      (copy-file (misete-gt-test-fixture "plain-40s.json") (misete-gt-transcript-file "v1"))
      (misete-gt-write-source "v1" '((id . "v1") (title . "テスト") (video . "v1.mp4")))
      (let ((buffer (misete-gt-open "v1")))
        (unwind-protect (with-current-buffer buffer ,@body)
          (kill-buffer buffer))))))

(ert-deftest misete-gt-test-reader-layout ()
  "One sentence per line, an empty line between sentences, read-only."
  (misete-gt-test-with-reader
   (should (derived-mode-p 'misete-gt-reader-mode))
   (should buffer-read-only)
   (should (equal (buffer-name) "*misete-gt: テスト*"))
   (let ((lines (split-string (buffer-string) "\n")))
     (should (equal (car lines) "はい、皆さんこんにちは。"))
     (should (equal (nth 1 lines) ""))
     (should (equal (nth 2 lines) "バイトサイズジャパニーズのレイラです。"))
     ;; Sentence lines alternate with empty lines.
     (should (seq-every-p #'string-empty-p
                          (seq-filter #'identity
                                      (seq-map-indexed (lambda (l i) (and (cl-oddp i) l))
                                                       (butlast lines))))))
   (should-error (insert "x") :type 'buffer-read-only)))

(ert-deftest misete-gt-test-reader-properties ()
  "Every character of the text has its times; sentence ranges have theirs."
  (misete-gt-test-with-reader
   (let* ((tr (misete-gt-transcript-read (misete-gt-transcript-file "v1")))
          (first (car (misete-gt-transcript-sentences tr))))
     (should (equal (misete-gt-reader-range 'misete-gt-sentence (point-min))
                    (cons (point-min) (+ (point-min) (- (cdr first) (car first))))))
     (should (equal (misete-gt-reader-range-time
                     (misete-gt-reader-range 'misete-gt-sentence (point-min)))
                    (misete-gt-transcript-range-time tr first)))
     (should (seq-every-p (lambda (pos)
                            (or (eq (char-after pos) ?\n)
                                (and (get-text-property pos 'misete-gt-start)
                                     (get-text-property pos 'misete-gt-end))))
                          (number-sequence (point-min) (1- (point-max))))))))

(ert-deftest misete-gt-test-reader-sentence-moves ()
  "n and p move between the starts of sentences."
  (misete-gt-test-with-reader
   (goto-char (point-min))
   (misete-gt-next-sentence)
   (should (looking-at "バイトサイズ"))
   (misete-gt-next-sentence)
   (should (looking-at "元気ですか"))
   (forward-char 2)
   (misete-gt-previous-sentence)
   (should (looking-at "バイトサイズ"))
   (misete-gt-previous-sentence)
   (should (= (point) (point-min)))
   (misete-gt-previous-sentence)
   (should (= (point) (point-min)))
   ;; From an empty line, the next sentence is the one after it.
   (goto-char (point-min))
   (end-of-line)
   (forward-char 1)
   (should (equal (car (misete-gt-reader-range 'misete-gt-sentence))
                  (save-excursion (forward-line 1) (point))))))

(ert-deftest misete-gt-test-reader-phrase-moves ()
  "f and b move between phrases inside and across sentences."
  (let ((misete-gt-phrase-max 10))
    (misete-gt-test-with-reader
     (goto-char (point-min))
     (let ((first (misete-gt-reader-range 'misete-gt-phrase)))
       (should (equal (car first) (point-min)))
       (should (<= (- (cdr first) (car first)) 10))
       (misete-gt-next-phrase)
       (should (= (point) (cdr first)))
       (misete-gt-previous-phrase)
       (should (= (point) (point-min)))))))

(ert-deftest misete-gt-test-reader-needs-transcript ()
  "A video without a transcript cannot be opened."
  (misete-gt-test-with-library
   (make-directory (misete-gt-video-directory "v2") t)
   (misete-gt-write-source "v2" '((id . "v2")))
   (should-error (misete-gt-open "v2") :type 'user-error)))

(ert-deftest misete-gt-test-reader-play ()
  "Playing a sentence highlights it until it has played."
  (misete-gt-test-skip-unless-programs "mpv" "ffmpeg")
  (misete-gt-test-with-library
   (let ((dir (misete-gt-video-directory "v1"))
         (misete-gt-mpv-arguments '("--no-video" "--ao=null")))
     (make-directory (expand-file-name "cohere" dir) t)
     (let ((misete-gt-test-video-seconds 2))
       (misete-gt-test-make-video (expand-file-name "v1.mp4" dir)))
     (misete-gt-write-json
      (misete-gt-transcript-file "v1")
      '((transcription . [((text . "あい。うえ。")
                           (words . [((text . "あい。") (offsets (from . 100) (to . 400)))
                                     ((text . "うえ。") (offsets (from . 900) (to . 1300)))]))])))
     (misete-gt-write-source "v1" '((id . "v1") (video . "v1.mp4")))
     (let* ((buffer (misete-gt-open "v1"))
            (process nil))
       (unwind-protect
           (with-current-buffer buffer
             (goto-char (point-min))
             (misete-gt-next-sentence)
             (misete-gt-play-sentence)
             (should misete-gt-reader--playing)
             (should (equal (overlay-start misete-gt-reader--playing) (point)))
             (should (misete-gt-test-wait (lambda () (null misete-gt-reader--playing)) 5))
             (should (<= 1.25 (misete-gt-mpv-position misete-gt-reader--player) 1.6))
             (misete-gt-replay)
             (should misete-gt-reader--playing)
             (setq process (misete-gt-mpv-process misete-gt-reader--player)))
         (kill-buffer buffer))
       ;; Killing the buffer stops its mpv.
       (should (misete-gt-test-wait (lambda () (not (process-live-p process))) 5))))))

(provide 'misete-gt-reader-test)

;;; misete-gt-reader-test.el ends here
