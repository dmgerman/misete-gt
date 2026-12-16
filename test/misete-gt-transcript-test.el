;;; misete-gt-transcript-test.el --- Tests for misete-gt-transcript  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Times per character, sentences and phrases, on small hand-made
;; transcripts and on fixtures/plain-40s.json, the first 40 seconds of
;; a real CrispASR transcript.

;;; Code:

(require 'misete-gt-test-helpers)

(defun misete-gt-test-transcript (text &rest runs)
  "Return a transcript of TEXT timed by RUNS, each (RUN-TEXT FROM TO)."
  (misete-gt-transcript-from-json
   `((transcription
      ((text . ,text)
       (words . ,(mapcar (lambda (run)
                           `((text . ,(nth 0 run))
                             (offsets (from . ,(nth 1 run)) (to . ,(nth 2 run)))))
                         runs)))))))

(defun misete-gt-test-texts (transcript ranges)
  "Return the texts of RANGES of TRANSCRIPT."
  (mapcar (lambda (range)
            (substring (misete-gt-transcript-text transcript) (car range) (cdr range)))
          ranges))

;;;; Times

(ert-deftest misete-gt-test-transcript-times ()
  "A run's characters share its time evenly; a space gets the gap before it."
  (let ((tr (misete-gt-test-transcript "ab cd。" '("ab" 0 200) '("cd。" 300 600))))
    (should (equal (misete-gt-transcript-text tr) "ab cd。"))
    (should (equal (misete-gt-transcript-start tr) [0 100 200 300 400 500]))
    (should (equal (misete-gt-transcript-end tr) [100 200 200 400 500 600]))
    (should (equal (misete-gt-transcript-gap tr 3) 100))
    (should (equal (misete-gt-transcript-range-time tr '(3 . 6)) '(300 . 600)))))

(ert-deftest misete-gt-test-transcript-mismatch ()
  "Text and times that do not match are an error."
  (should-error (misete-gt-test-transcript "abc" '("abd" 0 300))))

(ert-deftest misete-gt-test-transcript-segments ()
  "Several segments are one text."
  (let ((tr (misete-gt-transcript-from-json
             '((transcription ((text . "あ。") (words ((text . "あ。") (offsets (from . 0) (to . 200)))))
                              ((text . "い。") (words ((text . "い。") (offsets (from . 500) (to . 700))))))))))
    (should (equal (misete-gt-transcript-text tr) "あ。い。"))
    (should (equal (misete-gt-transcript-start tr) [0 100 500 600]))))

;;;; Sentences

(ert-deftest misete-gt-test-sentences-punctuation ()
  "Sentences end after 。?！？!, with a closing bracket kept with them."
  (let ((tr (misete-gt-test-transcript "はい。元気?「そう。」と言った!残り"
                                       '("はい。元気?「そう。」と言った!残り" 0 1800))))
    (should (equal (misete-gt-test-texts tr (misete-gt-transcript-sentences tr))
                   '("はい。" "元気?" "「そう。」" "と言った!" "残り")))))

(ert-deftest misete-gt-test-sentences-trimmed ()
  "Whitespace around a sentence is left out.
A period is not a sentence end: in Japanese text it is mostly a decimal
point, as in 8.3インチ."
  (let ((tr (misete-gt-test-transcript "Yes! No? 8.3 ok" '("Yes!" 0 400) '("No?" 500 800)
                                       '("8.3" 900 1100) '("ok" 1200 1300))))
    (should (equal (misete-gt-test-texts tr (misete-gt-transcript-sentences tr))
                   '("Yes!" "No?" "8.3 ok")))))

(ert-deftest misete-gt-test-sentences-long-split-at-pause ()
  "A sentence longer than the limit is split at its longest pause."
  ;; Pauses: 100 ms after ab, 900 ms after abcd, 50 ms after abcdef.
  (let ((tr (misete-gt-test-transcript "abcdefgh。"
                                       '("ab" 0 200) '("cd" 300 500) '("ef" 1400 1600)
                                       '("gh。" 1650 1950)))
        (misete-gt-sentence-max 6))
    (should (equal (misete-gt-test-texts tr (misete-gt-transcript-sentences tr))
                   '("abcd" "efgh。")))
    (let ((misete-gt-sentence-max 3))
      (should (equal (misete-gt-test-texts tr (misete-gt-transcript-sentences tr))
                     '("ab" "cd" "ef" "gh。"))))))

(ert-deftest misete-gt-test-phrases ()
  "A sentence longer than the phrase limit is divided at its longest pauses."
  (let* ((tr (misete-gt-test-transcript "abcdefgh。"
                                        '("ab" 0 200) '("cd" 300 500) '("ef" 1400 1600)
                                        '("gh。" 1650 1950)))
         (sentence (car (misete-gt-transcript-sentences tr))))
    (should (equal (misete-gt-test-texts tr (misete-gt-transcript-phrases tr sentence))
                   '("abcdefgh。")))
    (let ((misete-gt-phrase-max 6))
      (should (equal (misete-gt-test-texts tr (misete-gt-transcript-phrases tr sentence))
                     '("abcd" "efgh。"))))))

(ert-deftest misete-gt-test-transcript-real ()
  "On a real transcript, sentences cover the text and their times increase."
  (let* ((tr (misete-gt-transcript-read (misete-gt-test-fixture "plain-40s.json")))
         (sentences (misete-gt-transcript-sentences tr))
         (text (misete-gt-transcript-text tr)))
    (should (equal (car (misete-gt-test-texts tr sentences)) "はい、皆さんこんにちは。"))
    (should (equal (apply #'concat (misete-gt-test-texts tr sentences)) text))
    (should (< 8 (length sentences) 15))
    (should (seq-every-p (lambda (s) (<= (- (cdr s) (car s)) misete-gt-sentence-max)) sentences))
    (let ((times (mapcar (lambda (s) (misete-gt-transcript-range-time tr s)) sentences)))
      (should (seq-every-p (lambda (time) (< (car time) (cdr time))) times))
      (should (equal times (sort (copy-sequence times) (lambda (a b) (< (car a) (car b)))))))))

(provide 'misete-gt-transcript-test)

;;; misete-gt-transcript-test.el ends here
