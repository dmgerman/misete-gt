;;; misete-gt-punctuate-test.el --- Tests for misete-gt-punctuate  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Restoring punctuation with a stand-in for the language model, so no
;; test calls gptel or the network.

;;; Code:

(require 'misete-gt-test-helpers)

(defun misete-gt-test-punctuate-after-minasan (text callback)
  "Stand-in model: put 、 after every 皆さん of TEXT, then call CALLBACK.
The fixture never has 、 there, so the change is visible.  The callback
is called from a timer, as a real request would be."
  (run-at-time 0 nil callback (replace-regexp-in-string "皆さん" "皆さん、" text)))

(defmacro misete-gt-test-with-transcript (&rest body)
  "Run BODY with a library video v1 whose transcript is the 40 s fixture."
  (declare (indent 0) (debug t))
  `(misete-gt-test-with-library
    (make-directory (expand-file-name "cohere" (misete-gt-video-directory "v1")) t)
    (copy-file (misete-gt-test-fixture "plain-40s.json") (misete-gt-transcript-file "v1"))
    (misete-gt-write-source "v1" '((id . "v1") (video . "v1.mp4")))
    ,@body))

;;;; Aligning a punctuated text

(ert-deftest misete-gt-test-align-inserted-punctuation ()
  "Inserted punctuation gets the time where the character before it ends."
  (let ((tr (misete-gt-transcript-from-json
             '((transcription ((text . "あいう")
                               (words ((text . "あい") (offsets (from . 0) (to . 200)))
                                      ((text . "う") (offsets (from . 500) (to . 600)))))))
             "あい。う、")))
    (should (equal (misete-gt-transcript-text tr) "あい。う、"))
    (should (equal (misete-gt-transcript-start tr) [0 100 200 500 600]))
    (should (equal (misete-gt-transcript-end tr) [100 200 200 600 600]))))

(ert-deftest misete-gt-test-align-removed-punctuation ()
  "Timed punctuation missing from the text is skipped."
  (let ((tr (misete-gt-transcript-from-json
             '((transcription ((text . "あ、い")
                               (words ((text . "あ、") (offsets (from . 0) (to . 200)))
                                      ((text . "い") (offsets (from . 300) (to . 400)))))))
             "あい。")))
    (should (equal (misete-gt-transcript-start tr) [0 300 400]))))

(ert-deftest misete-gt-test-align-changed-text ()
  "A text with other characters changed is an error."
  (should-error (misete-gt-transcript-from-json
                 '((transcription ((text . "あい")
                                   (words ((text . "あい") (offsets (from . 0) (to . 200)))))))
                 "あう")))

;;;; Chunks and checks

(ert-deftest misete-gt-test-punctuation-chunks ()
  "Chunks cover the text, and a stretch without sentence end is split."
  (let* ((tr (misete-gt-transcript-read (misete-gt-test-fixture "plain-40s.json")))
         (text (misete-gt-transcript-text tr)))
    (should (equal (apply #'concat (misete-gt-punctuation-chunks tr)) text))
    (let ((misete-gt-punctuation-chunk 60))
      (let ((chunks (misete-gt-punctuation-chunks tr)))
        (should (equal (apply #'concat chunks) text))
        (should (< 3 (length chunks)))))
    ;; With no sentence end at all, pieces are cut at pauses.
    (let* ((plain (replace-regexp-in-string "[。？?！!]" "" text))
           (tr2 (misete-gt-transcript-read (misete-gt-test-fixture "plain-40s.json") plain))
           (misete-gt-punctuation-piece 50)
           (misete-gt-punctuation-chunk 40))
      (should (seq-every-p (lambda (c) (<= (length c) 50)) (misete-gt-punctuation-chunks tr2))))))

(ert-deftest misete-gt-test-punctuation-valid ()
  "A reply is valid only if it differs in punctuation and whitespace."
  (should (misete-gt-punctuation-valid-p "はいそうですね" "はい、そうですね。"))
  (should (misete-gt-punctuation-valid-p "はい。そう" "はいそう？"))
  (should-not (misete-gt-punctuation-valid-p "はいそうですね" "はい、そうですよね。"))
  (should-not (misete-gt-punctuation-valid-p "皆さん" "みなさん"))
  (should-not (misete-gt-punctuation-valid-p "はい" nil)))

;;;; The command

(ert-deftest misete-gt-test-punctuate ()
  "The punctuated text is written and the reader shows it."
  (misete-gt-test-with-transcript
   (let* ((misete-gt-punctuation-function #'misete-gt-test-punctuate-after-minasan)
          (result (misete-gt-test-run (misete-gt-punctuate "v1" nil))))
     (should (eq (car result) 'done))
     (let ((record (misete-gt-read-json-file (misete-gt-punctuation-file "v1"))))
       (should (equal (alist-get 'valid record) (alist-get 'chunks record)))
       (should (string-match-p "皆さん、こんにちは" (alist-get 'text record))))
     (let ((tr (misete-gt-video-transcript "v1")))
       (should (string-match-p "皆さん、こんにちは" (misete-gt-transcript-text tr))))
     (let ((buffer (misete-gt-open "v1")))
       (unwind-protect
           (with-current-buffer buffer
             (goto-char (point-min))
             (should (search-forward "皆さん、こんにちは" nil t))
             (should (get-text-property (1- (point)) 'misete-gt-start)))
         (kill-buffer buffer))))))

(ert-deftest misete-gt-test-reader-remade-after-punctuating ()
  "A reader buffer opened before punctuating shows the punctuation when reopened."
  (misete-gt-test-with-transcript
   (let ((buffer (misete-gt-open "v1")))
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (should-not (save-excursion (goto-char (point-min))
                                         (search-forward "皆さん、こんにちは" nil t))))
           (let ((misete-gt-punctuation-function #'misete-gt-test-punctuate-after-minasan))
             (misete-gt-test-run (misete-gt-punctuate "v1" nil)))
           (should (eq (misete-gt-open "v1") buffer))
           (with-current-buffer buffer
             (should (save-excursion (goto-char (point-min))
                                     (search-forward "皆さん、こんにちは" nil t)))))
       (kill-buffer buffer)))))

(ert-deftest misete-gt-test-reader-keeps-point-when-unchanged ()
  "Reopening an unchanged transcript keeps point."
  (misete-gt-test-with-transcript
   (let ((buffer (misete-gt-open "v1")))
     (unwind-protect
         (progn
           (with-current-buffer buffer (goto-char 30))
           (misete-gt-open "v1")
           (with-current-buffer buffer (should (= (point) 30))))
       (kill-buffer buffer)))))

(ert-deftest misete-gt-test-punctuate-invalid-reply-kept ()
  "A reply that changes other characters keeps Cohere's chunk."
  (misete-gt-test-with-transcript
   (let* ((misete-gt-punctuation-chunk 60)
          (calls 0)
          (misete-gt-punctuation-function
           (lambda (text callback)
             (setq calls (1+ calls))
             ;; The first chunk comes back changed, the others punctuated.
             (funcall callback (if (= calls 1) (concat text "余計")
                                 (concat text "。")))))
          (result (misete-gt-test-run (misete-gt-punctuate "v1" nil)))
          (record (misete-gt-read-json-file (misete-gt-punctuation-file "v1"))))
     (should (eq (car result) 'done))
     (should (equal (alist-get 'valid record) (1- (alist-get 'chunks record))))
     (should-not (string-match-p "余計" (alist-get 'text record))))))

(ert-deftest misete-gt-test-punctuate-all-fail ()
  "If no chunk can be punctuated, nothing is written and the error is reported."
  (misete-gt-test-with-transcript
   (let* ((misete-gt-punctuation-function (lambda (_text callback) (funcall callback nil)))
          (result (misete-gt-test-run (misete-gt-punctuate "v1" nil))))
     (should (eq (car result) 'error))
     (should-not (file-exists-p (misete-gt-punctuation-file "v1"))))))

(ert-deftest misete-gt-test-punctuate-skips-done ()
  "A punctuated transcript is not punctuated again unless asked."
  (misete-gt-test-with-transcript
   (let ((misete-gt-punctuation-function #'misete-gt-test-punctuate-after-minasan))
     (misete-gt-test-run (misete-gt-punctuate "v1" nil))
     (let ((misete-gt-punctuation-function (lambda (&rest _) (error "Called again"))))
       (should (eq (car (misete-gt-test-run (misete-gt-punctuate "v1" nil))) 'done))
       (should-error (misete-gt-punctuate "v1" t))))))

(provide 'misete-gt-punctuate-test)

;;; misete-gt-punctuate-test.el ends here
