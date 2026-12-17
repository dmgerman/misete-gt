;;; misete-gt-annotate-test.el --- Tests for misete-gt-annotate  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Annotations kept in the sidecar Org file and shown in the transcript.

;;; Code:

(require 'misete-gt-test-helpers)

(defmacro misete-gt-test-with-annotated (&rest body)
  "Run BODY in a reader of two sentences, 0.1-0.4 s and 0.9-1.3 s."
  (declare (indent 0) (debug t))
  `(misete-gt-test-with-library
    (let ((misete-gt-use-yomikun nil))
      (make-directory (expand-file-name "cohere" (misete-gt-video-directory "v1")) t)
      (misete-gt-write-json
       (misete-gt-transcript-file "v1")
       '((transcription . [((text . "あい。うえ。")
                            (words . [((text . "あい。") (offsets (from . 100) (to . 400)))
                                      ((text . "うえ。") (offsets (from . 900) (to . 1300)))]))])))
      (misete-gt-write-source "v1" '((id . "v1") (title . "テスト") (video . "v1.mp4")))
      (let ((buffer (misete-gt-open "v1")))
        (unwind-protect (with-current-buffer buffer ,@body)
          (kill-buffer buffer))))))

(defun misete-gt-test--shown ()
  "Return the annotation text shown in the buffer, concatenated."
  (mapconcat (lambda (o) (overlay-get o 'after-string))
             (seq-filter (lambda (o) (overlay-get o 'misete-gt-annotation))
                         (overlays-in (point-min) (point-max)))
             ""))

(defun misete-gt-test--second-sentence ()
  "Move point to the second sentence."
  (goto-char (point-min))
  (search-forward "うえ")
  (backward-char 1))

(ert-deftest misete-gt-test-annotations-round-trip ()
  "Annotations written are read back, sorted by time, text included."
  (misete-gt-test-with-library
   (make-directory (misete-gt-video-directory "v1") t)
   (let* ((a (misete-gt-annotation-make 900 "うえ。" "first line\nsecond line"))
          (b (misete-gt-annotation-make 100 "あい。" "")))
     (misete-gt-annotations-write "v1" (list a b) "テスト")
     (let ((read (misete-gt-annotations-read "v1")))
       (should (equal (mapcar (lambda (x) (plist-get x :time)) read) '(100 900)))
       (should (equal (plist-get (cadr read) :text) "first line\nsecond line"))
       (should (equal (plist-get (car read) :text) ""))
       (should (equal (plist-get (cadr read) :id) (plist-get a :id)))
       (should (string-match-p "\\`\\[[0-9]\\{4\\}-" (plist-get (car read) :created))))
     (should (string-match-p "^\\* Progress$"
                             (with-temp-buffer
                               (insert-file-contents (misete-gt-annotations-file "v1"))
                               (buffer-string))))
     (should (equal (file-name-nondirectory (misete-gt-annotations-file "v1"))
                    "v1.annotations.org")))))

(ert-deftest misete-gt-test-annotations-shown ()
  "Annotations are shown after their sentence, with date, without changing the text."
  (misete-gt-test-with-annotated
   (let ((text (buffer-substring-no-properties (point-min) (point-max))))
     (misete-gt-annotations-write
      "v1" (list (misete-gt-annotation-make 900 "うえ。" "a note")))
     (misete-gt-annotate-show)
     (should (string-match-p "✎ \\[[0-9-]+ [A-Za-z]+ [0-9:]+\\] a note" (misete-gt-test--shown)))
     (should (equal (buffer-substring-no-properties (point-min) (point-max)) text))
     (let ((overlay (seq-find (lambda (o) (overlay-get o 'misete-gt-annotation))
                              (overlays-in (point-min) (point-max)))))
       ;; At the end of the second sentence.
       (should (equal (buffer-substring-no-properties
                       (- (overlay-start overlay) 3) (overlay-start overlay))
                      "うえ。"))))))

(ert-deftest misete-gt-test-annotate-add ()
  "a opens a buffer; saving it adds the annotation to the sentence at point."
  (misete-gt-test-with-annotated
   (misete-gt-test--second-sentence)
   (let ((edit (save-window-excursion (misete-gt-annotate) (current-buffer))))
     (with-current-buffer edit
       (should misete-gt-annotation-edit-mode)
       (insert "コスパの意味")
       (misete-gt-annotation-edit-finish)))
   (let ((read (misete-gt-annotations-read "v1")))
     (should (equal (length read) 1))
     (should (equal (plist-get (car read) :time) 900))
     (should (equal (plist-get (car read) :sentence) "うえ。")))
   (should (string-match-p "コスパの意味" (misete-gt-test--shown)))))

(ert-deftest misete-gt-test-annotate-cancel-or-empty ()
  "Cancelling, or saving nothing with a, adds no annotation."
  (misete-gt-test-with-annotated
   (with-current-buffer (save-window-excursion (misete-gt-annotate) (current-buffer))
     (misete-gt-annotation-edit-cancel))
   (with-current-buffer (save-window-excursion (misete-gt-annotate) (current-buffer))
     (misete-gt-annotation-edit-finish))
   (should-not (misete-gt-annotations-read "v1"))))

(ert-deftest misete-gt-test-annotate-progress ()
  "A marks progress: an annotation with only its date and time."
  (misete-gt-test-with-annotated
   (goto-char (point-min))
   (misete-gt-annotate-progress)
   (let ((read (misete-gt-annotations-read "v1")))
     (should (equal (plist-get (car read) :text) ""))
     (should (equal (plist-get (car read) :time) 100)))
   (should (string-match-p "✎ \\[[0-9-]+ [A-Za-z]+ [0-9:]+\\]\\'" (misete-gt-test--shown)))))

(ert-deftest misete-gt-test-annotation-edit-and-delete ()
  "e changes the text and keeps the date; D removes it after confirmation."
  (misete-gt-test-with-annotated
   (misete-gt-annotations-write "v1" (list (misete-gt-annotation-make 900 "うえ。" "old")))
   (misete-gt-test--second-sentence)
   (let ((created (plist-get (car (misete-gt-annotations-read "v1")) :created)))
     (with-current-buffer (save-window-excursion (misete-gt-annotation-edit) (current-buffer))
       (should (equal (buffer-string) "old"))
       (erase-buffer)
       (insert "new")
       (misete-gt-annotation-edit-finish))
     (let ((a (car (misete-gt-annotations-read "v1"))))
       (should (equal (plist-get a :text) "new"))
       (should (equal (plist-get a :created) created))))
   (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
     (misete-gt-annotation-delete))
   (should (misete-gt-annotations-read "v1"))
   (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
     (misete-gt-annotation-delete))
   (should-not (misete-gt-annotations-read "v1"))
   (should (equal (misete-gt-test--shown) ""))))

(ert-deftest misete-gt-test-annotation-choose-among-several ()
  "With several annotations on a sentence, e asks which."
  (misete-gt-test-with-annotated
   (misete-gt-annotations-write "v1" (list (misete-gt-annotation-make 900 "うえ。" "one")
                                           (misete-gt-annotation-make 900 "うえ。" "two")))
   (misete-gt-test--second-sentence)
   (cl-letf (((symbol-function 'completing-read)
              (lambda (_prompt choices &rest _)
                (car (seq-find (lambda (c) (string-match-p "two" (car c))) choices)))))
     (with-current-buffer (save-window-excursion (misete-gt-annotation-edit) (current-buffer))
       (should (equal (buffer-string) "two"))
       (misete-gt-annotation-edit-cancel)))))

(ert-deftest misete-gt-test-annotation-follows-time ()
  "An annotation goes to the sentence playing at its time, whatever its text."
  (misete-gt-test-with-annotated
   ;; Written for an older transcript: the text differs, the time is
   ;; inside the second sentence.
   (misete-gt-annotations-write "v1" (list (misete-gt-annotation-make 950 "古い文" "kept")))
   (misete-gt-annotate-show)
   (let ((overlay (seq-find (lambda (o) (overlay-get o 'misete-gt-annotation))
                            (overlays-in (point-min) (point-max)))))
     (should (equal (buffer-substring-no-properties
                     (- (overlay-start overlay) 3) (overlay-start overlay))
                    "うえ。")))))

(ert-deftest misete-gt-test-annotation-keys ()
  "a, A, e and D are the annotation commands."
  (should (eq (keymap-lookup misete-gt-reader-mode-map "a") #'misete-gt-annotate))
  (should (eq (keymap-lookup misete-gt-reader-mode-map "A") #'misete-gt-annotate-progress))
  (should (eq (keymap-lookup misete-gt-reader-mode-map "e") #'misete-gt-annotation-edit))
  (should (eq (keymap-lookup misete-gt-reader-mode-map "D") #'misete-gt-annotation-delete)))

(provide 'misete-gt-annotate-test)

;;; misete-gt-annotate-test.el ends here
