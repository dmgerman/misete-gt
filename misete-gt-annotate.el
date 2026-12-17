;;; misete-gt-annotate.el --- Annotations on transcripts  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; Author: Daniel M. German <dmg@uvic.ca>
;; URL: https://github.com/dmgerman/misete-gt
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A transcript buffer is made again from the transcript files each
;; time it is opened, so annotations are kept in a sidecar file with
;; the video's other files: VIDEO-DIR/ID.annotations.org.  Each
;; annotation is an Org heading whose properties are the start time of
;; its sentence (TIME, in milliseconds), the sentence's text (SENTENCE)
;; and when it was written (CREATED); its body is the annotation.  The
;; start time anchors the annotation: it survives restored punctuation
;; and sentences split differently, and on a new transcript the
;; annotation goes to the sentence playing at that time.
;;
;; In the transcript buffer an annotation is shown after its sentence,
;; with its date and time, as display-only text (an overlay): the
;; transcript's text, its positions and times are not changed, so
;; playback, following and yomikun-gt are unaffected.
;;
;; An annotation with no text is a progress mark: where one stopped,
;; and when.

;;; Code:

(require 'org)
(require 'seq)
(require 'misete-gt-library)

(defvar misete-gt-reader-id)
(defvar misete-gt-reader--sentence-times)
(declare-function misete-gt-reader-range "misete-gt-reader" (property &optional pos))
(declare-function misete-gt-reader-range-time "misete-gt-reader" (range))
(declare-function misete-gt-reader-sentence-at-time "misete-gt-reader" (ms))

(defface misete-gt-annotation
  '((t :inherit font-lock-comment-face))
  "Face of the annotations shown in a transcript."
  :group 'misete-gt)

(defconst misete-gt-annotation-time-format "[%Y-%m-%d %a %H:%M]"
  "Format of an annotation's date and time (an inactive Org timestamp).")

;;;; Storage

(defun misete-gt-annotations-file (id)
  "Return the annotations file of the video ID."
  (expand-file-name (concat id ".annotations.org") (misete-gt-video-directory id)))

(defun misete-gt-annotation-make (time sentence text)
  "Return a new annotation of the sentence starting at TIME ms, SENTENCE.
TEXT is the annotation, empty for a progress mark."
  (list :id (format "%08x%04x" (truncate (float-time)) (random 65536))
        :time time
        :sentence sentence
        :created (format-time-string misete-gt-annotation-time-format)
        :text text))

(defun misete-gt-annotations-read (id)
  "Return the annotations of the video ID, in order of time.
Each is a plist with :id, :time, :sentence, :created and :text."
  (let ((file (misete-gt-annotations-file id)))
    (when (file-exists-p file)
      (with-temp-buffer
        (let ((coding-system-for-read 'utf-8))
          (insert-file-contents file))
        (delay-mode-hooks (org-mode))
        (misete-gt-annotations--sort
         (org-map-entries
          (lambda ()
            (list :id (org-entry-get nil "ID")
                  :time (string-to-number (or (org-entry-get nil "TIME") "0"))
                  :sentence (or (org-entry-get nil "SENTENCE") "")
                  :created (or (org-entry-get nil "CREATED") "")
                  :text (let ((end (org-entry-end-position)))
                          ;; With no body, skipping the properties lands
                          ;; on the next heading: keep within this entry.
                          (string-trim
                           (save-excursion
                             (org-end-of-meta-data t)
                             (buffer-substring-no-properties (min (point) end) end))))))))))))

(defun misete-gt-annotations--sort (annotations)
  "Return ANNOTATIONS sorted by time, then by creation."
  (sort (copy-sequence annotations)
        (lambda (a b)
          (or (< (plist-get a :time) (plist-get b :time))
              (and (= (plist-get a :time) (plist-get b :time))
                   (string< (plist-get a :created) (plist-get b :created)))))))

(defun misete-gt-annotation--headline (annotation)
  "Return the Org headline of ANNOTATION: its first line, or Progress."
  (let ((text (plist-get annotation :text)))
    (if (string-empty-p text)
        "Progress"
      (truncate-string-to-width (car (split-string text "\n")) 60 nil nil "…"))))

(defun misete-gt-annotations-write (id annotations &optional title)
  "Write ANNOTATIONS as the annotations file of the video ID.
TITLE, if non-nil, is the file's title."
  (let ((file (misete-gt-annotations-file id)))
    (with-temp-file file
      (setq buffer-file-coding-system 'utf-8-unix)
      (insert (format "#+TITLE: Annotations: %s\n\n" (or title id)))
      (dolist (a (misete-gt-annotations--sort annotations))
        (insert (format "* %s\n:PROPERTIES:\n:ID:       %s\n:TIME:     %d\n:SENTENCE: %s\n:CREATED:  %s\n:END:\n"
                        (misete-gt-annotation--headline a)
                        (plist-get a :id) (plist-get a :time)
                        (replace-regexp-in-string "\n" " " (plist-get a :sentence))
                        (plist-get a :created)))
        (unless (string-empty-p (plist-get a :text))
          (insert (plist-get a :text) "\n"))))
    file))

(defun misete-gt-annotations-replace (annotations id text)
  "Return ANNOTATIONS with the text of the one with ID set to TEXT."
  (mapcar (lambda (a)
            (if (equal (plist-get a :id) id) (plist-put (copy-sequence a) :text text) a))
          annotations))

(defun misete-gt-annotations-remove (annotations id)
  "Return ANNOTATIONS without the one with ID."
  (seq-remove (lambda (a) (equal (plist-get a :id) id)) annotations))

;;;; Display

(defun misete-gt-annotation--display (annotation)
  "Return the display text of ANNOTATION: its date and time, then its text."
  (let ((lines (split-string (plist-get annotation :text) "\n")))
    (propertize
     (concat "\n  ✎ " (plist-get annotation :created)
             (if (string-empty-p (car lines)) "" (concat " " (car lines)))
             (mapconcat (lambda (line) (concat "\n      " line)) (cdr lines) ""))
     'face 'misete-gt-annotation)))

(defun misete-gt-annotate-show ()
  "Show the annotations of the buffer's video after their sentences.
Annotations shown before are removed first."
  (remove-overlays (point-min) (point-max) 'misete-gt-annotation t)
  (let ((by-sentence
         (seq-group-by (lambda (a) (cdr (misete-gt-reader-sentence-at-time (plist-get a :time))))
                       (seq-filter (lambda (a) (misete-gt-reader-sentence-at-time (plist-get a :time)))
                                   (misete-gt-annotations-read misete-gt-reader-id)))))
    (dolist (group by-sentence)
      (let ((overlay (make-overlay (car group) (car group))))
        (overlay-put overlay 'misete-gt-annotation t)
        (overlay-put overlay 'after-string
                     (mapconcat #'misete-gt-annotation--display (cdr group) ""))))))

;;;; Commands

(defun misete-gt-annotate--sentence ()
  "Return the start time and text of the sentence at point."
  (let ((range (or (misete-gt-reader-range 'misete-gt-sentence)
                   (user-error "No sentence here"))))
    (cons (car (misete-gt-reader-range-time range))
          (buffer-substring-no-properties (car range) (cdr range)))))

(defun misete-gt-annotate--of-sentence ()
  "Return the annotations of the sentence at point."
  (let ((range (misete-gt-reader-range 'misete-gt-sentence)))
    (seq-filter (lambda (a) (equal (misete-gt-reader-sentence-at-time (plist-get a :time)) range))
                (misete-gt-annotations-read misete-gt-reader-id))))

(defun misete-gt-annotate--choose (prompt)
  "Return an annotation of the sentence at point, asking with PROMPT if several."
  (let ((annotations (or (misete-gt-annotate--of-sentence)
                         (user-error "No annotation on this sentence"))))
    (if (null (cdr annotations))
        (car annotations)
      (let ((choices (mapcar (lambda (a) (cons (format "%s %s" (plist-get a :created)
                                                       (misete-gt-annotation--headline a))
                                               a))
                             annotations)))
        (cdr (assoc (completing-read prompt choices nil t) choices))))))

(defun misete-gt-annotate--save (annotations)
  "Write ANNOTATIONS for the buffer's video and show them."
  (misete-gt-annotations-write misete-gt-reader-id annotations
                               (alist-get 'title (misete-gt-read-source misete-gt-reader-id)))
  (misete-gt-annotate-show))

(defvar-local misete-gt-annotation-edit--finish nil
  "Function called with the text when the annotation being edited is saved.")

(defvar-keymap misete-gt-annotation-edit-mode-map
  :doc "Keymap of `misete-gt-annotation-edit-mode'."
  "C-c C-c" #'misete-gt-annotation-edit-finish
  "C-c C-k" #'misete-gt-annotation-edit-cancel)

(define-minor-mode misete-gt-annotation-edit-mode
  "Minor mode of the buffer where an annotation is written.
\\[misete-gt-annotation-edit-finish] saves it, \\[misete-gt-annotation-edit-cancel] cancels."
  :lighter " Annotation")

(defun misete-gt-annotate--edit (text finish)
  "Pop up a buffer to write an annotation starting with TEXT.
FINISH is called with the text, in the transcript buffer, when it is
saved."
  (let ((transcript (current-buffer))
        (buffer (generate-new-buffer "*misete-gt annotation*")))
    (with-current-buffer buffer
      (org-mode)
      (misete-gt-annotation-edit-mode 1)
      (insert text)
      (setq header-line-format "Annotation: C-c C-c to save, C-c C-k to cancel")
      (setq misete-gt-annotation-edit--finish
            (lambda (new-text)
              (when (buffer-live-p transcript)
                (with-current-buffer transcript (funcall finish new-text))))))
    (pop-to-buffer buffer '(display-buffer-below-selected (window-height . 8)))
    buffer))

(defun misete-gt-annotation-edit--close ()
  "Close the annotation buffer: its window if shown, else just the buffer."
  (if-let* ((window (get-buffer-window (current-buffer))))
      (quit-window t window)
    (kill-buffer (current-buffer))))

(defun misete-gt-annotation-edit-finish ()
  "Save the annotation being written and close its buffer."
  (interactive)
  (let ((text (string-trim (buffer-string)))
        (finish misete-gt-annotation-edit--finish))
    (misete-gt-annotation-edit--close)
    (funcall finish text)))

(defun misete-gt-annotation-edit-cancel ()
  "Close the annotation being written without saving it."
  (interactive)
  (misete-gt-annotation-edit--close))

(defun misete-gt-annotate ()
  "Write an annotation for the sentence at point."
  (interactive)
  (let ((sentence (misete-gt-annotate--sentence)))
    (misete-gt-annotate--edit
     ""
     (lambda (text)
       (unless (string-empty-p text)
         (misete-gt-annotate--save
          (cons (misete-gt-annotation-make (car sentence) (cdr sentence) text)
                (misete-gt-annotations-read misete-gt-reader-id))))))))

(defun misete-gt-annotate-progress ()
  "Mark progress: an annotation with only the date and time, at point's sentence."
  (interactive)
  (let ((sentence (misete-gt-annotate--sentence)))
    (misete-gt-annotate--save
     (cons (misete-gt-annotation-make (car sentence) (cdr sentence) "")
           (misete-gt-annotations-read misete-gt-reader-id)))
    (message "misete-gt: progress marked")))

(defun misete-gt-annotation-edit ()
  "Edit an annotation of the sentence at point."
  (interactive)
  (let ((annotation (misete-gt-annotate--choose "Edit annotation: ")))
    (misete-gt-annotate--edit
     (plist-get annotation :text)
     (lambda (text)
       (misete-gt-annotate--save
        (misete-gt-annotations-replace (misete-gt-annotations-read misete-gt-reader-id)
                                       (plist-get annotation :id) text))))))

(defun misete-gt-annotation-delete ()
  "Delete an annotation of the sentence at point, after confirmation."
  (interactive)
  (let ((annotation (misete-gt-annotate--choose "Delete annotation: ")))
    (when (y-or-n-p (format "Delete the annotation of %s? " (plist-get annotation :created)))
      (misete-gt-annotate--save
       (misete-gt-annotations-remove (misete-gt-annotations-read misete-gt-reader-id)
                                     (plist-get annotation :id))))))

(provide 'misete-gt-annotate)

;;; misete-gt-annotate.el ends here
