;;; misete-gt-punctuate.el --- Restore the punctuation of transcripts  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; Author: Daniel M. German <dmg@uvic.ca>
;; URL: https://github.com/dmgerman/misete-gt
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Cohere leaves long stretches of speech without a sentence end, even
;; with 15 s chunks: one test video had a "sentence" of 218 characters
;; that was about seven sentences.  Sentences matter for playing, and
;; for MeCab: each sentence is a line, and yomikun-gt turns each line
;; break into a space, which MeCab takes as a word boundary.
;;
;; `misete-gt-punctuate' sends the transcript to a language model
;; through gptel (gpt-4.1 by default), asking it to insert 。、？！
;; and to change no other character.  Each reply is checked: without
;; punctuation and whitespace it must be the same characters as what
;; was sent, so the per-character times still apply; a reply that
;; fails keeps Cohere's text.  CrispASR's own punctuation models were
;; tested and do nothing for Japanese.
;;
;; The text is sent in chunks of about 600 characters, one at a
;; time.  A stretch with
;; no sentence end is first split at its longest pause into pieces of
;; at most 300 characters: sent whole, a 1,169-character stretch came
;; back with few sentence ends.
;;
;; The result is VIDEO-DIR/cohere/punctuated.json; the reader uses its
;; text when it exists.  See ai/2026-12-16-misete-punctuation.org in
;; the author's configuration for the measurements.

;;; Code:

(require 'misete-gt-library)
(require 'misete-gt-process)
(require 'misete-gt-transcribe)
(require 'misete-gt-transcript)
(require 'misete-gt-subtitles)

(declare-function gptel-request "ext:gptel")
(declare-function gptel-get-backend "ext:gptel")
(defvar gptel-backend)
(defvar gptel-model)

(defcustom misete-gt-punctuation-backend "ChatGPT"
  "Name of the gptel backend that restores punctuation."
  :type 'string
  :group 'misete-gt)

(defcustom misete-gt-punctuation-model 'gpt-4.1
  "The gptel model that restores punctuation.
gpt-4o-mini was tested and does not: it removed sentence ends."
  :type 'symbol
  :group 'misete-gt)

(defcustom misete-gt-punctuation-function #'misete-gt-punctuate-with-gptel
  "Function that punctuates one chunk of text.
It is called with the text and a callback, and must call the callback
with the punctuated text, or with nil if it failed."
  :type 'function
  :group 'misete-gt)

(defconst misete-gt-punctuation-prompt
  "You add punctuation to transcripts of spoken Japanese.  Insert 。 at the
end of every sentence, ？ after a question, and 、 where a clause ends or
the speaker pauses.  Keep the punctuation already there.  Do not change,
add, remove or reorder any other character: no corrections, no changes
between kanji and kana, no spaces, no quotes.  Reply with the text only."
  "Instructions given to the model with each chunk.")

(defconst misete-gt-punctuation-piece 300
  "Longest piece, in characters, of a stretch without a sentence end.")

(defconst misete-gt-punctuation-chunk 600
  "Characters sent to the model at a time, about.")

(defun misete-gt-punctuation-file (id)
  "Return the file of the punctuated text of the video ID."
  (expand-file-name "punctuated.json" (file-name-directory (misete-gt-transcript-file id))))

(defun misete-gt-punctuation-chunks (transcript)
  "Return the text of TRANSCRIPT as chunks to punctuate, in order.
The chunks, concatenated, are the text.  Stretches without a sentence
end are split at their longest pause into pieces of at most
`misete-gt-punctuation-piece' characters, and pieces are grouped while
a chunk stays under `misete-gt-punctuation-chunk' characters."
  (let* ((text (misete-gt-transcript-text transcript))
         (sentences (let ((misete-gt-sentence-max misete-gt-punctuation-piece))
                      (misete-gt-transcript-sentences transcript)))
         (starts (append (cons 0 (cdr (mapcar #'car sentences))) (list (length text))))
         (pieces (seq-mapn (lambda (beg end) (substring text beg end))
                           (butlast starts) (cdr starts))))
    (reverse
     (seq-reduce (lambda (chunks piece)
                   (if (and chunks (< (+ (length (car chunks)) (length piece))
                                      misete-gt-punctuation-chunk))
                       (cons (concat (car chunks) piece) (cdr chunks))
                     (cons piece chunks)))
                 pieces nil))))

(defun misete-gt-punctuation--strip (text)
  "Return TEXT without the characters punctuation may add or remove."
  (replace-regexp-in-string misete-gt-transcript-untimed-regexp "" text))

(defun misete-gt-punctuation-valid-p (original punctuated)
  "Return non-nil if PUNCTUATED differs from ORIGINAL only in punctuation.
Punctuation and whitespace are those of
`misete-gt-transcript-untimed-regexp'."
  (and (stringp punctuated)
       (equal (misete-gt-punctuation--strip original)
              (misete-gt-punctuation--strip punctuated))))

(defun misete-gt-punctuate-with-gptel (text callback)
  "Ask the gptel model to punctuate TEXT; call CALLBACK with the reply or nil.
The backend and model are `misete-gt-punctuation-backend' and
`misete-gt-punctuation-model'."
  (let ((gptel-backend (gptel-get-backend misete-gt-punctuation-backend))
        (gptel-model misete-gt-punctuation-model))
    (gptel-request text
                   :system misete-gt-punctuation-prompt
                   :callback (lambda (response _info)
                               (funcall callback (and (stringp response) (string-trim response)))))))

;;;###autoload
(defun misete-gt-punctuate (id &optional again on-done on-error)
  "Restore the punctuation of the transcript of the video ID, in the background.
A transcript already punctuated is skipped, unless AGAIN is non-nil
\(interactively, a prefix argument).  ON-DONE, if non-nil, is called
with the punctuated file when it is written; ON-ERROR, if non-nil,
with the message if nothing could be punctuated."
  (interactive (list (misete-gt-read-library-id "Punctuate: ") current-prefix-arg))
  (unless (misete-gt-transcribed-p id)
    (user-error "%s has no transcript: transcribe it first (M-x misete-gt-transcribe)" id))
  (when (and (eq misete-gt-punctuation-function #'misete-gt-punctuate-with-gptel)
             (not (require 'gptel nil t)))
    (user-error "Restoring punctuation needs the gptel package"))
  (if (and (file-exists-p (misete-gt-punctuation-file id)) (not again))
      (progn (message "misete-gt: %s is already punctuated" id)
             (when on-done (funcall on-done (misete-gt-punctuation-file id))))
    (let ((chunks (misete-gt-punctuation-chunks
                   (misete-gt-transcript-read (misete-gt-transcript-file id)))))
      (message "misete-gt: punctuating %s (%d chunks)..." id (length chunks))
      (misete-gt-process-log "punctuate %s: %d chunks with %s" id (length chunks)
                             misete-gt-punctuation-model)
      (misete-gt--punctuate-next id chunks nil (float-time) on-done on-error))))

(defun misete-gt--punctuate-next (id chunks replies started on-done on-error)
  "Punctuate the next of CHUNKS of ID, then the rest.
REPLIES are the replies to the chunks before it, the last first; a
failed reply is nil.  The chunks are sent one at a time, so the
replies are collected without shared state.  STARTED, ON-DONE and
ON-ERROR are as in `misete-gt--punctuate-finish'."
  (if (= (length replies) (length chunks))
      (misete-gt--punctuate-finish id chunks (reverse replies) started on-done on-error)
    (funcall misete-gt-punctuation-function (nth (length replies) chunks)
             (lambda (reply)
               (misete-gt--punctuate-next id chunks (cons reply replies)
                                          started on-done on-error)))))

(defun misete-gt--punctuate-finish (id chunks replies started on-done on-error)
  "Write the punctuated text of ID from CHUNKS and the model's REPLIES.
REPLIES are in the order of CHUNKS.  A reply that is not valid keeps
its chunk.  STARTED is when the
requests were sent.  ON-DONE and ON-ERROR are as in
`misete-gt-punctuate'."
  (let* ((valid (seq-mapn #'misete-gt-punctuation-valid-p chunks replies))
         (text (apply #'concat (seq-mapn (lambda (chunk reply ok) (if ok reply chunk))
                                         chunks replies valid)))
         (count (seq-count #'identity valid)))
    (seq-do-indexed (lambda (ok i)
                      (unless ok
                        (misete-gt-process-log "punctuate %s: chunk %d kept as it was" id i)))
                    valid)
    (if (zerop count)
        (misete-gt-process-fail on-error "no chunk of %s could be punctuated" id)
      (misete-gt-write-json (misete-gt-punctuation-file id)
                            `((model . ,(format "%s" misete-gt-punctuation-model))
                              (date . ,(format-time-string "%FT%T%z"))
                              (seconds . ,(- (float-time) started))
                              (chunks . ,(length chunks))
                              (valid . ,count)
                              (text . ,text)))
      (message "misete-gt: %s is punctuated (%d of %d chunks)" id count (length chunks))
      (when on-done (funcall on-done (misete-gt-punctuation-file id))))))

(defun misete-gt-video-has-transcript-p (id)
  "Return non-nil if the video ID can be read: transcribed, or with subtitles."
  (or (misete-gt-transcribed-p id) (misete-gt-video-subtitle-file id)))

(defun misete-gt-video-transcript (id)
  "Return the transcript of the video ID.
Its speech-recognition transcript, punctuated if it has been, or, if it
has none or `misete-gt-prefer-subtitles' is non-nil, a transcript of
its subtitles, timed by cue."
  (let ((subtitles (misete-gt-video-subtitle-file id)))
    (if (and subtitles (or misete-gt-prefer-subtitles (not (misete-gt-transcribed-p id))))
        (misete-gt-subtitles-transcript
         (misete-gt-subtitles-shift (misete-gt-subtitles-read subtitles)
                                    (misete-gt-video-subtitle-offset id)))
      (misete-gt-transcript-read
       (misete-gt-transcript-file id)
       (alist-get 'text (misete-gt-read-json-file (misete-gt-punctuation-file id)))))))

(provide 'misete-gt-punctuate)

;;; misete-gt-punctuate.el ends here
