;;; misete-gt-transcript.el --- Transcripts with a time per character  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; Author: Daniel M. German <dmg@uvic.ca>
;; URL: https://github.com/dmgerman/misete-gt
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A transcript is CrispASR's JSON output (cohere/plain.json).  It
;; gives the text in segments, and times (milliseconds) for runs of one
;; or a few characters.  This file turns it into the text and one start
;; and one end time per character, and divides the text into sentences
;; and phrases.  It runs no program and changes no buffer.
;;
;; Sentences are kept whole because each is a line of the reader
;; buffer, and yomikun-gt sends MeCab the buffer with every line break
;; turned into a space, which forces a word boundary: a sentence cut in
;; two could get a word cut in two.  The text is split after 。 ? !
;; ？ ！ (with any closing bracket after them), and a unit longer than
;; `misete-gt-sentence-max' characters is split at its longest pause.
;; Phrases are the parts of a long sentence that can be played on
;; their own: a sentence longer than `misete-gt-phrase-max' characters
;; is split at its longest pauses.  A pause is the gap between one
;; character's end and the next character's start.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'misete-gt-library)

(defcustom misete-gt-sentence-max 250
  "Longest sentence, in characters, before it is split at a pause.
Each sentence is a line of the reader buffer, and a line break becomes
a word boundary for MeCab, so sentences are split only when they are
very long."
  :type 'natnum
  :group 'misete-gt)

(defcustom misete-gt-phrase-max 80
  "Longest phrase, in characters, before it is split at a pause."
  :type 'natnum
  :group 'misete-gt)

(defconst misete-gt-sentence-end-regexp
  "[。？！?!]+[」』）)\"”’]*"
  "Regexp matching the end of a sentence, with closing brackets after it.")

(cl-defstruct (misete-gt-transcript (:constructor misete-gt-transcript--make))
  "A transcript: its TEXT and the START and END time of each character.
START and END are vectors of milliseconds, one element per character
of TEXT.  UNITS, if non-nil, is the list of its sentences as (BEG .
END), given by the source (the cues of a subtitle file) rather than
found from punctuation.  CUE-TIMED is non-nil when the times are those
of whole cues, not of single characters: phrases and words then have
no times of their own."
  text start end units cue-timed)

(defun misete-gt-transcript--align (text runs)
  "Return the start and end vectors of TEXT, timed by RUNS.
RUNS is a list of (RUN-TEXT FROM TO): RUN-TEXT's characters are, in
order, TEXT's characters other than whitespace, and they share FROM to
TO evenly.  A character of TEXT with no time (whitespace, inserted punctuation)
starts and ends where the previous character ends.  Return (START . END)."
  (let* ((timed (seq-mapcat
                 (lambda (run)
                   (let* ((chars (string-to-list (nth 0 run)))
                          (from (nth 1 run))
                          (to (nth 2 run))
                          (n (length chars)))
                     (seq-map-indexed
                      (lambda (char i)
                        (list char (+ from (/ (* (- to from) i) n))
                              (+ from (/ (* (- to from) (1+ i)) n))))
                      chars)))
                 runs))
         (times (misete-gt-transcript--assign (string-to-list text) timed)))
    (cons (vconcat (mapcar #'car times)) (vconcat (mapcar #'cdr times)))))

(defconst misete-gt-transcript-untimed-regexp
  "[[:space:]。、？！?!，．,.・]"
  "Regexp matching characters of a text that may have no time of their own.
Whitespace, and the punctuation that restoring the punctuation of a
transcript can insert or remove.")

(defun misete-gt-transcript--untimed-p (char)
  "Return non-nil if CHAR may have no time of its own."
  (string-match-p misete-gt-transcript-untimed-regexp (string char)))

(defun misete-gt-transcript--assign (chars timed)
  "Return a (START . END) for each character of CHARS.
TIMED is the list of (CHAR START END) of the timed characters, in
order.  A character of CHARS matching
`misete-gt-transcript-untimed-regexp' that is not the next timed
character (a space, or inserted punctuation) starts and ends where the
character before it ends; timed punctuation missing from CHARS is
skipped.  Any other difference is an error."
  (reverse
   (car (seq-reduce
         (lambda (state char)
           (pcase-let* ((`(,result ,timed ,previous-end) state)
                        (timed (seq-drop-while
                                (lambda (entry)
                                  (and (not (eq (car entry) char))
                                       (misete-gt-transcript--untimed-p (car entry))))
                                timed)))
             (cond ((and timed (eq (car (car timed)) char))
                    (list (cons (cons (nth 1 (car timed)) (nth 2 (car timed))) result)
                          (cdr timed) (nth 2 (car timed))))
                   ((misete-gt-transcript--untimed-p char)
                    (list (cons (cons previous-end previous-end) result) timed previous-end))
                   (t (error "Transcript text and times differ at %S" (string char))))))
         chars (list nil timed 0)))))

(defun misete-gt-transcript-from-json (json &optional text)
  "Return the transcript in JSON, CrispASR's output parsed into alists.
TEXT, if non-nil, replaces the text of JSON: it must be the same
characters, with punctuation and whitespace added or removed, as
written by `misete-gt-punctuate'."
  (let* ((segments (alist-get 'transcription json))
         (text (or text (mapconcat (lambda (segment) (alist-get 'text segment)) segments "")))
         (runs (seq-mapcat
                (lambda (segment)
                  (mapcar (lambda (word)
                            (let ((offsets (alist-get 'offsets word)))
                              (list (alist-get 'text word)
                                    (alist-get 'from offsets)
                                    (alist-get 'to offsets))))
                          (alist-get 'words segment)))
                segments))
         (times (misete-gt-transcript--align text runs)))
    (misete-gt-transcript--make :text text :start (car times) :end (cdr times))))

(defun misete-gt-transcript-read (file &optional text)
  "Return the transcript in FILE, a CrispASR JSON output.
TEXT is as in `misete-gt-transcript-from-json'."
  (misete-gt-transcript-from-json (misete-gt-read-json-file file) text))

(defun misete-gt-transcript-gap (transcript i)
  "Return the pause before character I of TRANSCRIPT, in milliseconds."
  (- (aref (misete-gt-transcript-start transcript) i)
     (aref (misete-gt-transcript-end transcript) (1- i))))

(defun misete-gt-transcript-split-long (transcript beg end max)
  "Split the range BEG to END of TRANSCRIPT into parts of at most MAX characters.
A range longer than MAX is split before the character after its
longest pause, and each part again, until none is longer.  Return the
list of (BEG . END)."
  (if (or (<= (- end beg) max) (< (- end beg) 2))
      (list (cons beg end))
    (let ((cut (seq-reduce (lambda (best i)
                             (if (> (misete-gt-transcript-gap transcript i)
                                    (misete-gt-transcript-gap transcript best))
                                 i best))
                           (number-sequence (+ beg 2) (1- end))
                           (1+ beg))))
      (append (misete-gt-transcript-split-long transcript beg cut max)
              (misete-gt-transcript-split-long transcript cut end max)))))

(defun misete-gt-transcript--trim (transcript range)
  "Return RANGE of TRANSCRIPT without whitespace at its ends, or nil if empty."
  (let* ((text (misete-gt-transcript-text transcript))
         (beg (car range))
         (end (cdr range))
         (beg (or (seq-find (lambda (i) (not (string-match-p "[[:space:]]" (string (aref text i)))))
                            (number-sequence beg (1- end)))
                  end))
         (end (if (= beg end) end
                (1+ (seq-find (lambda (i) (not (string-match-p "[[:space:]]" (string (aref text i)))))
                              (number-sequence (1- end) beg -1))))))
    (when (< beg end) (cons beg end))))

(defun misete-gt-transcript-sentences (transcript)
  "Return the sentences of TRANSCRIPT as a list of (BEG . END) ranges.
The text is split after each match of `misete-gt-sentence-end-regexp';
a sentence longer than `misete-gt-sentence-max' is split at its longest
pause.  Whitespace around a sentence is left out."
  (if (misete-gt-transcript-units transcript)
      (misete-gt-transcript-units transcript)
    (misete-gt-transcript--sentences-by-punctuation transcript)))

(defun misete-gt-transcript--sentences-by-punctuation (transcript)
  "Return the sentences of TRANSCRIPT found from its punctuation and pauses."
  (let* ((ends (misete-gt-transcript--sentence-ends (misete-gt-transcript-text transcript)))
         (ranges (seq-mapn #'cons (cons 0 (butlast ends)) ends)))
    (seq-keep (lambda (range) (misete-gt-transcript--trim transcript range))
              (seq-mapcat (lambda (range)
                            (misete-gt-transcript-split-long
                             transcript (car range) (cdr range) misete-gt-sentence-max))
                          (seq-filter (lambda (range) (< (car range) (cdr range))) ranges)))))

(defun misete-gt-transcript--sentence-ends (text)
  "Return the position after each sentence of TEXT, the last being its end.
A sentence ends after a match of `misete-gt-sentence-end-regexp'."
  (let ((pieces (split-string (replace-regexp-in-string
                               misete-gt-sentence-end-regexp "\\&\0" text t)
                              "\0")))
    (cdr (seq-reduce (lambda (positions piece)
                       (append positions (list (+ (car (last positions)) (length piece)))))
                     pieces (list 0)))))

(defun misete-gt-transcript-phrases (transcript sentence)
  "Return the phrases of SENTENCE, a (BEG . END) range of TRANSCRIPT.
A sentence longer than `misete-gt-phrase-max' is split at its longest
pauses; otherwise it is one phrase."
  (if (misete-gt-transcript-cue-timed transcript)
      (list sentence)
    (misete-gt-transcript-split-long transcript (car sentence) (cdr sentence)
                                     misete-gt-phrase-max)))

(defun misete-gt-transcript-range-time (transcript range)
  "Return (START . END), in milliseconds, of RANGE of TRANSCRIPT."
  (cons (aref (misete-gt-transcript-start transcript) (car range))
        (aref (misete-gt-transcript-end transcript) (1- (cdr range)))))

(provide 'misete-gt-transcript)

;;; misete-gt-transcript.el ends here
