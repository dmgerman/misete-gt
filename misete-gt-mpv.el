;;; misete-gt-mpv.el --- Play parts of a video with mpv  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; Author: Daniel M. German <dmg@uvic.ca>
;; URL: https://github.com/dmgerman/misete-gt
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A player is an mpv process with the video loaded and paused, and a
;; connection to mpv's JSON IPC socket.  `misete-gt-mpv-play' plays a
;; range of the video: it seeks exactly to the start, plays, and pauses
;; when mpv reports a playback position at or past the end.  mpv
;; reports the position (the time-pos property) about once per video
;; frame, so playback stops within a frame of the end.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'misete-gt-process)

(defcustom misete-gt-mpv-program "mpv"
  "The mpv program."
  :type 'string
  :group 'misete-gt)

(defcustom misete-gt-mpv-arguments '("--force-window=yes")
  "Extra arguments given to mpv.
For example (\"--no-video\") to play the sound only."
  :type '(repeat string)
  :group 'misete-gt)

(cl-defstruct (misete-gt-mpv (:constructor misete-gt-mpv--make))
  "A player: the mpv PROCESS, the IPC CONNECTION, the SOCKET file.
STATE is a mutable plist: :stop-at (seconds) and :on-stop (function)
while a range plays, :position (seconds) as last reported, :paused
\(non-nil when mpv is paused, as last reported), :on-position (a
function called with each reported position), and :requests, an alist
of request ids and their callbacks."
  process connection socket (state (list :requests nil :paused t)))

(defun misete-gt-mpv--state-get (player key)
  "Return KEY of the state of PLAYER."
  (plist-get (misete-gt-mpv-state player) key))

(defun misete-gt-mpv--state-put (player key value)
  "Set KEY of the state of PLAYER to VALUE."
  (setf (misete-gt-mpv-state player)
        (plist-put (misete-gt-mpv-state player) key value)))

(defun misete-gt-mpv-start (file)
  "Start mpv paused on FILE and return the player.
Wait up to five seconds for its IPC socket; signal an error if mpv does
not open it."
  (misete-gt-process-check (list misete-gt-mpv-program))
  (let* ((socket (make-temp-name (expand-file-name "misete-gt-mpv-" temporary-file-directory)))
         (process (make-process
                   :name "misete-gt-mpv"
                   :buffer (generate-new-buffer " *misete-gt mpv*")
                   :command (append (list misete-gt-mpv-program "--pause" "--keep-open=yes"
                                          "--idle=yes" "--no-terminal"
                                          (concat "--input-ipc-server=" socket))
                                    misete-gt-mpv-arguments
                                    (list "--" (expand-file-name file)))
                   :noquery t
                   :connection-type 'pipe))
         (deadline (+ (float-time) 5)))
    (while (and (not (file-exists-p socket)) (process-live-p process)
                (< (float-time) deadline))
      (accept-process-output process 0.05))
    (unless (file-exists-p socket)
      (when (process-live-p process) (kill-process process))
      (error "Could not start mpv on %s (see buffer %s)" file (process-buffer process)))
    (let ((player (misete-gt-mpv--make :process process :socket socket)))
      (setf (misete-gt-mpv-connection player)
            (make-network-process :name "misete-gt-mpv-ipc" :family 'local
                                  :service socket :noquery t :coding 'utf-8
                                  :filter (misete-gt-mpv--filter player)))
      (misete-gt-mpv-command player '("observe_property" 1 "time-pos"))
      (misete-gt-mpv-command player '("observe_property" 2 "pause"))
      (misete-gt-mpv--wait-loaded player file)
      player)))

(defun misete-gt-mpv--wait-loaded (player file)
  "Wait until PLAYER's mpv has loaded FILE, at most ten seconds.
A seek sent before the file is loaded is ignored, so playing waits for
mpv to know the file's duration.  Signal an error if it never does."
  (let ((deadline (+ (float-time) 10))
        (loaded nil))
    (while (and (not loaded) (< (float-time) deadline))
      (let ((reply nil))
        (misete-gt-mpv-command player '("get_property" "duration")
                               (lambda (message) (setq reply message)))
        (while (and (not reply) (< (float-time) deadline))
          (accept-process-output (misete-gt-mpv-connection player) 0.05))
        (if (equal (alist-get 'error reply) "success")
            (setq loaded t)
          (sleep-for 0.05))))
    (unless loaded
      (misete-gt-mpv-quit player)
      (error "Could not load %s in mpv" file))))

(defun misete-gt-mpv-live-p (player)
  "Return non-nil if PLAYER's mpv is running and connected."
  (and player
       (process-live-p (misete-gt-mpv-process player))
       (process-live-p (misete-gt-mpv-connection player))))

(defun misete-gt-mpv-quit (player)
  "Stop PLAYER's mpv and remove its socket."
  (when player
    (when (process-live-p (misete-gt-mpv-connection player))
      (delete-process (misete-gt-mpv-connection player)))
    (when (process-live-p (misete-gt-mpv-process player))
      (kill-process (misete-gt-mpv-process player)))
    (ignore-errors (delete-file (misete-gt-mpv-socket player)))))

(defvar misete-gt-mpv--request-counter 0
  "The last request id sent to an mpv.")

(defun misete-gt-mpv-command (player command &optional callback)
  "Send COMMAND, a list, to PLAYER's mpv.
If CALLBACK is non-nil, it is called with mpv's reply, an alist."
  (let ((id (setq misete-gt-mpv--request-counter (1+ misete-gt-mpv--request-counter))))
    (when callback
      (misete-gt-mpv--state-put player :requests
                                (cons (cons id callback)
                                      (misete-gt-mpv--state-get player :requests))))
    (process-send-string (misete-gt-mpv-connection player)
                         (concat (json-serialize `((command . ,(vconcat command))
                                                   (request_id . ,id)))
                                 "\n"))))

(defun misete-gt-mpv--filter (player)
  "Return the filter of PLAYER's IPC connection.
It reads mpv's messages, one JSON object per line, and passes each to
`misete-gt-mpv--handle'."
  (let ((pending ""))
    (lambda (_connection output)
      (let ((lines (split-string (concat pending output) "\n")))
        (setq pending (car (last lines)))
        (dolist (line (butlast lines))
          (unless (string-empty-p line)
            (misete-gt-mpv--handle
             player (json-parse-string line :object-type 'alist :null-object nil
                                       :false-object nil))))))))

(defun misete-gt-mpv--handle (player message)
  "Act on MESSAGE from PLAYER's mpv: a reply, or a change of property.
A change of position stops a range that has reached its end and is
passed to the :on-position function; a change of pause is recorded."
  (let ((id (alist-get 'request_id message)))
    (cond
     ((and id (assq id (misete-gt-mpv--state-get player :requests)))
      (let ((callback (cdr (assq id (misete-gt-mpv--state-get player :requests)))))
        (misete-gt-mpv--state-put player :requests
                                  (assq-delete-all id (misete-gt-mpv--state-get player :requests)))
        (funcall callback message)))
     ((and (equal (alist-get 'event message) "property-change")
           (equal (alist-get 'name message) "time-pos")
           (numberp (alist-get 'data message)))
      (let ((position (alist-get 'data message))
            (stop-at (misete-gt-mpv--state-get player :stop-at)))
        (misete-gt-mpv--state-put player :position position)
        (when-let* ((on-position (misete-gt-mpv--state-get player :on-position)))
          (funcall on-position position))
        (when (and stop-at (>= position stop-at))
          (misete-gt-mpv-stop player))))
     ((and (equal (alist-get 'event message) "property-change")
           (equal (alist-get 'name message) "pause"))
      ;; mpv reports pause as true or false; false is read as nil.
      (misete-gt-mpv--state-put player :paused (eq (alist-get 'data message) t))))))

(defun misete-gt-mpv-play (player start end &optional on-stop)
  "Play PLAYER's video from START to END, in seconds.
ON-STOP, if non-nil, is called with no arguments when playback of the
range stops: at END, by `misete-gt-mpv-stop', or when another range
starts."
  (misete-gt-mpv-stop player)
  (misete-gt-mpv--state-put player :stop-at end)
  (misete-gt-mpv--state-put player :on-stop on-stop)
  (misete-gt-mpv-command player `("seek" ,start "absolute+exact"))
  (misete-gt-mpv-command player '("set_property" "pause" :false)))

(defun misete-gt-mpv-stop (player)
  "Pause PLAYER, and end the range it plays, if any."
  (let ((on-stop (misete-gt-mpv--state-get player :on-stop)))
    (misete-gt-mpv--state-put player :stop-at nil)
    (misete-gt-mpv--state-put player :on-stop nil)
    (misete-gt-mpv-command player '("set_property" "pause" t))
    (when on-stop (funcall on-stop))))

(defun misete-gt-mpv-play-from (player start)
  "Play PLAYER's video from START, in seconds, without stopping.
A range being played is ended first, as by `misete-gt-mpv-stop'."
  (misete-gt-mpv-stop player)
  (misete-gt-mpv-command player `("seek" ,start "absolute+exact"))
  (misete-gt-mpv-command player '("set_property" "pause" :false)))

(defun misete-gt-mpv-resume (player)
  "Resume PLAYER where it paused, without stopping at any end."
  (misete-gt-mpv--state-put player :stop-at nil)
  (misete-gt-mpv-command player '("set_property" "pause" :false)))

(defun misete-gt-mpv-paused-p (player)
  "Return non-nil if PLAYER's mpv is paused, as last reported."
  (misete-gt-mpv--state-get player :paused))

(defun misete-gt-mpv-set-on-position (player function)
  "Call FUNCTION with each playback position PLAYER reports, in seconds.
FUNCTION nil stops the calls."
  (misete-gt-mpv--state-put player :on-position function))

(defun misete-gt-mpv-position (player)
  "Return the playback position of PLAYER, in seconds, as last reported."
  (misete-gt-mpv--state-get player :position))

(provide 'misete-gt-mpv)

;;; misete-gt-mpv.el ends here
