;;; misete-gt-player.el --- The operations of a player  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; Author: Daniel M. German <dmg@uvic.ca>
;; URL: https://github.com/dmgerman/misete-gt
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; The reader plays a video through a player: mpv for a video in the
;; library (misete-gt-mpv.el), or the page of a Web browser tab for a
;; video that plays only there (misete-gt-browser.el).  This file
;; declares the operations every player has, and implements them for
;; mpv.  Times are in seconds.

;;; Code:

(require 'cl-lib)
(require 'misete-gt-mpv)

(cl-defgeneric misete-gt-player-live-p (player)
  "Return non-nil if PLAYER can still play.")

(cl-defgeneric misete-gt-player-quit (player)
  "Stop using PLAYER.")

(cl-defgeneric misete-gt-player-play (player start end &optional on-stop)
  "Play PLAYER's video from START to END.
ON-STOP, if non-nil, is called with no arguments when playback of the
range stops: at END, by `misete-gt-player-stop', or when another range
starts.")

(cl-defgeneric misete-gt-player-stop (player)
  "Pause PLAYER, and end the range it plays, if any.")

(cl-defgeneric misete-gt-player-play-from (player start)
  "Play PLAYER's video from START without stopping.")

(cl-defgeneric misete-gt-player-resume (player)
  "Resume PLAYER where it paused, without stopping at any end.")

(cl-defgeneric misete-gt-player-paused-p (player)
  "Return non-nil if PLAYER is paused, as last reported.")

(cl-defgeneric misete-gt-player-position (player)
  "Return PLAYER's playback position now, in seconds, or nil if it has none.")

(cl-defgeneric misete-gt-player-set-on-position (player function)
  "Call FUNCTION with each playback position PLAYER reports.
FUNCTION nil stops the calls.")

;;;; No player

(cl-defmethod misete-gt-player-live-p ((_player null))
  "No player is not live."
  nil)

(cl-defmethod misete-gt-player-quit ((_player null))
  "There is nothing to quit."
  nil)

;;;; mpv

(cl-defmethod misete-gt-player-live-p ((player misete-gt-mpv))
  "Return non-nil if PLAYER's mpv runs."
  (misete-gt-mpv-live-p player))

(cl-defmethod misete-gt-player-quit ((player misete-gt-mpv))
  "Terminate PLAYER's mpv."
  (misete-gt-mpv-quit player))

(cl-defmethod misete-gt-player-play ((player misete-gt-mpv) start end &optional on-stop)
  "Play PLAYER's video from START to END; see `misete-gt-mpv-play' for ON-STOP."
  (misete-gt-mpv-play player start end on-stop))

(cl-defmethod misete-gt-player-stop ((player misete-gt-mpv))
  "Pause PLAYER's mpv."
  (misete-gt-mpv-stop player))

(cl-defmethod misete-gt-player-play-from ((player misete-gt-mpv) start)
  "Play PLAYER's video from START."
  (misete-gt-mpv-play-from player start))

(cl-defmethod misete-gt-player-resume ((player misete-gt-mpv))
  "Resume PLAYER's mpv."
  (misete-gt-mpv-resume player))

(cl-defmethod misete-gt-player-paused-p ((player misete-gt-mpv))
  "Return non-nil if PLAYER's mpv is paused."
  (misete-gt-mpv-paused-p player))

(cl-defmethod misete-gt-player-position ((player misete-gt-mpv))
  "Return the position PLAYER's mpv last reported."
  (misete-gt-mpv-position player))

(cl-defmethod misete-gt-player-set-on-position ((player misete-gt-mpv) function)
  "Call FUNCTION with each position PLAYER's mpv reports."
  (misete-gt-mpv-set-on-position player function))

(provide 'misete-gt-player)

;;; misete-gt-player.el ends here
