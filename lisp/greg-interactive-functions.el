;;; ====================================================================================  -*- lexical-binding: t; -*-
;;; greg-interactive-functions.el
;;; Greg Silverstein
;;; ====================================================================================
;;; This file contains functions that I call interactivelly that I have made over time
;;; ====================================================================================
(provide 'greg-interactive-functions)
(message "Loading Interactive Functions")

(defun read-the-law () 
  "This function just opens up my laws file for me to look at"
  (interactive)
  (find-file "~/Organization/00_Books_And_Reference/Logic/rules-laws-and-isms.org"))



(defun set-desktop-size ()
  "Sets fonts etc for desktop mode / size"
  (interactive
   (progn
     (set-face-attribute 'default nil :height 80))))


(defun set-mobile-size ()
  "Sets fonts etc for mobile mode / size"
  (interactive
   (progn
     (set-face-attribute 'default nil :height 130))))

(defun log-bike-ride (duration distance elevation)
  "Prompt for a bike ride log and append it to ~/bike_log.csv.
Prompts for DURATION, DISTANCE, and ELEVATION gained, and appends
a line to the file with today's date."
  (interactive
   (list
    (read-string "Duration (e.g., 1h30m): ")
    (read-string "Distance (km or mi): ")
    (read-string "Elevation gain (m or ft): ")))
  (let* ((date (format-time-string "%Y-%m-%d"))
         (line (format "%s,%s,%s,%s\n" date duration distance elevation))
         (file (expand-file-name "~/bike_log.csv")))
    (with-temp-buffer
      (insert line)
      (append-to-file (point-min) (point-max) file))
    (message "Logged ride on %s." date)))
