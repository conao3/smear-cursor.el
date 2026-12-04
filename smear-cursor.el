;;; smear-cursor.el --- Renders smear trail behind the cursor  -*- lexical-binding: t; -*-

;; Copyright (C) 2024  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 0.0.1
;; Keywords: convenience
;; Package-Requires: ((emacs "26.1"))
;; URL: https://github.com/conao3/smear-cursor.el

;; Original Author: mattn <mattn.jp@gmail.com>
;; Original URL: https://github.com/mattn/vim-smear-cursor
;; Original License: MIT

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Renders smear trail behind the cursor.


;;; Code:

(require 'cl-lib)

(defgroup smear-cursor nil
  "Renders smear trail behind the cursor."
  :group 'convenience
  :link '(url-link :tag "Github" "https://github.com/conao3/smear-cursor.el"))

(defcustom smear-cursor-erase-interval 0.01
  "Interval in seconds between animation erase steps."
  :type 'number
  :group 'smear-cursor)

(defcustom smear-cursor-min-distance 3
  "Minimum cursor movement distance to trigger the smear effect."
  :type 'number
  :group 'smear-cursor)

(defcustom smear-cursor-aspect 2.0
  "Aspect ratio correction: row distances are multiplied by this value."
  :type 'float
  :group 'smear-cursor)

(defcustom smear-cursor-head-width 0.9
  "Smear half-width at the head (new cursor position)."
  :type 'float
  :group 'smear-cursor)

(defcustom smear-cursor-tail-width 0.5
  "Smear half-width at the tail (previous cursor position)."
  :type 'float
  :group 'smear-cursor)

(defface smear-cursor-lv1
  '((t :foreground "#e0e0e0"))
  "Smear highlight level 1, head (brightest)."
  :group 'smear-cursor)

(defface smear-cursor-lv2
  '((t :foreground "#b0b0b0"))
  "Smear highlight level 2."
  :group 'smear-cursor)

(defface smear-cursor-lv3
  '((t :foreground "#888888"))
  "Smear highlight level 3."
  :group 'smear-cursor)

(defface smear-cursor-lv4
  '((t :foreground "#666666"))
  "Smear highlight level 4."
  :group 'smear-cursor)

(defface smear-cursor-lv5
  '((t :foreground "#484848"))
  "Smear highlight level 5."
  :group 'smear-cursor)

(defface smear-cursor-lv6
  '((t :foreground "#303030"))
  "Smear highlight level 6, tail (dimmest)."
  :group 'smear-cursor)

(defconst smear-cursor--eighth-blocks
  ["▁" "▂" "▃" "▄" "▅" "▆" "▇" "█"]
  "Bottom-aligned eighth-block characters ordered by coverage.")

(defconst smear-cursor--faces
  [smear-cursor-lv1 smear-cursor-lv2 smear-cursor-lv3
   smear-cursor-lv4 smear-cursor-lv5 smear-cursor-lv6]
  "Face names for smear gradient, head (bright) to tail (dim).")

(defvar smear-cursor--previous nil
  "Previous cursor point and window context.")

(defvar smear-cursor--entries nil
  "Alist of (overlay . progress) pairs sorted from tail to head.")

(defvar smear-cursor--timer nil
  "Active timer for progressive smear erasure.")

(defun smear-cursor--context (window)
  "Return the buffer and viewport state of WINDOW."
  (with-current-buffer (window-buffer window)
    (list window (current-buffer) (window-start window) (window-hscroll window)
          (buffer-chars-modified-tick) (point-min) (point-max))))

(defun smear-cursor--stop ()
  "Cancel the animation timer and remove all smear overlays."
  (when smear-cursor--timer
    (cancel-timer smear-cursor--timer)
    (setq smear-cursor--timer nil))
  (let ((buffer (nth 2 smear-cursor--previous)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (remove-hook 'kill-buffer-hook #'smear-cursor--stop t)
        (remove-hook 'change-major-mode-hook #'smear-cursor--stop t))))
  (dolist (entry smear-cursor--entries)
    (delete-overlay (car entry)))
  (setq smear-cursor--entries nil))

(defun smear-cursor--check-context ()
  "Stop any trail whose window or buffer has changed."
  (when (and smear-cursor--entries
             (not (equal (cdr smear-cursor--previous)
                         (smear-cursor--context (selected-window)))))
    (smear-cursor--stop)))

(defun smear-cursor--on-scroll (window start)
  "Stop the trail if WINDOW scrolls to a different START."
  (when (and (eq window (nth 1 smear-cursor--previous))
             (or (not (eq (window-buffer window) (nth 2 smear-cursor--previous)))
                 (not (eql start (nth 3 smear-cursor--previous)))))
    (smear-cursor--stop)))

(defun smear-cursor--erase ()
  "Erase approximately one third of the remaining smear overlays."
  (smear-cursor--check-context)
  (let* ((total (length smear-cursor--entries))
         (count (min total (max 5 (ceiling total 3)))))
    (dotimes (_ count)
      (delete-overlay (car (pop smear-cursor--entries))))
    (unless smear-cursor--entries
      (smear-cursor--stop))))

(defun smear-cursor--draw-cell (window row col start-row start-col dy dx length-squared)
  "Draw the trail at point in WINDOW for ROW and COL.
START-ROW and START-COL are the tail's coordinates.  DY and DX are the
aspect-corrected distance components and LENGTH-SQUARED is their squared norm."
  (let* ((y (* (- row start-row) smear-cursor-aspect))
         (x (- col start-col))
         (fraction (/ (+ (* y dy) (* x dx)) length-squared)))
    (when (<= -0.05 fraction 1.05)
      (let* ((progress (max 0.0 (min 1.0 fraction)))
             (py (- y (* progress dy)))
             (px (- x (* progress dx)))
             (perpendicular (sqrt (+ (* py py) (* px px))))
             (width (+ smear-cursor-tail-width
                       (* progress (- smear-cursor-head-width smear-cursor-tail-width)))))
        (when (< perpendicular width)
          (let* ((coverage (/ (- width perpendicular)
                              (if (> smear-cursor-head-width 0)
                                  smear-cursor-head-width smear-cursor-tail-width)))
                 (glyph (aref smear-cursor--eighth-blocks
                              (min 7 (round (* coverage 7.0)))))
                 (level (round (* (- 1.0 progress) (1- (length smear-cursor--faces)))))
                 (overlay (make-overlay (point) (1+ (point)))))
            (overlay-put overlay 'window window)
            (overlay-put overlay 'evaporate t)
            (overlay-put overlay 'display
                         (propertize glyph 'face (aref smear-cursor--faces level)))
            (push (cons overlay progress) smear-cursor--entries)))))))

(defun smear-cursor--plain-cell-p ()
  "Return non-nil if replacing the character at point preserves a text cell."
  (and (<= 32 (char-after) 126)
       (not (memq (get-char-code-property (or (char-after (1+ (point))) 0)
                                         'general-category)
                  '(Mn Mc Me)))
       (not (get-char-property (point) 'composition))
       (not (get-char-property (point) 'display))
       (not (invisible-p (point)))))

(defun smear-cursor--draw (window from to start end)
  "Draw a trail in WINDOW from FROM to TO within visible positions START and END."
  (save-excursion
    (goto-char start)
    (let* ((top (line-beginning-position))
           (r0 (progn (goto-char from) (count-lines top (line-beginning-position))))
           (c0 (current-column))
           (r1 (progn (goto-char to) (count-lines top (line-beginning-position))))
           (c1 (current-column))
           (dr (- r1 r0))
           (dx (- c1 c0))
           (dy (* dr (float smear-cursor-aspect)))
           (length-squared (+ (* dy dy) (* dx dx)))
           (width (window-body-width window))
           (height (window-body-height window))
           (margin (min width (1+ (ceiling (max 0 smear-cursor-head-width
                                                smear-cursor-tail-width)))))
           (first-row (max 0 (- (min r0 r1) margin)))
           (last-row (+ (max r0 r1) margin))
           (first-col (max (window-hscroll window) (- (min c0 c1) margin)))
           (last-col (+ (max c0 c1) margin)))
      (when (and (>= (+ (* dr dr) (* dx dx)) (expt smear-cursor-min-distance 2))
                 (> length-squared 0)
                 (<= (abs dx) width)
                 (<= (abs dr) height))
        (goto-char top)
        (forward-line first-row)
        (cl-loop for row from first-row to last-row
                 while (< (point) end) do
                 (save-excursion
                   (move-to-column first-col)
                   (while (and (< (point) end) (not (eolp))
                               (<= (current-column) last-col))
                     (when (and (>= (point) start)
                                (/= (point) from) (/= (point) to)
                                (smear-cursor--plain-cell-p))
                       (smear-cursor--draw-cell window row (current-column)
                                                r0 c0 dy dx length-squared))
                     (forward-char)))
                 while (= 0 (forward-line 1)))))))

(defun smear-cursor--on-cursor-moved ()
  "Detect cursor movement and render a smear trail in the selected window."
  (let* ((window (selected-window))
         (position (window-point window))
         (context (smear-cursor--context window))
         (previous (car smear-cursor--previous))
         (same-context (equal context (cdr smear-cursor--previous))))
    (unless (and same-context (= position previous))
      (smear-cursor--stop)
      (setq smear-cursor--previous (cons position context))
      (when (and same-context (not (window-minibuffer-p window)))
        (with-current-buffer (window-buffer window)
          (let ((start (window-start window))
                (end (window-end window t)))
            (when (and end (<= start previous end) (<= start position end))
              (unwind-protect
                  (progn
                    (smear-cursor--draw window previous position start end)
                    (when smear-cursor--entries
                      (setq smear-cursor--entries
                            (sort smear-cursor--entries (lambda (a b) (< (cdr a) (cdr b)))))
                      (add-hook 'kill-buffer-hook #'smear-cursor--stop nil t)
                      (add-hook 'change-major-mode-hook #'smear-cursor--stop nil t)
                      (setq smear-cursor--timer
                            (run-with-timer smear-cursor-erase-interval
                                            smear-cursor-erase-interval
                                            #'smear-cursor--erase))))
                (unless smear-cursor--timer
                  (smear-cursor--stop))))))))))

;;;###autoload
(define-minor-mode smear-cursor-mode
  "Toggle smear trail effect for cursor movement."
  :global t
  :lighter " Smear"
  (if smear-cursor-mode
      (progn
        (add-hook 'post-command-hook #'smear-cursor--on-cursor-moved)
        (add-hook 'window-scroll-functions #'smear-cursor--on-scroll)
        (add-hook 'window-configuration-change-hook #'smear-cursor--check-context)
        (smear-cursor--on-cursor-moved))
    (remove-hook 'post-command-hook #'smear-cursor--on-cursor-moved)
    (remove-hook 'window-scroll-functions #'smear-cursor--on-scroll)
    (remove-hook 'window-configuration-change-hook #'smear-cursor--check-context)
    (smear-cursor--stop)
    (setq smear-cursor--previous nil)))

(provide 'smear-cursor)

;;; smear-cursor.el ends here
