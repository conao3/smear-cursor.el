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
  "Interval in seconds between animation erase steps.
A nonpositive interval disables drawing."
  :type 'number
  :group 'smear-cursor)

(defcustom smear-cursor-min-distance 3
  "Minimum cursor movement distance to trigger the smear effect."
  :type 'number
  :group 'smear-cursor)

(defcustom smear-cursor-max-distance nil
  "Maximum cursor movement distance to animate, or nil for no extra limit.
Like `smear-cursor-min-distance', this is measured in logical rows and
text columns before aspect correction."
  :type '(choice (const :tag "Use the viewport limit only" nil) number)
  :group 'smear-cursor)

(defcustom smear-cursor-excluded-modes nil
  "Major modes in which to skip the smear effect.
Modes derived from a listed mode are also skipped.  The minibuffer
is always excluded."
  :type '(repeat symbol)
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
  "Return the buffer and viewport state of eligible WINDOW, or nil."
  (when (and (window-live-p window) (not (window-minibuffer-p window)))
    (with-current-buffer (window-buffer window)
      (unless (apply #'derived-mode-p smear-cursor-excluded-modes)
        (list window (current-buffer) (window-start window)
              (window-hscroll window) (window-vscroll window t)
              (window-body-width window) (window-body-height window)
              (buffer-chars-modified-tick) (point-min) (point-max)
              major-mode tab-width truncate-lines)))))

(defun smear-cursor--stop ()
  "Cancel the animation timer and remove all smear overlays."
  (when smear-cursor--timer
    (cancel-timer smear-cursor--timer)
    (setq smear-cursor--timer nil))
  (dolist (entry smear-cursor--entries)
    (delete-overlay (car entry)))
  (setq smear-cursor--entries nil))

(defun smear-cursor--reset ()
  "Stop the animation and forget its cursor position and window."
  (smear-cursor--stop)
  (let ((buffer (nth 2 smear-cursor--previous)))
    (setq smear-cursor--previous nil)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (remove-hook 'kill-buffer-hook #'smear-cursor--reset t)
        (remove-hook 'change-major-mode-hook #'smear-cursor--reset t)))))

(defun smear-cursor--remember (position context)
  "Remember cursor POSITION in CONTEXT and watch its buffer for changes."
  (smear-cursor--reset)
  (setq smear-cursor--previous (cons position context))
  (with-current-buffer (nth 1 context)
    (add-hook 'kill-buffer-hook #'smear-cursor--reset nil t)
    (add-hook 'change-major-mode-hook #'smear-cursor--reset nil t)))

(defun smear-cursor--clean-clone ()
  "Remove trail overlays and local hooks copied into a cloned indirect buffer."
  (save-restriction
    (widen)
    (dolist (overlay (overlays-in (point-min) (point-max)))
      (when (overlay-get overlay 'smear-cursor)
        (delete-overlay overlay))))
  (remove-hook 'kill-buffer-hook #'smear-cursor--reset t)
  (remove-hook 'change-major-mode-hook #'smear-cursor--reset t))

(defun smear-cursor--check-window (&optional _frame)
  "Forget the cursor if its window or viewport has changed.
Redisplay can call this with a temporarily selected frame, so check
the original window rather than comparing against the selected frame."
  (when smear-cursor--previous
    (let ((window (nth 1 smear-cursor--previous)))
      (unless (and (window-live-p window)
                   (eq window (frame-selected-window (window-frame window)))
                   (equal (cdr smear-cursor--previous)
                          (smear-cursor--context window)))
        (smear-cursor--reset)))))

(defun smear-cursor--on-scroll (window start)
  "Forget the cursor if WINDOW scrolls to a different START."
  (when (and (eq window (nth 1 smear-cursor--previous))
             (not (and (equal start (nth 3 smear-cursor--previous))
                       (equal (cdr smear-cursor--previous)
                              (smear-cursor--context window)))))
    (smear-cursor--reset)))

(defun smear-cursor--erase ()
  "Erase approximately one third of the remaining smear overlays."
  (unless (eq (selected-window) (nth 1 smear-cursor--previous))
    (smear-cursor--reset))
  (smear-cursor--check-window)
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
             (tail (max 0.0 smear-cursor-tail-width))
             (head (max 0.0 smear-cursor-head-width))
             (width (+ tail (* progress (- head tail)))))
        (when (< perpendicular width)
          (let* ((coverage (/ (- width perpendicular) (max head tail)))
                 (glyph (aref smear-cursor--eighth-blocks
                              (min 7 (round (* coverage 7.0)))))
                 (level (round (* (- 1.0 progress) (1- (length smear-cursor--faces)))))
                 (overlay (make-overlay (point) (1+ (point)))))
            (overlay-put overlay 'smear-cursor t)
            (overlay-put overlay 'window window)
            (overlay-put overlay 'evaporate t)
            (overlay-put overlay 'display
                         (propertize glyph 'face (aref smear-cursor--faces level)))
            (push (cons overlay progress) smear-cursor--entries)))))))

(defun smear-cursor--plain-cell-p ()
  "Return non-nil if replacing the character at point preserves a text cell."
  (and (char-after)
       (<= 32 (char-after) 126)
       (not (memq (get-char-code-property (or (char-after (1+ (point))) 0)
                                         'general-category)
                  '(Mn Mc Me)))
       (not (get-char-property (point) 'composition))
       (not (get-char-property (point) 'display))
       (not (invisible-p (point)))))

(defun smear-cursor--unwrapped-p (window top end last-row right)
  "Return non-nil when rows through LAST-ROW can use logical coordinates.
Check visible text from TOP to END in WINDOW, where RIGHT is the first
column beyond the viewport.  Do not animate through a wrapped line.
Subtract the width of a string `line-prefix', and treat a line with any
other kind of prefix as wrapped."
  (or truncate-lines (> (window-hscroll window) 0)
      (and (not (window-full-width-p window))
           (if (integerp truncate-partial-width-windows)
               (< (window-total-width window) truncate-partial-width-windows)
             truncate-partial-width-windows))
      (save-excursion
        (goto-char top)
        (cl-loop for row from 0 to last-row
                 while (< (point) end)
                 always (let* ((prefix (or (get-char-property (point) 'line-prefix)
                                           line-prefix))
                               (limit (cond ((null prefix) right)
                                            ((stringp prefix)
                                             (- right (string-width prefix)))
                                            (t 0))))
                          (save-excursion (< (move-to-column right) limit)))
                 while (= 0 (forward-line 1))))))

(defun smear-cursor--text-width (window)
  "Return the columns available for text in selected WINDOW.
Exclude the columns occupied by line numbers."
  (- (window-body-width window)
     (if display-line-numbers
         (ceiling (line-number-display-width 'columns))
       0)))

(defun smear-cursor--simple-row-p ()
  "Return non-nil if plain cells on the row at point are one column wide.
Point must be at the beginning of the row.  Display tables and display,
invisible or composition properties can change the width of a cell."
  (let ((eol (line-end-position)))
    (and (not (or buffer-display-table standard-display-table
                  (window-display-table)))
         (cl-loop for prop in '(display invisible composition)
                  always (and (null (get-char-property (point) prop))
                              (null (get-char-property eol prop))
                              (= eol (next-single-char-property-change
                                      (point) prop nil eol)))))))

(defun smear-cursor--draw (window from to start end)
  "Draw a trail in WINDOW from FROM to TO within visible positions START and END."
  (save-excursion
    (goto-char start)
    (let* ((inhibit-field-text-motion t)
           (top (line-beginning-position))
           (r0 (progn (goto-char from) (count-lines top (line-beginning-position))))
           (c0 (current-column))
           (r1 (progn (goto-char to) (count-lines top (line-beginning-position))))
           (c1 (current-column))
           (dr (- r1 r0))
           (dx (- c1 c0))
           (dy (* dr (float smear-cursor-aspect)))
           (length-squared (+ (* dy dy) (* dx dx)))
           (distance-squared (+ (* dr dr) (* dx dx)))
           (width (smear-cursor--text-width window))
           (height (window-body-height window))
           (left (window-hscroll window))
           (right (+ left width))
           (margin (min width (1+ (ceiling (max 0 smear-cursor-head-width
                                                smear-cursor-tail-width)))))
           (first-row (max 0 (- (min r0 r1) margin)))
           (last-row (min (1- height) (+ (max r0 r1) margin)))
           (first-col (max left (- (min c0 c1) margin)))
           (last-col (min (1- right) (+ (max c0 c1) margin))))
      (when (and (> smear-cursor-aspect 0)
                 (> length-squared 0)
                 (>= distance-squared (expt (max 0 smear-cursor-min-distance) 2))
                 (or (null smear-cursor-max-distance)
                     (and (>= smear-cursor-max-distance 0)
                          (<= distance-squared (expt smear-cursor-max-distance 2))))
                 (<= left (min c0 c1))
                 (< (max c0 c1) right)
                 (< (max r0 r1) height)
                 (smear-cursor--unwrapped-p window top end last-row right))
        (goto-char top)
        (forward-line first-row)
        (cl-loop for row from first-row to last-row
                 while (< (point) end) do
                 (save-excursion
                   ;; On a simple row, visit only the columns the trail can reach.
                   (let* ((fast (smear-cursor--simple-row-p))
                          (reach (max 0.0 smear-cursor-head-width
                                      smear-cursor-tail-width))
                          (y (* (- row r0) (float smear-cursor-aspect)))
                          (ta (if (= dy 0) 0.0
                                (max 0.0 (min 1.0 (/ (- y reach) dy)))))
                          (tb (if (= dy 0) 1.0
                                (max 0.0 (min 1.0 (/ (+ y reach) dy)))))
                          (xa (* ta dx))
                          (xb (* tb dx))
                          (first-col
                           (if fast
                               (max first-col (+ c0 (floor (- (min xa xb) reach))))
                             first-col))
                          (last-col
                           (if fast
                               (min last-col (+ c0 (ceiling (+ (max xa xb) reach))))
                             last-col))
                          (col (progn (move-to-column first-col) (current-column))))
                     (while (and (< (point) end) (not (eolp)) (<= col last-col))
                       (let ((plain (and (>= (point) start)
                                         (/= (point) from) (/= (point) to)
                                         (smear-cursor--plain-cell-p))))
                         (when plain
                           (smear-cursor--draw-cell window row col
                                                    r0 c0 dy dx length-squared))
                         (forward-char)
                         (setq col (if (and fast plain) (1+ col)
                                     (current-column)))))))
                 while (= 0 (forward-line 1)))))))

(defun smear-cursor--animate (window from to)
  "Start the trail in WINDOW from FROM to TO if both positions are visible."
  (when (and (numberp smear-cursor-erase-interval)
             (> smear-cursor-erase-interval 0))
    (with-current-buffer (window-buffer window)
      (let* ((end (window-end window t))
             (start (max (point-min) (window-start window)))
             (end (and end (min end (point-max)))))
        (when (and end
                   (equal (cdr smear-cursor--previous) (smear-cursor--context window))
                   (<= start from end) (<= start to end))
          (unwind-protect
              (progn
                (smear-cursor--draw window from to start end)
                (when smear-cursor--entries
                  (setq smear-cursor--entries
                        (sort smear-cursor--entries (lambda (a b) (< (cdr a) (cdr b)))))
                  (setq smear-cursor--timer
                        (run-with-timer smear-cursor-erase-interval
                                        smear-cursor-erase-interval
                                        #'smear-cursor--erase))))
            (unless smear-cursor--timer
              (smear-cursor--stop))))))))

(defun smear-cursor--on-cursor-moved ()
  "Detect cursor movement and render a smear trail in the selected window."
  (let* ((window (selected-window))
         (context (smear-cursor--context window))
         (position (window-point window))
         (previous (car smear-cursor--previous)))
    (cond
     ((null context) (smear-cursor--reset))
     ((not (equal context (cdr smear-cursor--previous)))
      (smear-cursor--remember position context))
     ((/= position previous)
      (smear-cursor--stop)
      (setcar smear-cursor--previous position)
      (smear-cursor--animate window previous position)))))

;;;###autoload
(define-minor-mode smear-cursor-mode
  "Toggle smear trail effect for cursor movement."
  :global t
  :lighter " Smear"
  (if smear-cursor-mode
      (progn
        (add-hook 'post-command-hook #'smear-cursor--on-cursor-moved)
        (add-hook 'window-scroll-functions #'smear-cursor--on-scroll)
        (add-hook 'window-configuration-change-hook #'smear-cursor--check-window)
        (when (boundp 'window-selection-change-functions)
          (add-hook 'window-selection-change-functions #'smear-cursor--check-window))
        (add-hook 'clone-indirect-buffer-hook #'smear-cursor--clean-clone)
        (add-hook 'minibuffer-setup-hook #'smear-cursor--reset)
        (add-hook 'minibuffer-exit-hook #'smear-cursor--reset)
        (smear-cursor--on-cursor-moved))
    (remove-hook 'post-command-hook #'smear-cursor--on-cursor-moved)
    (remove-hook 'window-scroll-functions #'smear-cursor--on-scroll)
    (remove-hook 'window-configuration-change-hook #'smear-cursor--check-window)
    (when (boundp 'window-selection-change-functions)
      (remove-hook 'window-selection-change-functions #'smear-cursor--check-window))
    (remove-hook 'clone-indirect-buffer-hook #'smear-cursor--clean-clone)
    (remove-hook 'minibuffer-setup-hook #'smear-cursor--reset)
    (remove-hook 'minibuffer-exit-hook #'smear-cursor--reset)
    (smear-cursor--reset)))

(defun smear-cursor-unload-function ()
  "Disable `smear-cursor-mode' and continue standard feature unloading."
  (smear-cursor-mode -1)
  nil)

(provide 'smear-cursor)

;;; smear-cursor.el ends here
