;;; smear-cursor-tests.el --- Test definitions for smear-cursor  -*- lexical-binding: t; -*-

;; Copyright (C) 2024  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/smear-cursor.el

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

;; Test definitions for `smear-cursor'.


;;; Code:

(require 'cort)
(require 'smear-cursor)

(defmacro smear-cursor-tests--with-buffer (text &rest body)
  "Run BODY in a displayed temporary buffer containing TEXT."
  (declare (indent 1))
  (let ((buffer (make-symbol "buffer")))
    `(save-window-excursion
       (let ((,buffer (generate-new-buffer "*smear-cursor test*"))
             (smear-cursor-erase-interval 60))
         (unwind-protect
             (progn
               (switch-to-buffer ,buffer)
               (delete-other-windows)
               (insert ,text)
               (goto-char (point-min))
               (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 80)))
                 (smear-cursor-mode 1)
                 ,@body))
           (smear-cursor-mode -1)
           (when (buffer-live-p ,buffer)
             (kill-buffer ,buffer)))))))

(defun smear-cursor-tests--move (position)
  "Move to POSITION and run the cursor movement hook."
  (goto-char position)
  (run-hooks 'post-command-hook))

(cort-deftest smear-cursor-tests-display-cells
  '((:equal
     (smear-cursor-tests--with-buffer "ab\t日本語 é xyz"
       (let ((window (selected-window)))
         (smear-cursor-tests--move (point-max))
         (list (mapcar (lambda (entry)
                         (char-after (overlay-start (car entry))))
                       smear-cursor--entries)
               (cl-every (lambda (entry) (eq window (overlay-get (car entry) 'window)))
                         smear-cursor--entries)
               (buffer-string))))
     '((?b ?\s ?\s ?x ?y ?z) t "ab\t日本語 é xyz"))))

(cort-deftest smear-cursor-tests-blank-lines
  '((:equal
     (smear-cursor-tests--with-buffer "abcd\n\n\n\nwxyz\n"
       (smear-cursor-tests--move (1- (point-max)))
       (mapcar (lambda (entry) (char-after (overlay-start (car entry))))
               smear-cursor--entries))
     nil)))

(cort-deftest smear-cursor-tests-progressive-erase
  '((:equal
     (smear-cursor-tests--with-buffer "abcdefghijklmnopqrstuvwxyz"
       (smear-cursor-tests--move (point-max))
       (let ((overlays (mapcar #'car smear-cursor--entries))
             (timer smear-cursor--timer))
         (smear-cursor--erase)
         (prog1 (list (length overlays) (length smear-cursor--entries)
                      (overlay-buffer (car overlays)) (eq timer smear-cursor--timer))
           (while smear-cursor--entries (smear-cursor--erase))
           (when (or smear-cursor--timer (overlays-in (point-min) (point-max)))
             (error "The completed animation left state behind")))))
     '(25 16 nil t))))

(cort-deftest smear-cursor-tests-mode-disable
  '((:equal
     (smear-cursor-tests--with-buffer "abcdefghijk"
       (smear-cursor-tests--move (point-max))
       (let ((timer smear-cursor--timer))
         (smear-cursor-mode -1)
         (list (timerp timer) (memq timer timer-list) smear-cursor--timer
               smear-cursor--previous
               (memq #'smear-cursor--reset kill-buffer-hook)
               (memq #'smear-cursor--reset change-major-mode-hook)
               smear-cursor--entries (overlays-in (point-min) (point-max)))))
     '(t nil nil nil nil nil nil nil))))

(cort-deftest smear-cursor-tests-switch-window
  '((:equal
     (smear-cursor-tests--with-buffer "abcdefghijk"
       (let ((other (split-window-below)))
         (smear-cursor-tests--move (point-min))
         (smear-cursor-tests--move (point-max))
         (let ((active (timerp smear-cursor--timer)))
           (select-window other)
           (goto-char (point-min))
           (run-hooks 'post-command-hook)
           (list active smear-cursor--timer (overlays-in (point-min) (point-max))))))
     '(t nil nil))))

(cort-deftest smear-cursor-tests-switch-buffer
  '((:equal
     (smear-cursor-tests--with-buffer "abcdefghijk"
       (let ((buffer (current-buffer)))
         (smear-cursor-tests--move (point-max))
         (with-temp-buffer
           (switch-to-buffer (current-buffer))
           (run-hooks 'post-command-hook)
           (list smear-cursor--timer
                 (with-current-buffer buffer (overlays-in (point-min) (point-max)))))))
     '(nil nil))))

(cort-deftest smear-cursor-tests-scroll
  '((:equal
     (smear-cursor-tests--with-buffer "abcdefghijk\nsecond line\n"
       (smear-cursor-tests--move (line-end-position))
       (let ((active (timerp smear-cursor--timer))
             (start (line-beginning-position 2)))
         (set-window-start (selected-window) start)
         (smear-cursor--on-scroll (selected-window) start)
         (list active smear-cursor--timer (overlays-in (point-min) (point-max)))))
     '(t nil nil))))

(cort-deftest smear-cursor-tests-buffer-kill
  '((:equal
     (smear-cursor-tests--with-buffer "abcdefghijk"
       (smear-cursor-tests--move (point-max))
       (let ((active (timerp smear-cursor--timer))
             (overlays (mapcar #'car smear-cursor--entries)))
         (kill-buffer (current-buffer))
         (list active smear-cursor--timer (cl-some #'overlay-buffer overlays))))
     '(t nil nil))))

(cort-deftest smear-cursor-tests-offscreen-jump
  '((:equal
     (smear-cursor-tests--with-buffer (apply #'concat (make-list 200 "abcdefghijk\n"))
       (smear-cursor-tests--move (point-max))
       (list smear-cursor--timer (overlays-in (point-min) (point-max))))
     '(nil nil))))


(defun smear-cursor-tests--active-p ()
  "Return non-nil when a timer and overlays are both active."
  (and (timerp smear-cursor--timer) (not (null smear-cursor--entries))))

(defun smear-cursor-tests--clean-p (timer overlays)
  "Return non-nil when TIMER and OVERLAYS have been discarded."
  (and (not (memq timer timer-list))
       (cl-every (lambda (overlay) (not (overlay-buffer overlay))) overlays)
       (not (or smear-cursor--timer smear-cursor--entries smear-cursor--previous))))

(cort-deftest smear-cursor-tests-delete-window
  '((:equal
     (smear-cursor-tests--with-buffer "abcdefghijk"
       (let ((other (split-window-below)))
         (select-window other)
         (smear-cursor-tests--move (point-min))
         (smear-cursor-tests--move (point-max))
         (let ((active (smear-cursor-tests--active-p))
               (timer smear-cursor--timer)
               (overlays (mapcar #'car smear-cursor--entries)))
           (delete-window other)
           (run-hooks 'window-configuration-change-hook)
           (list active (smear-cursor-tests--clean-p timer overlays)))))
     '(t t))))

(cort-deftest smear-cursor-tests-forget-idle-anchor-after-scroll
  '((:equal
     (smear-cursor-tests--with-buffer "abcdefghijk\nsecond line\n"
       (let* ((window (selected-window))
              (next-line (line-beginning-position 2)))
         (set-window-start window next-line)
         (run-hook-with-args 'window-scroll-functions window next-line)
         (set-window-start window (point-min))
         (smear-cursor-tests--move (line-end-position))
         (list smear-cursor--timer smear-cursor--entries)))
     '(nil nil))))

(cort-deftest smear-cursor-tests-minibuffer-boundary
  '((:equal
     (smear-cursor-tests--with-buffer "abcdefghijk"
       (list
        (smear-cursor--context (minibuffer-window))
        (mapcar
         (lambda (hook)
           (smear-cursor-tests--move (point-min))
           (smear-cursor-tests--move (point-max))
           (let ((active (smear-cursor-tests--active-p))
                 (timer smear-cursor--timer)
                 (overlays (mapcar #'car smear-cursor--entries)))
             (run-hooks hook)
             (list active (smear-cursor-tests--clean-p timer overlays))))
         '(minibuffer-setup-hook minibuffer-exit-hook))))
     '(nil ((t t) (t t))))))

(define-derived-mode smear-cursor-tests--derived-mode text-mode "Smear Test"
  "Provide a child of Text mode for testing exclusions.")

(cort-deftest smear-cursor-tests-mode-exclusion
  '((:equal
     (smear-cursor-tests--with-buffer "abcdefghijk"
       (smear-cursor-tests--move (point-max))
       (let ((active (smear-cursor-tests--active-p))
             (timer smear-cursor--timer)
             (overlays (mapcar #'car smear-cursor--entries))
             (smear-cursor-excluded-modes '(text-mode)))
         (smear-cursor-tests--derived-mode)
         (let ((clean (smear-cursor-tests--clean-p timer overlays)))
           (smear-cursor-tests--move (point-min))
           (smear-cursor-tests--move (point-max))
           (let ((excluded (not (or smear-cursor--previous smear-cursor--timer))))
             (fundamental-mode)
             (smear-cursor-tests--move (point-min))
             (smear-cursor-tests--move (point-max))
             (list active clean excluded (smear-cursor-tests--active-p))))))
     '(t t t t))))

(cort-deftest smear-cursor-tests-narrowing
  '((:equal
     (smear-cursor-tests--with-buffer "before\nabcdefghijkl\nafter"
       (narrow-to-region (line-beginning-position 2) (line-end-position 2))
       (set-window-start (selected-window) (point-min))
       (smear-cursor-tests--move (point-min))
       (smear-cursor-tests--move (point-max))
       (let* ((timer smear-cursor--timer)
              (overlays (mapcar #'car smear-cursor--entries))
              (inside (and overlays
                           (cl-every (lambda (overlay)
                                       (<= (point-min) (overlay-start overlay)
                                           (overlay-end overlay) (point-max)))
                                     overlays))))
         (widen)
         (smear-cursor--erase)
         (list inside (smear-cursor-tests--clean-p timer overlays))))
     '(t t))))

(cort-deftest smear-cursor-tests-horizontal-viewport
  '((:equal
     (smear-cursor-tests--with-buffer "abcdefghijklmnopqrstuvwxyz"
       (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 8)))
         (set-window-hscroll (selected-window) 8)
         (smear-cursor-tests--move 10)
         (smear-cursor-tests--move 15)
         (let ((visible (mapcar (lambda (entry) (overlay-start (car entry)))
                                smear-cursor--entries)))
           (smear-cursor-tests--move 23)
           (list visible smear-cursor--timer smear-cursor--entries))))
     '((11 12 13 14) nil nil))))

(cort-deftest smear-cursor-tests-wrapped-line
  '((:equal
     (smear-cursor-tests--with-buffer "abcdefghijklmnopqrst\nabcdefghijk\n"
       (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 8)))
         (let ((truncate-lines nil)
               (truncate-partial-width-windows nil)
               (to (+ (line-beginning-position 2) 4)))
           (smear-cursor-tests--move (point-min))
           (smear-cursor-tests--move to)
           (list smear-cursor--timer smear-cursor--entries))))
     '(nil nil))))

(cort-deftest smear-cursor-tests-max-distance
  '((:equal
     (smear-cursor-tests--with-buffer "abcdefghijklmnop"
       (let ((smear-cursor-max-distance 5))
         (smear-cursor-tests--move 7)
         (let ((long-jump (smear-cursor-tests--active-p)))
           (smear-cursor-tests--move 12)
           (let ((short-jump (smear-cursor-tests--active-p))
                 (smear-cursor-max-distance nil))
             (smear-cursor-tests--move (point-min))
             (list long-jump short-jump (smear-cursor-tests--active-p))))))
     '(nil t t))))

(cort-deftest smear-cursor-tests-stationary-and-disabled
  '((:equal
     (smear-cursor-tests--with-buffer "abcdefghijk"
       (let ((smear-cursor-min-distance 0))
         (smear-cursor-tests--move (point-min))
         (let ((stationary (smear-cursor-tests--active-p))
               (smear-cursor-erase-interval 0))
           (smear-cursor-tests--move (point-max))
           (list stationary smear-cursor--timer smear-cursor--entries))))
     '(nil nil nil))))

(cort-deftest smear-cursor-tests-timer-creation-error
  '((:equal
     (smear-cursor-tests--with-buffer "abcdefghijk"
       (cl-letf (((symbol-function 'run-with-timer)
                  (lambda (&rest _) (error "Simulated timer error"))))
         (goto-char (point-max))
         (let ((failed (condition-case nil
                           (progn (smear-cursor--on-cursor-moved) nil)
                         (error t))))
           (list failed smear-cursor--timer smear-cursor--entries
                 (overlays-in (point-min) (point-max))))))
     '(t nil nil nil))))

(cort-deftest smear-cursor-tests-unload
  '((:equal
     (smear-cursor-tests--with-buffer "abcdefghijk"
       (smear-cursor-tests--move (point-max))
       (let ((active (smear-cursor-tests--active-p))
             (timer smear-cursor--timer)
             (overlays (mapcar #'car smear-cursor--entries)))
         (list active
               (smear-cursor-unload-function)
               smear-cursor-mode
               (and (boundp 'window-selection-change-functions)
                    (memq #'smear-cursor--check-window
                          window-selection-change-functions))
               (smear-cursor-tests--clean-p timer overlays))))
     '(t nil nil nil t))))

(cort-deftest smear-cursor-tests-clone-indirect-buffer
  '((:equal
     (smear-cursor-tests--with-buffer "abcdefghijk"
       (smear-cursor-tests--move (point-max))
       (let ((clone (clone-indirect-buffer nil nil)))
         (unwind-protect
             (list (with-current-buffer clone
                     (list (overlays-in (point-min) (point-max))
                           (memq #'smear-cursor--reset kill-buffer-hook)
                           (memq #'smear-cursor--reset change-major-mode-hook)))
                   (smear-cursor-tests--active-p)
                   (cl-every (lambda (entry) (overlay-buffer (car entry)))
                             smear-cursor--entries))
           (kill-buffer clone))))
     '((nil nil nil) t t))))

(cort-deftest smear-cursor-tests-line-number-wrapping
  '((:equal
     (smear-cursor-tests--with-buffer
         (concat (make-string 78 ?a) "\n" (make-string 40 ?b) "\n")
       (cl-letf (((symbol-function 'line-number-display-width) (lambda (&rest _) 4.0)))
         (let ((truncate-lines nil)
               (truncate-partial-width-windows nil)
               (to (+ (line-beginning-position 2) 20)))
           (mapcar (lambda (numbers)
                     (setq display-line-numbers numbers)
                     (smear-cursor-tests--move (point-min))
                     (smear-cursor-tests--move to)
                     (smear-cursor-tests--active-p))
                   '(nil t)))))
     '(t nil))))

(cort-deftest smear-cursor-tests-field-boundary
  '((:equal
     (mapcar
      (lambda (prompt)
        (smear-cursor-tests--with-buffer (concat prompt "abcdefghijklmnopqrstuvwxyz")
          (mapcar (lambda (range)
                    (smear-cursor-tests--move (car range))
                    (smear-cursor-tests--move (cdr range))
                    (sort (mapcar (lambda (entry) (overlay-start (car entry)))
                                  smear-cursor--entries)
                          #'<))
                  '((1 . 25) (10 . 30)))))
      (list "prompt> " (propertize "prompt> " 'field 'output 'rear-nonsticky t)))
     (let ((trails (list (number-sequence 2 24) (number-sequence 11 29))))
       (list trails trails)))))

(cort-deftest smear-cursor-tests-line-prefix-wrapping
  '((:equal
     (smear-cursor-tests--with-buffer
         (concat (make-string 74 ?a) "\n" (make-string 40 ?b) "\n")
       (let ((truncate-lines nil)
             (truncate-partial-width-windows nil)
             (to (+ (line-beginning-position 2) 20)))
         (mapcar (lambda (width)
                   (put-text-property (point-min) (point-max)
                                      'line-prefix (make-string width ?\s))
                   (smear-cursor-tests--move (point-min))
                   (smear-cursor-tests--move to)
                   (smear-cursor-tests--active-p))
                 '(0 5 10))))
     '(t t nil))))

;;; smear-cursor-tests.el ends here
