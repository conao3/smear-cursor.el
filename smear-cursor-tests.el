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
               (when noninteractive
                 (set-frame-size (selected-frame) 80 24))
               (insert ,text)
               (goto-char (point-min))
               (smear-cursor-mode 1)
               ,@body)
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
               smear-cursor--entries (overlays-in (point-min) (point-max)))))
     '(t nil nil nil nil))))

(cort-deftest smear-cursor-tests-switch-window
  '((:equal
     (smear-cursor-tests--with-buffer "abcdefghijk"
       (let ((other (split-window-below)))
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


;;; smear-cursor-tests.el ends here
