;;; ddskk-posframe.el --- Show DDSKK conversion candidates -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>
;; Keywords: convenience, i18n
;; Version: 1.0.9
;; URL: https://github.com/conao3/ddskk-posframe.el
;; Package-Requires: ((emacs "26.1") (posframe "1.5.1") (ddskk "17.2"))

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the Affero GNU General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.

;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the Affero
;; GNU General Public License for more details.

;; You should have received a copy of the Affero GNU General Public
;; License along with this program.  If not, see
;; <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Enable `ddskk-posframe-mode' to display DDSKK conversion candidates
;; in a child frame.

;;; Code:

(require 'posframe)
(require 'skk)

(defgroup ddskk-posframe nil
  "Display DDSKK conversion candidates with `posframe'."
  :group 'completion)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Custom variables
;;

(defcustom ddskk-posframe-style 'point
  "Position of the candidate tooltip."
  :type '(choice (const :tag "At point" point)
                 (const :tag "Center of window" window-center)
                 (const :tag "Center of frame" frame-center)
                 (const :tag "Bottom left of window" window-bottom-left)
                 (const :tag "Bottom left of frame" frame-bottom-left)
                 (const :tag "Bottom of frame, centered in window"
                        frame-bottom-window-center)
                 (symbol :tag "Custom style")))

(defcustom ddskk-posframe-font nil
  "Font for the candidate tooltip.
A nil value inherits the selected frame's font."
  :type '(choice (const :tag "Inherit" nil) string))

(defcustom ddskk-posframe-width nil
  "Width of the candidate tooltip in columns.
A nil value sizes the tooltip to its contents."
  :type '(choice (const :tag "Fit contents" nil) natnum))

(defcustom ddskk-posframe-height nil
  "Height of the candidate tooltip in lines.
A nil value sizes the tooltip to its contents."
  :type '(choice (const :tag "Fit contents" nil) natnum))

(defcustom ddskk-posframe-min-width nil
  "Minimum width of the candidate tooltip in columns.
A nil value uses 10 columns."
  :type '(choice (const :tag "Default" nil) natnum))

(defcustom ddskk-posframe-min-height nil
  "Minimum height of the candidate tooltip in lines.
A nil value uses one line."
  :type '(choice (const :tag "Default" nil) natnum))

(defcustom ddskk-posframe-border-width 1
  "Border width of the candidate tooltip in pixels.
Use zero or nil to hide the border."
  :type '(choice (const :tag "No border" nil) natnum))

(defcustom ddskk-posframe-parameters nil
  "Alist of additional frame parameters for the candidate tooltip."
  :type '(alist :key-type symbol :value-type sexp))

(defface ddskk-posframe
  '((t (:inherit default)))
  "Face for the candidate tooltip.")

(defface ddskk-posframe-border
  '((t (:background "gray50")))
  "Face whose background colors the candidate tooltip border.")

(defvar ddskk-posframe-buffer " *ddskk-posframe-buffer*"
  "Buffer for the candidate tooltip.")

(defvar ddskk-posframe--frame nil
  "Last frame used to display the candidate tooltip.")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Functions
;;

(defun ddskk-posframe--display (str poshandler)
  "Show STR in the candidate tooltip using POSHANDLER."
  (when (ddskk-posframe-workable-p)
    (setq ddskk-posframe--frame
          (posframe-show
           ddskk-posframe-buffer
           :font ddskk-posframe-font
           :string str
           :position (point)
           :poshandler poshandler
           :background-color (face-background 'ddskk-posframe nil t)
           :foreground-color (face-foreground 'ddskk-posframe nil t)
           :height ddskk-posframe-height
           :width ddskk-posframe-width
           :min-height (or ddskk-posframe-min-height 1)
           :min-width (or ddskk-posframe-min-width 10)
           :border-width ddskk-posframe-border-width
           :border-color (face-background 'ddskk-posframe-border nil t)
           :override-parameters ddskk-posframe-parameters))))

(defun ddskk-posframe-display (str)
  "Display STR at the location chosen by `ddskk-posframe-style'."
  (let ((function (intern-soft
                   (format "ddskk-posframe-display-at-%s" ddskk-posframe-style))))
    (funcall (if (and function (fboundp function))
                 function
               #'ddskk-posframe-display-at-point)
             str)))

(defun ddskk-posframe-display-at-point (str)
  "Display STR below point."
  (ddskk-posframe--display str #'posframe-poshandler-point-bottom-left-corner))

(defun ddskk-posframe-display-at-window-center (str)
  "Display STR at the center of the selected window."
  (ddskk-posframe--display str #'posframe-poshandler-window-center))

(defun ddskk-posframe-display-at-frame-center (str)
  "Display STR at the center of the selected frame."
  (ddskk-posframe--display
   str (lambda (info)
         (let ((position (posframe-poshandler-frame-center info)))
           (cons (max 0 (car position)) (max 0 (cdr position)))))))

(defun ddskk-posframe-display-at-window-bottom-left (str)
  "Display STR at the bottom left of the selected window."
  (ddskk-posframe--display
   str (lambda (info)
         (let ((position (posframe-poshandler-window-bottom-left-corner info)))
           (cons (car position) (max 0 (cdr position)))))))

(defun ddskk-posframe--frame-bottom (info)
  "Compute the absolute Y position for a bottom-aligned tooltip from INFO."
  (max 0 (- (plist-get info :parent-frame-height)
            (plist-get info :posframe-height)
            (plist-get info :mode-line-height)
            (plist-get info :minibuffer-height))))

(defun ddskk-posframe-display-at-frame-bottom-left (str)
  "Display STR at the bottom left of the selected frame."
  (ddskk-posframe--display
   str (lambda (info) (cons 0 (ddskk-posframe--frame-bottom info)))))

(defun ddskk-posframe-display-at-frame-bottom-window-center (str)
  "Display STR at the bottom of the frame, centered on the selected window."
  (ddskk-posframe--display
   str (lambda (info)
         (cons (car (posframe-poshandler-window-center info))
               (ddskk-posframe--frame-bottom info)))))

(defun ddskk-posframe-cleanup ()
  "Hide the DDSKK candidate tooltip."
  (posframe-hide ddskk-posframe-buffer))

(defun ddskk-posframe-workable-p ()
  "Return non-nil if a candidate tooltip can be shown."
  (and (display-graphic-p) (posframe-workable-p)))

(defun ddskk-posframe-window ()
  "Return the latest candidate tooltip window, or nil if it is gone."
  (when (frame-live-p ddskk-posframe--frame)
    (frame-selected-window ddskk-posframe--frame)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Minor mode definition
;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Advice
;;

(defvar ddskk-posframe-advice-alist
  '((skk-henkan . ddskk-posframe--call-with-cleanup)
    (skk-henkan-in-minibuff . ddskk-posframe--skk-henkan-in-minibuff)
    (skk-input-by-code-or-menu . ddskk-posframe--call-with-cleanup)))

(defun ddskk-posframe--call-with-cleanup (function &rest args)
  "Call FUNCTION with ARGS and hide the DDSKK tooltip on exit."
  (unwind-protect
      (apply function args)
    (ddskk-posframe-cleanup)))

(defun ddskk-posframe--skk-henkan-in-minibuff (function &rest args)
  "Show the registration tooltip while running FUNCTION with ARGS."
  (unwind-protect
      (progn
        (ddskk-posframe-display "↓辞書登録中↓")
        (apply function args))
    (ddskk-posframe-cleanup)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Variables
;;

(defvar ddskk-posframe-saved-variables-alist nil
  "Default DDSKK settings to restore when the mode is disabled.")
(defvar ddskk-posframe-variables-alist
  '((skk-show-tooltip     . t)
    (skk-tooltip-function . ddskk-posframe-display)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Minor mode
;;

;;;###autoload
(define-minor-mode ddskk-posframe-mode
  "Display DDSKK conversion candidates in a child frame."
  :global t
  :lighter " SKK-pf"
  :group 'ddskk-posframe
  (if ddskk-posframe-mode
      (progn
        (unless ddskk-posframe-saved-variables-alist
          (dolist (entry ddskk-posframe-variables-alist)
            (push (cons (car entry) (default-value (car entry)))
                  ddskk-posframe-saved-variables-alist)))
        (dolist (entry ddskk-posframe-variables-alist)
          (set-default (car entry) (cdr entry)))
        (dolist (entry ddskk-posframe-advice-alist)
          (advice-add (car entry) :around (cdr entry))))
    (dolist (entry ddskk-posframe-advice-alist)
      (advice-remove (car entry) (cdr entry)))
    (dolist (entry ddskk-posframe-saved-variables-alist)
      (set-default (car entry) (cdr entry)))
    (setq ddskk-posframe-saved-variables-alist nil)
    (ddskk-posframe-cleanup)))

(provide 'ddskk-posframe)
;;; ddskk-posframe.el ends here
