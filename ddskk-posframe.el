;;; ddskk-posframe.el --- Show DDSKK conversion candidates -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>
;; Keywords: convenience, i18n
;; Version: 1.0.9
;; URL: https://github.com/conao3/ddskk-posframe.el
;; Package-Requires: ((emacs "26.1") (posframe "1.5.1") (ddskk "17.2"))

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.

;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the Affero
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public
;; License along with this program.  If not, see
;; <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Enable `ddskk-posframe-mode' to display DDSKK conversion candidates
;; in a child frame.  When a child frame is unavailable, candidates
;; handled by this package are shown in the echo area.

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
  "Position of the candidate tooltip.
A custom symbol STYLE calls `ddskk-posframe-display-at-STYLE' if
that function is defined; otherwise use the point style."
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
  :type '(choice (const :tag "Fit contents" nil) integer))

(defcustom ddskk-posframe-height nil
  "Height of the candidate tooltip in lines.
A nil value sizes the tooltip to its contents."
  :type '(choice (const :tag "Fit contents" nil) integer))

(defcustom ddskk-posframe-min-width nil
  "Minimum width of the candidate tooltip in columns.
A nil value uses 10 columns."
  :type '(choice (const :tag "Default" nil) integer))

(defcustom ddskk-posframe-min-height nil
  "Minimum height of the candidate tooltip in lines.
A nil value uses one line."
  :type '(choice (const :tag "Default" nil) integer))

(defcustom ddskk-posframe-border-width 1
  "Border width of the candidate tooltip in pixels.
Use zero or nil to hide the border."
  :type '(choice (const :tag "No border" nil) integer))

(defcustom ddskk-posframe-parameters nil
  "Alist of additional frame parameters for the candidate tooltip."
  :type '(alist :key-type symbol :value-type sexp))

(defcustom ddskk-posframe-registration-indicator "↓辞書登録中↓"
  "Text shown while DDSKK reads a new dictionary entry.
Set this to nil to hide the registration indicator."
  :type '(choice (const :tag "No indicator" nil) string))

(defface ddskk-posframe
  '((t (:inherit default)))
  "Face for the candidate tooltip.")

(defface ddskk-posframe-border
  '((t (:background "gray50")))
  "Face whose background colors the candidate tooltip border.")

(defvar ddskk-posframe-buffer " *ddskk-posframe-buffer*"
  "Name of the buffer used for the candidate tooltip.")

(defvar ddskk-posframe--buffer nil
  "Buffer currently managed for the candidate tooltip.")

(defvar ddskk-posframe--owns-buffer nil
  "Non-nil when this package created the tooltip buffer.")

(defvar ddskk-posframe--frame nil
  "Frame currently displaying the candidate tooltip.")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Functions
;;

(defun ddskk-posframe--display (str poshandler)
  "Show STR in the candidate tooltip using POSHANDLER."
  (if (not (ddskk-posframe-workable-p))
      (let ((message-log-max nil))
        (ddskk-posframe-cleanup)
        (message "%s" str))
    (let ((buffer (get-buffer ddskk-posframe-buffer)))
      (unless (and buffer (eq buffer ddskk-posframe--buffer))
        (ddskk-posframe--delete)
        (setq ddskk-posframe--owns-buffer (not buffer)
              ddskk-posframe--buffer (or buffer
                                         (get-buffer-create
                                          ddskk-posframe-buffer)))))
    (let (shown)
      (unwind-protect
          (let ((frame (posframe-show
                        ddskk-posframe--buffer
                        :font ddskk-posframe-font
                        :string (copy-sequence str)
                        :position (point)
                        :poshandler poshandler
                        :background-color (face-background 'ddskk-posframe nil t)
                        :foreground-color (face-foreground 'ddskk-posframe nil t)
                        :height ddskk-posframe-height
                        :width ddskk-posframe-width
                        :min-height (or ddskk-posframe-min-height 1)
                        :min-width (or ddskk-posframe-min-width 10)
                        :border-width (or ddskk-posframe-border-width 0)
                        :border-color (face-background 'ddskk-posframe-border nil t)
                        :override-parameters ddskk-posframe-parameters)))
            ;; X can report a just-hidden frame as iconified.  Posframe
            ;; treats that non-nil state as visible when reusing the frame.
            (when (and (frame-live-p frame) (eq 'icon (frame-visible-p frame)))
              (make-frame-visible frame))
            (setq shown t
                  ddskk-posframe--frame frame))
        (unless shown
          (ddskk-posframe-cleanup))))))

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
  (ddskk-posframe--display str #'ddskk-posframe--frame-center))

(defun ddskk-posframe--frame-center (info)
  "Return a nonnegative frame-center position for INFO."
  (let ((position (posframe-poshandler-frame-center info)))
    (cons (max 0 (car position)) (max 0 (cdr position)))))

(defun ddskk-posframe-display-at-window-bottom-left (str)
  "Display STR at the bottom left of the selected window."
  (ddskk-posframe--display str #'ddskk-posframe--window-bottom-left))

(defun ddskk-posframe--window-bottom-left (info)
  "Return a nonnegative window-bottom-left position for INFO."
  (let ((position (posframe-poshandler-window-bottom-left-corner info)))
    (cons (max 0 (car position)) (max 0 (cdr position)))))

(defun ddskk-posframe--frame-bottom (info)
  "Compute the absolute Y position for a bottom-aligned tooltip from INFO."
  (max 0 (- (plist-get info :parent-frame-height)
            (plist-get info :posframe-height)
            (plist-get info :mode-line-height)
            (plist-get info :minibuffer-height))))

(defun ddskk-posframe-display-at-frame-bottom-left (str)
  "Display STR at the bottom left of the selected frame."
  (ddskk-posframe--display str #'ddskk-posframe--frame-bottom-left))

(defun ddskk-posframe--frame-bottom-left (info)
  "Return the frame-bottom-left position for INFO."
  (cons 0 (ddskk-posframe--frame-bottom info)))

(defun ddskk-posframe-display-at-frame-bottom-window-center (str)
  "Display STR at the bottom of the frame, centered on the selected window."
  (ddskk-posframe--display str #'ddskk-posframe--frame-bottom-window-center))

(defun ddskk-posframe--frame-bottom-window-center (info)
  "Return the frame-bottom position centered on the window from INFO."
  (cons (car (posframe-poshandler-window-center info))
        (ddskk-posframe--frame-bottom info)))

(defun ddskk-posframe-cleanup ()
  "Hide the DDSKK candidate tooltip, leaving its buffer available for reuse."
  (setq ddskk-posframe--frame nil)
  (when (buffer-live-p ddskk-posframe--buffer)
    (posframe-hide ddskk-posframe--buffer)))

(defun ddskk-posframe--delete ()
  "Delete the DDSKK candidate frame and release its buffer."
  (let ((buffer ddskk-posframe--buffer)
        (owned ddskk-posframe--owns-buffer))
    (setq ddskk-posframe--buffer nil
          ddskk-posframe--owns-buffer nil
          ddskk-posframe--frame nil)
    (when (buffer-live-p buffer)
      (posframe-hide buffer)
      (if owned
          (posframe-delete buffer)
        (posframe-delete-frame buffer)))))

(defun ddskk-posframe-workable-p ()
  "Return non-nil if a candidate tooltip can be shown."
  (and (display-graphic-p) (posframe-workable-p)))

(defun ddskk-posframe-window ()
  "Return the visible DDSKK candidate tooltip window, or nil."
  (when (and (frame-live-p ddskk-posframe--frame)
             (eq t (frame-visible-p ddskk-posframe--frame)))
    (frame-selected-window ddskk-posframe--frame)))

(defvar ddskk-posframe-advice-alist
  '((skk-henkan . ddskk-posframe--call-with-cleanup)
    (skk-henkan-in-minibuff . ddskk-posframe--skk-henkan-in-minibuff)
    (skk-input-by-code-or-menu . ddskk-posframe--call-with-cleanup))
  "DDSKK functions and the surrounding tooltip advice to install.")

(defun ddskk-posframe--call-with-cleanup (function &rest args)
  "Call FUNCTION with ARGS and hide the DDSKK tooltip on exit."
  (unwind-protect
      (apply function args)
    (ddskk-posframe-cleanup)))

(defun ddskk-posframe--skk-henkan-in-minibuff (function &rest args)
  "Show the registration tooltip while running FUNCTION with ARGS."
  (unwind-protect
      (progn
        (if (and ddskk-posframe-registration-indicator
                 (ddskk-posframe-workable-p))
            (ddskk-posframe-display ddskk-posframe-registration-indicator)
          (ddskk-posframe-cleanup))
        (apply function args))
    (ddskk-posframe-cleanup)))

(defvar ddskk-posframe-saved-variables-alist nil
  "Original DDSKK defaults to restore when disabling the mode.")

(defvar ddskk-posframe-variables-alist
  '((skk-show-tooltip     . t)
    (skk-tooltip-function . ddskk-posframe-display))
  "DDSKK tooltip defaults to install when enabling the mode.")

(defvar ddskk-posframe--installed-defaults nil
  "DDSKK defaults installed by the current activation.")

(defvar ddskk-posframe--installed-advice nil
  "Advice installed by the current activation.")

(defvar ddskk-posframe--active nil
  "Non-nil after the mode has installed its DDSKK integration.")

(defun ddskk-posframe--enable ()
  "Install DDSKK tooltip defaults and advice once."
  (unless ddskk-posframe--active
    (dolist (entry ddskk-posframe-variables-alist)
      (push (cons (car entry) (default-value (car entry)))
            ddskk-posframe-saved-variables-alist)
      (set-default (car entry) (cdr entry))
      (push entry ddskk-posframe--installed-defaults))
    (dolist (entry ddskk-posframe-advice-alist)
      (unless (advice-member-p (cdr entry) (car entry))
        (advice-add (car entry) :around (cdr entry))
        (push entry ddskk-posframe--installed-advice)))
    (setq ddskk-posframe--active t)))

(defun ddskk-posframe--disable ()
  "Undo owned DDSKK changes and destroy the tooltip."
  (dolist (entry ddskk-posframe--installed-advice)
    (advice-remove (car entry) (cdr entry)))
  (dolist (entry ddskk-posframe-saved-variables-alist)
    (let ((variable (car entry)))
      (when (eq (default-value variable)
                (cdr (assq variable ddskk-posframe--installed-defaults)))
        (set-default variable (cdr entry)))))
  (setq ddskk-posframe-saved-variables-alist nil
        ddskk-posframe--installed-defaults nil
        ddskk-posframe--installed-advice nil
        ddskk-posframe--active nil)
  (ddskk-posframe--delete))

;;;###autoload
(define-minor-mode ddskk-posframe-mode
  "Display DDSKK conversion candidates in a child frame."
  :global t
  :lighter " SKK-pf"
  :group 'ddskk-posframe
  (if ddskk-posframe-mode
      (unwind-protect
          (ddskk-posframe--enable)
        (unless ddskk-posframe--active
          (setq ddskk-posframe-mode nil)
          (ddskk-posframe--disable)))
    (ddskk-posframe--disable)))

(provide 'ddskk-posframe)
;;; ddskk-posframe.el ends here
