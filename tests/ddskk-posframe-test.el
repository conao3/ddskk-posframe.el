;;; ddskk-posframe-test.el --- Test DDSKK candidate tooltips -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/ddskk-posframe.el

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

;; Exercise placement, appearance, and the DDSKK advice lifecycle.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'cus-edit)
(require 'ddskk-posframe)
(require 'skk-kcode)

(defmacro ddskk-posframe-test--with-mode (&rest body)
  "Run BODY with isolated DDSKK settings and tooltip state."
  (declare (indent 0) (debug t))
  `(let ((visibility (default-value 'skk-show-tooltip))
         (renderer (default-value 'skk-tooltip-function))
         (ddskk-posframe-buffer (generate-new-buffer-name " *ddskk-posframe-test*")))
     (unwind-protect
         (progn
           (set-default 'skk-show-tooltip nil)
           (set-default 'skk-tooltip-function #'ignore)
           ,@body)
       (ddskk-posframe-mode -1)
       (set-default 'skk-show-tooltip visibility)
       (set-default 'skk-tooltip-function renderer))))

(ert-deftest ddskk-posframe-test-display-options ()
  (ddskk-posframe-test--with-mode
    (let ((ddskk-posframe-style 'unknown)
          (ddskk-posframe-border-width nil)
          (ddskk-posframe-parameters '((left-fringe . 4)))
          (candidate (propertize "Candidate" 'read-only t))
          options shown-buffer)
      (cl-letf (((symbol-function 'ddskk-posframe-workable-p) (lambda () t))
                ((symbol-function 'face-attribute)
                 (lambda (&rest _) 'unspecified))
                ((symbol-function 'posframe-show)
                 (lambda (buffer &rest args)
                   (setq shown-buffer buffer options args)
                   (remove-text-properties
                    0 1 '(read-only nil) (plist-get args :string))
                   (selected-frame))))
        (ddskk-posframe-display candidate)
        (should (eq shown-buffer (get-buffer ddskk-posframe-buffer)))
        (should (equal (plist-get options :string) candidate))
        (should (get-text-property 0 'read-only candidate))
        (should (eq (plist-get options :poshandler)
                    #'posframe-poshandler-point-bottom-left-corner))
        (should (equal (plist-get options :border-width) 0))
        (should (equal (plist-get options :override-parameters)
                       ddskk-posframe-parameters))
        (should (equal (plist-get options :min-width) 10))
        (should (equal (plist-get options :min-height) 1))
        (dolist (property '(:background-color :foreground-color :border-color))
          (should-not (plist-get options property)))))))

(ert-deftest ddskk-posframe-test-numeric-options-are-customizable ()
  (dolist (option '(ddskk-posframe-width
                    ddskk-posframe-height
                    ddskk-posframe-min-width
                    ddskk-posframe-min-height
                    ddskk-posframe-border-width))
    (let ((widget (widget-convert (custom-variable-type option))))
      (dolist (value '(nil 0 5))
        (should (widget-apply widget :match value)))
      (should-not (widget-apply widget :match "5")))))

(ert-deftest ddskk-posframe-test-custom-style ()
  (let ((ddskk-posframe-style 'test-style))
    (cl-letf (((symbol-function 'ddskk-posframe-display-at-test-style)
               #'identity))
      (should (equal (ddskk-posframe-display "Candidate") "Candidate")))))

(ert-deftest ddskk-posframe-test-echo-fallback ()
  (ddskk-posframe-test--with-mode
    (let (messages)
      (cl-letf (((symbol-function 'ddskk-posframe-workable-p) #'ignore)
                ((symbol-function 'posframe-show)
                 (lambda (&rest _) (ert-fail "Unexpected frame creation")))
                ((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages))))
        (ddskk-posframe-display "100% ready")
        (should (equal messages '("100% ready")))
        (should-not (get-buffer ddskk-posframe-buffer))
        (should-not (ddskk-posframe-window))))))

(ert-deftest ddskk-posframe-test-absolute-placement ()
  (let ((info (list :parent-frame-width 320 :parent-frame-height 240
                    :parent-window-left 40 :parent-window-top 0
                    :parent-window-width 200 :parent-window-height 45
                    :mode-line-height 10 :minibuffer-height 15
                    :posframe-width 80 :posframe-height 100)))
    (cl-letf (((symbol-function 'ddskk-posframe--display)
               (lambda (_str handler) (funcall handler info))))
      (should (equal (ddskk-posframe-display-at-window-bottom-left "A") '(40 . 0)))
      (should (equal (ddskk-posframe-display-at-frame-bottom-left "A") '(0 . 115)))
      (should (equal (ddskk-posframe-display-at-frame-bottom-window-center "A")
                     '(100 . 115)))
      (setq info (plist-put info :posframe-height 300)
            info (plist-put info :posframe-width 400))
      (should (equal (ddskk-posframe-display-at-frame-center "A") '(0 . 0)))
      (should (equal (ddskk-posframe-display-at-frame-bottom-left "A") '(0 . 0))))))

(ert-deftest ddskk-posframe-test-conversion-cleanup ()
  (let ((cleaned 0))
    (cl-letf (((symbol-function 'ddskk-posframe-cleanup)
               (lambda () (cl-incf cleaned))))
      (should (eq (ddskk-posframe--call-with-cleanup #'identity 'candidate)
                  'candidate))
      (should (eq (catch 'cancel
                    (ddskk-posframe--call-with-cleanup
                     (lambda () (throw 'cancel 'cancelled))))
                  'cancelled))
      (should-error (ddskk-posframe--call-with-cleanup #'error "Failed"))
      (should (= cleaned 3)))))

(ert-deftest ddskk-posframe-test-registration-indicator ()
  (let ((ddskk-posframe-registration-indicator "Registering")
        events)
    (cl-letf (((symbol-function 'ddskk-posframe-workable-p) (lambda () t))
              ((symbol-function 'ddskk-posframe-display)
               (lambda (str) (push str events)))
              ((symbol-function 'ddskk-posframe-cleanup)
               (lambda () (push 'cleaned events))))
      (should-error
       (ddskk-posframe--skk-henkan-in-minibuff
        (lambda () (push 'registration events) (error "Registration failed"))))
      (should (equal (nreverse events) '("Registering" registration cleaned)))
      (setq ddskk-posframe-registration-indicator nil
            events nil)
      (should (eq (ddskk-posframe--skk-henkan-in-minibuff
                   (lambda () (push 'registration events) 'result))
                  'result))
      (should (equal (nreverse events) '(cleaned registration cleaned))))))

(ert-deftest ddskk-posframe-test-jis-code-menu ()
  (ddskk-posframe-test--with-mode
    (ddskk-posframe-mode 1)
    (let (events)
      (cl-letf (((symbol-function 'ddskk-posframe-display)
                 (lambda (_str) (push 'displayed events)))
                ((symbol-function 'ddskk-posframe-cleanup)
                 (lambda () (push 'cleaned events)))
                ((symbol-function 'skk-kcode-read-code-string)
                 (lambda (&rest _) "")))
        (with-temp-buffer
          (let ((skk-kcode-method 'code-or-menu)
                (unread-command-events '(?s ?s)))
            (skk-input-by-code-or-menu)
            (should (equal (buffer-string) "＿"))
            (should (memq 'displayed events))
            (should (eq (car events) 'cleaned))))
        (setq events nil)
        (with-temp-buffer
          (let ((skk-kcode-method 'code-or-menu)
                (unread-command-events '(?\C-g)))
            (should (eq (condition-case nil
                            (skk-input-by-code-or-menu)
                          (quit 'cancelled))
                        'cancelled))
            (should (equal (buffer-string) ""))
            (should (memq 'displayed events))
            (should (eq (car events) 'cleaned))))))))

(ert-deftest ddskk-posframe-test-mode-is-idempotent ()
  (ddskk-posframe-test--with-mode
    (with-temp-buffer
      (setq-local skk-show-tooltip t)
      (setq-local skk-tooltip-function #'identity)
      (ddskk-posframe-mode 1)
      (ddskk-posframe-mode 1)
      (should (default-value 'skk-show-tooltip))
      (should (eq (default-value 'skk-tooltip-function) #'ddskk-posframe-display))
      (dolist (entry ddskk-posframe-advice-alist)
        (should (advice-member-p (cdr entry) (car entry))))
      (ddskk-posframe-mode -1)
      (should-not (default-value 'skk-show-tooltip))
      (should (eq (default-value 'skk-tooltip-function) #'ignore))
      (should skk-show-tooltip)
      (should (eq skk-tooltip-function #'identity))
      (dolist (entry ddskk-posframe-advice-alist)
        (should-not (advice-member-p (cdr entry) (car entry))))
      (set-default 'skk-tooltip-function #'list)
      (ddskk-posframe-mode -1)
      (should (eq (default-value 'skk-tooltip-function) #'list)))))

(ert-deftest ddskk-posframe-test-mode-preserves-user-changes ()
  (ddskk-posframe-test--with-mode
    (let ((function 'skk-henkan)
          (existing #'ddskk-posframe--call-with-cleanup))
      (unwind-protect
          (progn
            (advice-add function :around existing)
            (ddskk-posframe-mode 1)
            (set-default 'skk-tooltip-function #'list)
            (ddskk-posframe-mode 1)
            (should (eq (default-value 'skk-tooltip-function) #'list))
            (ddskk-posframe-mode -1)
            (should (eq (default-value 'skk-tooltip-function) #'list))
            (should (advice-member-p existing function)))
        (advice-remove function existing)))))

(ert-deftest ddskk-posframe-test-mode-rolls-back-partial-enable ()
  (ddskk-posframe-test--with-mode
    (let ((add (symbol-function 'advice-add)))
      (cl-letf (((symbol-function 'advice-add)
                 (lambda (symbol &rest args)
                   (if (eq symbol 'skk-henkan-in-minibuff)
                       (error "Installation failed")
                     (apply add symbol args)))))
        (should-error (ddskk-posframe-mode 1)))
      (should-not ddskk-posframe-mode)
      (should-not (default-value 'skk-show-tooltip))
      (should (eq (default-value 'skk-tooltip-function) #'ignore))
      (dolist (entry ddskk-posframe-advice-alist)
        (should-not (advice-member-p (cdr entry) (car entry)))))))

(ert-deftest ddskk-posframe-test-reuses-and-deletes-owned-buffer ()
  (ddskk-posframe-test--with-mode
    (let (events)
      (cl-letf (((symbol-function 'ddskk-posframe-workable-p) (lambda () t))
                ((symbol-function 'posframe-show) (lambda (&rest _) (selected-frame)))
                ((symbol-function 'posframe-hide)
                 (lambda (buffer) (push (cons 'hide buffer) events)))
                ((symbol-function 'posframe-delete)
                 (lambda (buffer) (push (cons 'delete buffer) events)
                   (kill-buffer buffer))))
        (ddskk-posframe-mode 1)
        (ddskk-posframe-display "First")
        (let ((buffer (get-buffer ddskk-posframe-buffer)))
          (should (eq (ddskk-posframe-window) (selected-window)))
          (ddskk-posframe-cleanup)
          (should (buffer-live-p buffer))
          (should-not (ddskk-posframe-window))
          (ddskk-posframe-display "Second")
          (should (eq (get-buffer ddskk-posframe-buffer) buffer))
          (ddskk-posframe-mode -1)
          (should-not (buffer-live-p buffer))
          (should-not (ddskk-posframe-window))
          (should (equal (mapcar #'car events) '(delete hide hide))))))))

(ert-deftest ddskk-posframe-test-hides-partial-render ()
  (ddskk-posframe-test--with-mode
    (let (hidden)
      (cl-letf (((symbol-function 'ddskk-posframe-workable-p) (lambda () t))
                ((symbol-function 'posframe-show)
                 (lambda (&rest _) (error "Rendering failed")))
                ((symbol-function 'posframe-hide)
                 (lambda (buffer) (setq hidden buffer))))
        (should-error (ddskk-posframe-display "Candidate"))
        (should (eq hidden (get-buffer ddskk-posframe-buffer)))
        (should-not (ddskk-posframe-window))))))

(ert-deftest ddskk-posframe-test-preserves-preexisting-buffer ()
  (ddskk-posframe-test--with-mode
    (let ((buffer (get-buffer-create ddskk-posframe-buffer))
          deleted-frame)
      (unwind-protect
          (cl-letf (((symbol-function 'ddskk-posframe-workable-p) (lambda () t))
                    ((symbol-function 'posframe-show) (lambda (&rest _) (selected-frame)))
                    ((symbol-function 'posframe-delete-frame)
                     (lambda (target) (setq deleted-frame target))))
            (ddskk-posframe-display "Candidate")
            (ddskk-posframe-mode -1)
            (should (eq deleted-frame buffer))
            (should (buffer-live-p buffer)))
        (kill-buffer buffer)))))

(ert-deftest ddskk-posframe-test-graphical-lifecycle ()
  (skip-unless (ddskk-posframe-workable-p))
  (ddskk-posframe-test--with-mode
    (let ((ddskk-posframe-border-width nil))
      (ddskk-posframe-mode 1)
      (funcall skk-tooltip-function "Candidate")
      (let* ((window (ddskk-posframe-window))
             (frame (and window (window-frame window)))
             (buffer (and window (window-buffer window))))
        (should (frame-live-p frame))
        (should (eq (frame-parent frame) (selected-frame)))
        (should (equal (with-current-buffer buffer (buffer-string)) "Candidate"))
        (ddskk-posframe-cleanup)
        (should-not (eq t (frame-visible-p frame)))
        (should-not (ddskk-posframe-window))
        (funcall skk-tooltip-function "Second")
        (should (eq (window-frame (ddskk-posframe-window)) frame))
        (ddskk-posframe-mode -1)
        (should-not (frame-live-p frame))
        (should-not (buffer-live-p buffer))))))

;;; ddskk-posframe-test.el ends here
