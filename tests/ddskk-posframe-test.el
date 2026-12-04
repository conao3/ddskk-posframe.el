;;; ddskk-posframe-test.el --- Test DDSKK candidate tooltips -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/ddskk-posframe.el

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

;; Exercise placement, appearance, and the DDSKK advice lifecycle.

;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'ddskk-posframe)
(require 'skk-kcode)

(describe "Candidate tooltip display"
  (it "uses Posframe's border arguments and omits unspecified colors"
    (let ((ddskk-posframe--frame nil)
          (ddskk-posframe-style 'unknown)
          (ddskk-posframe-border-width 3)
          (ddskk-posframe-parameters '((left-fringe . 4)))
          arguments)
      (cl-letf (((symbol-function 'ddskk-posframe-workable-p) (lambda () t))
                ((symbol-function 'posframe-workable-p) (lambda () t))
                ((symbol-function 'face-attribute)
                 (lambda (&rest _) 'unspecified))
                ((symbol-function 'posframe-show)
                 (lambda (_buffer &rest options)
                   (setq arguments options)
                   (selected-frame))))
        (ddskk-posframe-display "Candidate")
        (expect (plist-get arguments :string) :to-equal "Candidate")
        (expect (plist-get arguments :poshandler)
                :to-be #'posframe-poshandler-point-bottom-left-corner)
        (expect (plist-get arguments :border-width) :to-equal 3)
        (expect (plist-get arguments :override-parameters)
                :to-equal ddskk-posframe-parameters)
        (expect (plist-get arguments :background-color) :to-be nil)
        (expect (plist-get arguments :foreground-color) :to-be nil)
        (expect (plist-get arguments :border-color) :to-be nil)
        (expect (ddskk-posframe-window) :to-be (selected-window)))))

  (it "skips display when Posframe is unavailable"
    (spy-on 'posframe-show)
    (ddskk-posframe-display "Candidate")
    (expect 'posframe-show :not :to-have-been-called))

  (it "keeps absolute positions when the tooltip is taller than the window"
    (let ((info '(:parent-frame-width 320 :parent-frame-height 240
                  :parent-window-left 40 :parent-window-top 0
                  :parent-window-width 200 :parent-window-height 45
                  :mode-line-height 10 :minibuffer-height 15
                  :posframe-width 80 :posframe-height 100)))
      (cl-letf (((symbol-function 'ddskk-posframe--display)
                 (lambda (_str handler) (funcall handler info))))
        (expect (ddskk-posframe-display-at-window-bottom-left "Candidate")
                :to-equal '(40 . 0))
        (expect (ddskk-posframe-display-at-frame-bottom-left "Candidate")
                :to-equal '(0 . 115))
        (expect (ddskk-posframe-display-at-frame-bottom-window-center "Candidate")
                :to-equal '(100 . 115))
        (setq info (plist-put (copy-sequence info) :posframe-height 300))
        (setq info (plist-put info :posframe-width 400))
        (expect (ddskk-posframe-display-at-frame-center "Candidate")
                :to-equal '(0 . 0))
        (expect (ddskk-posframe-display-at-frame-bottom-left "Candidate")
                :to-equal '(0 . 0))))))

(describe "DDSKK advice"
  (it "preserves the conversion result and hides the tooltip"
    (spy-on 'ddskk-posframe-cleanup)
    (expect (ddskk-posframe--call-with-cleanup #'identity 'candidate)
            :to-be 'candidate)
    (expect 'ddskk-posframe-cleanup :to-have-been-called))

  (it "hides the tooltip when conversion exits nonlocally"
    (spy-on 'ddskk-posframe-cleanup)
    (expect (catch 'cancel
              (ddskk-posframe--call-with-cleanup
               (lambda () (throw 'cancel 'cancelled))))
            :to-be 'cancelled)
    (expect 'ddskk-posframe-cleanup :to-have-been-called))

  (it "hides the registration tooltip after an error"
    (spy-on 'ddskk-posframe-display)
    (spy-on 'ddskk-posframe-cleanup)
    (expect (ddskk-posframe--skk-henkan-in-minibuff
             (lambda () (error "Registration failed")))
            :to-throw 'error)
    (expect 'ddskk-posframe-display :to-have-been-called-with "↓辞書登録中↓")
    (expect 'ddskk-posframe-cleanup :to-have-been-called)))

(describe "JIS code menu"
  (before-each
    (spy-on 'ddskk-posframe-display)
    (spy-on 'ddskk-posframe-cleanup)
    (spy-on 'skk-kcode-read-code-string :and-return-value "")
    (ddskk-posframe-mode 1))

  (after-each
    (ddskk-posframe-mode -1))

  (it "hides the tooltip after inserting the selected character"
    (with-temp-buffer
      (let ((skk-kcode-method 'code-or-menu)
            (unread-command-events '(?s ?s)))
        (skk-input-by-code-or-menu)
        (expect (buffer-string) :to-equal "＿")
        (expect 'ddskk-posframe-display :to-have-been-called)
        (expect 'ddskk-posframe-cleanup :to-have-been-called))))

  (it "hides the tooltip when the menu is cancelled"
    (with-temp-buffer
      (let ((skk-kcode-method 'code-or-menu)
            (unread-command-events '(?\C-g)))
        (expect (condition-case nil
                    (skk-input-by-code-or-menu)
                  (quit 'cancelled))
                :to-be 'cancelled)
        (expect (buffer-string) :to-equal "")
        (expect 'ddskk-posframe-display :to-have-been-called)
        (expect 'ddskk-posframe-cleanup :to-have-been-called)))))

(describe "DDSKK Posframe mode"
  (it "restores the original defaults and removes advice on disable"
    (let ((original-visibility (default-value 'skk-show-tooltip))
          (original-function (default-value 'skk-tooltip-function)))
      (spy-on 'posframe-hide)
      (unwind-protect
          (with-temp-buffer
            (setq-default skk-show-tooltip nil)
            (setq-default skk-tooltip-function #'ignore)
            (setq-local skk-show-tooltip t)
            (setq-local skk-tooltip-function #'identity)
            (ddskk-posframe-mode 1)
            (ddskk-posframe-mode 1)
            (expect (default-value 'skk-show-tooltip) :to-be t)
            (expect (default-value 'skk-tooltip-function)
                    :to-be #'ddskk-posframe-display)
            (expect (advice-member-p #'ddskk-posframe--call-with-cleanup 'skk-henkan)
                    :not :to-be nil)
            (ddskk-posframe-mode -1)
            (expect (default-value 'skk-show-tooltip) :to-be nil)
            (expect (default-value 'skk-tooltip-function) :to-be #'ignore)
            (expect skk-show-tooltip :to-be t)
            (expect skk-tooltip-function :to-be #'identity)
            (dolist (entry ddskk-posframe-advice-alist)
              (expect (advice-member-p (cdr entry) (car entry)) :to-be nil))
            (expect 'posframe-hide :to-have-been-called-with ddskk-posframe-buffer)
            (setq-default skk-tooltip-function #'list)
            (ddskk-posframe-mode -1)
            (expect (default-value 'skk-tooltip-function) :to-be #'list))
        (ddskk-posframe-mode -1)
        (setq-default skk-show-tooltip original-visibility)
        (setq-default skk-tooltip-function original-function)))))

;;; ddskk-posframe-test.el ends here
