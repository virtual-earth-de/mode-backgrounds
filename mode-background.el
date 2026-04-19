;;; mode-background.el --- Theme-aware per-mode background tinting -*- lexical-binding: t; -*-

;; Copyright (C) 2026 virtual earth GmbH

;; Author: Mathias Picker
;; Maintainer: Mathias Picker
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: faces, theme, convenience
;; URL: https://github.com/virtual-earth-de/mode-backgrounds
;; SPDX-License-Identifier: BSD-2-Clause

;; Redistribution and use in source and binary forms, with or without
;; modification, are permitted provided that the following conditions are met:
;;
;; 1. Redistributions of source code must retain the above copyright notice,
;;    this list of conditions and the following disclaimer.
;;
;; 2. Redistributions in binary form must reproduce the above copyright notice,
;;    this list of conditions and the following disclaimer in the documentation
;;    and/or other materials provided with the distribution.
;;
;; THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
;; AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
;; IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
;; DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE
;; FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
;; DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
;; SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
;; CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY,
;; OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
;; OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

;;; Commentary:

;; mode-background applies a subtle, buffer-local background tint based on the
;; current major mode and recalculates that tint whenever the active theme
;; changes.  It uses `face-remap-add-relative' so the effect is buffer-local and
;; follows the underlying theme instead of replacing it globally.
;;
;; Default groups:
;;
;; - programming modes   -> green
;; - org/markdown/asciidoc-like text modes -> blue
;; - help/info/man modes -> red
;;
;; The package retints the current `default' background in HSL space, clamps the
;; lightness away from pure black/white, and blends the result back toward the
;; original theme background so the tint remains subtle.
;;
;; Basic setup:
;;
;;   (require 'mode-background)
;;   (mode-background-mode 1)
;;
;; `mode-background-mode' is global.  It adds hooks for major-mode changes and
;; theme changes, then refreshes all live buffers.

;;; Code:

(require 'cl-lib)
(require 'color)

(defgroup mode-background nil
  "Theme-aware per-mode background tinting."
  :group 'faces
  :prefix "mode-background-")

(defcustom mode-background-hues
  '((prog . 0.33)   ; green
    (text . 0.60)   ; blue
    (help . 0.00))  ; red
  "Hue per mode group, in the range 0.0..1.0."
  :type '(alist :key-type symbol :value-type number))

(defcustom mode-background-text-modes
  '(org-mode markdown-mode gfm-mode adoc-mode asciidoc-mode)
  "Modes that should use the text hue.

Matching is done with `derived-mode-p', so parent modes are enough in many
cases, but concrete modes are fine as well."
  :type '(repeat symbol))

(defcustom mode-background-help-modes
  '(help-mode Info-mode Man-mode)
  "Modes that should use the help hue.

Matching is done with `derived-mode-p'."
  :type '(repeat symbol))

(defcustom mode-background-use-prog-mode t
  "Whether modes derived from `prog-mode' should use the programming hue."
  :type 'boolean)

(defcustom mode-background-min-saturation 0.18
  "Minimum saturation of the tinted background."
  :type 'number)

(defcustom mode-background-min-lightness 0.10
  "Minimum allowed HSL lightness for the tinted color.

This prevents very dark themes from collapsing to nearly black."
  :type 'number)

(defcustom mode-background-max-lightness 0.90
  "Maximum allowed HSL lightness for the tinted color.

This prevents very light themes from collapsing to nearly white."
  :type 'number)

(defcustom mode-background-blend 0.35
  "Strength of the tint in the final background.

0.0 keeps the original theme background.
1.0 uses the fully retinted background.
Values around 0.25 to 0.40 usually work well."
  :type 'number)

(defvar-local mode-background--cookie nil
  "Cookie returned by `face-remap-add-relative' for this buffer.")

(defun mode-background--clamp (value lower upper)
  "Clamp VALUE to the interval [LOWER, UPPER]."
  (min upper (max lower value)))

(defun mode-background--base-background ()
  "Return the current background color of the `default' face."
  (or (face-background 'default nil t)
      (face-attribute 'default :background nil 'default)
      "#000000"))

(defun mode-background--blend-rgb (left right alpha)
  "Blend RGB triples LEFT and RIGHT using ALPHA influence from LEFT.

LEFT and RIGHT are lists of three floats in the range 0.0..1.0."
  (cl-mapcar (lambda (x y)
               (+ (* alpha x)
                  (* (- 1.0 alpha) y)))
             left right))

(defun mode-background--group ()
  "Return the symbolic color group for the current buffer.

Possible return values are `prog', `text', `help', or nil."
  (cond
   ((and mode-background-text-modes
         (apply #'derived-mode-p mode-background-text-modes))
    'text)
   ((and mode-background-help-modes
         (apply #'derived-mode-p mode-background-help-modes))
    'help)
   ((and mode-background-use-prog-mode
         (derived-mode-p 'prog-mode))
    'prog)
   (t nil)))

(defun mode-background--retint-rgb (base-rgb hue)
  "Retint BASE-RGB to HUE while preserving brightness loosely.

BASE-RGB is a list of three floats in the range 0.0..1.0."
  (pcase-let* ((`(,old-hue ,old-sat ,old-light)
                 (apply #'color-rgb-to-hsl base-rgb))
               (sat (max mode-background-min-saturation old-sat))
               (light (mode-background--clamp
                       old-light
                       mode-background-min-lightness
                       mode-background-max-lightness)))
    (ignore old-hue)
    (color-hsl-to-rgb hue sat light)))

(defun mode-background--final-color (base-color hue)
  "Return a final hex background color based on BASE-COLOR and HUE."
  (let* ((base-rgb (or (color-name-to-rgb base-color)
                       '(0.0 0.0 0.0)))
         (retinted-rgb (mode-background--retint-rgb base-rgb hue))
         (final-rgb (mode-background--blend-rgb
                     retinted-rgb
                     base-rgb
                     (mode-background--clamp mode-background-blend 0.0 1.0))))
    (apply #'color-rgb-to-hex (append final-rgb '(2)))))

(defun mode-background-clear-buffer ()
  "Remove the mode-background remap from the current buffer."
  (interactive)
  (when mode-background--cookie
    (face-remap-remove-relative mode-background--cookie)
    (setq mode-background--cookie nil)))

(defun mode-background-apply-to-buffer (&rest _)
  "Apply the mode-specific background tint to the current buffer."
  (mode-background-clear-buffer)
  (let* ((group (mode-background--group))
         (hue (alist-get group mode-background-hues)))
    (when hue
      (setq mode-background--cookie
            (face-remap-add-relative
             'default
             `(:background
               ,(mode-background--final-color
                 (mode-background--base-background)
                 hue)))))))

(defun mode-background--for-each-live-buffer (fn)
  "Call FN in each live buffer."
  (dolist (buffer (buffer-list))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (funcall fn)))))

;;;###autoload
(defun mode-background-refresh (&rest _)
  "Refresh mode-background in all live buffers."
  (interactive)
  (mode-background--for-each-live-buffer #'mode-background-apply-to-buffer))

(defun mode-background-clear-all-buffers ()
  "Remove mode-background remaps from all live buffers."
  (interactive)
  (mode-background--for-each-live-buffer #'mode-background-clear-buffer))

(defun mode-background--enable ()
  "Enable `mode-background-mode'."
  (add-hook 'after-change-major-mode-hook #'mode-background-apply-to-buffer)
  (add-hook 'enable-theme-functions #'mode-background-refresh)
  (when (boundp 'disable-theme-functions)
    (add-hook 'disable-theme-functions #'mode-background-refresh))
  (mode-background-refresh))

(defun mode-background--disable ()
  "Disable `mode-background-mode'."
  (remove-hook 'after-change-major-mode-hook #'mode-background-apply-to-buffer)
  (remove-hook 'enable-theme-functions #'mode-background-refresh)
  (when (boundp 'disable-theme-functions)
    (remove-hook 'disable-theme-functions #'mode-background-refresh))
  (mode-background-clear-all-buffers))

;;;###autoload
(define-minor-mode mode-background-mode
  "Toggle theme-aware per-mode background tinting.

When enabled, buffers are tinted according to `mode-background-hues' and the
current major mode, using buffer-local face remapping.  The tint is recalculated
when the major mode changes and whenever a theme is enabled or disabled."
  :global t
  :group 'mode-background
  (if mode-background-mode
      (mode-background--enable)
    (mode-background--disable)))

(provide 'mode-background)

;;; mode-background.el ends here
