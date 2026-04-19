;;; mode-background.el --- Per-mode background tinting that follows theme changes -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: OpenAI ChatGPT
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: faces, convenience, themes
;; URL: https://example.invalid/mode-background

;; This file is not part of GNU Emacs.

;;; Commentary:

;; mode-background-mode applies a subtle, buffer-local background tint
;; depending on the current major mode.  The tint is recomputed whenever
;; the major mode changes and whenever a theme is enabled, so the package
;; keeps the current theme's darkness/lightness characteristics while
;; adjusting the hue per configured rule.
;;
;; Rules are configured via `mode-background-rules'.  Each rule matches
;; against the current major mode using `derived-mode-p'.  The first rule
;; that matches wins.
;;
;; Short rule form:
;;
;;   ((MODE1 MODE2 ...) . HUE)
;;
;; Extended rule form:
;;
;;   ((MODE1 MODE2 ...)
;;    :hue HUE
;;    [:saturation SAT]
;;    [:min-saturation MIN-SAT]
;;    [:lightness LIGHT]
;;    [:min-lightness MIN-LIGHT]
;;    [:max-lightness MAX-LIGHT])
;;
;; Example:
;;
;;   (setq mode-background-rules
;;         '(((org-mode markdown-mode gfm-mode adoc-mode asciidoc-mode)
;;            :hue 0.60
;;            :min-saturation 0.20
;;            :min-lightness 0.14
;;            :max-lightness 0.88)
;;           ((prog-mode)
;;            :hue 0.33)
;;           ((help-mode Info-mode Man-mode)
;;            :hue 0.00
;;            :lightness 0.22)))
;;
;;   (mode-background-mode 1)

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'face-remap)

(defgroup mode-background nil
  "Per-major-mode background tint that follows theme changes."
  :group 'faces)

(defcustom mode-background-rules
  '(((org-mode markdown-mode gfm-mode adoc-mode asciidoc-mode) . 0.60)
    ((prog-mode) . 0.33)
    ((help-mode Info-mode Man-mode) . 0.00))
  "Rules for background tinting.

Each rule is either:

  ((MODE1 MODE2 ...) . HUE)

or the extended form:

  ((MODE1 MODE2 ...)
   :hue HUE
   [:saturation SAT]
   [:min-saturation MIN-SAT]
   [:lightness LIGHT]
   [:min-lightness MIN-LIGHT]
   [:max-lightness MAX-LIGHT])

Matching is done with `derived-mode-p'.  The first matching rule wins."
  :type 'sexp)

(defcustom mode-background-default-min-saturation 0.18
  "Default minimum saturation for tinted backgrounds."
  :type 'float)

(defcustom mode-background-default-min-lightness 0.10
  "Default lower clamp for lightness."
  :type 'float)

(defcustom mode-background-default-max-lightness 0.90
  "Default upper clamp for lightness."
  :type 'float)

(defvar-local mode-background--cookie nil
  "Cookie returned by `face-remap-add-relative' for this buffer.")

(defun mode-background--clamp (x lo hi)
  "Clamp X to the interval [LO, HI]."
  (min hi (max lo x)))

(defun mode-background--normalize-rule (rule)
  "Normalize RULE to the form (MODES . PLIST).

Supported input forms are documented in `mode-background-rules'."
  (cond
   ;; Short form: ((modes...) . hue)
   ((and (consp rule)
         (listp (car rule))
         (numberp (cdr rule)))
    (cons (car rule) (list :hue (cdr rule))))

   ;; Long form: ((modes...) :hue ...)
   ((and (consp rule)
         (listp (car rule))
         (listp (cdr rule))
         (keywordp (car (cdr rule))))
    (let ((props (cdr rule)))
      (unless (numberp (plist-get props :hue))
        (error "Invalid :hue in extended rule: %S" rule))
      (cons (car rule) props)))

   (t
    (error "Invalid rule in `mode-background-rules': %S" rule))))

(defun mode-background--base-background ()
  "Return the current theme's default background color."
  (or (face-background 'default nil t)
      (face-attribute 'default :background nil 'default)
      "#000000"))

(defun mode-background--rule-match-p (rule)
  "Return non-nil if RULE matches the current major mode."
  (let ((modes (car (mode-background--normalize-rule rule))))
    (and modes
         (apply #'derived-mode-p modes))))

(defun mode-background--matching-rule ()
  "Return the first normalized matching rule, or nil."
  (catch 'match
    (dolist (rule mode-background-rules)
      (when (mode-background--rule-match-p rule)
        (throw 'match (mode-background--normalize-rule rule))))
    nil))

(defun mode-background--rule-saturation (hsl props)
  "Return the saturation to use for HSL and PROPS."
  (mode-background--clamp
   (or (plist-get props :saturation)
       (max (or (plist-get props :min-saturation)
                mode-background-default-min-saturation)
            (nth 1 hsl)))
   0.0 1.0))

(defun mode-background--rule-lightness (hsl props)
  "Return the lightness to use for HSL and PROPS."
  (let* ((min-light (or (plist-get props :min-lightness)
                        mode-background-default-min-lightness))
         (max-light (or (plist-get props :max-lightness)
                        mode-background-default-max-lightness))
         (lo (min min-light max-light))
         (hi (max min-light max-light)))
    (mode-background--clamp
     (or (plist-get props :lightness)
         (mode-background--clamp (nth 2 hsl) lo hi))
     0.0 1.0)))

(defun mode-background--tinted-color (base-color props)
  "Return a tinted variant of BASE-COLOR according to PROPS."
  (let* ((hue (plist-get props :hue))
         (rgb (or (color-name-to-rgb base-color)
                  '(0.0 0.0 0.0)))
         (hsl (apply #'color-rgb-to-hsl rgb))
         (sat (mode-background--rule-saturation hsl props))
         (light (mode-background--rule-lightness hsl props))
         (new-rgb (color-hsl-to-rgb hue sat light)))
    (apply #'color-rgb-to-hex (append new-rgb '(2)))))

(defun mode-background-clear ()
  "Remove this buffer's existing background remap, if any."
  (interactive)
  (when mode-background--cookie
    (face-remap-remove-relative mode-background--cookie)
    (setq mode-background--cookie nil)))

(defun mode-background-apply (&rest _)
  "Apply the configured background tint in the current buffer."
  (mode-background-clear)
  (let ((rule (mode-background--matching-rule)))
    (when rule
      (setq mode-background--cookie
            (face-remap-add-relative
             'default
             `(:background
               ,(mode-background--tinted-color
                 (mode-background--base-background)
                 (cdr rule))))))))

(defun mode-background-refresh-all-buffers (&rest _theme)
  "Reapply configured background tint in all live buffers."
  (dolist (buf (buffer-list))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (mode-background-apply)))))

(defun mode-background--clear-all-buffers ()
  "Remove background remaps from all live buffers."
  (dolist (buf (buffer-list))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (mode-background-clear)))))

;;;###autoload
(define-minor-mode mode-background-mode
  "Toggle per-mode background tinting.

When enabled, buffer-local background remaps are applied according to
`mode-background-rules' and recomputed after theme changes."
  :global t
  :group 'mode-background
  (if mode-background-mode
      (progn
        (add-hook 'after-change-major-mode-hook #'mode-background-apply)
        (add-hook 'enable-theme-functions #'mode-background-refresh-all-buffers)
        (mode-background-refresh-all-buffers))
    (remove-hook 'after-change-major-mode-hook #'mode-background-apply)
    (remove-hook 'enable-theme-functions #'mode-background-refresh-all-buffers)
    (mode-background--clear-all-buffers)))

(provide 'mode-background)

;;; mode-background.el ends here
