;;; mode-background-tests.el --- Tests for mode-background -*- lexical-binding: t; -*-

(require 'ert)
(require 'mode-background)

(ert-deftest mode-background-clamp-limits-values ()
  (should (= 3 (mode-background--clamp 3 1 5)))
  (should (= 1 (mode-background--clamp 0 1 5)))
  (should (= 5 (mode-background--clamp 7 1 5))))

(ert-deftest mode-background-final-color-returns-hex-string ()
  (let ((mode-background-blend 0.35)
        (mode-background-min-saturation 0.18)
        (mode-background-min-lightness 0.10)
        (mode-background-max-lightness 0.90))
    (should (string-match-p
             "^#[[:xdigit:]]\\{6\\}$"
             (mode-background--final-color "#202020" 0.33)))))

(ert-deftest mode-background-group-detects-help-mode ()
  (with-temp-buffer
    (help-mode)
    (should (eq (mode-background--group) 'help))))

(ert-deftest mode-background-group-detects-prog-mode ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (should (eq (mode-background--group) 'prog))))

(provide 'mode-background-tests)

;;; mode-background-tests.el ends here
