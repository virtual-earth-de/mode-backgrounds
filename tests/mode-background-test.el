;;; mode-background-test.el --- Tests for mode-background -*- lexical-binding: t; -*-

(require 'ert)
(require 'mode-background)

(define-derived-mode mode-background-test-prog-mode prog-mode "MB-Prog")
(define-derived-mode mode-background-test-text-mode text-mode "MB-Text")

(ert-deftest mode-background-test-normalize-short-rule ()
  (should
   (equal (mode-background--normalize-rule '((prog-mode) . 0.33))
          '((prog-mode) :hue 0.33))))

(ert-deftest mode-background-test-normalize-extended-rule ()
  (should
   (equal (mode-background--normalize-rule
           '((prog-mode) :hue 0.33 :saturation 0.25 :lightness 0.20))
          '((prog-mode) :hue 0.33 :saturation 0.25 :lightness 0.20))))

(ert-deftest mode-background-test-normalize-invalid-rule ()
  (should-error
   (mode-background--normalize-rule '(prog-mode . 0.33))))

(ert-deftest mode-background-test-matching-rule-derived-parent ()
  (let ((mode-background-rules '(((prog-mode) . 0.33)
                                 ((text-mode) . 0.60))))
    (with-temp-buffer
      (mode-background-test-prog-mode)
      (should
       (equal (mode-background--matching-rule)
              '((prog-mode) :hue 0.33))))))

(ert-deftest mode-background-test-first-match-wins ()
  (let ((mode-background-rules '(((prog-mode) . 0.33)
                                 ((mode-background-test-prog-mode) . 0.80))))
    (with-temp-buffer
      (mode-background-test-prog-mode)
      (should
       (equal (mode-background--matching-rule)
              '((prog-mode) :hue 0.33))))))

(ert-deftest mode-background-test-no-match-returns-nil ()
  (let ((mode-background-rules '(((prog-mode) . 0.33))))
    (with-temp-buffer
      (fundamental-mode)
      (should-not (mode-background--matching-rule)))))

(ert-deftest mode-background-test-rule-saturation-default-floor ()
  (let ((mode-background-default-min-saturation 0.18))
    (should (= (mode-background--rule-saturation '(0.4 0.05 0.3) '(:hue 0.33))
               0.18))))

(ert-deftest mode-background-test-rule-saturation-fixed-override ()
  (should (= (mode-background--rule-saturation '(0.4 0.05 0.3)
                                               '(:hue 0.33 :saturation 0.25))
             0.25)))

(ert-deftest mode-background-test-rule-lightness-clamp ()
  (let ((mode-background-default-min-lightness 0.10)
        (mode-background-default-max-lightness 0.90))
    (should (= (mode-background--rule-lightness '(0.4 0.2 0.01) '(:hue 0.33))
               0.10))
    (should (= (mode-background--rule-lightness '(0.4 0.2 0.99) '(:hue 0.33))
               0.90))))

(ert-deftest mode-background-test-rule-lightness-fixed-override ()
  (should (= (mode-background--rule-lightness '(0.4 0.2 0.5)
                                              '(:hue 0.33 :lightness 0.22))
             0.22)))

(ert-deftest mode-background-test-tinted-color-returns-hex ()
  (let ((mode-background-default-min-lightness 0.10)
        (mode-background-default-max-lightness 0.90)
        (mode-background-default-min-saturation 0.18))
    (should (string-match-p
             "^#[0-9a-fA-F]\\{6\\}$"
             (mode-background--tinted-color "#010101" '(:hue 0.33))))))

(ert-deftest mode-background-test-apply-and-clear-cookie ()
  (let ((mode-background-rules '(((prog-mode) . 0.33))))
    (with-temp-buffer
      (mode-background-test-prog-mode)
      (mode-background-apply)
      (should mode-background--cookie)
      (mode-background-clear)
      (should-not mode-background--cookie))))

(ert-deftest mode-background-test-mode-installs-and-removes-hooks ()
  (let ((was-enabled mode-background-mode))
    (unwind-protect
        (progn
          (when mode-background-mode
            (mode-background-mode -1))
          (mode-background-mode 1)
          (should (memq #'mode-background-apply after-change-major-mode-hook))
          (should (memq #'mode-background-refresh-all-buffers enable-theme-functions))
          (mode-background-mode -1)
          (should-not (memq #'mode-background-apply after-change-major-mode-hook))
          (should-not (memq #'mode-background-refresh-all-buffers enable-theme-functions)))
      (if was-enabled
          (unless mode-background-mode
            (mode-background-mode 1))
        (when mode-background-mode
          (mode-background-mode -1))))))

(provide 'mode-background-test)

;;; mode-background-test.el ends here
