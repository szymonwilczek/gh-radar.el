;;; gh-radar-config-test.el --- Tests for config -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Szymon Wilczek
;; Author: Szymon Wilczek <swilczek.lx@gmail.com>
;; License: GPL-3.0-or-later

;;; Commentary:
;; Unit tests for configuration options and icon resolution.

;;; Code:

(require 'test-helper)

(ert-deftest gh-radar-config-test-resolve-icon-fallback ()
  "Test resolving icon returns fallback when key is not in gh-radar-icons."
  (let ((gh-radar-icons nil))
    (should (equal (gh-radar-resolve-icon :unknown "F") "F"))
    (should (equal (gh-radar-resolve-icon :unknown "F" 'bold)
                   (propertize "F" 'face 'bold 'font-lock-face 'bold)))))

(ert-deftest gh-radar-config-test-resolve-icon-custom ()
  "Test resolving icon returns custom glyph configured in gh-radar-icons."
  (cl-letf (((symbol-function 'display-graphic-p) (lambda () t)))
    (let ((gh-radar-icons '((issues . "!"))))
      (should (equal (gh-radar-icon :issues) "!")))))

(ert-deftest gh-radar-config-test-defaults ()
  "Test default values for primary customizable variables."
  (should (> gh-radar-interval 0))
  (should (memq gh-radar-count-display '(all only-new)))
  (should (integerp gh-radar-recent-items-limit)))

(ert-deftest gh-radar-config-test-github-host ()
  "Test configurable GitHub Enterprise host."
  (should (stringp gh-radar-github-host))
  (let ((gh-radar-github-host "ghe.myorg.internal"))
    (should (equal gh-radar-github-host "ghe.myorg.internal"))))

(ert-deftest gh-radar-config-test-startup-grace-period ()
  "Test default value for startup grace period."
  (should (integerp gh-radar-startup-grace-period))
  (should (> gh-radar-startup-grace-period 0)))

(ert-deftest gh-radar-config-test-dashboard-display-style ()
  "Test that the dashboard opens in the current window by default."
  (should (eq (default-value 'gh-radar-dashboard-display-style)
              'same-window)))

(ert-deftest gh-radar-config-test-discussions-defaults ()
  "Test default configuration for discussions icon, face, and modeline."
  (should gh-radar-show-discussion-icon)
  (should (memq 'discussions gh-radar-modeline-icons))
  (should (facep 'gh-radar-discussion-face))
  (should (equal (cdr (assq 'discussions gh-radar-icons))
                 "nf-oct-comment_discussion"))
  (should (equal (gh-radar-icon :discussions) "D"))
  (cl-letf (((symbol-function 'display-graphic-p) (lambda () t)))
    (let ((gh-radar-icons '((inbox . "@"))))
      (should (equal (gh-radar-icon :discussions) "D")))))

(ert-deftest gh-radar-config-test-repo-targets ()
  "Test canonical normalization and matching of repository targets."
  (should (eq (gh-radar-normalize-target "DISCUSSIONS") :discussions))
  (should (eq (gh-radar-normalize-target :discussion) :discussions))
  (should (eq (gh-radar-normalize-target 'pulls) :pr))
  (should (eq (gh-radar-normalize-target "none") :none))
  (should-not (gh-radar-normalize-target nil))
  (should-not (gh-radar-normalize-target "unknown"))
  (should (equal (gh-radar-repo-targets nil) '(:issues :pr :discussions)))
  (should (equal (gh-radar-repo-targets '("none")) nil))
  (should (equal (gh-radar-repo-targets '("issues" :pr "DISCUSSIONS"))
                 '(:issues :pr :discussions)))
  (should (gh-radar-repo-tracks-p nil :discussions))
  (should (gh-radar-repo-tracks-p '(:discussion) "discussions"))
  (should-not (gh-radar-repo-tracks-p '("none") :issues)))

(provide 'gh-radar-config-test)
;;; gh-radar-config-test.el ends here
