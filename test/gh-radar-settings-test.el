;;; gh-radar-settings-test.el --- Settings tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Szymon Wilczek
;; Author: Szymon Wilczek <swilczek.lx@gmail.com>
;; License: GPL-3.0-or-later

;;; Commentary:
;; Unit tests for interactive settings buffer and toggle handlers.

;;; Code:

(require 'test-helper)

(ert-deftest gh-radar-settings-test-render ()
  "Test rendering settings buffer."
  (let* ((tmp (make-temp-file "gh-radar-settings-test" nil ".eld"))
         (gh-radar-cache-file tmp)
         (gh-radar-cache--data nil)
         (gh-radar-repos nil)
         (buf (get-buffer-create "*gh-radar-test-settings*")))
    (unwind-protect
        (with-current-buffer buf
          (gh-radar-settings-mode)
          (gh-radar-cache-set-repos
           '(("owner/repo" "issues" "pr" "discussions")))
          (gh-radar-settings-render buf)
          (let ((content (buffer-string)))
            (should (string-match-p "gh-radar Settings" content))
            (should (string-match-p "\\[RET\\] Toggle / Edit" content))
            (should (string-match-p "\\[a\\] Add repository" content))
            (should (string-match-p "\\[q\\] Return to dashboard" content))
            (should (string-match-p "General Settings" content))
            (should (string-match-p "Configured Repositories" content))
            (should (string-match-p "\\[u\\] Discussions:" content))
            (should (string-match-p "Discussions Icon:" content))
            (should (string-match-p "owner/repo" content))))
      (when (buffer-live-p buf)
        (kill-buffer buf))
      (when (file-exists-p tmp)
        (delete-file tmp)))))

(ert-deftest gh-radar-settings-test-toggles ()
  "Test toggling settings switches options and updates cache."
  (let* ((tmp (make-temp-file "gh-radar-settings-test" nil ".eld"))
         (gh-radar-cache-file tmp)
         (gh-radar-cache--data nil)
         (gh-radar-track-notifications t)
         (gh-radar-count-display 'all)
         (gh-radar-bell-modeline nil))
    (unwind-protect
        (progn
          (gh-radar-settings-toggle-notifications)
          (should-not gh-radar-track-notifications)
          (gh-radar-settings-toggle-count-display)
          (should (eq gh-radar-count-display 'only-new))
          (gh-radar-settings-toggle-bell)
          (should gh-radar-bell-modeline))
      (when (file-exists-p tmp)
        (delete-file tmp)))))

(ert-deftest gh-radar-settings-test-host ()
  "Test configuring GitHub host in settings."
  (let* ((tmp (make-temp-file "gh-radar-settings-test" nil ".eld"))
         (gh-radar-cache-file tmp)
         (gh-radar-cache--data nil)
         (gh-radar-github-host "github.com"))
    (unwind-protect
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _) "ghe.corp.internal")))
          (gh-radar-settings-set-host)
          (should (equal gh-radar-github-host "ghe.corp.internal"))
          (should (equal (gh-radar-cache-get-setting :github-host)
                         "ghe.corp.internal")))
      (when (file-exists-p tmp)
        (delete-file tmp)))))

(ert-deftest gh-radar-settings-test-limit ()
  "Test configuring recent items limit in settings."
  (let* ((tmp (make-temp-file "gh-radar-settings-test" nil ".eld"))
         (gh-radar-cache-file tmp)
         (gh-radar-cache--data nil)
         (gh-radar-recent-items-limit 10))
    (unwind-protect
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _) "25")))
          (gh-radar-settings-set-limit)
          (should (= gh-radar-recent-items-limit 25))
          (should (= (gh-radar-cache-get-setting :recent-items-limit) 25)))
      (when (file-exists-p tmp)
        (delete-file tmp)))))

(ert-deftest gh-radar-settings-test-help ()
  "Test opening settings help popup buffer."
  (gh-radar-settings-help)
  (let ((buf (get-buffer "*gh-radar settings help*")))
    (should (buffer-live-p buf))
    (with-current-buffer buf
      (should (string-match-p "gh-radar settings keys" (buffer-string))))
    (when (buffer-live-p buf)
      (kill-buffer buf))))

(ert-deftest gh-radar-settings-test-quit-kills-buffer ()
  "Test that quitting settings kills its buffer."
  (unwind-protect
      (progn
        (gh-radar-settings)
        (with-current-buffer "*gh-radar settings*"
          (gh-radar-settings-quit))
        (should-not (get-buffer "*gh-radar settings*")))
    (when (get-buffer "*gh-radar settings*")
      (kill-buffer "*gh-radar settings*"))))

(ert-deftest gh-radar-settings-test-quit-returns-to-dashboard ()
  "Test that quitting same-window settings returns to the dashboard."
  (let ((gh-radar-state-data nil)
        (gh-radar-track-notifications nil)
        (gh-radar-state-last-error nil)
        (gh-radar-dashboard-display-style 'same-window)
        (other-buf (get-buffer-create "*gh-radar-test-other*"))
        (orig-conf (current-window-configuration)))
    (unwind-protect
        (progn
          (delete-other-windows)
          (let ((other-win (split-window)))
            (gh-radar-dashboard)
            (gh-radar-settings)
            (set-window-buffer other-win other-buf)
            (with-current-buffer "*gh-radar settings*"
              (gh-radar-settings-quit))
            (should (eq (window-buffer (selected-window))
                        (get-buffer "*gh-radar*")))
            (should (eq (window-buffer other-win) other-buf))
            (should-not (get-buffer "*gh-radar settings*"))))
      (set-window-configuration orig-conf)
      (kill-buffer other-buf)
      (dolist (name '("*gh-radar*" "*gh-radar settings*"))
        (when (get-buffer name)
          (kill-buffer name))))))

(ert-deftest gh-radar-settings-test-unknown-style-keeps-splits ()
  "Test that an unknown display style opens settings in place."
  (let ((gh-radar-dashboard-display-style 'bogus)
        (orig-conf (current-window-configuration)))
    (unwind-protect
        (progn
          (delete-other-windows)
          (split-window)
          (gh-radar-settings)
          (should (= (length (window-list)) 2))
          (should (eq (window-buffer (selected-window))
                      (get-buffer "*gh-radar settings*"))))
      (set-window-configuration orig-conf)
      (when (get-buffer "*gh-radar settings*")
        (kill-buffer "*gh-radar settings*")))))

(ert-deftest gh-radar-settings-test-toggle-discussions ()
  "Test toggling discussions tracking for a repository in settings."
  (let* ((tmp (make-temp-file "gh-radar-settings-test" nil ".eld"))
         (gh-radar-cache-file tmp)
         (gh-radar-cache--data nil)
         (gh-radar-repos nil)
         (gh-radar-state-data
          '(("other/repo" . (:owner "other" :name "repo"
                                    :discussions 1 :new-discussions 1
                                    :unread-discussions
                                    ((:number 5 :title "D5"
                                              :type :discussion))))))
         (buf (get-buffer-create "*gh-radar settings*")))
    (unwind-protect
        (with-current-buffer buf
          (gh-radar-settings-mode)
          (gh-radar-cache-set-repos
           '(("owner/repo")
             ("other/repo" :discussions)))
          (gh-radar-settings-render buf)
          (goto-char (point-min))
          (re-search-forward "owner/repo")
          (gh-radar-settings-toggle-discussions)
          (should (equal (cdr (assoc "owner/repo"
                                     (gh-radar-cache-get-repos)))
                         '("issues" "pr")))
          (gh-radar-settings-toggle-discussions)
          (should (member "discussions"
                          (cdr (assoc "owner/repo"
                                      (gh-radar-cache-get-repos)))))
          ;; symbol target toggles off cleanly and clears unread discussions
          (goto-char (point-min))
          (re-search-forward "other/repo")
          (gh-radar-settings-toggle-discussions)
          (should (equal (cdr (assoc "other/repo"
                                     (gh-radar-cache-get-repos)))
                         '("none")))
          (should (= (plist-get (gh-radar-state-get "other/repo")
                                :new-discussions)
                     0)))
      (when (buffer-live-p buf)
        (kill-buffer buf))
      (when (file-exists-p tmp)
        (delete-file tmp)))))

(ert-deftest gh-radar-settings-test-render-defcustom-fallback ()
  "Test settings buffer reflects Emacs defcustom values when cache is empty."
  (let* ((tmp (make-temp-file "gh-radar-settings-test" nil ".eld"))
         (gh-radar-cache-file tmp)
         (gh-radar-cache--data nil)
         (gh-radar-track-notifications nil)
         (gh-radar-count-display 'only-new)
         (gh-radar-repos '(("custom/repo" "issues")))
         (buf (get-buffer-create "*gh-radar-test-settings*")))
    (unwind-protect
        (with-current-buffer buf
          (gh-radar-settings-mode)
          (gh-radar-settings-render buf)
          (let ((content (buffer-string)))
            (should (string-match-p "Configured Repositories (1)" content))
            (should (string-match-p "custom/repo" content))
            (should (string-match-p "\\[ DISABLED \\]" content))
            (should (string-match-p "\\[ ONLY NEW (\\+Delta) \\]" content))))
      (when (buffer-live-p buf)
        (kill-buffer buf))
      (when (file-exists-p tmp)
        (delete-file tmp)))))

(provide 'gh-radar-settings-test)
;;; gh-radar-settings-test.el ends here
