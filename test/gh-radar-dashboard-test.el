;;; gh-radar-dashboard-test.el --- Dashboard tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Szymon Wilczek
;; Author: Szymon Wilczek <swilczek.lx@gmail.com>
;; License: GPL-3.0-or-later

;;; Commentary:
;; Unit tests for dashboard rendering, relative time formatting, and layout.

;;; Code:

(require 'test-helper)

(ert-deftest gh-radar-dashboard-test-time-ago ()
  "Test relative time formatting helper."
  (should (equal (gh-radar-dashboard--time-ago nil) "never"))
  (let ((now (current-time)))
    (should (equal (gh-radar-dashboard--time-ago now) "just now"))
    (should (equal (gh-radar-dashboard--time-ago
                    (time-subtract now (seconds-to-time 120)))
                   "2m ago"))
    (should (equal (gh-radar-dashboard--time-ago
                    (time-subtract now (seconds-to-time 7200)))
                   "2h ago"))
    (should (equal (gh-radar-dashboard--time-ago
                    (time-subtract now (seconds-to-time (* 86400 3))))
                   "3d ago"))))

(ert-deftest gh-radar-dashboard-test-width ()
  "Test dashboard width calculation adheres to bounds."
  (let ((gh-radar-dashboard-max-width 90))
    (should (>= (gh-radar-dashboard-width) 40))
    (should (<= (gh-radar-dashboard-width) 90))))

(ert-deftest gh-radar-dashboard-test-render-empty ()
  "Test rendering dashboard buffer with empty state."
  (let ((gh-radar-state-data nil)
        (gh-radar-track-notifications nil)
        (buf (get-buffer-create "*gh-radar-test-dashboard*")))
    (unwind-protect
        (with-current-buffer buf
          (gh-radar-dashboard-mode)
          (gh-radar-dashboard-render)
          (let ((content (buffer-string)))
            (should (string-match-p "gh-radar" content))
            (should (string-match-p "No repository data available" content))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest gh-radar-dashboard-test-render-with-data ()
  "Test rendering dashboard buffer with populated repository state."
  (let* ((gh-radar-state-data
          '(("user/repo" . (:owner "user" :name "repo" :issues 12 :pr 3
                                   :new-issues 1 :new-pr 0
                                   :unread-issues
                                   ((:number 42 :title "Bug fix"
                                             :author "alice" :url "http://x"))
                                   :unread-prs nil))))
         (buf (get-buffer-create "*gh-radar-test-dashboard*")))
    (unwind-protect
        (with-current-buffer buf
          (gh-radar-dashboard-mode)
          (gh-radar-dashboard-render)
          (let ((content (buffer-string)))
            (should (string-match-p "user/repo" content))
            (should (string-match-p "New Activity" content))
            (should (string-match-p "#42" content))
            (should (string-match-p "Bug fix" content))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest gh-radar-dashboard-test-render-with-error ()
  "Test rendering dashboard buffer with active fetch error banner."
  (let ((gh-radar-state-data nil)
        (gh-radar-track-notifications nil)
        (gh-radar-state-last-error "gh: failed to authenticate")
        (buf (get-buffer-create "*gh-radar-test-dashboard*")))
    (unwind-protect
        (with-current-buffer buf
          (gh-radar-dashboard-mode)
          (gh-radar-dashboard-render)
          (let ((content (buffer-string)))
            (should (string-match-p "Offline / Error" content))
            (should (string-match-p "failed to authenticate" content))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest gh-radar-dashboard-test-quit-kills-buffer ()
  "Test that quitting the dashboard kills its buffer."
  (let ((gh-radar-state-data nil)
        (gh-radar-track-notifications nil)
        (gh-radar-state-last-error nil))
    (unwind-protect
        (progn
          (gh-radar-dashboard)
          (with-current-buffer "*gh-radar*"
            (gh-radar-dashboard-quit))
          (should-not (get-buffer "*gh-radar*")))
      (when (get-buffer "*gh-radar*")
        (kill-buffer "*gh-radar*")))))

(ert-deftest gh-radar-dashboard-test-quit-keeps-other-windows ()
  "Test that quitting a same-window dashboard leaves other splits alone."
  (let ((gh-radar-state-data nil)
        (gh-radar-track-notifications nil)
        (gh-radar-state-last-error nil)
        (gh-radar-dashboard-display-style 'same-window)
        (other-buf (get-buffer-create "*gh-radar-test-other*"))
        (orig-conf (current-window-configuration)))
    (unwind-protect
        (progn
          (delete-other-windows)
          (switch-to-buffer "*scratch*")
          (let ((other-win (split-window)))
            (gh-radar-dashboard)
            (should (eq (window-buffer (selected-window))
                        (get-buffer "*gh-radar*")))
            (should (window-live-p other-win))
            (set-window-buffer other-win other-buf)
            (with-current-buffer "*gh-radar*"
              (gh-radar-dashboard-quit))
            (should (window-live-p other-win))
            (should (eq (window-buffer other-win) other-buf))
            (should-not (get-buffer "*gh-radar*"))))
      (set-window-configuration orig-conf)
      (kill-buffer other-buf)
      (when (get-buffer "*gh-radar*")
        (kill-buffer "*gh-radar*")))))

(ert-deftest gh-radar-dashboard-test-unknown-style-keeps-splits ()
  "Test that an unknown display style opens in place, keeping splits."
  (let ((gh-radar-state-data nil)
        (gh-radar-track-notifications nil)
        (gh-radar-state-last-error nil)
        (gh-radar-dashboard-display-style 'bogus)
        (orig-conf (current-window-configuration)))
    (unwind-protect
        (progn
          (delete-other-windows)
          (split-window)
          (gh-radar-dashboard)
          (should (= (length (window-list)) 2))
          (should (eq (window-buffer (selected-window))
                      (get-buffer "*gh-radar*"))))
      (set-window-configuration orig-conf)
      (when (get-buffer "*gh-radar*")
        (kill-buffer "*gh-radar*")))))

(ert-deftest gh-radar-dashboard-test-discussions-render-and-open ()
  "Test rendering discussions, dismissing, and opening discussions URL."
  (let* ((tmp (make-temp-file "gh-radar-dash-test" nil ".eld"))
         (gh-radar-cache-file tmp)
         (gh-radar-cache--data nil)
         (gh-radar-track-notifications nil)
         (gh-radar-state-data
          '(("user/repo" . (:owner "user" :name "repo"
                                   :issues 2 :pr 1 :discussions 6
                                   :new-issues 0 :new-pr 0 :new-discussions 1
                                   :unread-issues nil
                                   :unread-prs nil
                                   :unread-discussions
                                   ((:number 19 :title "Roadmap"
                                             :type :discussion
                                             :author "bob"
                                             :url "http://disc/19"))))))
         (buf (get-buffer-create "*gh-radar-test-dashboard*"))
         (opened-url nil))
    (unwind-protect
        (cl-letf (((symbol-function 'browse-url)
                   (lambda (url) (setq opened-url url))))
          (with-current-buffer buf
            (gh-radar-dashboard-mode)
            (gh-radar-dashboard-render)
            (let ((content (buffer-string)))
              (should (string-match-p "6 open discussions" content))
              (should (string-match-p "6 discussions" content))
              (should (string-match-p "Roadmap" content))
              (should (string-match-p "(discussion)" content)))
            ;; point starts on first row (unread discussion #19)
            (gh-radar-dashboard-dismiss)
            (should (= (plist-get (gh-radar-state-get "user/repo")
                                  :new-discussions)
                       0))
            ;; now point is on repo row; open discussions URL
            (gh-radar-dashboard-open-discussions)
            (should (string-match-p "user/repo/discussions$" opened-url)))
          ;; verify gh-radar-browse supports discussions target
          (let ((gh-radar-repos '(("user/repo" "discussions")))
                (gh-radar-cache--data '(:version 1 :repos nil))
                (gh-radar-github-host "github.com"))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt coll &rest _)
                         (if (member "discussions" coll)
                             "discussions"
                           "user/repo"))))
              (gh-radar-browse)
              (should (equal opened-url
                             "https://github.com/user/repo/discussions")))))
      (when (buffer-live-p buf)
        (kill-buffer buf))
      (when (file-exists-p tmp)
        (delete-file tmp)))))

(ert-deftest gh-radar-dashboard-test-target-filtering ()
  "Test dashboard hides disabled per-repo targets and muted repos."
  (let* ((gh-radar-track-notifications nil)
         (gh-radar-cache--data '(:version 1 :repos nil))
         (gh-radar-repos '(("user/repo" "issues" "pr")
                           ("user/muted" "none")))
         (gh-radar-state-data
          '(("user/repo" . (:owner "user" :name "repo"
                                   :issues 2 :pr 1 :discussions 4))
            ("user/muted" . (:owner "user" :name "muted"
                                    :issues 5 :pr 5 :discussions 5))))
         (buf (get-buffer-create "*gh-radar-test-dashboard*")))
    (unwind-protect
        (with-current-buffer buf
          (gh-radar-dashboard-mode)
          (gh-radar-dashboard-render)
          (let ((content (buffer-string)))
            (should (string-match-p "2 open issues" content))
            (should (string-match-p "1 open PRs" content))
            (should-not (string-match-p "open discussions" content))
            (should-not (string-match-p "4 discussions" content))
            (should (string-match-p "tracking paused" content))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(provide 'gh-radar-dashboard-test)
;;; gh-radar-dashboard-test.el ends here
