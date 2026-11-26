;;; gh-radar-state-test.el --- Tests for state -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Szymon Wilczek
;; Author: Szymon Wilczek <swilczek.lx@gmail.com>
;; License: GPL-3.0-or-later

;;; Commentary:
;; Unit tests for in-memory state tracking, deltas, and unread queue.

;;; Code:

(require 'test-helper)

(ert-deftest gh-radar-state-test-initial-update ()
  "Test initial state update populates watermarks without false deltas."
  (let* ((tmp (make-temp-file "gh-radar-state-test" nil ".eld"))
         (gh-radar-cache-file tmp)
         (gh-radar-cache--data nil)
         (gh-radar-state-data nil)
         (records '((:repo "o/r" :owner "o" :name "r" :issues 10 :pr 5
                           :recent-issues ((:number 10 :title "Issue 10"))
                           :recent-prs ((:number 5 :title "PR 5"))))))
    (unwind-protect
        (progn
          (gh-radar-state-update records)
          (let ((state (gh-radar-state-get "o/r")))
            (should state)
            (should (= (plist-get state :issues) 10))
            (should (= (plist-get state :pr) 5))
            (should (= (plist-get state :last-seen-issue) 10))
            (should (= (plist-get state :last-seen-pr) 5))
            (should (= (plist-get state :new-issues) 0))
            (should (= (plist-get state :new-pr) 0))))
      (when (file-exists-p tmp)
        (delete-file tmp)))))

(ert-deftest gh-radar-state-test-delta-detection ()
  "Test detecting new issues and PRs arriving in subsequent fetch."
  (let* ((tmp (make-temp-file "gh-radar-state-test" nil ".eld"))
         (gh-radar-cache-file tmp)
         (gh-radar-cache--data nil)
         (gh-radar-state-data nil)
         (rec1 '((:repo "o/r" :owner "o" :name "r" :issues 10 :pr 5
                        :recent-issues ((:number 10 :title "Issue 10"))
                        :recent-prs ((:number 5 :title "PR 5")))))
         (rec2 '((:repo "o/r" :owner "o" :name "r" :issues 11 :pr 6
                        :recent-issues ((:number 11 :title "Issue 11")
                                        (:number 10 :title "Issue 10"))
                        :recent-prs ((:number 6 :title "PR 6")
                                     (:number 5 :title "PR 5"))))))
    (unwind-protect
        (progn
          (gh-radar-state-update rec1)
          (gh-radar-state-update rec2)
          (let ((state (gh-radar-state-get "o/r")))
            (should (= (plist-get state :issues) 11))
            (should (= (plist-get state :pr) 6))
            (should (= (plist-get state :new-issues) 1))
            (should (= (plist-get state :new-pr) 1))
            (should (= (length (plist-get state :unread-issues)) 1))
            (should (= (plist-get (car (plist-get state :unread-issues))
                                  :number)
                       11))))
      (when (file-exists-p tmp)
        (delete-file tmp)))))

(ert-deftest gh-radar-state-test-dismiss-unread ()
  "Test dismissing individual and all unread items."
  (let* ((tmp (make-temp-file "gh-radar-state-test" nil ".eld"))
         (gh-radar-cache-file tmp)
         (gh-radar-cache--data nil)
         (gh-radar-state-data nil)
         (rec1 '((:repo "o/r" :owner "o" :name "r" :issues 1 :pr 0
                        :recent-issues ((:number 1 :title "Old"))
                        :recent-prs nil)))
         (rec2 '((:repo "o/r" :owner "o" :name "r" :issues 3 :pr 0
                        :recent-issues ((:number 3 :title "New 3")
                                        (:number 2 :title "New 2")
                                        (:number 1 :title "Old"))
                        :recent-prs nil))))
    (unwind-protect
        (progn
          (gh-radar-state-update rec1)
          (gh-radar-state-update rec2)
          (should (= (length (gh-radar-state-unread-items)) 2))
          ;; dismiss one
          (gh-radar-state-dismiss-item "o/r" :issue 2)
          (should (= (length (gh-radar-state-unread-items)) 1))
          ;; dismiss all
          (gh-radar-state-dismiss-all)
          (should (= (length (gh-radar-state-unread-items)) 0)))
      (when (file-exists-p tmp)
        (delete-file tmp)))))

(ert-deftest gh-radar-state-test-notifications ()
  "Test notification state tracking."
  (let ((gh-radar-state-notifications nil))
    (gh-radar-state-update-notifications 5 '((:id "1" :title "Notif 1")))
    (should (= (plist-get gh-radar-state-notifications :count) 5))
    (should (= (length (plist-get gh-radar-state-notifications :items)) 1))
    (gh-radar-state-update-notifications 7 '((:id "2" :title "Notif 2")))
    (should (= (plist-get gh-radar-state-notifications :count) 7))
    (should (= (plist-get gh-radar-state-notifications :new) 2))))

(ert-deftest gh-radar-state-test-discussions-delta-and-dismiss ()
  "Test detecting, persisting, and dismissing unread discussions."
  (let* ((tmp (make-temp-file "gh-radar-state-test" nil ".eld"))
         (gh-radar-cache-file tmp)
         (gh-radar-cache--data nil)
         (gh-radar-state-data nil)
         (rec1 '((:repo "o/r" :owner "o" :name "r"
                        :issues 1 :pr 0 :discussions 3
                        :recent-issues ((:number 1 :title "I1" :type :issue))
                        :recent-prs nil
                        :recent-discussions
                        ((:number 3 :title "D3" :type :discussion)))))
         (rec2 '((:repo "o/r" :owner "o" :name "r"
                        :issues 1 :pr 0 :discussions 5
                        :recent-issues ((:number 1 :title "I1" :type :issue))
                        :recent-prs nil
                        :recent-discussions
                        ((:number 5 :title "D5" :type :discussion)
                         (:number 4 :title "D4" :type :discussion)
                         (:number 3 :title "D3" :type :discussion))))))
    (unwind-protect
        (progn
          (gh-radar-state-update rec1)
          (let ((state1 (gh-radar-state-get "o/r")))
            (should (= (plist-get state1 :discussions) 3))
            (should (= (plist-get state1 :last-seen-discussion) 3))
            (should (= (plist-get state1 :new-discussions) 0)))
          (gh-radar-state-update rec2)
          (let ((state2 (gh-radar-state-get "o/r")))
            (should (= (plist-get state2 :discussions) 5))
            (should (= (plist-get state2 :new-discussions) 2))
            (should (= (length (gh-radar-state-unread-items)) 2)))
          ;; reload from disk cache preserves unread discussions
          (setq gh-radar-state-data nil)
          (setq gh-radar-cache--data nil)
          (gh-radar-state-load-cache)
          (let ((reloaded (gh-radar-state-get "o/r")))
            (should (= (plist-get reloaded :discussions) 5))
            (should (= (plist-get reloaded :new-discussions) 2)))
          ;; dismiss one discussion
          (gh-radar-state-dismiss-item "o/r" :discussion 4)
          (should (= (plist-get (gh-radar-state-get "o/r") :new-discussions) 1))
          (should (= (length (gh-radar-state-unread-items)) 1))
          ;; dismiss repo clears unread discussions
          (gh-radar-state-dismiss-repo "o/r")
          (should (= (plist-get (gh-radar-state-get "o/r") :new-discussions)
                     0)))
      (when (file-exists-p tmp)
        (delete-file tmp)))))

(ert-deftest gh-radar-state-test-discussions-upgrade-baseline ()
  "Test enabling discussions on an existing cached repo sets baseline."
  (let* ((tmp (make-temp-file "gh-radar-state-test" nil ".eld"))
         (gh-radar-cache-file tmp)
         (gh-radar-cache--data nil)
         (gh-radar-state-data nil)
         (legacy '((:repo "o/r" :owner "o" :name "r" :issues 2 :pr 1
                          :recent-issues ((:number 2 :title "I2" :type :issue))
                          :recent-prs ((:number 1 :title "P1" :type :pr)))))
         (with-disc '((:repo "o/r" :owner "o" :name "r"
                             :issues 2 :pr 1 :discussions 10
                             :recent-issues
                             ((:number 2 :title "I2" :type :issue))
                             :recent-prs ((:number 1 :title "P1" :type :pr))
                             :recent-discussions
                             ((:number 10 :title "Old disc"
                                       :type :discussion)))))
         (next-disc '((:repo "o/r" :owner "o" :name "r"
                             :issues 2 :pr 1 :discussions 11
                             :recent-issues
                             ((:number 2 :title "I2" :type :issue))
                             :recent-prs ((:number 1 :title "P1" :type :pr))
                             :recent-discussions
                             ((:number 11 :title "New disc" :type :discussion)
                              (:number 10 :title "Old disc"
                                       :type :discussion))))))
    (unwind-protect
        (progn
          (gh-radar-state-update legacy)
          (should-not (plist-get (gh-radar-state-get "o/r")
                                 :last-seen-discussion))
          (gh-radar-state-update with-disc)
          (let ((s (gh-radar-state-get "o/r")))
            (should (= (plist-get s :last-seen-discussion) 10))
            (should (= (plist-get s :new-discussions) 0)))
          (gh-radar-state-update next-disc)
          (let ((s (gh-radar-state-get "o/r")))
            (should (= (plist-get s :last-seen-discussion) 11))
            (should (= (plist-get s :new-discussions) 1)))
          ;; disabling discussions clears stale unread discussions
          (let ((gh-radar-repos '(("o/r" "issues" "pr"))))
            (gh-radar-state-update
             '((:repo "o/r" :owner "o" :name "r" :issues 2 :pr 1
                      :recent-issues ((:number 2 :title "I2" :type :issue))
                      :recent-prs ((:number 1 :title "P1" :type :pr)))))
            (let ((s (gh-radar-state-get "o/r")))
              (should (= (plist-get s :new-discussions) 0))
              (should-not (plist-get s :unread-discussions))
              (should (= (plist-get s :last-seen-discussion) 11)))))
      (when (file-exists-p tmp)
        (delete-file tmp)))))

(ert-deftest gh-radar-state-test-load-preserves-custom-defaults ()
  "Test loading empty or stale cache preserves custom Emacs config."
  (let* ((tmp (make-temp-file "gh-radar-state-test" nil ".eld"))
         (gh-radar-cache-file tmp)
         (gh-radar-cache--data nil)
         (gh-radar-state-data nil)
         (gh-radar-track-notifications nil)
         (gh-radar-count-display 'only-new)
         (gh-radar-repos '(("custom/repo" "issues"))))
    (unwind-protect
        (progn
          (gh-radar-cache-save '(:version 1 :settings nil
                                          :repos (("stale/repo" "pr"))
                                          :items nil))
          (setq gh-radar-cache--data nil)
          (gh-radar-state-load-cache)
          (should-not gh-radar-track-notifications)
          (should (eq gh-radar-count-display 'only-new))
          (should (equal gh-radar-repos '(("custom/repo" "issues")))))
      (when (file-exists-p tmp)
        (delete-file tmp)))))

(provide 'gh-radar-state-test)
;;; gh-radar-state-test.el ends here
