;;; gh-radar-modeline.el --- Mode-line presentation -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Szymon Wilczek
;; Author: Szymon Wilczek <swilczek.lx@gmail.com>
;; License: GPL-3.0-or-later

;;; Commentary:
;; Renders mode-line segments with GitHub issue, PR, and discussion metrics.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'gh-radar-config)
(require 'gh-radar-cache)
(require 'gh-radar-state)

(declare-function nerd-icons-octicon "nerd-icons")
(declare-function gh-radar-refresh "gh-radar")
(declare-function gh-radar-dashboard "gh-radar-dashboard")

(defun gh-radar-modeline--icon (name fallback)
  "Resolve nerd-icon NAME or return FALLBACK string."
  (gh-radar-resolve-icon name fallback))

(defun gh-radar-modeline--entry-tracks-p (targets target)
  "Return non-nil if repo TARGETS enables TARGET."
  (gh-radar-repo-tracks-p targets target))

(defun gh-radar-modeline--target-enabled-p (target)
  "Return non-nil if TARGET is enabled in any monitored repository.
TARGET can be \"issues\", \"pr\", \"discussions\", or a symbol."
  (let ((repos (or (when (fboundp 'gh-radar-cache-get-repos)
                     (gh-radar-cache-get-repos))
                   gh-radar-repos)))
    (cl-some (lambda (entry)
               (gh-radar-repo-tracks-p (cdr entry) target))
             repos)))

(defun gh-radar-modeline--repo-totals ()
  "Compute total issues, PRs, discussions, and new counts across repos.
Returns a plist with :issues, :prs, :discussions, :new-issues,
:new-prs, and :new-discussions."
  (let ((tot-issues 0)
        (tot-prs 0)
        (tot-disc 0)
        (tot-new-issues 0)
        (tot-new-prs 0)
        (tot-new-disc 0)
        (repos (or (when (fboundp 'gh-radar-cache-get-repos)
                     (gh-radar-cache-get-repos))
                   gh-radar-repos)))
    (dolist (item gh-radar-state-data)
      (let* ((repo-name (car item))
             (entry (assoc repo-name repos))
             (targets (cdr entry))
             (track-issues
              (or (null entry)
                  (gh-radar-modeline--entry-tracks-p targets 'issues)))
             (track-prs
              (or (null entry)
                  (gh-radar-modeline--entry-tracks-p targets 'pr)))
             (track-disc
              (or (null entry)
                  (gh-radar-modeline--entry-tracks-p targets 'discussions)))
             (data (cdr item)))
        (when track-issues
          (setq tot-issues (+ tot-issues (or (plist-get data :issues) 0)))
          (setq tot-new-issues
                (+ tot-new-issues (or (plist-get data :new-issues) 0))))
        (when track-prs
          (setq tot-prs (+ tot-prs (or (plist-get data :pr) 0)))
          (setq tot-new-prs (+ tot-new-prs (or (plist-get data :new-pr) 0))))
        (when track-disc
          (setq tot-disc (+ tot-disc (or (plist-get data :discussions) 0)))
          (setq tot-new-disc
                (+ tot-new-disc (or (plist-get data :new-discussions) 0))))))
    (list :issues tot-issues
          :prs tot-prs
          :discussions tot-disc
          :new-issues tot-new-issues
          :new-prs tot-new-prs
          :new-discussions tot-new-disc)))

(defun gh-radar-modeline--show-icon-p (type)
  "Check if icon for TYPE should be displayed.
TYPE can be `:inbox', `:issue', `:pr', `:discussion', or `:bell'."
  (if (eq type :bell)
      gh-radar-show-bell-icon
    (and (if (boundp 'gh-radar-modeline-icons)
             (let ((sym (pcase type
                          (:inbox 'inbox)
                          (:issue 'issues)
                          (:pr 'pr)
                          (:discussion 'discussions))))
               (or (memq sym gh-radar-modeline-icons)
                   (memq type gh-radar-modeline-icons)))
           t)
         (pcase type
           (:inbox gh-radar-show-inbox-icon)
           (:issue gh-radar-show-issue-icon)
           (:pr gh-radar-show-pr-icon)
           (:discussion gh-radar-show-discussion-icon)
           (_ t)))))

(defun gh-radar-modeline--hide-zero-p (type count)
  "Return non-nil if segment TYPE with COUNT should be hidden.
TYPE can be `:inbox', `:issue', `:pr', `:discussion', or `:bell'."
  (and (zerop count)
       (cond
        ((eq gh-radar-hide-zero-counts t) t)
        ((or (null gh-radar-hide-zero-counts)
             (eq gh-radar-hide-zero-counts 'never))
         nil)
        ((listp gh-radar-hide-zero-counts)
         (let ((sym (pcase type
                      (:inbox 'inbox)
                      (:issue 'issues)
                      (:pr 'pr)
                      (:discussion 'discussions)
                      (:bell 'bell))))
           (or (memq sym gh-radar-hide-zero-counts)
               (memq type gh-radar-hide-zero-counts))))
        (t nil))))

(defun gh-radar-modeline--format-segment (icon total new)
  "Format a mode-line metric segment with ICON, TOTAL count, and NEW delta."
  (let ((only-new (memq gh-radar-count-display '(new only-new))))
    (if only-new
        (format "%s%s"
                (if icon (format "%s " icon) "")
                (if (> new 0)
                    (propertize (format "+%d" new) 'face 'gh-radar-new-face)
                  "0"))
      (format "%s%d%s"
              (if icon (format "%s " icon) "")
              total
              (if (> new 0)
                  (propertize (format " (+%d)" new) 'face 'gh-radar-new-face)
                "")))))

(defun gh-radar-modeline-format ()
  "Format radar metrics and notifications into a mode-line string."
  (when (or gh-radar-state-data
            (and gh-radar-track-notifications gh-radar-state-notifications)
            gh-radar-state-last-error)
    (let ((parts nil))
      (if gh-radar-bell-modeline
          (let* ((inbox-cnt
                  (if (and gh-radar-track-notifications
                           gh-radar-state-notifications)
                      (or (plist-get gh-radar-state-notifications :count) 0)
                    0))
                 (inbox-new
                  (if (and gh-radar-track-notifications
                           gh-radar-state-notifications)
                      (or (plist-get gh-radar-state-notifications :new) 0)
                    0))
                 (totals (gh-radar-modeline--repo-totals))
                 (total-cnt (+ inbox-cnt
                               (plist-get totals :issues)
                               (plist-get totals :prs)
                               (plist-get totals :discussions)))
                 (total-new (+ inbox-new
                               (plist-get totals :new-issues)
                               (plist-get totals :new-prs)
                               (plist-get totals :new-discussions)))
                 (active-cnt (if (memq gh-radar-count-display '(new only-new))
                                 total-new
                               total-cnt)))
            (unless (gh-radar-modeline--hide-zero-p :bell active-cnt)
              (let ((bell-icon (when (gh-radar-modeline--show-icon-p :bell)
                                 (gh-radar-icon :bell))))
                (push (gh-radar-modeline--format-segment
                       bell-icon total-cnt total-new)
                      parts))))
        (when (and gh-radar-track-notifications gh-radar-state-notifications)
          (let* ((inbox-cnt
                  (or (plist-get gh-radar-state-notifications :count) 0))
                 (inbox-new
                  (or (plist-get gh-radar-state-notifications :new) 0))
                 (active-cnt (if (memq gh-radar-count-display '(new only-new))
                                 inbox-new
                               inbox-cnt)))
            (unless (gh-radar-modeline--hide-zero-p :inbox active-cnt)
              (let ((inbox-icon (when (gh-radar-modeline--show-icon-p :inbox)
                                  (gh-radar-icon :inbox))))
                (push (gh-radar-modeline--format-segment
                       inbox-icon inbox-cnt inbox-new)
                      parts)))))
        (when gh-radar-state-data
          (let* ((totals (gh-radar-modeline--repo-totals))
                 (only-new (memq gh-radar-count-display '(new only-new)))
                 (tot-issues (plist-get totals :issues))
                 (tot-prs (plist-get totals :prs))
                 (tot-disc (plist-get totals :discussions))
                 (tot-new-issues (plist-get totals :new-issues))
                 (tot-new-prs (plist-get totals :new-prs))
                 (tot-new-disc (plist-get totals :new-discussions))
                 (act-issues (if only-new tot-new-issues tot-issues))
                 (act-prs (if only-new tot-new-prs tot-prs))
                 (act-disc (if only-new tot-new-disc tot-disc)))
            (when (and (gh-radar-modeline--target-enabled-p "issues")
                       (not (gh-radar-modeline--hide-zero-p :issue act-issues)))
              (let ((issue-icon (when (gh-radar-modeline--show-icon-p :issue)
                                  (gh-radar-icon :issues))))
                (push (gh-radar-modeline--format-segment
                       issue-icon tot-issues tot-new-issues)
                      parts)))
            (when (and (gh-radar-modeline--target-enabled-p "pr")
                       (not (gh-radar-modeline--hide-zero-p :pr act-prs)))
              (let ((pr-icon (when (gh-radar-modeline--show-icon-p :pr)
                               (gh-radar-icon :pr))))
                (push (gh-radar-modeline--format-segment
                       pr-icon tot-prs tot-new-prs)
                      parts)))
            (when (and (gh-radar-modeline--target-enabled-p "discussions")
                       (not (gh-radar-modeline--hide-zero-p
                             :discussion act-disc)))
              (let ((disc-icon
                     (when (gh-radar-modeline--show-icon-p :discussion)
                       (gh-radar-icon :discussions))))
                (push (gh-radar-modeline--format-segment
                       disc-icon tot-disc tot-new-disc)
                      parts))))))
      (when gh-radar-state-last-error
        (push (propertize "!" 'face 'error
                          'help-echo
                          (format "gh-radar error: %s"
                                  gh-radar-state-last-error))
              parts))
      (when parts
        (let* ((prefix-str
                (when gh-radar-show-prefix
                  (format "%s  " (propertize (gh-radar-icon :prefix)
                                             'face 'gh-radar-prefix-face))))
               (map (let ((km (make-sparse-keymap)))
                      (define-key km [mode-line mouse-1] #'gh-radar-dashboard)
                      km))
               (str (format " %s%s"
                            (or prefix-str "")
                            (string-join (nreverse parts) " "))))
          (propertize str
                      'mouse-face 'mode-line-highlight
                      'local-map map))))))

(provide 'gh-radar-modeline)
;;; gh-radar-modeline.el ends here
