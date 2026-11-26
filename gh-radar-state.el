;;; gh-radar-state.el --- State management -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Szymon Wilczek
;; Author: Szymon Wilczek <swilczek.lx@gmail.com>
;; License: GPL-3.0-or-later

;;; Commentary:
;; In-memory state cache, persistent unread queue tracking, and hooks.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'gh-radar-config)
(require 'gh-radar-cache)

(defvar gh-radar-state-data nil
  "Current state alist mapping repository names to their radar metrics.
Each item is of the form:
  (REPO . (:owner STR :name STR :issues INT :pr INT :discussions INT
           :last-seen-issue INT :last-seen-pr INT
           :last-seen-discussion INT
           :unread-issues LIST :unread-prs LIST :unread-discussions LIST
           :new-issues INT :new-pr INT :new-discussions INT
           :timestamp TIME))")

(defvar gh-radar-state-notifications nil
  "Current state plist for GitHub notifications inbox.
Format:
  (:count INT :new INT :timestamp TIME :items LIST)")

(defvar gh-radar-state-last-error nil
  "Last error message or status from subprocess execution, nil if healthy.")

(defun gh-radar-state-set-error (err)
  "Record ERR as the last fetch error and update mode-line."
  (setq gh-radar-state-last-error err)
  (force-mode-line-update t))

(defun gh-radar-state-clear-error ()
  "Clear the last fetch error state and update mode-line."
  (setq gh-radar-state-last-error nil)
  (force-mode-line-update t))

(defvar gh-radar-update-hook nil
  "Hook run after gh-radar finishes updating state.
Each function is called with the full `gh-radar-state-data` alist.")

(defun gh-radar-state-get (repo)
  "Retrieve cached metrics plist for REPO (\"owner/name\")."
  (cdr (assoc repo gh-radar-state-data)))

(defun gh-radar-state-load-cache ()
  "Initialize `gh-radar-state-data`, repos, and settings from disk cache."
  (when-let* ((cached (gh-radar-cache-load)))
    (when-let* ((repos (plist-get cached :repos)))
      (unless (or (bound-and-true-p gh-radar-repos)
                  (get 'gh-radar-repos 'saved-value))
        (setq gh-radar-repos repos)))
    (let ((notif
           (gh-radar-cache-get-setting :track-notifications :unspecified)))
      (unless (eq notif :unspecified)
        (setq gh-radar-track-notifications notif)))
    (let ((cd (gh-radar-cache-get-setting :count-display :unspecified)))
      (unless (eq cd :unspecified)
        (setq gh-radar-count-display cd)))
    (let ((bell (gh-radar-cache-get-setting :bell-modeline :unspecified)))
      (unless (eq bell :unspecified)
        (setq gh-radar-bell-modeline bell)))
    (let ((hz (gh-radar-cache-get-setting :hide-zero-counts :unspecified)))
      (unless (eq hz :unspecified)
        (setq gh-radar-hide-zero-counts hz)))
    (let ((host (gh-radar-cache-get-setting :github-host :unspecified)))
      (unless (eq host :unspecified)
        (setq gh-radar-github-host host)))
    (let ((lim (gh-radar-cache-get-setting :recent-items-limit :unspecified)))
      (unless (eq lim :unspecified)
        (setq gh-radar-recent-items-limit lim)))
    (when-let* ((icons (gh-radar-cache-get-setting :icons nil)))
      (dolist (entry icons)
        (let ((existing (assq (car entry) gh-radar-icons)))
          (if existing
              (setcdr existing (cdr entry))
            (push entry gh-radar-icons)))))
    (let ((records nil)
          (items (plist-get cached :items)))
      (dolist (item items)
        (let* ((repo (car item))
               (data (cdr item))
               (parts (split-string repo "/"))
               (owner (car parts))
               (name (cadr parts))
               (ui (plist-get data :unread-issues))
               (up (plist-get data :unread-prs))
               (ud (plist-get data :unread-discussions)))
          (push (cons repo
                      (list :repo repo
                            :owner owner
                            :name name
                            :issues (or (plist-get data :issues) 0)
                            :pr (or (plist-get data :pr) 0)
                            :discussions (or (plist-get data :discussions) 0)
                            :last-seen-issue (plist-get data :last-seen-issue)
                            :last-seen-pr (plist-get data :last-seen-pr)
                            :last-seen-discussion
                            (plist-get data :last-seen-discussion)
                            :unread-issues ui
                            :unread-prs up
                            :unread-discussions ud
                            :new-issues (length ui)
                            :new-pr (length up)
                            :new-discussions (length ud)
                            :timestamp nil))
                records)))
      (setq gh-radar-state-data (nreverse records)))))

(defun gh-radar-state--max-number (items)
  "Return the maximum `:number' among ITEMS, or 0 if empty."
  (if items
      (apply #'max (mapcar (lambda (x) (plist-get x :number)) items))
    0))

(defun gh-radar-state--merge-unread (reference incoming fetched-count
                                               seen-key unread-key
                                               &optional tracked-p)
  "Compute updated watermark and unread queue for one metric type.
REFERENCE is the prior state plist or nil.  INCOMING is the list of
recently fetched nodes.  FETCHED-COUNT is non-nil when this target was
included in the API response.  SEEN-KEY and UNREAD-KEY name the plist
fields in REFERENCE.  When TRACKED-P is nil and FETCHED-COUNT is nil,
clear stale unread items while preserving the watermark.
Returns (LAST-SEEN UNREAD-LIST NEWLY-DETECTED)."
  (if (null fetched-count)
      (list (when reference (plist-get reference seen-key))
            (when tracked-p
              (copy-sequence
               (when reference (plist-get reference unread-key))))
            0)
    (let ((baseline (when reference (plist-get reference seen-key))))
      (if (null baseline)
          (list (gh-radar-state--max-number incoming) nil 0)
        (let ((last-seen baseline)
              (unread (copy-sequence
                       (or (plist-get reference unread-key) nil)))
              (detected 0))
          (dolist (node incoming)
            (let ((num (plist-get node :number)))
              (when (and (> num baseline)
                         (not (cl-some (lambda (x)
                                         (= (plist-get x :number) num))
                                       unread)))
                (push node unread)
                (setq last-seen (max last-seen num))
                (setq detected (1+ detected)))))
          (setq unread
                (sort unread
                      (lambda (a b) (> (plist-get a :number)
                                       (plist-get b :number)))))
          (list last-seen unread detected))))))

(defun gh-radar-state--save-repo-cache (repo data)
  "Persist repository metrics DATA for REPO to disk cache."
  (gh-radar-cache-put
   repo
   (list :issues (plist-get data :issues)
         :pr (plist-get data :pr)
         :discussions (plist-get data :discussions)
         :last-seen-issue (plist-get data :last-seen-issue)
         :last-seen-pr (plist-get data :last-seen-pr)
         :last-seen-discussion (plist-get data :last-seen-discussion)
         :unread-issues (plist-get data :unread-issues)
         :unread-prs (plist-get data :unread-prs)
         :unread-discussions (plist-get data :unread-discussions))))

(defun gh-radar-state-update (new-records)
  "Update `gh-radar-state-data` with NEW-RECORDS and update unread queue."
  (let ((updated-alist nil)
        (newly-detected-issues 0)
        (newly-detected-prs 0)
        (newly-detected-discussions 0))
    (dolist (item new-records)
      (let* ((repo (plist-get item :repo))
             (cached (gh-radar-cache-get repo))
             (mem (gh-radar-state-get repo))
             (reference (or mem cached))
             (raw-issues (plist-get item :issues))
             (raw-prs (plist-get item :pr))
             (raw-disc (plist-get item :discussions))
             (cur-issues (or raw-issues 0))
             (cur-prs (or raw-prs 0))
             (cur-disc (or raw-disc 0))
             (repo-entry (assoc repo (gh-radar-cache-active-repos)))
             (track-issues
              (or (null repo-entry)
                  (gh-radar-repo-tracks-p (cdr repo-entry) :issues)))
             (track-prs
              (or (null repo-entry)
                  (gh-radar-repo-tracks-p (cdr repo-entry) :pr)))
             (track-disc
              (or (null repo-entry)
                  (gh-radar-repo-tracks-p (cdr repo-entry) :discussions)))
             (m-issues (gh-radar-state--merge-unread
                        reference (plist-get item :recent-issues) raw-issues
                        :last-seen-issue :unread-issues track-issues))
             (m-prs (gh-radar-state--merge-unread
                     reference (plist-get item :recent-prs) raw-prs
                     :last-seen-pr :unread-prs track-prs))
             (m-disc (gh-radar-state--merge-unread
                      reference (plist-get item :recent-discussions) raw-disc
                      :last-seen-discussion :unread-discussions track-disc))
             (last-issue (nth 0 m-issues))
             (unread-issues (nth 1 m-issues))
             (last-pr (nth 0 m-prs))
             (unread-prs (nth 1 m-prs))
             (last-disc (nth 0 m-disc))
             (unread-disc (nth 1 m-disc))
             (repo-data
              (list :repo repo
                    :owner (plist-get item :owner)
                    :name (plist-get item :name)
                    :issues cur-issues
                    :pr cur-prs
                    :discussions cur-disc
                    :has-more-issues (plist-get item :has-more-issues)
                    :has-more-prs (plist-get item :has-more-prs)
                    :has-more-discussions
                    (plist-get item :has-more-discussions)
                    :has-more (plist-get item :has-more)
                    :last-seen-issue last-issue
                    :last-seen-pr last-pr
                    :last-seen-discussion last-disc
                    :unread-issues unread-issues
                    :unread-prs unread-prs
                    :unread-discussions unread-disc
                    :new-issues (length unread-issues)
                    :new-pr (length unread-prs)
                    :new-discussions (length unread-disc)
                    :timestamp (current-time))))
        (setq newly-detected-issues (+ newly-detected-issues (nth 2 m-issues)))
        (setq newly-detected-prs (+ newly-detected-prs (nth 2 m-prs)))
        (setq newly-detected-discussions
              (+ newly-detected-discussions (nth 2 m-disc)))
        (gh-radar-state--save-repo-cache repo repo-data)
        (push (cons repo repo-data) updated-alist)))
    (setq gh-radar-state-data (nreverse updated-alist))
    (setq gh-radar-state-last-error nil)
    (when (and gh-radar-notify-on-new
               (> (+ newly-detected-issues
                     newly-detected-prs
                     newly-detected-discussions)
                  0))
      (let ((msg (format (concat "New activity detected: +%d issues, "
                                 "+%d pull requests, +%d discussions")
                         newly-detected-issues
                         newly-detected-prs
                         newly-detected-discussions)))
        (message "[gh-radar] %s" msg)
        (gh-radar-notify-desktop "GitHub Radar" msg)))
    (run-hook-with-args 'gh-radar-update-hook gh-radar-state-data)
    (force-mode-line-update t)))

(defun gh-radar-state-unread-items ()
  "Return a flat list of all unread items across all monitored repositories."
  (let ((items nil))
    (dolist (entry gh-radar-state-data)
      (let* ((repo (car entry))
             (data (cdr entry))
             (owner (plist-get data :owner))
             (name (plist-get data :name)))
        (dolist (key '(:unread-issues :unread-prs :unread-discussions))
          (dolist (item (plist-get data key))
            (push (append (list :repo repo :owner owner :name name) item)
                  items)))))
    (nreverse items)))

(defun gh-radar-state-dismiss-item (repo type number)
  "Dismiss a single unread item of TYPE with NUMBER in REPO.
TYPE can be `:issue', `:pr', or `:discussion'."
  (when-let* ((entry (assoc repo gh-radar-state-data)))
    (let* ((data (copy-sequence (cdr entry)))
           (pair (pcase type
                   (:issue '(:unread-issues . :new-issues))
                   (:pr '(:unread-prs . :new-pr))
                   (:discussion '(:unread-discussions . :new-discussions)))))
      (when pair
        (let* ((unread-key (car pair))
               (count-key (cdr pair))
               (filtered (cl-remove-if
                          (lambda (x) (= (plist-get x :number) number))
                          (plist-get data unread-key))))
          (setq data (plist-put data unread-key filtered))
          (setq data (plist-put data count-key (length filtered)))
          (setcdr entry data)
          (gh-radar-state--save-repo-cache repo data)
          (run-hook-with-args 'gh-radar-update-hook gh-radar-state-data)
          (force-mode-line-update t))))))

(defun gh-radar-state-clear-target-unread (repo target)
  "Clear unread items for TARGET in REPO while keeping the watermark."
  (when-let* ((entry (assoc repo gh-radar-state-data))
              (norm (gh-radar-normalize-target target))
              (pair (pcase norm
                      (:issues '(:unread-issues . :new-issues))
                      (:pr '(:unread-prs . :new-pr))
                      (:discussions
                       '(:unread-discussions . :new-discussions)))))
    (let ((data (copy-sequence (cdr entry))))
      (setq data (plist-put data (car pair) nil))
      (setq data (plist-put data (cdr pair) 0))
      (setcdr entry data)
      (gh-radar-state--save-repo-cache repo data)
      (run-hook-with-args 'gh-radar-update-hook gh-radar-state-data)
      (force-mode-line-update t))))

(defun gh-radar-state--clear-unread-entry (entry)
  "Clear all unread items in state ENTRY and persist to cache."
  (let* ((repo (car entry))
         (data (copy-sequence (cdr entry))))
    (dolist (pair '((:unread-issues . :new-issues)
                    (:unread-prs . :new-pr)
                    (:unread-discussions . :new-discussions)))
      (setq data (plist-put data (car pair) nil))
      (setq data (plist-put data (cdr pair) 0)))
    (setcdr entry data)
    (gh-radar-state--save-repo-cache repo data)))

(defun gh-radar-state-dismiss-repo (repo)
  "Dismiss all unread items for REPO."
  (when-let* ((entry (assoc repo gh-radar-state-data)))
    (gh-radar-state--clear-unread-entry entry)
    (run-hook-with-args 'gh-radar-update-hook gh-radar-state-data)
    (force-mode-line-update t)))

(defun gh-radar-state-dismiss-all ()
  "Dismiss all unread items across all monitored repositories."
  (dolist (entry gh-radar-state-data)
    (gh-radar-state--clear-unread-entry entry))
  (when gh-radar-state-notifications
    (setq gh-radar-state-notifications
          (plist-put gh-radar-state-notifications :new 0)))
  (run-hook-with-args 'gh-radar-update-hook gh-radar-state-data)
  (force-mode-line-update t))

(defun gh-radar-state-update-notifications (count &optional items)
  "Update `gh-radar-state-notifications` with COUNT and optional ITEMS list."
  (let* ((old-count (or (plist-get gh-radar-state-notifications :count) 0))
         (cur-count (or count 0))
         (new-count (if gh-radar-state-notifications
                        (max 0 (- cur-count old-count))
                      0)))
    (setq gh-radar-state-notifications
          (list :count cur-count
                :new new-count
                :timestamp (current-time)
                :items items))
    (setq gh-radar-state-last-error nil)
    (when (and gh-radar-notify-on-new (> new-count 0))
      (let ((msg (format "New notifications detected: +%d unread" new-count)))
        (message "[gh-radar] %s" msg)
        (gh-radar-notify-desktop "GitHub Notifications" msg)))
    (run-hook-with-args 'gh-radar-update-hook gh-radar-state-data)
    (force-mode-line-update t)))

(defun gh-radar-state-clear ()
  "Reset all cached radar metrics and notifications."
  (setq gh-radar-state-data nil)
  (setq gh-radar-state-notifications nil)
  (setq gh-radar-state-last-error nil)
  (force-mode-line-update t))

(gh-radar-state-load-cache)

(provide 'gh-radar-state)
;;; gh-radar-state.el ends here
