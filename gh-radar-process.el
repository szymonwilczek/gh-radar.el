;;; gh-radar-process.el --- Asynchronous gh CLI -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Szymon Wilczek
;; Author: Szymon Wilczek <swilczek.lx@gmail.com>
;; License: GPL-3.0-or-later

;;; Commentary:
;; Subprocess management for invoking GitHub CLI asynchronously.

;;; Code:

(require 'json)
(require 'seq)
(require 'subr-x)
(require 'gh-radar-config)
(require 'gh-radar-query)
(require 'gh-radar-state)

(defvar gh-radar-process--current nil
  "Current active gh-radar repository process instance.")

(defvar gh-radar--start-time nil
  "Time when `gh-radar-mode' was enabled, used for grace period calculation.")

(defvar gh-radar-process--grace-timer nil
  "Timer for retrying fetch after a transient error during grace period.")

(defun gh-radar-process--in-grace-period-p (&optional time)
  "Return non-nil if TIME falls within the startup grace period.
TIME defaults to the current time."
  (and gh-radar-startup-grace-period
       (> gh-radar-startup-grace-period 0)
       gh-radar--start-time
       (< (float-time (time-subtract (or time (current-time))
                                     gh-radar--start-time))
          gh-radar-startup-grace-period)))

(defun gh-radar-process-cancel-grace-timer ()
  "Cancel active grace period retry timer if running."
  (when (and gh-radar-process--grace-timer
             (timerp gh-radar-process--grace-timer))
    (cancel-timer gh-radar-process--grace-timer)
    (setq gh-radar-process--grace-timer nil)))

(defun gh-radar-process--schedule-grace-retry ()
  "Schedule a quiet retry after a transient error during startup."
  (unless (and gh-radar-process--grace-timer
               (timerp gh-radar-process--grace-timer))
    (setq gh-radar-process--grace-timer
          (run-with-timer 5 nil
                          (lambda ()
                            (setq gh-radar-process--grace-timer nil)
                            (when gh-radar--start-time
                              (gh-radar-process-fetch nil t)))))))

(defun gh-radar-process--extract-nodes (connection type)
  "Extract item node plists from CONNECTION hash-table for TYPE.
TYPE is `:issue', `:pr', or `:discussion'."
  (when (hash-table-p connection)
    (let* ((nodes (gethash "nodes" connection))
           (node-list (if (vectorp nodes) (append nodes nil) nodes)))
      (delq nil
            (mapcar
             (lambda (node)
               (when (hash-table-p node)
                 (let* ((author (gethash "author" node))
                        (author-login (when (hash-table-p author)
                                        (gethash "login" author))))
                   (list :number (gethash "number" node)
                         :title (gethash "title" node)
                         :url (gethash "url" node)
                         :created-at (gethash "createdAt" node)
                         :author (or author-login "ghost")
                         :type type))))
             node-list)))))

(defun gh-radar-process--parse-connection (repo-node field type)
  "Parse GraphQL connection FIELD of TYPE from REPO-NODE hash-table.
Returns plist (:count INT-OR-NIL :has-more BOOL :recent LIST)."
  (let* ((conn (gethash field repo-node))
         (cnt (when (hash-table-p conn) (gethash "totalCount" conn)))
         (pi (when (hash-table-p conn) (gethash "pageInfo" conn)))
         (has-more (when (hash-table-p pi)
                     (eq (gethash "hasNextPage" pi) t)))
         (recent (gh-radar-process--extract-nodes conn type)))
    (list :count cnt :has-more has-more :recent recent)))

(defun gh-radar-process--parse-response (raw-json alias-map)
  "Parse RAW-JSON string from GraphQL response using ALIAS-MAP.
Returns a list of repository metric plists."
  (condition-case err
      (let* ((parsed (if (fboundp 'json-parse-string)
                         (json-parse-string raw-json :object-type 'hash-table)
                       (let ((json-object-type 'hash-table))
                         (json-read-from-string raw-json))))
             (data (when (hash-table-p parsed) (gethash "data" parsed)))
             (errors (when (hash-table-p parsed) (gethash "errors" parsed)))
             (records nil))
        (when errors
          (let ((err-msgs
                 (mapconcat
                  (lambda (e)
                    (if (hash-table-p e)
                        (or (gethash "message" e) "Unknown GraphQL error")
                      (format "%s" e)))
                  (if (vectorp errors) (append errors nil) errors)
                  "; ")))
            (message "[gh-radar] GraphQL error: %s" err-msgs)))
        (when (hash-table-p data)
          (dolist (mapping alias-map)
            (let* ((alias (car mapping))
                   (meta (cdr mapping))
                   (node (gethash alias data)))
              (when (hash-table-p node)
                (let* ((issues (gh-radar-process--parse-connection
                                node "issues" :issue))
                       (prs (gh-radar-process--parse-connection
                             node "pullRequests" :pr))
                       (discussions (gh-radar-process--parse-connection
                                     node "discussions" :discussion))
                       (has-more-issues (plist-get issues :has-more))
                       (has-more-pr (plist-get prs :has-more))
                       (has-more-disc (plist-get discussions :has-more)))
                  (push (list :repo (plist-get meta :repo)
                              :owner (plist-get meta :owner)
                              :name (plist-get meta :name)
                              :issues (plist-get issues :count)
                              :pr (plist-get prs :count)
                              :discussions (plist-get discussions :count)
                              :has-more-issues has-more-issues
                              :has-more-prs has-more-pr
                              :has-more-discussions has-more-disc
                              :has-more (or has-more-issues
                                            has-more-pr
                                            has-more-disc)
                              :recent-issues (plist-get issues :recent)
                              :recent-prs (plist-get prs :recent)
                              :recent-discussions
                              (plist-get discussions :recent))
                        records))))))
        (nreverse records))
    (error
     (message "[gh-radar] Failed to parse API response: %s" err)
     nil)))

(defun gh-radar-process-fetch-repos (&optional callback force)
  "Trigger asynchronous GraphQL fetch for `gh-radar-repos'.
If FORCE is non-nil, cancel active subprocess before fetching.
Otherwise, if a query is already running, skip starting a redundant one.
Calls optional CALLBACK with updated state data on completion."
  (if (and gh-radar-process--current
           (process-live-p gh-radar-process--current))
      (if force
          (progn
            (process-put gh-radar-process--current :cancelled t)
            (delete-process gh-radar-process--current))
        (when callback (funcall callback gh-radar-state-data)))
    nil)
  (unless (and gh-radar-process--current
               (process-live-p gh-radar-process--current))
    (if-let* ((repos (if (fboundp 'gh-radar-cache-active-repos)
                         (gh-radar-cache-active-repos)
                       gh-radar-repos))
              (built (gh-radar-query-build repos)))
        (let* ((default-directory (expand-file-name "~/"))
               (query-str (car built))
               (alias-map (cdr built))
               (stdout-buf (generate-new-buffer " *gh-radar-output*"))
               (stderr-buf (generate-new-buffer " *gh-radar-stderr*"))
               (host-args (when (and gh-radar-github-host
                                     (not (string-empty-p
                                           gh-radar-github-host))
                                     (not (equal gh-radar-github-host
                                                 "github.com")))
                            (list "--hostname" gh-radar-github-host)))
               (cmd (append (list gh-radar-gh-executable "api")
                            host-args
                            (list "graphql"
                                  "-f" (concat "query=" query-str))))
               (process-environment
                (append (list "NO_COLOR=1" "CLICOLOR=0"
                              (format "GH_HOST=%s"
                                      (or gh-radar-github-host "github.com")))
                        process-environment)))
          (setq gh-radar-process--current
                (make-process
                 :name "gh-radar"
                 :buffer stdout-buf
                 :stderr stderr-buf
                 :connection-type 'pipe
                 :command cmd
                 :noquery t
                 :sentinel
                 (lambda (proc event)
                   (when (memq (process-status proc) '(exit signal))
                     (let* ((status (process-exit-status proc))
                            (cancelled (or (process-get proc :cancelled)
                                           (memq status '(9 15)))))
                       (cond
                        ((zerop status)
                         (with-current-buffer (process-buffer proc)
                           (let* ((output (buffer-string))
                                  (records
                                   (gh-radar-process--parse-response
                                    output alias-map)))
                             (when records
                               (gh-radar-state-clear-error)
                               (gh-radar-state-update records))
                             (when callback
                               (funcall callback gh-radar-state-data))))
                         (when (buffer-live-p (process-buffer proc))
                           (kill-buffer (process-buffer proc)))
                         (when (buffer-live-p stderr-buf)
                           (kill-buffer stderr-buf)))
                        (cancelled
                         ;; subprocess was cancelled or terminated
                         (when callback (funcall callback nil)))
                        ((gh-radar-process--in-grace-period-p
                          (process-get proc :started))
                         (gh-radar-process--schedule-grace-retry)
                         (when callback (funcall callback nil)))
                        (t
                         (let ((err-msg
                                (when (buffer-live-p stderr-buf)
                                  (with-current-buffer stderr-buf
                                    (string-trim (buffer-string))))))
                           (gh-radar-state-set-error
                            (or (and err-msg (not (string-empty-p err-msg))
                                     err-msg)
                                (format "gh api failed (code %d)" status)))
                           (message
                            "[gh-radar] gh api failed (code %d): %s %s"
                            status (string-trim event) (or err-msg "")))
                         (when callback (funcall callback nil))))
                       (setq gh-radar-process--current nil))))))
          (process-put gh-radar-process--current :started (current-time)))
      (when callback (funcall callback nil)))))

(defvar gh-radar-process--notifications nil
  "Current active gh-radar notifications process instance.")

(defun gh-radar-process-fetch-notifications (&optional callback force)
  "Trigger asynchronous fetch for GitHub unread notifications.
If FORCE is non-nil, cancel active subprocess before fetching.
Otherwise, if a fetch is already running, skip starting a redundant one.
Calls optional CALLBACK with updated notification state on success."
  (if (and gh-radar-process--notifications
           (process-live-p gh-radar-process--notifications))
      (if force
          (progn
            (process-put gh-radar-process--notifications :cancelled t)
            (delete-process gh-radar-process--notifications))
        (when callback
          (funcall callback gh-radar-state-notifications)))
    nil)
  (unless (and gh-radar-process--notifications
               (process-live-p gh-radar-process--notifications))
    (let* ((default-directory (expand-file-name "~/"))
           (stdout-buf (generate-new-buffer " *gh-radar-notifications*"))
           (stderr-buf (generate-new-buffer " *gh-radar-notifications-err*"))
           (host-args (when (and gh-radar-github-host
                                 (not (string-empty-p gh-radar-github-host))
                                 (not (equal gh-radar-github-host
                                             "github.com")))
                        (list "--hostname" gh-radar-github-host)))
           (cmd (append (list gh-radar-gh-executable "api")
                        host-args
                        (list "notifications")))
           (process-environment
            (append (list "NO_COLOR=1" "CLICOLOR=0"
                          (format "GH_HOST=%s"
                                  (or gh-radar-github-host "github.com")))
                    process-environment)))
      (setq gh-radar-process--notifications
            (make-process
             :name "gh-radar-notifications"
             :buffer stdout-buf
             :stderr stderr-buf
             :connection-type 'pipe
             :command cmd
             :noquery t
             :sentinel
             (lambda (proc event)
               (when (memq (process-status proc) '(exit signal))
                 (let* ((status (process-exit-status proc))
                        (cancelled (or (process-get proc :cancelled)
                                       (memq status '(9 15)))))
                   (cond
                    ((zerop status)
                     (with-current-buffer (process-buffer proc)
                       (let* ((raw (buffer-string))
                              (items
                               (condition-case _
                                   (if (fboundp 'json-parse-string)
                                       (json-parse-string
                                        raw :array-type 'list)
                                     (let ((json-array-type 'list))
                                       (json-read-from-string raw)))
                                 (error nil)))
                              (count (if (listp items) (length items) 0)))
                         (gh-radar-state-update-notifications count items)
                         (when callback
                           (funcall callback gh-radar-state-notifications))))
                     (when (buffer-live-p (process-buffer proc))
                       (kill-buffer (process-buffer proc)))
                     (when (buffer-live-p stderr-buf)
                       (kill-buffer stderr-buf)))
                    (cancelled
                     ;; subprocess was cancelled or terminated
                     (when callback (funcall callback nil)))
                    ((gh-radar-process--in-grace-period-p
                      (process-get proc :started))
                     (gh-radar-process--schedule-grace-retry)
                     (when callback (funcall callback nil)))
                    (t
                     (let ((err-msg
                            (when (buffer-live-p stderr-buf)
                              (with-current-buffer stderr-buf
                                (string-trim (buffer-string))))))
                       (gh-radar-state-set-error
                        (or (and err-msg (not (string-empty-p err-msg))
                                 err-msg)
                            (format "notifications fetch failed (code %d)"
                                    status)))
                       (message
                        "[gh-radar] notifications fetch failed (code %d): %s %s"
                        status (string-trim event) (or err-msg "")))
                     (when callback (funcall callback nil))))
                   (setq gh-radar-process--notifications nil))))))
      (process-put gh-radar-process--notifications
                   :started (current-time)))))

(defun gh-radar-process-fetch (&optional callback force)
  "Trigger asynchronous fetch for repository metrics and notifications.
If FORCE is non-nil, cancel active subprocesses and fetch anew.
Calls optional CALLBACK with state data when all fetches complete."
  (let* ((pending 0)
         (on-complete (lambda (&rest _)
                        (setq pending (1- pending))
                        (when (and (<= pending 0) callback)
                          (funcall callback gh-radar-state-data)))))
    (when gh-radar-track-notifications
      (setq pending (1+ pending))
      (gh-radar-process-fetch-notifications on-complete force))
    (when (if (fboundp 'gh-radar-cache-active-repos)
              (gh-radar-cache-active-repos)
            gh-radar-repos)
      (setq pending (1+ pending))
      (gh-radar-process-fetch-repos on-complete force))
    (when (and (zerop pending) callback)
      (funcall callback gh-radar-state-data))))

(provide 'gh-radar-process)
;;; gh-radar-process.el ends here
