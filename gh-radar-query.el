;;; gh-radar-query.el --- GraphQL query generator -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Szymon Wilczek
;; Author: Szymon Wilczek <swilczek.lx@gmail.com>
;; License: GPL-3.0-or-later

;;; Commentary:
;; Parses user repository configurations and generates unified GraphQL queries.

;;; Code:

(require 'subr-x)
(require 'gh-radar-config)

(defun gh-radar-query--parse-target (target)
  "Normalize TARGET string or symbol into :issues, :pr, or :discussions."
  (let ((norm (gh-radar-normalize-target target)))
    (unless (eq norm :none)
      norm)))

(defun gh-radar-query--parse-repo-entry (entry)
  "Parse ENTRY into (OWNER NAME TARGETS-LIST)."
  (let* ((repo-spec (car entry))
         (parts (split-string (string-trim repo-spec) "/")))
    (when (and (= (length parts) 2)
               (not (string-empty-p (car parts)))
               (not (string-empty-p (cadr parts))))
      (list (car parts) (cadr parts)
            (gh-radar-repo-targets (cdr entry))))))

(defcustom gh-radar-recent-items-limit 10
  "Number of recent issues, PRs, and discussions to fetch per repository."
  :type 'integer
  :group 'gh-radar)

(defun gh-radar-query--connection-field (field limit)
  "Build a GraphQL connection sub-query for FIELD with LIMIT."
  (format (concat "%s(states: OPEN, first: %d, "
                  "orderBy: {field: CREATED_AT, direction: DESC}) "
                  "{ totalCount pageInfo { hasNextPage } "
                  "nodes { number title url createdAt "
                  "author { login } } }")
          field limit))

(defun gh-radar-query-build (repos)
  "Generate a consolidated GraphQL query string and alias map for REPOS list.
Returns a cons cell (QUERY-STRING . ALIAS-MAP)."
  (let ((fields nil)
        (alias-map nil)
        (limit (max 1 (or gh-radar-recent-items-limit 10)))
        (index 0))
    (dolist (entry repos)
      (when-let* ((parsed (gh-radar-query--parse-repo-entry entry)))
        (let* ((owner (nth 0 parsed))
               (name (nth 1 parsed))
               (targets (nth 2 parsed))
               (alias (format "repo_%d" index))
               (parts nil))
          (when (memq :issues targets)
            (push (gh-radar-query--connection-field "issues" limit) parts))
          (when (memq :pr targets)
            (push (gh-radar-query--connection-field "pullRequests" limit)
                  parts))
          (when (memq :discussions targets)
            (push (gh-radar-query--connection-field "discussions" limit)
                  parts))
          (when parts
            (push (format "%s: repository(owner: \"%s\", name: \"%s\") { %s }"
                          alias owner name (string-join (nreverse parts) " "))
                  fields)
            (push (cons alias
                        (list :owner owner
                              :name name
                              :repo (format "%s/%s" owner name)
                              :targets targets))
                  alias-map)
            (setq index (1+ index))))))
    (when fields
      (cons (format "query { %s }" (string-join (nreverse fields) " "))
            (nreverse alias-map)))))

(provide 'gh-radar-query)
;;; gh-radar-query.el ends here
