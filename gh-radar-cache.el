;;; gh-radar-cache.el --- Persistent disk cache -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Szymon Wilczek
;; Author: Szymon Wilczek <swilczek.lx@gmail.com>
;; License: GPL-3.0-or-later

;;; Commentary:
;; Disk persistence for repository configurations, tracking settings,
;; seen watermarks, and unread activity across sessions.

;;; Code:

(require 'cl-lib)
(require 'gh-radar-config)

(defcustom gh-radar-cache-file (locate-user-emacs-file "gh-radar-cache.eld")
  "File path for storing persistent configuration and unread activity."
  :type 'file
  :group 'gh-radar)

(defvar gh-radar-cache--data nil
  "In-memory representation of persisted cache and configuration.")

(defun gh-radar-cache--normalize (raw)
  "Normalize RAW loaded data into standard plist format."
  (cond
   ((null raw)
    (list :version 1 :settings nil :repos nil :items nil))
   ((and (consp raw) (keywordp (car raw)))
    raw)
   ((consp raw)
    (list :version 1 :settings nil :repos nil :items raw))
   (t
    (list :version 1 :settings nil :repos nil :items nil))))

(defun gh-radar-cache-load ()
  "Load persisted radar configuration and state from `gh-radar-cache-file`.
Returns the normalized cache plist."
  (if (and gh-radar-cache-file (file-exists-p gh-radar-cache-file))
      (condition-case err
          (with-temp-buffer
            (insert-file-contents gh-radar-cache-file)
            (goto-char (point-min))
            (setq gh-radar-cache--data
                  (gh-radar-cache--normalize (read (current-buffer)))))
        (error
         (message "[gh-radar] Failed to read cache file: %s" err)
         (setq gh-radar-cache--data (gh-radar-cache--normalize nil))))
    (setq gh-radar-cache--data (gh-radar-cache--normalize nil)))
  gh-radar-cache--data)

(defun gh-radar-cache--get-data ()
  "Return active cache data, loading from disk if not yet loaded."
  (unless gh-radar-cache--data
    (gh-radar-cache-load))
  gh-radar-cache--data)

(defun gh-radar-cache-save (&optional data)
  "Save DATA (or current cache data) to `gh-radar-cache-file`."
  (when data
    (setq gh-radar-cache--data data))
  (let ((payload (gh-radar-cache--get-data)))
    (when gh-radar-cache-file
      (condition-case err
          (let ((dir (file-name-directory gh-radar-cache-file)))
            (when (and dir (not (file-directory-p dir)))
              (make-directory dir t))
            (with-temp-file gh-radar-cache-file
              (insert
               (concat ";; gh-radar persistent configuration & cache"
                       " -*- lisp-data -*-\n"))
              (prin1 payload (current-buffer))
              (insert "\n")))
        (error
         (message "[gh-radar] Failed to write cache file: %s" err))))))

(defun gh-radar-cache-get-repos ()
  "Return configured repositories list from cache."
  (plist-get (gh-radar-cache--get-data) :repos))

(defun gh-radar-cache-active-repos ()
  "Return active repository list, preferring `gh-radar-repos' over cache."
  (or (bound-and-true-p gh-radar-repos)
      (gh-radar-cache-get-repos)))

(defun gh-radar-cache-set-repos (repos)
  "Set configured REPOS list in cache and persist to disk."
  (let ((data (gh-radar-cache--get-data)))
    (setq gh-radar-cache--data (plist-put data :repos repos))
    (when (boundp 'gh-radar-repos)
      (setq gh-radar-repos repos))
    (gh-radar-cache-save)))

(defun gh-radar-cache-add-repo (repo-name &optional targets)
  "Add or update REPO-NAME with TARGETS in cache."
  (let* ((repos (copy-sequence (gh-radar-cache-active-repos)))
         (existing (assoc repo-name repos))
         (tgs (or targets '("issues" "pr" "discussions"))))
    (if existing
        (setcdr existing tgs)
      (setq repos (append repos (list (cons repo-name tgs)))))
    (gh-radar-cache-set-repos repos)))

(defun gh-radar-cache-remove-repo (repo-name)
  "Remove REPO-NAME from configured repositories and cached items."
  (let* ((repos (cl-remove-if (lambda (r) (string= (car r) repo-name))
                              (gh-radar-cache-active-repos)))
         (items (cl-remove-if (lambda (i) (string= (car i) repo-name))
                              (plist-get (gh-radar-cache--get-data) :items)))
         (data (gh-radar-cache--get-data)))
    (setq data (plist-put data :repos repos))
    (setq data (plist-put data :items items))
    (setq gh-radar-cache--data data)
    (when (boundp 'gh-radar-repos)
      (setq gh-radar-repos repos))
    (gh-radar-cache-save)))

(defun gh-radar-cache--target-string (norm)
  "Return canonical cache string for normalized target NORM."
  (pcase norm
    (:issues "issues")
    (:pr "pr")
    (:discussions "discussions")))

(defun gh-radar-cache-toggle-target (repo-name target)
  "Toggle TARGET (\"issues\", \"pr\", or \"discussions\") for REPO-NAME."
  (let* ((repos (copy-sequence (gh-radar-cache-active-repos)))
         (entry (assoc repo-name repos))
         (norm (gh-radar-normalize-target target)))
    (when (and entry norm (not (eq norm :none)))
      (let* ((active (gh-radar-repo-targets (cdr entry)))
             (new-norms (if (memq norm active)
                            (delq norm (copy-sequence active))
                          (append active (list norm))))
             (new-targets (if new-norms
                              (mapcar #'gh-radar-cache--target-string
                                      new-norms)
                            '("none"))))
        (setcdr entry new-targets)
        (gh-radar-cache-set-repos repos)))))

(defun gh-radar-cache-get-setting (key &optional default)
  "Return value for setting KEY from cache, or DEFAULT if absent."
  (let ((settings (plist-get (gh-radar-cache--get-data) :settings)))
    (if (and settings (plist-member settings key))
        (plist-get settings key)
      default)))

(defun gh-radar-cache-set-setting (key val)
  "Store setting KEY with VAL in cache and persist to disk."
  (let* ((data (gh-radar-cache--get-data))
         (settings (copy-sequence (or (plist-get data :settings) nil))))
    (setq settings (plist-put settings key val))
    (setq data (plist-put data :settings settings))
    (setq gh-radar-cache--data data)
    (when (and (eq key :track-notifications)
               (boundp 'gh-radar-track-notifications))
      (setq gh-radar-track-notifications val))
    (when (and (eq key :count-display) (boundp 'gh-radar-count-display))
      (setq gh-radar-count-display val))
    (when (and (eq key :bell-modeline) (boundp 'gh-radar-bell-modeline))
      (setq gh-radar-bell-modeline val))
    (when (and (eq key :hide-zero-counts) (boundp 'gh-radar-hide-zero-counts))
      (setq gh-radar-hide-zero-counts val))
    (when (and (eq key :icons) (boundp 'gh-radar-icons))
      (dolist (entry val)
        (let ((existing (assq (car entry) gh-radar-icons)))
          (if existing
              (setcdr existing (cdr entry))
            (push entry gh-radar-icons)))))
    (gh-radar-cache-save)))

(defun gh-radar-cache-set-icon (type name)
  "Set icon NAME for TYPE in cache and save."
  (let* ((type-sym (if (keywordp type)
                       (intern (substring (symbol-name type) 1))
                     type))
         (icons (copy-sequence (gh-radar-cache-get-setting :icons nil)))
         (existing (assq type-sym icons)))
    (if existing
        (setcdr existing name)
      (push (cons type-sym name) icons))
    (gh-radar-cache-set-setting :icons icons)))

(defun gh-radar-cache-get (repo)
  "Retrieve cached item metrics plist for REPO (\"owner/name\")."
  (let ((items (plist-get (gh-radar-cache--get-data) :items)))
    (cdr (assoc repo items))))

(defun gh-radar-cache-put (repo plist)
  "Store PLIST for REPO in cached items and persist to disk."
  (let* ((data (gh-radar-cache--get-data))
         (items (copy-sequence (or (plist-get data :items) nil)))
         (existing (assoc repo items)))
    (if existing
        (setcdr existing plist)
      (setq items (cons (cons repo plist) items)))
    (setq data (plist-put data :items items))
    (setq gh-radar-cache--data data)
    (gh-radar-cache-save)))

(provide 'gh-radar-cache)
;;; gh-radar-cache.el ends here
