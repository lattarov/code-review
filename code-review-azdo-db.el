;;; code-review-azdo-db.el --- Local cache for the Azure DevOps backend -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Emacs' built-in SQLite, separate from code-review's closql database,
;; whose schema this fork leaves untouched.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'sqlite)

(defvar code-review-db-database-file)

(defgroup code-review-azdo-db nil
  "Local cache of the Azure DevOps backend."
  :group 'code-review)

(defcustom code-review-azdo-db-file nil
  "SQLite file of the Azure DevOps cache.
When nil, \"code-review-azdo.sqlite\" next to
`code-review-db-database-file'."
  :type '(choice (const :tag "Next to code-review's database" nil) file))

(defcustom code-review-azdo-db-keep-loads 30
  "Number of PRs whose last load (API data and diff) the cache keeps.
A PR with a kept load opens at once from it; see
`code-review-azdo-open-from-cache'."
  :type 'natnum)

(defconst code-review-azdo-db-version 4
  "Schema version, stored in SQLite's user_version.")

(defconst code-review-azdo-db--schema
  '((1 "CREATE TABLE IF NOT EXISTS repos (
          key TEXT PRIMARY KEY, local_dir TEXT, repo_id TEXT,
          project_id TEXT, updated INTEGER)"
       "CREATE TABLE IF NOT EXISTS prs (
          repo_key TEXT, id INTEGER, title TEXT, author TEXT,
          source_ref TEXT, target_ref TEXT, draft INTEGER, status TEXT,
          created TEXT, data TEXT, fetched INTEGER,
          PRIMARY KEY (repo_key, id))"
       "CREATE TABLE IF NOT EXISTS identities (
          org TEXT, id TEXT, display_name TEXT, unique_name TEXT,
          is_team INTEGER, project TEXT, updated INTEGER,
          PRIMARY KEY (org, id))"
       "CREATE TABLE IF NOT EXISTS seen (
          repo_key TEXT, pr_id INTEGER, thread_id INTEGER,
          last_updated TEXT, PRIMARY KEY (repo_key, pr_id, thread_id))"
       "CREATE TABLE IF NOT EXISTS fetches (what TEXT PRIMARY KEY, updated INTEGER)")
    (2 "CREATE TABLE IF NOT EXISTS merge_policies (
          repo_key TEXT, ref TEXT, allowed TEXT, protected INTEGER,
          fetched INTEGER, PRIMARY KEY (repo_key, ref))")
    (3 "CREATE TABLE IF NOT EXISTS branch_answers (
          repo_key TEXT, branch TEXT, answer TEXT, updated INTEGER,
          PRIMARY KEY (repo_key, branch))")
    (4 "CREATE TABLE IF NOT EXISTS loads (
          repo_key TEXT, pr_id INTEGER, data TEXT, diff TEXT,
          fetched INTEGER, PRIMARY KEY (repo_key, pr_id))"))
  "Statements upgrading the schema to each version.")

(defvar code-review-azdo-db--connection nil
  "Open connection, as (FILE . DB).")

(defun code-review-azdo-db--file ()
  "File of the cache database."
  (or code-review-azdo-db-file
      (expand-file-name "code-review-azdo.sqlite"
                        (if (bound-and-true-p code-review-db-database-file)
                            (file-name-directory code-review-db-database-file)
                          user-emacs-directory))))

(defun code-review-azdo-db--migrate (db)
  "Bring DB to `code-review-azdo-db-version'."
  (let ((version (caar (sqlite-select db "PRAGMA user_version"))))
    (when (< version code-review-azdo-db-version)
      (with-sqlite-transaction db
        (pcase-dolist (`(,v . ,statements) code-review-azdo-db--schema)
          (when (> v version)
            (dolist (stmt statements) (sqlite-execute db stmt))))
        (sqlite-execute db (format "PRAGMA user_version = %d"
                                   code-review-azdo-db-version))))))

(defun code-review-azdo-db ()
  "Return the open cache database, opening and migrating it if needed."
  (let ((file (code-review-azdo-db--file)))
    (unless (and code-review-azdo-db--connection
                 (equal (car code-review-azdo-db--connection) file)
                 (sqlitep (cdr code-review-azdo-db--connection)))
      (code-review-azdo-db-close)
      (make-directory (file-name-directory file) t)
      (let ((db (sqlite-open file)))
        (code-review-azdo-db--migrate db)
        (setq code-review-azdo-db--connection (cons file db))))
    (cdr code-review-azdo-db--connection)))

(defun code-review-azdo-db-close ()
  "Close the cache database."
  (when-let* ((db (cdr code-review-azdo-db--connection)))
    (ignore-errors (sqlite-close db)))
  (setq code-review-azdo-db--connection nil))

(defun code-review-azdo-db--now ()
  "Current time in seconds."
  (truncate (float-time)))

(defun code-review-azdo-db--print (object)
  "Print OBJECT readably for storage.
JSON would not round-trip: API arrays are parsed as lists, which
`json-serialize' takes for objects."
  (let ((print-length nil) (print-level nil) (print-circle nil))
    (prin1-to-string object)))

(defun code-review-azdo-db--read (string)
  "Read the object STRING was printed from by `code-review-azdo-db--print'."
  (car (read-from-string string)))

;;;; Freshness

(defun code-review-azdo-db-fetched-at (what)
  "Time WHAT was last fetched, in seconds, or nil."
  (caar (sqlite-select (code-review-azdo-db)
                       "SELECT updated FROM fetches WHERE what = ?" (list what))))

(defun code-review-azdo-db-touch (what)
  "Record that WHAT was fetched now."
  (sqlite-execute (code-review-azdo-db)
                  "INSERT OR REPLACE INTO fetches (what, updated) VALUES (?, ?)"
                  (list what (code-review-azdo-db--now))))

(defun code-review-azdo-db-stale-p (what max-age)
  "Non-nil when WHAT was never fetched or more than MAX-AGE seconds ago."
  (let ((at (code-review-azdo-db-fetched-at what)))
    (or (null at) (> (- (code-review-azdo-db--now) at) max-age))))

;;;; Repositories

(defun code-review-azdo-db-repo-dir (key)
  "Local clone directory recorded for repository KEY."
  (caar (sqlite-select (code-review-azdo-db)
                       "SELECT local_dir FROM repos WHERE key = ?" (list key))))

(defun code-review-azdo-db-set-repo-dir (key dir)
  "Record DIR as the local clone of repository KEY; nil forgets it."
  (sqlite-execute (code-review-azdo-db)
                  "INSERT INTO repos (key, local_dir, updated) VALUES (?1, ?2, ?3)
                   ON CONFLICT(key) DO UPDATE SET local_dir = ?2, updated = ?3"
                  (list key dir (code-review-azdo-db--now))))

(defun code-review-azdo-db-set-repo-ids (key repo-id project-id)
  "Record REPO-ID and PROJECT-ID of repository KEY."
  (sqlite-execute (code-review-azdo-db)
                  "INSERT INTO repos (key, repo_id, project_id, updated)
                   VALUES (?1, ?2, ?3, ?4)
                   ON CONFLICT(key) DO UPDATE SET repo_id = ?2, project_id = ?3,
                   updated = ?4"
                  (list key repo-id project-id (code-review-azdo-db--now))))

;;;; Pull requests

(defun code-review-azdo-db--pr-row (key pr now)
  "Row values of PR, a pullRequest alist, in repository KEY at NOW."
  (list key
        (alist-get 'pullRequestId pr)
        (alist-get 'title pr)
        (alist-get 'displayName (alist-get 'createdBy pr))
        (alist-get 'sourceRefName pr)
        (alist-get 'targetRefName pr)
        (if (alist-get 'isDraft pr) 1 0)
        (alist-get 'status pr)
        (alist-get 'creationDate pr)
        (code-review-azdo-db--print pr)
        now))

(defconst code-review-azdo-db--insert-pr
  "INSERT OR REPLACE INTO prs (repo_key, id, title, author, source_ref,
   target_ref, draft, status, created, data, fetched)
   VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)")

(defun code-review-azdo-db-put-prs (key prs)
  "Make PRS the complete list of active pull requests of repository KEY.
Cached PRs of KEY missing from PRS are dropped: they were completed or
abandoned."
  (let ((db (code-review-azdo-db))
        (now (code-review-azdo-db--now)))
    (with-sqlite-transaction db
      (sqlite-execute db "DELETE FROM prs WHERE repo_key = ?" (list key))
      (dolist (pr prs)
        (sqlite-execute db code-review-azdo-db--insert-pr
                        (code-review-azdo-db--pr-row key pr now))))
    (code-review-azdo-db-touch (concat "prs:" key))))

(defun code-review-azdo-db-put-pr (key pr)
  "Update the cached PR of repository KEY: keep it if active, else drop it."
  (if (equal (alist-get 'status pr) "active")
      (sqlite-execute (code-review-azdo-db) code-review-azdo-db--insert-pr
                      (code-review-azdo-db--pr-row key pr (code-review-azdo-db--now)))
    (sqlite-execute (code-review-azdo-db)
                    "DELETE FROM prs WHERE repo_key = ? AND id = ?"
                    (list key (alist-get 'pullRequestId pr)))))

(defun code-review-azdo-db-prs (key &optional source-ref)
  "Cached active pull requests of repository KEY, newest first.
With SOURCE-REF (\"refs/heads/...\"), only those from that branch.
Each PR is the alist returned by the REST API."
  (mapcar (lambda (row) (code-review-azdo-db--read (car row)))
          (if source-ref
              (sqlite-select (code-review-azdo-db)
                             "SELECT data FROM prs WHERE repo_key = ? AND source_ref = ?
                              ORDER BY id DESC" (list key source-ref))
            (sqlite-select (code-review-azdo-db)
                           "SELECT data FROM prs WHERE repo_key = ? ORDER BY id DESC"
                           (list key)))))

;;;; Identities

(defun code-review-azdo-db-put-identities (org identities &optional project)
  "Record IDENTITIES of ORG, a list of identity alists.
Each has `id', `displayName', and optionally `uniqueName' and
`isContainer' (teams and groups), as in the REST API.  PROJECT, when
given, is stored as where the identity was found."
  (let ((db (code-review-azdo-db))
        (now (code-review-azdo-db--now)))
    (with-sqlite-transaction db
      (dolist (i identities)
        (when-let* ((id (alist-get 'id i))
                    (name (alist-get 'displayName i)))
          (sqlite-execute
           db "INSERT INTO identities (org, id, display_name, unique_name, is_team,
                                       project, updated)
               VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7)
               ON CONFLICT(org, id) DO UPDATE SET display_name = ?3,
                 unique_name = coalesce(?4, unique_name), is_team = ?5,
                 project = coalesce(?6, project), updated = ?7"
           (list org (downcase id) name (alist-get 'uniqueName i)
                 (if (alist-get 'isContainer i) 1 0) project now)))))))

(defun code-review-azdo-db-identities (org &optional teams)
  "People of ORG as alists (id display-name unique-name team).
Teams and groups are included when TEAMS is non-nil."
  (mapcar (pcase-lambda (`(,id ,name ,unique ,team))
            `((id . ,id) (display-name . ,name) (unique-name . ,unique)
              (team . ,(eql team 1))))
          (sqlite-select (code-review-azdo-db)
                         (concat "SELECT id, display_name, unique_name, is_team
                                  FROM identities WHERE org = ?"
                                 (unless teams " AND is_team = 0")
                                 " ORDER BY display_name COLLATE NOCASE")
                         (list org))))

(defun code-review-azdo-db-identity-name (org id)
  "Display name of identity ID in ORG, or nil."
  (caar (sqlite-select (code-review-azdo-db)
                       "SELECT display_name FROM identities WHERE org = ? AND id = ?"
                       (list org (downcase id)))))

;;;; Seen threads

(defun code-review-azdo-db-seen (key pr-id)
  "Hash table of thread id to the last activity seen, for PR-ID of KEY."
  (let ((table (make-hash-table)))
    (pcase-dolist (`(,tid ,updated)
                   (sqlite-select (code-review-azdo-db)
                                  "SELECT thread_id, last_updated FROM seen
                                   WHERE repo_key = ? AND pr_id = ?"
                                  (list key pr-id)))
      (puthash tid updated table))
    table))

(defun code-review-azdo-db-mark-seen (key pr-id threads)
  "Record THREADS, a list of (THREAD-ID . LAST-UPDATED), as seen in PR-ID of KEY."
  (let ((db (code-review-azdo-db)))
    (with-sqlite-transaction db
      (pcase-dolist (`(,tid . ,updated) threads)
        (sqlite-execute db "INSERT OR REPLACE INTO seen (repo_key, pr_id, thread_id,
                                                         last_updated)
                            VALUES (?, ?, ?, ?)"
                        (list key pr-id tid updated))))))

;;;; Branch merge policies

(defun code-review-azdo-db-merge-policy (key ref)
  "Cached merge policy of branch REF in repository KEY, or nil.
A plist (:allowed STRATEGIES :protected BOOL :fetched SECONDS)."
  (pcase (car (sqlite-select (code-review-azdo-db)
                             "SELECT allowed, protected, fetched FROM merge_policies
                              WHERE repo_key = ? AND ref = ?"
                             (list key ref)))
    (`(,allowed ,protected ,fetched)
     (list :allowed (code-review-azdo-db--read allowed)
           :protected (eql protected 1)
           :fetched fetched))))

(defun code-review-azdo-db-put-merge-policy (key ref allowed protected)
  "Record the merge policy of branch REF in repository KEY.
ALLOWED are the strategies its policies allow; PROTECTED means it has
policies at all."
  (sqlite-execute (code-review-azdo-db)
                  "INSERT OR REPLACE INTO merge_policies
                   (repo_key, ref, allowed, protected, fetched) VALUES (?, ?, ?, ?, ?)"
                  (list key ref (code-review-azdo-db--print allowed)
                        (if protected 1 0) (code-review-azdo-db--now))))

;;;; Last loads of PRs

(defun code-review-azdo-db-put-load (key pr-id data diff)
  "Store DATA, the fetched API resources of PR-ID of KEY, and its DIFF.
Only the `code-review-azdo-db-keep-loads' newest loads are kept."
  (let ((db (code-review-azdo-db)))
    (with-sqlite-transaction db
      (sqlite-execute db "INSERT OR REPLACE INTO loads (repo_key, pr_id, data, diff, fetched)
                          VALUES (?, ?, ?, ?, ?)"
                      (list key pr-id (code-review-azdo-db--print data) diff
                            (code-review-azdo-db--now)))
      (sqlite-execute db "DELETE FROM loads WHERE rowid NOT IN
                            (SELECT rowid FROM loads ORDER BY fetched DESC, rowid DESC
                             LIMIT ?)"
                      (list code-review-azdo-db-keep-loads)))))

(defun code-review-azdo-db-load (key pr-id)
  "Last load of PR-ID of KEY, as (DATA . DIFF), or nil."
  (pcase (car (sqlite-select (code-review-azdo-db)
                             "SELECT data, diff FROM loads WHERE repo_key = ? AND pr_id = ?"
                             (list key pr-id)))
    (`(,data ,diff) (cons (code-review-azdo-db--read data) diff))))

;;;; Cleanup of closed PRs

(defun code-review-azdo-db-forget-pr (key pr-id &optional source-ref target-ref)
  "Delete what is cached about PR-ID of repository KEY.
That is its active-list row, its last load and its seen threads, and
the cached merge policies of SOURCE-REF and TARGET-REF
\(\"refs/heads/...\") unless another cached PR of KEY still uses that
branch."
  (let ((db (code-review-azdo-db)))
    (with-sqlite-transaction db
      (sqlite-execute db "DELETE FROM prs WHERE repo_key = ? AND id = ?"
                      (list key pr-id))
      (sqlite-execute db "DELETE FROM seen WHERE repo_key = ? AND pr_id = ?"
                      (list key pr-id))
      (sqlite-execute db "DELETE FROM loads WHERE repo_key = ? AND pr_id = ?"
                      (list key pr-id))
      (dolist (ref (delete-dups (delq nil (list source-ref target-ref))))
        (unless (sqlite-select db "SELECT 1 FROM prs WHERE repo_key = ?1
                                   AND (source_ref = ?2 OR target_ref = ?2) LIMIT 1"
                               (list key ref))
          (sqlite-execute db "DELETE FROM merge_policies WHERE repo_key = ? AND ref = ?"
                          (list key ref)))))))

(defun code-review-azdo-db-branch-answer (key branch)
  "Remembered answer about deleting local BRANCH of repository KEY, or nil."
  (caar (sqlite-select (code-review-azdo-db)
                       "SELECT answer FROM branch_answers
                        WHERE repo_key = ? AND branch = ?" (list key branch))))

(defun code-review-azdo-db-set-branch-answer (key branch answer)
  "Remember ANSWER (a string, e.g. \"no\") about deleting local BRANCH of KEY."
  (sqlite-execute (code-review-azdo-db)
                  "INSERT OR REPLACE INTO branch_answers (repo_key, branch, answer, updated)
                   VALUES (?, ?, ?, ?)"
                  (list key branch answer (code-review-azdo-db--now))))

(provide 'code-review-azdo-db)
;;; code-review-azdo-db.el ends here
