;;; code-review-azdo-db-test.el --- Specs of the Azure DevOps cache -*- lexical-binding: t; -*-

;;; Code:

(require 'buttercup)
(require 'code-review-azdo-db)

(defmacro code-review-azdo-db-test--with-db (&rest body)
  "Run BODY with the cache in a fresh temporary file."
  (declare (indent 0))
  `(let* ((dir (make-temp-file "code-review-azdo-db" t))
          (code-review-azdo-db-file (expand-file-name "cache.sqlite" dir)))
     (unwind-protect (progn ,@body)
       (code-review-azdo-db-close)
       (delete-directory dir t))))

(defun code-review-azdo-db-test--pr (id &rest props)
  "A pullRequest alist with ID and PROPS (an alist)."
  (append props
          `((pullRequestId . ,id) (title . ,(format "PR %s" id)) (status . "active")
            (isDraft) (createdBy (displayName . "Ann") (id . "A1"))
            (sourceRefName . ,(format "refs/heads/b%s" id))
            (targetRefName . "refs/heads/main")
            (reviewers ((id . "R1") (vote . 0)) ((id . "R2") (vote . 10)))
            (creationDate . "2026-12-01T00:00:00Z"))))

(describe "The Azure DevOps cache"
  (it "creates the schema and records its version"
    (code-review-azdo-db-test--with-db
      (let ((db (code-review-azdo-db)))
        (expect (caar (sqlite-select db "PRAGMA user_version"))
                :to-equal code-review-azdo-db-version)
        (expect (mapcar #'car (sqlite-select db "SELECT name FROM sqlite_master
                                                 WHERE type = 'table' ORDER BY name"))
                :to-equal '("branch_answers" "fetches" "identities" "loads" "merge_policies" "prs"
                  "repos" "seen")))))

  (it "migrates a version 1 cache, keeping its data"
    (code-review-azdo-db-test--with-db
      ;; a cache as the first release created it
      (let ((db (sqlite-open code-review-azdo-db-file)))
        (dolist (stmt (cdr (assq 1 code-review-azdo-db--schema)))
          (sqlite-execute db stmt))
        (sqlite-execute db "PRAGMA user_version = 1")
        (sqlite-execute db "INSERT INTO repos (key, local_dir) VALUES ('o/p/r', '/src/r/')")
        (sqlite-close db))
      (expect (code-review-azdo-db-repo-dir "o/p/r") :to-equal "/src/r/")
      (expect (caar (sqlite-select (code-review-azdo-db) "PRAGMA user_version"))
              :to-equal code-review-azdo-db-version)
      (code-review-azdo-db-put-merge-policy "o/p/r" "refs/heads/main" '("squash") t)
      (let ((cached (code-review-azdo-db-merge-policy "o/p/r" "refs/heads/main")))
        (expect (plist-get cached :allowed) :to-equal '("squash"))
        (expect (plist-get cached :protected) :to-be t)
        (expect (plist-get cached :fetched) :to-be-truthy))
      (expect (code-review-azdo-db-merge-policy "o/p/r" "refs/heads/dev") :to-be nil)))

  (it "keeps data across closing and reopening the file"
    (code-review-azdo-db-test--with-db
      (code-review-azdo-db-set-repo-dir "o/p/r" "/src/r/")
      (code-review-azdo-db-close)
      (expect (code-review-azdo-db-repo-dir "o/p/r") :to-equal "/src/r/")))

  (it "keeps repo ids and local directory independently"
    (code-review-azdo-db-test--with-db
      (code-review-azdo-db-set-repo-ids "o/p/r" "RID" "PID")
      (code-review-azdo-db-set-repo-dir "o/p/r" "/src/r/")
      (code-review-azdo-db-set-repo-ids "o/p/r" "RID2" "PID")
      (expect (code-review-azdo-db-repo-dir "o/p/r") :to-equal "/src/r/")
      (expect (sqlite-select (code-review-azdo-db) "SELECT repo_id FROM repos")
              :to-equal '(("RID2")))))

  (it "stores PR lists, newest first, and round-trips the API data"
    (code-review-azdo-db-test--with-db
      (code-review-azdo-db-put-prs "o/p/r" (list (code-review-azdo-db-test--pr 1)
                                                 (code-review-azdo-db-test--pr 3)))
      (let ((prs (code-review-azdo-db-prs "o/p/r")))
        (expect (mapcar (lambda (p) (alist-get 'pullRequestId p)) prs) :to-equal '(3 1))
        (expect (car prs) :to-equal (code-review-azdo-db-test--pr 3)))
      (expect (code-review-azdo-db-prs "o/p/other") :to-be nil)))

  (it "drops PRs that vanished from a new list"
    (code-review-azdo-db-test--with-db
      (code-review-azdo-db-put-prs "o/p/r" (list (code-review-azdo-db-test--pr 1)
                                                 (code-review-azdo-db-test--pr 2)))
      (code-review-azdo-db-put-prs "o/p/r" (list (code-review-azdo-db-test--pr 2)))
      (expect (mapcar (lambda (p) (alist-get 'pullRequestId p))
                      (code-review-azdo-db-prs "o/p/r"))
              :to-equal '(2))))

  (it "filters PRs by source branch"
    (code-review-azdo-db-test--with-db
      (code-review-azdo-db-put-prs "o/p/r" (list (code-review-azdo-db-test--pr 1)
                                                 (code-review-azdo-db-test--pr 2)))
      (expect (mapcar (lambda (p) (alist-get 'pullRequestId p))
                      (code-review-azdo-db-prs "o/p/r" "refs/heads/b2"))
              :to-equal '(2))))

  (it "updates one PR, dropping it once it is no longer active"
    (code-review-azdo-db-test--with-db
      (code-review-azdo-db-put-pr "o/p/r" (code-review-azdo-db-test--pr 5 '(title . "new")))
      (expect (alist-get 'title (car (code-review-azdo-db-prs "o/p/r"))) :to-equal "new")
      (code-review-azdo-db-put-pr "o/p/r" (code-review-azdo-db-test--pr 5 '(status . "completed")))
      (expect (code-review-azdo-db-prs "o/p/r") :to-be nil)))

  (it "records when lists were fetched"
    (code-review-azdo-db-test--with-db
      (expect (code-review-azdo-db-stale-p "prs:o/p/r" 60) :to-be-truthy)
      (code-review-azdo-db-put-prs "o/p/r" nil)
      (expect (code-review-azdo-db-stale-p "prs:o/p/r" 60) :to-be nil)
      (expect (code-review-azdo-db-stale-p "prs:o/p/r" -1) :to-be-truthy)))

  (it "stores people and teams, case-insensitively by id"
    (code-review-azdo-db-test--with-db
      (code-review-azdo-db-put-identities
       "o" '(((id . "ABC") (displayName . "Zoe") (uniqueName . "zoe@x"))
             ((id . "def") (displayName . "ann"))
             ((id . "T1") (displayName . "Core team") (isContainer . t))
             ((displayName . "no id"))))
      ;; a later sighting without uniqueName keeps the known one
      (code-review-azdo-db-put-identities "o" '(((id . "abc") (displayName . "Zoe Z"))) "p")
      (expect (mapcar (lambda (i) (alist-get 'display-name i))
                      (code-review-azdo-db-identities "o"))
              :to-equal '("ann" "Zoe Z"))
      (expect (alist-get 'unique-name (cadr (code-review-azdo-db-identities "o")))
              :to-equal "zoe@x")
      (expect (length (code-review-azdo-db-identities "o" t)) :to-equal 3)
      (expect (code-review-azdo-db-identity-name "o" "ABC") :to-equal "Zoe Z")
      (expect (code-review-azdo-db-identity-name "other" "abc") :to-be nil)))

  (it "remembers the last activity seen on each thread"
    (code-review-azdo-db-test--with-db
      (code-review-azdo-db-mark-seen "o/p/r" 7 '((1 . "2026-12-01") (2 . "2026-12-02")))
      (code-review-azdo-db-mark-seen "o/p/r" 7 '((2 . "2026-12-03")))
      (let ((seen (code-review-azdo-db-seen "o/p/r" 7)))
        (expect (gethash 1 seen) :to-equal "2026-12-01")
        (expect (gethash 2 seen) :to-equal "2026-12-03"))
      (expect (hash-table-count (code-review-azdo-db-seen "o/p/r" 8)) :to-equal 0)))

  (it "forgets a closed PR: its row, seen threads and unshared merge policies"
    (code-review-azdo-db-test--with-db
      (code-review-azdo-db-put-prs "o/p/r" (list (code-review-azdo-db-test--pr 1)
                                                 (code-review-azdo-db-test--pr 2)))
      (code-review-azdo-db-mark-seen "o/p/r" 1 '((0 . "x")))
      (code-review-azdo-db-mark-seen "o/p/r" 2 '((0 . "x")))
      (dolist (ref '("refs/heads/b1" "refs/heads/b2" "refs/heads/main"))
        (code-review-azdo-db-put-merge-policy "o/p/r" ref '("squash") nil))
      (code-review-azdo-db-forget-pr "o/p/r" 1 "refs/heads/b1" "refs/heads/main")
      (expect (mapcar (lambda (p) (alist-get 'pullRequestId p)) (code-review-azdo-db-prs "o/p/r"))
              :to-equal '(2))
      (expect (hash-table-count (code-review-azdo-db-seen "o/p/r" 1)) :to-equal 0)
      (expect (hash-table-count (code-review-azdo-db-seen "o/p/r" 2)) :to-equal 1)
      (expect (code-review-azdo-db-merge-policy "o/p/r" "refs/heads/b1") :to-be nil)
      ;; PR 2 still targets main, and its own branch is not PR 1's
      (expect (code-review-azdo-db-merge-policy "o/p/r" "refs/heads/main") :not :to-be nil)
      (expect (code-review-azdo-db-merge-policy "o/p/r" "refs/heads/b2") :not :to-be nil)
      (code-review-azdo-db-forget-pr "o/p/r" 2 "refs/heads/b2" "refs/heads/main")
      (expect (code-review-azdo-db-merge-policy "o/p/r" "refs/heads/main") :to-be nil)))

  (it "remembers answers about local branches, per repository"
    (code-review-azdo-db-test--with-db
      (expect (code-review-azdo-db-branch-answer "o/p/r" "feat") :to-be nil)
      (code-review-azdo-db-set-branch-answer "o/p/r" "feat" "no")
      (expect (code-review-azdo-db-branch-answer "o/p/r" "feat") :to-equal "no")
      (expect (code-review-azdo-db-branch-answer "o/p/other" "feat") :to-be nil)))

  (it "keeps the last load of the most recently loaded PRs"
    (code-review-azdo-db-test--with-db
      (let ((code-review-azdo-db-keep-loads 2))
        (code-review-azdo-db-put-load "o/p/r" 1 '((pr (title . "one"))) "diff 1")
        (code-review-azdo-db-put-load "o/p/r" 2 '((pr (title . "two"))) "diff 2")
        (expect (code-review-azdo-db-load "o/p/r" 1)
                :to-equal '(((pr (title . "one"))) . "diff 1"))
        (code-review-azdo-db-put-load "o/p/r" 1 '((pr (title . "one again"))) "diff 1")
        (code-review-azdo-db-put-load "o/p/r" 3 '((pr (title . "three"))) "diff 3")
        ;; PR 2 is the oldest load
        (expect (code-review-azdo-db-load "o/p/r" 2) :to-be nil)
        (expect (caar (code-review-azdo-db-load "o/p/r" 1))
                :to-equal '(pr (title . "one again")))
        (expect (code-review-azdo-db-load "o/p/other" 3) :to-be nil))))

  (it "forgets the last load of a closed PR"
    (code-review-azdo-db-test--with-db
      (code-review-azdo-db-put-load "o/p/r" 1 '((pr (title . "one"))) "diff")
      (code-review-azdo-db-forget-pr "o/p/r" 1)
      (expect (code-review-azdo-db-load "o/p/r" 1) :to-be nil))))

(provide 'code-review-azdo-db-test)
;;; code-review-azdo-db-test.el ends here
