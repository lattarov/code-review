;;; code-review-azdo-cleanup-test.el --- Specs of cleaning up closed Azure DevOps PRs -*- lexical-binding: t; -*-

;;; Commentary:

;; The sandbox database is shared with the other specs, so these only
;; look at their own rows.

;;; Code:

(require 'code-review-azdo-test-util)

(defmacro code-review-azdo-cleanup-test--with-cache (&rest body)
  "Run BODY with the Azure DevOps cache in a fresh temporary file."
  (declare (indent 0))
  `(let* ((cache-dir (make-temp-file "code-review-azdo-cleanup" t))
          (code-review-azdo-db-file (expand-file-name "cache.sqlite" cache-dir)))
     (unwind-protect (progn ,@body)
       (code-review-azdo-db-close)
       (delete-directory cache-dir t))))

(defun code-review-azdo-cleanup-test--store (owner number &rest slots)
  "Store a copy of PR NUMBER of OWNER, with SLOTS; return its id."
  (let ((code-review-db-prune-on-open nil)
        (pr (code-review-azdo-repo :owner owner :repo "r" :number number)))
    (cl-loop for (slot value) on slots by #'cddr
             do (eieio-oset pr (intern (substring (symbol-name slot) 1)) value))
    (code-review-db--pullreq-create pr)
    (oref pr id)))

(defun code-review-azdo-cleanup-test--rows (owner)
  "Ids of OWNER's pullreq rows."
  (mapcar #'car (emacsql (code-review-db)
                         [:select [id] :from pullreq :where (= owner $s1)] owner)))

(defun code-review-azdo-cleanup-test--api-pr (id status)
  "A pullRequest alist numbered ID with STATUS."
  `((pullRequestId . ,id) (status . ,status) (title . "t")
    (sourceRefName . ,(format "refs/heads/b%s" id))
    (targetRefName . "refs/heads/main")
    (isDraft . :false) (createdBy (displayName . "Ann"))
    (lastMergeSourceCommit (commitId . "abc"))))

(describe "Cleaning up after a closed PR"
  :var (owner)
  (before-each
    (setq owner (format "cleanup-%s/proj" (random 100000)))
    (setq-default code-review-db--pullreq-id nil))

  (it "does nothing for an active PR"
    (code-review-azdo-cleanup-test--with-cache
      (let ((id (code-review-azdo-cleanup-test--store owner 5)))
        (code-review-azdo-db-put-prs (code-review-azdo--repo-key "o" "p" "r")
                                     (list (code-review-azdo-cleanup-test--api-pr 5 "active")))
        (setq-default code-review-db--pullreq-id nil)
        (expect (code-review-azdo-cleanup-pr (car (split-string owner "/")) "proj" "r"
                                             (code-review-azdo-cleanup-test--api-pr 5 "active"))
                :to-be nil)
        (expect (code-review-azdo-cleanup-test--rows owner) :to-equal (list id))
        (expect (code-review-azdo-db-prs (code-review-azdo--repo-key "o" "p" "r"))
                :not :to-be nil))))

  (it "forgets a completed or abandoned PR in both databases, sparing unfinished reviews"
    (code-review-azdo-cleanup-test--with-cache
      (let* ((org (car (split-string owner "/")))
             (key (code-review-azdo--repo-key org "proj" "r"))
             (saved (code-review-azdo-cleanup-test--store owner 5 :saved t))
             (copy (code-review-azdo-cleanup-test--store owner 5))
             (other (code-review-azdo-cleanup-test--store owner 6)))
        (setq-default code-review-db--pullreq-id nil)
        (code-review-azdo-db-put-prs key (list (code-review-azdo-cleanup-test--api-pr 5 "active")
                                               (code-review-azdo-cleanup-test--api-pr 6 "active")))
        (code-review-azdo-db-mark-seen key 5 '((0 . "x")))
        (code-review-azdo-db-put-merge-policy key "refs/heads/b5" '("squash") t)
        (expect (code-review-azdo-cleanup-pr org "proj" "r"
                                             (code-review-azdo-cleanup-test--api-pr 5 "abandoned"))
                :to-be-truthy)
        (expect (code-review-azdo-cleanup-test--rows owner)
                :to-have-same-items-as (list saved other))
        (expect (code-review-azdo-cleanup-test--rows owner) :not :to-contain copy)
        (expect (mapcar (lambda (p) (alist-get 'pullRequestId p)) (code-review-azdo-db-prs key))
                :to-equal '(6))
        (expect (hash-table-count (code-review-azdo-db-seen key 5)) :to-equal 0)
        (expect (code-review-azdo-db-merge-policy key "refs/heads/b5") :to-be nil))))

  (it "marks the open review buffer MERGED or ABANDONED and keeps it and its data"
    (code-review-azdo-cleanup-test--with-cache
      (let* ((org (car (split-string owner "/")))
             (id (code-review-azdo-cleanup-test--store owner 5))
             (buffer (generate-new-buffer (code-review-azdo-buffer-name org "proj" "r" 5))))
        (unwind-protect
            (progn
              (with-current-buffer buffer (setq-local code-review-db--pullreq-id id))
              (code-review-azdo-cleanup-pr org "proj" "r"
                                           (code-review-azdo-cleanup-test--api-pr 5 "completed"))
              (expect (buffer-live-p buffer) :to-be t)
              (expect (substring-no-properties
                       (buffer-local-value 'mode-line-process buffer))
                      :to-equal " MERGED")
              (expect (code-review-azdo-cleanup-test--rows owner) :to-equal (list id))
              (code-review-azdo-cleanup-pr org "proj" "r"
                                           (code-review-azdo-cleanup-test--api-pr 5 "abandoned"))
              (expect (substring-no-properties (buffer-local-value 'mode-line-process buffer))
                      :to-equal " ABANDONED")
              (code-review-azdo-cleanup-mark-buffer buffer "active")
              (expect (buffer-local-value 'mode-line-process buffer) :to-be nil))
          (kill-buffer buffer)))))

  (it "only reports failures"
    (code-review-azdo-cleanup-test--with-cache
      (let ((key (code-review-azdo--repo-key "o" "p" "r")))
        (code-review-azdo-db-put-prs key (list (code-review-azdo-cleanup-test--api-pr 5 "active")))
        (spy-on 'message)
        (spy-on 'code-review-db-delete-pr :and-throw-error 'error)
        (expect (code-review-azdo-cleanup-pr "o" "p" "r"
                                             (code-review-azdo-cleanup-test--api-pr 5 "completed"))
                :to-be-truthy)
        (expect 'message :to-have-been-called)
        ;; the other steps still ran
        (expect (code-review-azdo-db-prs key) :to-be nil)))))

(describe "Killing a review buffer"
  (before-each (setq-default code-review-db--pullreq-id nil))

  (it "kills the buffer, restores the layout like quit and deletes the PR's data when it is over"
    (let* ((owner (format "kill-%s/proj" (random 100000)))
           (id (code-review-azdo-cleanup-test--store owner 5))
           (buffer (generate-new-buffer "*review*"))
           (config (current-window-configuration)))
      (setq-default code-review-db--pullreq-id nil)
      (spy-on 'set-window-configuration)
      (spy-on 'code-review-db-get-pullreq
              :and-return-value (code-review-azdo-repo :owner owner :repo "r" :number 5))
      (with-current-buffer buffer
        (code-review-mode)
        (setq-local code-review-db--pullreq-id id
                    code-review--window-config config
                    code-review-azdo-cleanup--status "completed")
        (code-review-azdo-kill-review))
      (expect (buffer-live-p buffer) :to-be nil)
      (expect 'set-window-configuration :to-have-been-called-with config)
      (expect (code-review-azdo-cleanup-test--rows owner) :to-be nil)))

  (it "keeps the data of a PR that is not over, and quits the window without a saved layout"
    (let* ((owner (format "kill-%s/proj" (random 100000)))
           (id (code-review-azdo-cleanup-test--store owner 5))
           (buffer (generate-new-buffer "*review*")))
      (setq-default code-review-db--pullreq-id nil)
      (spy-on 'quit-window)
      (spy-on 'code-review-db-get-pullreq
              :and-return-value (code-review-azdo-repo :owner owner :repo "r" :number 5))
      (with-current-buffer buffer
        (code-review-mode)
        (setq-local code-review-db--pullreq-id id)
        (code-review-azdo-kill-review))
      (expect (buffer-live-p buffer) :to-be nil)
      (expect 'quit-window :to-have-been-called)
      (expect (code-review-azdo-cleanup-test--rows owner) :to-equal (list id))))

  (it "refuses outside review buffers"
    (with-temp-buffer
      (expect (code-review-azdo-kill-review) :to-throw 'user-error))))

(defun code-review-azdo-cleanup-test--git (dir &rest args)
  "Run git ARGS in DIR and return trimmed stdout."
  (let ((default-directory dir))
    (with-temp-buffer
      (unless (zerop (apply #'process-file "git" nil t nil args))
        (error "git %S failed: %s" args (buffer-string)))
      (string-trim (buffer-string)))))

(describe "Deleting the local branch of a completed PR"
  :var (dir git tip api-pr branch-p)
  (before-each
    (setq dir (file-name-as-directory (make-temp-file "code-review-azdo-branch" t))
          git (lambda (&rest args) (apply #'code-review-azdo-cleanup-test--git dir args)))
    (funcall git "init" "-q" "-b" "main")
    (funcall git "config" "user.email" "t@example.com")
    (funcall git "config" "user.name" "T")
    (funcall git "commit" "-q" "--allow-empty" "-m" "base")
    (funcall git "branch" "feat")
    (funcall git "checkout" "-q" "feat")
    (funcall git "commit" "-q" "--allow-empty" "-m" "work")
    (setq tip (funcall git "rev-parse" "HEAD"))
    ;; the squash merge: main gets an unrelated commit, feat stays as it is
    (funcall git "checkout" "-q" "main")
    (funcall git "commit" "-q" "--allow-empty" "-m" "squash of feat")
    (spy-on 'code-review-azdo-local-repo :and-return-value dir)
    (spy-on 'message))
  (after-each (delete-directory dir t))

  (before-each
    (setq api-pr (lambda (&optional status commit)
                   `((pullRequestId . 5) (status . ,(or status "completed"))
                     (sourceRefName . "refs/heads/feat")
                     (lastMergeSourceCommit (commitId . ,(if (eq commit :none) nil (or commit tip))))))
          branch-p (lambda ()
                     (let ((default-directory dir))
                       (zerop (process-file "git" nil nil nil "rev-parse" "--verify" "--quiet"
                                            "refs/heads/feat"))))))
    (it "deletes a branch with no commit beyond the merged one, even after a squash"
      (code-review-azdo-cleanup-test--with-cache
        (let ((code-review-azdo-delete-local-branch 'always))
          (expect (code-review-azdo-cleanup-local-branch "o" "p" "r" (funcall api-pr)) :to-be-truthy)
          (expect (funcall branch-p) :to-be nil))))

    (it "keeps a branch with commits beyond the merged source commit"
      (code-review-azdo-cleanup-test--with-cache
        (funcall git "checkout" "-q" "feat")
        (funcall git "commit" "-q" "--allow-empty" "-m" "more")
        (funcall git "checkout" "-q" "main")
        (let ((code-review-azdo-delete-local-branch 'always))
          (expect (code-review-azdo-cleanup-local-branch "o" "p" "r" (funcall api-pr)) :to-be nil)
          (expect (funcall branch-p) :to-be t))))

    (it "keeps the branch when the merged commit is unknown locally or not reported"
      (code-review-azdo-cleanup-test--with-cache
        (let ((code-review-azdo-delete-local-branch 'always))
          (expect (code-review-azdo-cleanup-local-branch
                   "o" "p" "r" (funcall api-pr "completed" (make-string 40 ?a)))
                  :to-be nil)
          (expect (code-review-azdo-cleanup-local-branch "o" "p" "r" (funcall api-pr "completed" :none))
                  :to-be nil)
          (expect (funcall branch-p) :to-be t))))

    (it "never touches a branch checked out here or in another worktree"
      (code-review-azdo-cleanup-test--with-cache
        (let ((code-review-azdo-delete-local-branch 'always)
              (other (file-name-as-directory (make-temp-file "code-review-azdo-wt" t))))
          (unwind-protect
              (progn
                (funcall git "checkout" "-q" "feat")
                (expect (code-review-azdo-cleanup-local-branch "o" "p" "r" (funcall api-pr)) :to-be nil)
                (funcall git "checkout" "-q" "main")
                (delete-directory other t)
                (funcall git "worktree" "add" "-q" other "feat")
                (expect (code-review-azdo-cleanup-local-branch "o" "p" "r" (funcall api-pr)) :to-be nil)
                (expect (funcall branch-p) :to-be t))
            (delete-directory other t)))))

    (it "does nothing for abandoned PRs or when set to never"
      (code-review-azdo-cleanup-test--with-cache
        (spy-on 'y-or-n-p)
        (let ((code-review-azdo-delete-local-branch 'always))
          (code-review-azdo-cleanup-pr "o" "p" "r" (funcall api-pr "abandoned")))
        (let ((code-review-azdo-delete-local-branch 'never))
          (code-review-azdo-cleanup-pr "o" "p" "r" (funcall api-pr)))
        (expect 'y-or-n-p :not :to-have-been-called)
        (expect (funcall branch-p) :to-be t)))

    (it "asks, deletes on yes, and remembers a no per branch"
      (code-review-azdo-cleanup-test--with-cache
        (let ((code-review-azdo-delete-local-branch 'ask))
          (spy-on 'y-or-n-p :and-return-value nil)
          (expect (code-review-azdo-cleanup-local-branch "o" "p" "r" (funcall api-pr)) :to-be nil)
          (expect (code-review-azdo-db-branch-answer "o/p/r" "feat") :to-equal "no")
          ;; not asked again, whichever way it is reached
          (spy-on 'run-with-idle-timer :and-return-value (timer-create))
          (code-review-azdo-cleanup-pr "o" "p" "r" (funcall api-pr))
          (code-review-azdo-cleanup--ask-pending)
          (expect 'y-or-n-p :to-have-been-called-times 1)
          (expect (funcall branch-p) :to-be t)
          ;; another repository's branch of that name is another question
          (spy-on 'y-or-n-p :and-return-value t)
          (expect (code-review-azdo-cleanup-local-branch "o" "p" "other" (funcall api-pr)) :to-be-truthy)
          (expect (funcall branch-p) :to-be nil))))

    (it "asks from an idle timer, not from the callback that cleaned up"
      (code-review-azdo-cleanup-test--with-cache
        (let ((code-review-azdo-delete-local-branch 'ask)
              (code-review-azdo-cleanup--pending nil)
              (code-review-azdo-cleanup--timer nil))
          (spy-on 'y-or-n-p :and-return-value t)
          (spy-on 'run-with-idle-timer :and-return-value (timer-create))
          (code-review-azdo-cleanup-pr "o" "p" "r" (funcall api-pr))
          (code-review-azdo-cleanup-pr "o" "p" "r" (funcall api-pr))
          (expect 'y-or-n-p :not :to-have-been-called)
          (expect 'run-with-idle-timer :to-have-been-called-times 1)
          (expect (length code-review-azdo-cleanup--pending) :to-equal 1)
          ;; a busy minibuffer postpones the question
          (spy-on 'active-minibuffer-window :and-return-value t)
          (code-review-azdo-cleanup--ask-pending)
          (expect 'y-or-n-p :not :to-have-been-called)
          (expect 'run-with-idle-timer :to-have-been-called-times 2)
          (spy-on 'active-minibuffer-window :and-return-value nil)
          (code-review-azdo-cleanup--ask-pending)
          (expect 'y-or-n-p :to-have-been-called-times 1)
          (expect code-review-azdo-cleanup--pending :to-be nil)
          (expect (funcall branch-p) :to-be nil))))

    (it "only reports a failure to delete"
      (code-review-azdo-cleanup-test--with-cache
        (let ((code-review-azdo-delete-local-branch 'always))
          (spy-on 'code-review-azdo-cleanup--git
                  :and-call-fake (lambda (_dir &rest args)
                                   (if (equal (car args) "branch") '(128 . "boom") '(0 . "0"))))
          (expect (code-review-azdo-cleanup-pr "o" "p" "r" (funcall api-pr)) :not :to-throw)
          (expect 'message :to-have-been-called-with
                  "code-review-azdo: cleaning up %s failed: %s" "the local branch"
                  "git branch -D failed: boom")))))

(declare-function code-review-azdo-test--fake-http "code-review-azdo-test")
(declare-function code-review-azdo-test--valid-token "code-review-azdo-test")
(declare-function code-review-azdo-test--wait "code-review-azdo-test")
(defun code-review-azdo-cleanup-test--serve (statuses)
  "Answer PR requests with a PR whose status is looked up by id in STATUSES."
  (setq code-review-azdo-test--requests nil)
  (code-review-azdo-test--valid-token)
  (setq azdo-core-request-function
        (code-review-azdo-test--fake-http
         (lambda (_method url _body)
           (let ((id (and (string-match "pullRequests/\\([0-9]+\\)" url)
                          (string-to-number (match-string 1 url)))))
             (if-let* ((status (cdr (assq id statuses))))
                 (cons 200 (json-serialize (code-review-azdo-cleanup-test--api-pr id status)))
               (cons 404 "{\"message\":\"gone\"}")))))))

(defun code-review-azdo-cleanup-test--gets ()
  "URLs requested so far."
  (mapcar (lambda (r) (plist-get r :url)) code-review-azdo-test--requests))

(describe "Confirming with Azure DevOps before cleaning up"
  :var (request-function)
  (before-each
    (setq request-function azdo-core-request-function)
    (spy-on 'message))
  (after-each (setq azdo-core-request-function request-function))

  (it "cleans up when the fetched PR is over, and only then"
    (code-review-azdo-cleanup-test--with-cache
      (let ((code-review-azdo-delete-local-branch 'always))
        (code-review-azdo-cleanup-test--serve '((5 . "completed") (6 . "active")))
        (spy-on 'code-review-azdo-cleanup-pr :and-call-through)
        (spy-on 'code-review-azdo-cleanup-local-branch)
        (code-review-azdo-cleanup-confirm "o" "p" "r" 5)
        (code-review-azdo-cleanup-confirm "o" "p" "r" 6)
        (expect (code-review-azdo-test--wait (lambda () (= 2 (spy-calls-count 'code-review-azdo-cleanup-pr)))))
        (expect 'code-review-azdo-cleanup-local-branch :to-have-been-called-times 1)
        (expect (alist-get 'pullRequestId
                           (cadddr (spy-calls-args-for 'code-review-azdo-cleanup-local-branch 0)))
                :to-equal 5))))

  (it "only reports when the request fails"
    (code-review-azdo-cleanup-test--with-cache
      (code-review-azdo-cleanup-test--serve nil)
      (spy-on 'code-review-azdo-cleanup-pr)
      (expect (code-review-azdo-cleanup-confirm "o" "p" "r" 5) :not :to-throw)
      (expect (code-review-azdo-test--wait (lambda () (spy-calls-any 'message))))
      (expect (car (spy-calls-args-for 'message 0))
              :to-equal "code-review-azdo: could not check PR #%s for cleanup: %s")
      (expect 'code-review-azdo-cleanup-pr :not :to-have-been-called))))

(describe "Cleaning up when a PR list refresh drops a PR"
  :var (request-function)
  (before-each
    (setq request-function azdo-core-request-function)
    (spy-on 'message)
    (spy-on 'code-review-azdo-cleanup-confirm))
  (after-each (setq azdo-core-request-function request-function))

  (cl-flet ((refresh (cached fresh)
              (code-review-azdo-cleanup-test--with-cache
                (setq code-review-azdo-test--requests nil)
                (code-review-azdo-test--valid-token)
                (setq azdo-core-request-function
                      (code-review-azdo-test--fake-http
                       (lambda (&rest _)
                         (cons 200 (json-serialize `((value . ,(vconcat fresh))))))))
                (code-review-azdo--refresh-prs '(:org "o" :project "p" :repo "r") cached)
                (expect (code-review-azdo-test--wait
                         (lambda () (code-review-azdo-db-fetched-at "prs:o/p/r")))))))
    (it "confirms each dropped PR with Azure DevOps"
      (refresh (list (code-review-azdo-cleanup-test--api-pr 1 "active")
                     (code-review-azdo-cleanup-test--api-pr 2 "active"))
               (list (code-review-azdo-cleanup-test--api-pr 2 "active")
                     (code-review-azdo-cleanup-test--api-pr 3 "active")))
      (expect 'code-review-azdo-cleanup-confirm :to-have-been-called-times 1)
      (expect 'code-review-azdo-cleanup-confirm :to-have-been-called-with "o" "p" "r" 1))

    (it "does nothing when nothing dropped"
      (refresh (list (code-review-azdo-cleanup-test--api-pr 1 "active"))
               (list (code-review-azdo-cleanup-test--api-pr 1 "active")
                     (code-review-azdo-cleanup-test--api-pr 2 "active")))
      (expect 'code-review-azdo-cleanup-confirm :not :to-have-been-called))

    (it "does nothing when the list was cut at the page limit"
      (refresh (list (code-review-azdo-cleanup-test--api-pr 1 "active"))
               (cl-loop for i from 2 below (+ 2 (code-review-azdo--page-limit))
                        collect (code-review-azdo-cleanup-test--api-pr i "active")))
      (expect 'code-review-azdo-cleanup-confirm :not :to-have-been-called))))

(describe "Cleaning up when loading a PR shows it is over"
  (before-each (spy-on 'code-review-azdo-cleanup-pr))
  (it "cleans up completed and abandoned PRs"
    (let ((pr (code-review-azdo-repo :owner "o/p" :repo "r" :number 5)))
      (code-review-azdo--cleanup-if-over pr (code-review-azdo-cleanup-test--api-pr 5 "completed"))
      (code-review-azdo--cleanup-if-over pr (code-review-azdo-cleanup-test--api-pr 5 "abandoned"))
      (expect 'code-review-azdo-cleanup-pr :to-have-been-called-times 2)
      (expect (spy-calls-args-for 'code-review-azdo-cleanup-pr 0)
              :to-equal (list "o" "p" "r" (code-review-azdo-cleanup-test--api-pr 5 "completed")))))
  (it "leaves active PRs alone"
    (code-review-azdo--cleanup-if-over (code-review-azdo-repo :owner "o/p" :repo "r" :number 5)
                                       (code-review-azdo-cleanup-test--api-pr 5 "active"))
    (expect 'code-review-azdo-cleanup-pr :not :to-have-been-called)))

(describe "Cleaning up when git fetch --prune deletes a source branch"
  :var (root bare work)
  (before-each
    (setq root (file-name-as-directory (make-temp-file "code-review-azdo-prune" t))
          bare (expand-file-name "remote.git" root)
          work (file-name-as-directory (expand-file-name "work" root)))
    (make-directory work)
    (code-review-azdo-cleanup-test--git root "init" "-q" "--bare" "-b" "main" bare)
    (code-review-azdo-cleanup-test--git work "init" "-q" "-b" "main")
    (code-review-azdo-cleanup-test--git work "config" "user.email" "t@example.com")
    (code-review-azdo-cleanup-test--git work "config" "user.name" "T")
    (code-review-azdo-cleanup-test--git work "commit" "-q" "--allow-empty" "-m" "base")
    (code-review-azdo-cleanup-test--git work "branch" "feat")
    (code-review-azdo-cleanup-test--git work "remote" "add" "origin" bare)
    (code-review-azdo-cleanup-test--git work "push" "-q" "origin" "main" "feat")
    (code-review-azdo-cleanup-test--git work "fetch" "-q" "origin")
    (spy-on 'message))
  (after-each (delete-directory root t))

  (it "lists remote-tracking branches without HEAD"
    (expect (code-review-azdo-cleanup-remote-branches work "origin")
            :to-have-same-items-as '("main" "feat")))

  (it "hands the deleted branches to the cleanup after the complete flow's fetch"
    (spy-on 'code-review-azdo-local-repo :and-return-value work)
    (spy-on 'code-review-azdo--matching-remote :and-return-value "origin")
    (spy-on 'code-review-azdo-cleanup-deleted-branches)
    (code-review-azdo-cleanup-test--git bare "branch" "-D" "feat")
    (code-review-azdo-complete--fetch-prune
     (code-review-azdo-repo :owner "o/p" :repo "r" :number 5))
    (expect (code-review-azdo-test--wait
             (lambda () (spy-calls-any 'code-review-azdo-cleanup-deleted-branches))))
    (expect 'code-review-azdo-cleanup-deleted-branches
            :to-have-been-called-with "o" "p" "r" '("feat")))

  (it "confirms the cached active PRs of those branches only"
    (code-review-azdo-cleanup-test--with-cache
      (spy-on 'code-review-azdo-cleanup-confirm)
      (code-review-azdo-db-put-prs "o/p/r" (list (code-review-azdo-cleanup-test--api-pr 5 "active")
                                                 (code-review-azdo-cleanup-test--api-pr 6 "active")))
      (code-review-azdo-cleanup-deleted-branches "o" "p" "r" '("b5" "unrelated"))
      (expect 'code-review-azdo-cleanup-confirm :to-have-been-called-times 1)
      (expect 'code-review-azdo-cleanup-confirm :to-have-been-called-with "o" "p" "r" 5))))

(describe "The build hook of an Azure DevOps review"
  (it "hands the fetched PR to the cleanup check"
    (spy-on 'code-review-azdo--cleanup-if-over)
    (spy-on 'code-review-azdo--after-load)
    (spy-on 'azdo-core-get :and-return-value nil)
    (let* ((pr (code-review-azdo-repo :owner "o/p" :repo "r" :number 5))
          (api-pr (code-review-azdo-cleanup-test--api-pr 5 "completed"))
          (code-review-azdo-mark-threads-read nil))
      (spy-on 'code-review-db-get-pullreq :and-return-value pr)
      (code-review--after-build pr (list "" `((pr . ,api-pr))) nil)
      (expect 'code-review-azdo--cleanup-if-over :to-have-been-called-with pr api-pr))))

(provide 'code-review-azdo-cleanup-test)
;;; code-review-azdo-cleanup-test.el ends here
