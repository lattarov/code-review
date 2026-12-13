;;; code-review-azdo-complete-test.el --- Specs of completing Azure DevOps PRs -*- lexical-binding: t; -*-

;;; Commentary:
;;; Code:

(require 'code-review-azdo-test-util)

(defconst code-review-azdo-complete-test--merge-type "fa4e907d-c16b-4a4c-9dfa-4916e5d171ab")

(defun code-review-azdo-complete-test--merge-policy (settings &optional scope)
  "A merge-type policy configuration with SETTINGS and SCOPE."
  `((isEnabled . t) (isBlocking . t)
    (type (id . ,code-review-azdo-complete-test--merge-type)
          (displayName . "Require a merge strategy"))
    (settings ,@settings (scope . ,(vconcat (or scope '(((refName . "refs/heads/main")
                                                           (matchKind . "Exact")
                                                           (repositoryId . "repo-guid")))))))))

(defun code-review-azdo-complete-test--build-policy ()
  "A non merge-type branch policy configuration."
  '((isEnabled . t) (isBlocking . t) (type (id . "0609b952") (displayName . "Build"))
    (settings (displayName . "PR build")
              (scope . [((refName . "refs/heads/feature/x") (matchKind . "Exact")
                         (repositoryId . "repo-guid"))]))))

(defun code-review-azdo-complete-test--push-policy ()
  "A repository-wide push policy, which names no branch."
  '((isEnabled . t) (isBlocking . t) (type (id . "2e26e725") (displayName . "File size restriction"))
    (settings (maximumGitBlobSizeInBytes . 1000) (scope . [((repositoryId . "repo-guid"))]))))

(describe "Merge policies"
  (it "allows every strategy without a merge-type policy"
    (expect (code-review-azdo--branch-policy nil)
            :to-equal '(("noFastForward" "squash" "rebase" "rebaseMerge"))))
  (it "allows what the policy allows, intersecting several"
    (expect (car (code-review-azdo--branch-policy
                  (list (code-review-azdo-complete-test--merge-policy
                         '((allowNoFastForward . t) (allowSquash . t)))
                        (code-review-azdo-complete-test--merge-policy
                         '((allowSquash . t) (allowRebase . t)))
                        (code-review-azdo-complete-test--build-policy))))
            :to-equal '("squash")))
  (it "understands the older squash-only setting"
    (expect (car (code-review-azdo--branch-policy
                  (list (code-review-azdo-complete-test--merge-policy '((useSquashMerge . t))))))
            :to-equal '("squash"))
    (expect (car (code-review-azdo--branch-policy
                  (list (code-review-azdo-complete-test--merge-policy '((useSquashMerge . :false))))))
            :to-equal '("noFastForward")))
  (it "applies project-wide policies (scopes without a repository)"
    (expect (car (code-review-azdo--branch-policy
                  (list (code-review-azdo-complete-test--merge-policy
                         '((allowRebase . t)) '(((refName . "refs/heads/main") (matchKind . "Exact")))))))
            :to-equal '("rebase")))
  (it "ignores disabled policies and reports protected branches"
    ;; a copy: the helper's backquote shares structure with its template
    (let ((disabled (copy-tree (code-review-azdo-complete-test--merge-policy '((allowSquash . t))))))
      (setf (alist-get 'isEnabled disabled) :false)
      (expect (code-review-azdo--branch-policy (list disabled))
              :to-equal '(("noFastForward" "squash" "rebase" "rebaseMerge"))))
    (expect (cdr (code-review-azdo--branch-policy (list (code-review-azdo-complete-test--build-policy))))
            :to-be t))
  (it "does not count repository-wide push policies as branch policies"
    (expect (code-review-azdo--branch-policy (list (code-review-azdo-complete-test--push-policy)))
            :to-equal '(("noFastForward" "squash" "rebase" "rebaseMerge"))))
  (it "does not count a disabled blocking policy"
    (expect (code-review-azdo-complete--blocking
             '(((status . "rejected")
                (configuration (isBlocking . t) (isEnabled)
                               (settings (displayName . "Off"))))
               ((status . "rejected")
                (configuration (isBlocking . t) (settings (displayName . "On"))))))
            :to-equal '("On"))))

(describe "Branch policy without a repository id"
  (before-each
    (code-review-azdo-test--valid-token)
    (setq code-review-azdo-test--requests nil))
  (it "sends no request and reports failure"
    (let ((azdo-core-request-function
           (code-review-azdo-test--fake-http (lambda (&rest _) '(200 . "{\"value\":[]}"))))
          (pr (code-review-azdo-test--pr))
          (called 'no))
      (oset pr raw-infos (list (list 'azdo)))
      (cl-letf (((symbol-function 'message) #'ignore))
        (code-review-azdo--fetch-branch-policy pr "refs/heads/main"
                                               (lambda (v) (setq called v))))
      (expect called :to-be nil)
      (expect code-review-azdo-test--requests :to-be nil)))
  (it "sends the repository id when known"
    (let ((azdo-core-request-function
           (code-review-azdo-test--fake-http (lambda (&rest _) '(200 . "{\"value\":[]}"))))
          (pr (code-review-azdo-test--pr))
          done)
      (cl-letf (((symbol-function 'code-review-azdo-db-put-merge-policy) #'ignore))
        (code-review-azdo--fetch-branch-policy pr "refs/heads/main" (lambda (_) (setq done t)))
        (code-review-azdo-test--wait (lambda () done)))
      (expect (car (code-review-azdo-test--urls)) :to-match "repositoryId=repo-guid")
      (expect (car (code-review-azdo-test--urls)) :not :to-match "repositoryId=nil"))))

(defmacro code-review-azdo-complete-test--with-pr (&rest body)
  "Run BODY with `pr' an Azure DevOps PR normalized from the fixtures.
`api-pr' is the PR as Azure DevOps returns it, `policies' maps refs
to their policy configurations, `evaluations' are the PR's policy
evaluations, `completed' turns true once a completion PATCH was sent."
  (declare (indent 0))
  `(let* ((cache-dir (make-temp-file "code-review-azdo-complete" t))
          (code-review-azdo-db-file (expand-file-name "cache.sqlite" cache-dir))
          (data (code-review-azdo-test--data))
          ;; arrays as vectors, so that the fake server can send it back
          (api-pr (with-temp-buffer
                    (insert-file-contents (expand-file-name "pr.json" code-review-azdo-test--dir))
                    (json-parse-buffer :object-type 'alist :array-type 'array
                                       :null-object :null :false-object :false)))
          (policies nil)
          (evaluations nil)
          (completed nil)
          (pr (code-review-azdo-repo :owner "myorg/My Project" :repo "my repo" :number 42))
          (azdo-core-request-function
           (code-review-azdo-test--fake-http
            (lambda (method url body)
              (cons 200
                    (json-serialize
                     (cond
                      ((string-match-p "policy/configurations" url)
                       (let ((ref (and (string-match "refName=\\([^&]+\\)" url)
                                       (url-unhex-string (match-string 1 url)))))
                         `((value . ,(vconcat (cdr (assoc ref policies)))))))
                      ((string-match-p "policy/evaluations" url)
                       `((value . ,(vconcat evaluations))))
                      ((equal method "PATCH")
                       (when (equal (alist-get 'status (json-parse-string body :object-type 'alist))
                                    "completed")
                         (setq completed t))
                       '((ok . t)))
                      (t (if completed
                             (append '((status . "completed")
                                       (lastMergeCommit (commitId . "abcdef0123456789")))
                                     api-pr)
                           api-pr)))))))))
     (code-review-azdo-test--valid-token)
     (setq code-review-azdo-test--requests nil)
     (let ((code-review-azdo-markdown-command nil))
       (oset pr raw-infos (code-review-azdo-normalize data (code-review-azdo-test--diff))))
     (spy-on 'code-review-db-get-pullreq :and-return-value pr)
     (spy-on 'code-review-azdo--reload)
     (unwind-protect (progn ,@body)
       (code-review-azdo-db-close)
       (delete-directory cache-dir t))))

(defun code-review-azdo-complete-test--patches ()
  "Bodies of the PATCH requests sent, oldest first."
  (mapcar (lambda (r) (plist-get r :body))
          (reverse (seq-filter (lambda (r) (equal (plist-get r :method) "PATCH"))
                               code-review-azdo-test--requests))))

(describe "Completing an Azure DevOps PR"
  (it "caches the branch policies and serves them without requests"
    (code-review-azdo-complete-test--with-pr
      (setq policies `(("refs/heads/main" ,(code-review-azdo-complete-test--merge-policy
                                             '((allowNoFastForward . t) (allowSquash . t))))))
      (expect (code-review-azdo-merge-policy pr) :to-equal '(("noFastForward" "squash")))
      (setq code-review-azdo-test--requests nil)
      (expect (code-review-azdo-merge-policy pr) :to-equal '(("noFastForward" "squash")))
      (expect code-review-azdo-test--requests :to-be nil)
      ;; stale: fetched again
      (let ((code-review-azdo-merge-policy-max-age -1))
        (code-review-azdo-merge-policy pr))
      (expect code-review-azdo-test--requests :not :to-be nil)))

  (it "drops rebase strategies when the source branch has policies"
    (code-review-azdo-complete-test--with-pr
      (setq policies `(("refs/heads/feature/x" ,(code-review-azdo-complete-test--build-policy))))
      (expect (code-review-azdo-merge-policy pr) :to-equal '(("noFastForward" "squash") . t))))

  (it "offers only allowed strategies, preselecting the first"
    (code-review-azdo-complete-test--with-pr
      (setq policies `(("refs/heads/main" ,(code-review-azdo-complete-test--merge-policy
                                             '((allowSquash . t) (allowRebase . t))))))
      (expect (code-review-azdo-complete--choices) :to-equal '("squash" "rebase"))
      (expect (code-review-azdo-complete--initial-args)
              :to-equal '("--strategy=squash" "--delete-source-branch" "--transition-work-items"))
      (let ((code-review-azdo-complete--preselect "rebase"))
        (expect (car (code-review-azdo-complete--initial-args)) :to-equal "--strategy=rebase"))
      ;; not allowed: ignored
      (let ((code-review-azdo-complete--preselect "noFastForward"))
        (expect (car (code-review-azdo-complete--initial-args)) :to-equal "--strategy=squash"))))

  (it "completes: checks, confirms, sends, waits, fetches and reloads"
    (code-review-azdo-complete-test--with-pr
      (spy-on 'y-or-n-p :and-return-value t)
      (spy-on 'code-review-azdo-local-repo :and-return-value "/clone/")
      (spy-on 'code-review-azdo--matching-remote :and-return-value "origin")
      (spy-on 'code-review-azdo--git)
      (code-review-azdo-complete-now '("--strategy=squash" "--delete-source-branch"
                                       "--message=Squashed"))
      (expect (car (spy-calls-args-for 'y-or-n-p 0))
              :to-equal "Complete PR #42 into main with squash, deleting feature/x?")
      (expect (code-review-azdo-test--wait (lambda () (spy-calls-any 'code-review-azdo--reload))))
      (expect (code-review-azdo-complete-test--patches)
              :to-equal '(((status . "completed")
                           (lastMergeSourceCommit (commitId . "2222222222222222222222222222222222222222"))
                           (completionOptions (mergeStrategy . "squash")
                                              (deleteSourceBranch . t)
                                              (transitionWorkItems . :false)
                                              (mergeCommitMessage . "Squashed")))))
      (expect 'code-review-azdo--git :to-have-been-called)
      (expect (car (spy-calls-args-for 'code-review-azdo--git 0)) :to-equal "/clone/")
      (expect (cadr (spy-calls-args-for 'code-review-azdo--git 0))
              :to-equal '("fetch" "--prune" "origin"))
      (expect (car (spy-calls-args-for 'code-review-azdo--reload 0))
              :to-match "PR #42 merged into main (abcdef01)")))

  (it "cleans up after the completed PR"
    (code-review-azdo-complete-test--with-pr
      (spy-on 'y-or-n-p :and-return-value t)
      (spy-on 'code-review-azdo-complete--fetch-prune)
      (spy-on 'code-review-azdo-cleanup-pr)
      (code-review-azdo-complete-now '("--strategy=squash"))
      (expect (code-review-azdo-test--wait (lambda () (spy-calls-any 'code-review-azdo--reload))))
      (expect 'code-review-azdo-cleanup-pr :to-have-been-called-times 1)
      (let ((args (spy-calls-args-for 'code-review-azdo-cleanup-pr 0)))
        (expect (seq-take args 3) :to-equal '("myorg" "My Project" "my repo"))
        (expect (alist-get 'status (nth 3 args)) :to-equal "completed"))))

  (it "sends nothing when the confirmation is declined"
    (code-review-azdo-complete-test--with-pr
      (spy-on 'y-or-n-p :and-return-value nil)
      (code-review-azdo-complete-now '("--strategy=squash"))
      (expect (code-review-azdo-complete-test--patches) :to-be nil)))

  (it "refuses drafts, conflicts, disallowed strategies and unapproved policies"
    (code-review-azdo-complete-test--with-pr
      (spy-on 'y-or-n-p :and-return-value t)
      (setf (alist-get 'isDraft api-pr) t)
      (expect (code-review-azdo-complete-now '("--strategy=squash"))
              :to-throw 'user-error '("PR #42 is a draft: publish it first (p)"))
      (setf (alist-get 'isDraft api-pr) :false
            (alist-get 'mergeStatus api-pr) "conflicts")
      (expect (code-review-azdo-complete-now '("--strategy=squash")) :to-throw 'user-error)
      (setf (alist-get 'mergeStatus api-pr) "succeeded")
      (setq policies `(("refs/heads/main" ,(code-review-azdo-complete-test--merge-policy
                                             '((allowNoFastForward . t))))))
      (expect (code-review-azdo-complete-now '("--strategy=squash"))
              :to-throw 'user-error '("squash is not allowed into main; allowed: merge commit"))
      (setq evaluations `(((status . "rejected")
                           (configuration ,@(code-review-azdo-complete-test--build-policy)))))
      (expect (code-review-azdo-complete-now '("--strategy=noFastForward"))
              :to-throw 'user-error)
      (expect (code-review-azdo-complete-test--patches) :to-be nil)
      ;; bypassing them is allowed, and said
      (code-review-azdo-complete-now '("--strategy=noFastForward" "--bypass=hotfix"))
      (expect (car (spy-calls-args-for 'y-or-n-p 0)) :to-match "BYPASSING POLICIES")
      (expect (alist-get 'completionOptions (car (code-review-azdo-complete-test--patches)))
              :to-equal '((mergeStrategy . "noFastForward") (deleteSourceBranch . :false)
                          (transitionWorkItems . :false) (bypassPolicy . t)
                          (bypassReason . "hotfix")))))

  (it "reports a failed merge without fetching"
    (code-review-azdo-complete-test--with-pr
      (spy-on 'y-or-n-p :and-return-value t)
      (spy-on 'code-review-azdo--git)
      (spy-on 'message)
      (let ((azdo-core-request-function
             (let ((inner azdo-core-request-function))
               (lambda (method url headers body then else)
                 (if (and (equal method "GET") (string-match-p "pullRequests/42\\?" url)
                          (seq-find (lambda (r) (equal (plist-get r :method) "PATCH"))
                                    code-review-azdo-test--requests))
                     (funcall then (cons 200 (json-serialize
                                              (append '((mergeFailureMessage . "Merge conflict"))
                                                      api-pr))))
                   (funcall inner method url headers body then else))))))
        (code-review-azdo-complete-now '("--strategy=squash"))
        (expect (code-review-azdo-test--wait (lambda () (spy-calls-any 'code-review-azdo--reload)))))
      (expect 'code-review-azdo--git :not :to-have-been-called)
      (expect 'message :to-have-been-called-with
              "Completing PR #%s failed: %s" 42 "Merge conflict")))

  (it "does not take a failure message left by an earlier attempt for this one's"
    (code-review-azdo-complete-test--with-pr
      (spy-on 'y-or-n-p :and-return-value t)
      (spy-on 'code-review-azdo--git)
      (spy-on 'message)
      (setq api-pr (append '((mergeFailureMessage . "Old conflict")) api-pr))
      (let* ((polls 0)
             (azdo-core-request-function
              (let ((inner azdo-core-request-function))
                (lambda (method url headers body then else)
                  ;; the first poll still shows the old message; the next
                  ;; one the merged PR
                  (if (and completed (equal method "GET") (string-match-p "pullRequests/42\\?" url)
                           (= 1 (cl-incf polls)))
                      (funcall then (cons 200 (json-serialize api-pr)))
                    (funcall inner method url headers body then else))))))
        (code-review-azdo-complete-now '("--strategy=squash"))
        (expect (code-review-azdo-test--wait (lambda () (spy-calls-any 'code-review-azdo--reload)) 10))
        (expect polls :to-be-greater-than 1))
      (expect (car (spy-calls-args-for 'code-review-azdo--reload 0)) :to-match "merged into")))

  (it "sets and cancels auto-complete as you"
    (code-review-azdo-complete-test--with-pr
      (code-review-azdo-set-auto-complete '("--strategy=squash" "--transition-work-items"))
      (expect (code-review-azdo-test--wait (lambda () (spy-calls-any 'code-review-azdo--reload))))
      (code-review-azdo-cancel-auto-complete)
      (expect (code-review-azdo-test--wait (lambda () (= 2 (spy-calls-count 'code-review-azdo--reload)))))
      (expect (code-review-azdo-complete-test--patches)
              :to-equal '(((autoCompleteSetBy (id . "u-me"))
                           (completionOptions (mergeStrategy . "squash")
                                              (deleteSourceBranch . :false)
                                              (transitionWorkItems . t)))
                          ((autoCompleteSetBy (id . "00000000-0000-0000-0000-000000000000")))))))

  (it "publishes drafts and marks PRs as draft after confirming"
    (code-review-azdo-complete-test--with-pr
      (spy-on 'y-or-n-p :and-return-value t)
      (code-review-azdo-publish-draft)
      (expect (code-review-azdo-test--wait (lambda () (spy-calls-any 'code-review-azdo--reload))))
      (code-review-azdo-mark-as-draft)
      (expect (code-review-azdo-test--wait (lambda () (= 2 (spy-calls-count 'code-review-azdo--reload)))))
      (expect (code-review-azdo-complete-test--patches)
              :to-equal '(((isDraft . :false)) ((isDraft . t))))
      (expect 'y-or-n-p :to-have-been-called-times 1)))

  (it "refuses auto-complete on drafts"
    (code-review-azdo-complete-test--with-pr
      (setf (alist-get 'is-draft (alist-get 'azdo (oref pr raw-infos))) t)
      (expect (code-review-azdo-set-auto-complete '("--strategy=squash")) :to-throw 'user-error)))

  (it "shows draft, auto-complete, merge types and failures in the status section"
    (code-review-azdo-complete-test--with-pr
      (let ((azdo (alist-get 'azdo (oref pr raw-infos))))
        (setf (alist-get 'is-draft azdo) t
              (alist-get 'auto-complete azdo) '((name . "Ann") (id . "a1"))
              (alist-get 'completion-options azdo) '((mergeStrategy . "squash")
                                                     (deleteSourceBranch . t))
              (alist-get 'merge-failure azdo) "Merge conflict")
        (code-review-azdo-db-put-merge-policy "myorg/my project/my repo" "refs/heads/main"
                                              '("noFastForward" "squash") nil)
        (with-temp-buffer
          (code-review-azdo--insert-completion-lines pr azdo "  ")
          (let ((text (buffer-string)))
            (expect text :to-match "Draft: yes, publish it to complete")
            (expect text :to-match "Auto-complete: set by Ann (squash, delete source branch)")
            (expect text :to-match "Merge failed: Merge conflict")
            (expect text :to-match "Merge types: merge commit, squash"))))))

  (it "opens its menu from the merge commands, with their strategy"
    (code-review-db--pullreq-create (code-review-azdo-repo :owner "o/p" :repo "r" :number 1))
    (spy-on 'transient-setup)
    (code-review-merge-squash)
    (expect 'transient-setup :to-have-been-called-with 'code-review-azdo-complete)
    (expect code-review-azdo-complete--preselect :to-equal "squash")
    (setq code-review-azdo-complete--preselect nil)))

(provide 'code-review-azdo-complete-test)
;;; code-review-azdo-complete-test.el ends here
