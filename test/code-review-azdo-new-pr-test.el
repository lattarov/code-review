;;; code-review-azdo-new-pr-test.el --- Specs of opening Azure DevOps PRs -*- lexical-binding: t; -*-

;;; Commentary:

;; The "Azure DevOps" remote is a bare repository: the clone's remote keeps an Azure DevOps URL, which
;; `url.<bare>.insteadOf' maps to it.

;;; Code:

(require 'code-review-azdo-test-util)

(describe "PR templates"
  (it "prefers the most specific branch template, then the default one"
    (let ((files '("docs/pull_request_template.md"
                   ".vsts/pull_request_template/branches/feature.md"
                   "Pull_Request_Template/Branches/feature/foo.TXT")))
      (expect (code-review-azdo-new-pr--pick-template files "feature/foo/december")
              :to-equal "Pull_Request_Template/Branches/feature/foo.TXT")
      (expect (code-review-azdo-new-pr--pick-template files "feature/bar")
              :to-equal ".vsts/pull_request_template/branches/feature.md")
      (expect (code-review-azdo-new-pr--pick-template files "main")
              :to-equal "docs/pull_request_template.md")
      (expect (code-review-azdo-new-pr--pick-template nil "main") :to-be nil)))
  (it "searches the folders in Azure DevOps' order"
    (expect (code-review-azdo-new-pr--pick-template
             '("pull_request_template.md" "docs/pull_request_template.md"
               ".vsts/pull_request_template.md" ".azuredevops/pull_request_template.md")
             "main")
            :to-equal ".azuredevops/pull_request_template.md")))

(describe "Prefilling a new PR"
  (it "takes the title from a single commit"
    (expect (code-review-azdo-new-pr--prefill '(("fix: freeze" . "")) nil "topics/me/fix_freeze")
            :to-equal '("fix: freeze" . "- fix: freeze")))
  (it "names the PR after the branch for several commits, listing them"
    (expect (code-review-azdo-new-pr--prefill '(("one" . "") ("two" . "why\nhow"))
                                              nil "topics/me/fix_freeze-now")
            :to-equal '("fix freeze now" . "- one\n- two\n\n  why\n  how")))
  (it "uses the template instead of the commits"
    (expect (cdr (code-review-azdo-new-pr--prefill '(("one" . "")) "## What?" "b"))
            :to-equal "## What?")))

(describe "The options of a new PR"
  (it "completes reviewer names that contain commas"
    (spy-on 'code-review-azdo-new-pr--people
            :and-return-value '(((id . "u-1") (display-name . "Doe, Jane"))
                                ((id . "u-2") (display-name . "Bob"))))
    (expect (code-review-azdo-new-pr--ids nil "Doe Jane, Bob") :to-equal '("u-1" "u-2")))

  (it "auto-completes a new PR with a strategy its target allows"
    (let ((ctx (list :org "o" :project "p" :repo "r" :repo-id "rid"
                     :source "topic" :target "main")))
      (spy-on 'code-review-azdo-merge-policy :and-return-value '(("squash" "rebase")))
      (let ((code-review-azdo-merge-strategy nil))
        (expect (code-review-azdo-new-pr--strategy ctx) :to-equal "squash"))
      (let ((code-review-azdo-merge-strategy "noFastForward"))
        (expect (code-review-azdo-new-pr--strategy ctx) :to-equal "squash"))
      (let ((code-review-azdo-merge-strategy "rebase"))
        (expect (code-review-azdo-new-pr--strategy ctx) :to-equal "rebase"))
      (expect (azdo-core-get (oref (car (spy-calls-args-for 'code-review-azdo-merge-policy 0))
                                           raw-infos)
                                     'azdo 'target-ref)
              :to-equal "refs/heads/main"))))

(defun code-review-azdo-new-pr-test--setup ()
  "Create the remote and the clone; return (CLONE . BARE)."
  (let* ((bare (file-name-as-directory (make-temp-file "azdo-remote" t)))
         (clone (file-name-as-directory (make-temp-file "azdo-clone" t)))
         (git (lambda (&rest args) (apply #'code-review-azdo-test--git clone args)))
         (write (lambda (file text)
                  (make-directory (file-name-directory (expand-file-name file clone)) t)
                  (with-temp-file (expand-file-name file clone) (insert text)))))
    (code-review-azdo-test--git bare "init" "-q" "--bare" "-b" "main")
    (funcall git "init" "-q" "-b" "main")
    (funcall git "config" "user.email" "t@example.com")
    (funcall git "config" "user.name" "T")
    (funcall git "remote" "add" "origin" "https://dev.azure.com/o/p/_git/r")
    (funcall git "config" (format "url.%s.insteadOf" bare) "https://dev.azure.com/o/p/_git/r")
    (funcall write "README" "base\n")
    (funcall write ".azuredevops/pull_request_template.md" "## What?\n")
    (funcall write "docs/pull_request_template/branches/features.md" "## Feature PR\n")
    (funcall git "add" ".")
    (funcall git "commit" "-q" "-m" "base")
    (funcall git "push" "-q" "origin" "main")
    (funcall git "checkout" "-q" "-b" "features/x")
    (funcall git "push" "-q" "origin" "features/x")
    (funcall git "checkout" "-q" "-b" "topics/me/fix_freeze")
    (funcall write "a.c" "1\n")
    (funcall git "add" ".")
    (funcall git "commit" "-q" "-m" "fix: freeze" "-m" "Because ISRs.")
    (cons clone bare)))

(describe "Opening a PR"
  :var (clone bare opened)
  (before-each
    (pcase-let ((`(,c . ,b) (code-review-azdo-new-pr-test--setup)))
      (setq clone c bare b opened nil))
    (code-review-azdo-test--valid-token)
    (setq code-review-azdo-test--requests nil)
    (clrhash code-review-azdo-new-pr--repositories)
    (spy-on 'code-review-azdo-new-pr--repository :and-return-value '("repo-guid" . "main"))
    (spy-on 'code-review-azdo-new-pr--existing)
    (spy-on 'code-review-azdo--refresh-people)
    (spy-on 'code-review-azdo--open
            :and-call-fake (lambda (_o _p _r id &rest _) (setq opened id))))
  (after-each
    (when-let* ((b (get-buffer code-review-azdo-new-pr--buffer-name)))
      (with-current-buffer b (code-review-comment--close)))
    (delete-other-windows)
    (delete-directory clone t)
    (delete-directory bare t))

  (cl-flet ((edit (args)
              (let ((default-directory clone))
                (code-review-azdo-new-pr-edit args))
              (code-review-azdo-test--wait
               (lambda () (get-buffer code-review-azdo-new-pr--buffer-name)) 10)))

    (it "knows when the source must be pushed"
      (let ((ctx (list :dir clone :remote "origin" :source "topics/me/fix_freeze")))
        (expect (code-review-azdo-new-pr--push-state ctx) :to-be 'missing)
        (code-review-azdo-test--git clone "push" "-q" "origin" "topics/me/fix_freeze")
        (expect (code-review-azdo-new-pr--push-state ctx) :to-be 'pushed)
        (code-review-azdo-test--git clone "commit" "-q" "--allow-empty" "-m" "more")
        (expect (code-review-azdo-new-pr--push-state ctx) :to-be 'ahead)
        ;; someone else pushed a commit we do not have: the branches diverged
        (let* ((remote-head (car (split-string (code-review-azdo-test--git
                                                clone "ls-remote" "origin"
                                                "refs/heads/topics/me/fix_freeze"))))
               (theirs (code-review-azdo-test--git clone "commit-tree" "HEAD^{tree}"
                                                   "-p" remote-head "-m" "theirs")))
          (code-review-azdo-test--git clone "push" "-q" "origin"
                                      (format "%s:refs/heads/topics/me/fix_freeze" theirs)))
        (expect (code-review-azdo-new-pr--push-state ctx) :to-throw 'user-error)))

    (it "sends nothing when you decline to push"
      (spy-on 'y-or-n-p :and-return-value nil)
      (spy-on 'code-review-azdo-new-pr--push)
      (let ((default-directory clone))
        (code-review-azdo-new-pr-edit '("--source=topics/me/fix_freeze")))
      (expect 'code-review-azdo-new-pr--push :not :to-have-been-called)
      (expect (get-buffer code-review-azdo-new-pr--buffer-name) :to-be nil)
      (expect code-review-azdo-test--requests :to-be nil))

    (it "pushes after asking, then opens the prefilled editor full frame"
      (spy-on 'y-or-n-p :and-return-value t)
      (spy-on 'magit-run-git-async
              :and-call-fake (lambda (&rest args)
                               (apply #'code-review-azdo-test--git clone args)
                               (start-process "fake-push" nil "true")))
      (spy-on 'magit-process-sentinel)
      (expect (edit '("--source=topics/me/fix_freeze")))
      (expect (car (spy-calls-args-for 'magit-run-git-async 0))
              :to-equal "push")
      (expect (code-review-azdo-test--git clone "ls-remote" "origin" "refs/heads/topics/me/fix_freeze")
              :not :to-equal "")
      (with-current-buffer code-review-azdo-new-pr--buffer-name
        ;; one commit: its subject is the title; the default template the body
        (expect (buffer-string) :to-equal "fix: freeze\n\n## What?\n")
        (expect (eval (cadr (list nil header-line-format)) t) :to-match "create the PR into main")
        ;; mentions inserted with C-c @ show who they are
        (expect (car code-review-comment--mention-keyword) :to-equal code-review-azdo--mention-regexp)
        (expect (length (window-list)) :to-equal 2)
        (expect (with-current-buffer code-review-comment--context-buffer-name (buffer-string))
                :to-match "topics/me/fix_freeze → main")))

    (it "targets the source's upstream branch by default, else the default branch"
      (let ((default-directory clone)
            (code-review-azdo-new-pr-target 'upstream))
        ;; no upstream yet
        (expect (code-review-azdo-new-pr--default-target "origin" "topics/me/fix_freeze" "main")
                :to-equal "main")
        (code-review-azdo-test--git clone "branch" "-q" "-u" "origin/features/x")
        (expect (code-review-azdo-new-pr--default-target "origin" "topics/me/fix_freeze" "main")
                :to-equal "features/x")
        (expect (plist-get (code-review-azdo-new-pr--context '("--source=topics/me/fix_freeze"))
                           :target)
                :to-equal "features/x")
        ;; tracking itself on the remote: not a target
        (code-review-azdo-test--git clone "push" "-q" "-u" "origin" "topics/me/fix_freeze")
        (expect (code-review-azdo-new-pr--default-target "origin" "topics/me/fix_freeze" "main")
                :to-equal "main")
        (let ((code-review-azdo-new-pr-target 'default-branch))
          (code-review-azdo-test--git clone "branch" "-q" "-u" "origin/features/x")
          (expect (code-review-azdo-new-pr--default-target "origin" "topics/me/fix_freeze" "main")
                  :to-equal "main"))
        (let ((code-review-azdo-new-pr-target "release"))
          (expect (code-review-azdo-new-pr--default-target "origin" "topics/me/fix_freeze" "main")
                  :to-equal "release"))))

    (it "uses the template of the target branch"
      (code-review-azdo-test--git clone "push" "-q" "origin" "topics/me/fix_freeze")
      (expect (edit '("--source=topics/me/fix_freeze" "--target=features/x")))
      (with-current-buffer code-review-azdo-new-pr--buffer-name
        (expect (buffer-string) :to-equal "fix: freeze\n\n## Feature PR\n")))

    (it "offers to open an existing PR instead"
      (spy-on 'code-review-azdo-new-pr--existing :and-return-value '((pullRequestId . 12)))
      (spy-on 'y-or-n-p :and-return-value t)
      (let ((default-directory clone))
        (code-review-azdo-new-pr-edit '("--source=topics/me/fix_freeze")))
      (expect opened :to-equal 12)
      (expect (get-buffer code-review-azdo-new-pr--buffer-name) :to-be nil))

    (it "creates the PR with its options and opens its review"
      (code-review-azdo-test--git clone "push" "-q" "origin" "topics/me/fix_freeze")
      (spy-on 'code-review-azdo-new-pr--ids
              :and-call-fake (lambda (_ctx names)
                               (mapcar (lambda (n) (concat "id-" n))
                                       (split-string (or names "") ", *" t))))
      (let* ((cache-dir (make-temp-file "azdo-new-pr-cache" t))
             (code-review-azdo-db-file (expand-file-name "c.sqlite" cache-dir))
             (azdo-core-request-function
              (code-review-azdo-test--fake-http
               (lambda (method url _body)
                 (cond ((string-match-p "connectionData" url)
                        '(200 . "{\"authenticatedUser\":{\"id\":\"me-id\"}}"))
                       ((equal method "POST")
                        (cons 200 (json-serialize
                                   '((pullRequestId . 77) (title . "fix: freeze")
                                     (status . "active")
                                     (sourceRefName . "refs/heads/topics/me/fix_freeze")
                                     (targetRefName . "refs/heads/main")))))
                       (t '(200 . "{}")))))))
        (unwind-protect
            (progn
              (expect (edit '("--source=topics/me/fix_freeze" "--draft" "--reviewers=Bob, Ann"
                              "--required=Core" "--work-items=12, 13" "--auto-complete")))
              (with-current-buffer code-review-azdo-new-pr--buffer-name
                (goto-char (point-max))
                (insert "More.\n")
                (code-review-azdo-new-pr-create))
              (expect (code-review-azdo-test--wait (lambda () opened) 10))
              (expect opened :to-equal 77)
              (let ((post (seq-find (lambda (r) (equal (plist-get r :method) "POST"))
                                    code-review-azdo-test--requests))
                    (patch (seq-find (lambda (r) (equal (plist-get r :method) "PATCH"))
                                     code-review-azdo-test--requests)))
                (expect (plist-get post :url) :to-match "p/_apis/git/repositories/repo-guid/pullrequests")
                (expect (plist-get post :body)
                        :to-equal '((sourceRefName . "refs/heads/topics/me/fix_freeze")
                                    (targetRefName . "refs/heads/main")
                                    (title . "fix: freeze")
                                    (description . "## What?\nMore.")
                                    (isDraft . t)
                                    (reviewers ((id . "id-Bob") (isRequired . :false))
                                               ((id . "id-Ann") (isRequired . :false))
                                               ((id . "id-Core") (isRequired . t)))
                                    (workItemRefs ((id . "12")) ((id . "13")))))
                (expect (plist-get patch :url) :to-match "pullRequests/77")
                (expect (alist-get 'autoCompleteSetBy (plist-get patch :body))
                        :to-equal '((id . "me-id"))))
              (expect (get-buffer code-review-azdo-new-pr--buffer-name) :to-be nil)
              (expect (mapcar (lambda (p) (alist-get 'pullRequestId p))
                              (code-review-azdo-db-prs "o/p/r"))
                      :to-equal '(77)))
          (code-review-azdo-db-close)
          (delete-directory cache-dir t))))

    (it "keeps the editor and its text when creating fails"
      (code-review-azdo-test--git clone "push" "-q" "origin" "topics/me/fix_freeze")
      (spy-on 'message)
      (let ((azdo-core-request-function
             (code-review-azdo-test--fake-http
              (lambda (&rest _) '(409 . "{\"message\":\"An active pull request already exists.\"}")))))
        (expect (edit '("--source=topics/me/fix_freeze")))
        (with-current-buffer code-review-azdo-new-pr--buffer-name
          (code-review-azdo-new-pr-create))
        (expect (code-review-azdo-test--wait
                 (lambda () (spy-calls-any 'message)) 5))
        (expect (with-current-buffer code-review-azdo-new-pr--buffer-name (buffer-string))
                :to-match "fix: freeze")
        (expect opened :to-be nil)))

    (it "refuses an empty title or a too long description"
      (code-review-azdo-test--git clone "push" "-q" "origin" "topics/me/fix_freeze")
      (expect (edit '("--source=topics/me/fix_freeze")))
      (with-current-buffer code-review-azdo-new-pr--buffer-name
        (erase-buffer)
        (insert "\n\nbody")
        (expect (code-review-azdo-new-pr-create) :to-throw 'user-error)
        (erase-buffer)
        (insert "title\n\n" (make-string 4001 ?x))
        (expect (code-review-azdo-new-pr-create) :to-throw 'user-error)
        (expect code-review-azdo-test--requests :to-be nil)))

    (it "cancels, restoring the windows"
      (code-review-azdo-test--git clone "push" "-q" "origin" "topics/me/fix_freeze")
      (delete-other-windows)
      (split-window-right)
      (expect (edit '("--source=topics/me/fix_freeze")))
      (with-current-buffer code-review-azdo-new-pr--buffer-name
        (code-review-azdo-new-pr-cancel))
      (expect (get-buffer code-review-azdo-new-pr--buffer-name) :to-be nil)
      (expect (length (window-list)) :to-equal 2))))

(provide 'code-review-azdo-new-pr-test)
;;; code-review-azdo-new-pr-test.el ends here
