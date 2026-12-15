;;; code-review-forge-test.el --- What each forge does today -*- lexical-binding: t; -*-
;;; Commentary:
;; Characterization specs: they pin down how GitHub, GitLab, Bitbucket and
;; Azure DevOps differ in the places where code asks which forge a PR lives
;; in (the `code-review-<forge>-repo-p' tests), so those places can be
;; restructured without changing what users get.  Network calls are mocked
;; at the `code-review-diff-deferred' / `code-review-infos-deferred' boundary
;; and at `code-review-send-review' and friends.
;;; Code:

(require 'buttercup)
(require 'code-review)
(require 'code-review-azdo)

(defconst code-review-forge-test--forges '(github gitlab bitbucket azdo))

(defun code-review-forge-test--pr (forge &optional infos)
  "An in-memory PR of FORGE (a symbol), with raw-infos INFOS."
  (let ((pr (pcase forge
              ('github (code-review-github-repo :owner "o" :repo "r" :number "1"))
              ('gitlab (code-review-gitlab-repo :owner "o" :repo "r" :number "1"))
              ('bitbucket (code-review-bitbucket-repo :owner "o" :repo "r" :number "1"))
              ('azdo (code-review-azdo-repo :owner "o/p" :repo "r" :number 1)))))
    (oset pr title "Title")
    (when infos (oset pr raw-infos infos))
    pr))

(defvar code-review-forge-test--said nil
  "Strings passed to `message' by `code-review-forge-test--messages', newest first.")

(defun code-review-forge-test--messages (fn)
  "Call FN and return the strings passed to `message' meanwhile, oldest first."
  (let ((code-review-forge-test--said nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args)
                 (when fmt (push (apply #'format fmt args) code-review-forge-test--said)))))
      (funcall fn))
    (nreverse code-review-forge-test--said)))

(defun code-review-forge-test--wait (pred)
  "Spin the event loop until PRED is non-nil, at most 5 seconds."
  (let ((end (+ (float-time) 5)))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.01))
    (funcall pred)))

;;; Detection

(describe "Building the PR object of a forge"
  (before-each
    (spy-on 'code-review-azdo-local-repo :and-return-value "/tmp/"))
  (dolist (case '((github code-review-github-repo-p "o" "r")
                  (gitlab code-review-gitlab-repo-p "o" "r")
                  (bitbucket code-review-bitbucket-repo-p "o" "r")
                  (azdo code-review-azdo-repo-p "o/p" "r")))
    (it (format "creates a %s repo" (car case))
      (code-review-utils-build-obj
       `((forge . ,(car case)) (owner . ,(nth 2 case)) (repo . ,(nth 3 case)) (num . "7")))
      (let ((pr (code-review-db-get-pullreq)))
        (dolist (p '(code-review-github-repo-p code-review-gitlab-repo-p
                     code-review-bitbucket-repo-p code-review-azdo-repo-p))
          (expect (funcall p pr) :to-equal (eq p (nth 1 case))))
        (expect (oref pr owner) :to-equal (nth 2 case))
        (expect (oref pr repo) :to-equal (nth 3 case)))))
  (it "refuses unknown forges"
    (expect (code-review-utils-build-obj '((forge . svn) (owner . "o") (repo . "r") (num . "7")))
            :to-throw 'error '("Forge not supported"))))

;;; Dispatch

(describe "The forge generics"
  (dolist (case '((github "Github" code-review-submit-github-review-p code-review-submit-github-replies-p
                          (comment-review-without-feedback title milestone request-review suggestion
                                                           promote-comment-to-issue))
                  (gitlab "Gitlab" code-review-submit-gitlab-review-p code-review-submit-gitlab-replies-p
                          (comment-review-without-feedback title))
                  (azdo "Azure DevOps" code-review-submit-azdo-review-p code-review-submit-azdo-replies-p
                        (comment-review-without-feedback title suggestion suggestion-range))
                  (bitbucket "Bitbucket" code-review-submit-bitbucket-review-p
                             code-review-submit-bitbucket-replies-p
                             ())))
    (describe (format "for %s" (car case))
      :var (pr)
      (before-each (setq pr (code-review-forge-test--pr (car case))))
      (it "has a name" (expect (code-review-forge-name pr) :to-equal (nth 1 case)))
      (it "makes review and replies objects"
        (expect (funcall (nth 2 case) (code-review-make-review-obj pr)) :to-be-truthy)
        (expect (funcall (nth 3 case) (code-review-make-replies-obj pr)) :to-be-truthy))
      (it "supports what it should"
        (dolist (feature '(comment-review-without-feedback title milestone request-review
                                                           suggestion suggestion-range
                                                           promote-comment-to-issue nonsense))
          (expect (code-review-supports-p pr feature)
                  :to-equal (and (memq feature (nth 4 case)) t)))))))

;;; Submitting

(describe "The review and replies objects"
  (dolist (case '((github code-review-submit-github-review-p code-review-submit-github-replies-p)
                  (gitlab code-review-submit-gitlab-review-p code-review-submit-gitlab-replies-p)
                  (bitbucket code-review-submit-bitbucket-review-p code-review-submit-bitbucket-replies-p)
                  (azdo code-review-submit-azdo-review-p code-review-submit-azdo-replies-p)))
    (it (format "are the %s ones" (car case))
      (let ((pr (code-review-forge-test--pr (car case)))
            (code-review-buffer-name "*code-review-forge-test*")
            review)
        (spy-on 'code-review-db-get-pullreq :and-return-value pr)
        (spy-on 'code-review-send-review :and-call-fake (lambda (obj _cb) (setq review obj)))
        (with-current-buffer (get-buffer-create code-review-buffer-name)
          (code-review--submit "APPROVE"))
        (expect (funcall (nth 1 case) review) :to-be-truthy)
        (expect (oref review pr) :to-be pr)
        (expect (oref review state) :to-equal "APPROVE")
        (let ((replies (code-review--replies-object pr)))
          (expect (funcall (nth 2 case) replies) :to-be-truthy)
          (expect (oref replies pr) :to-be pr)))))

  (describe "needing feedback"
    (let ((code-review-buffer-name "*code-review-forge-test*"))
      (dolist (case '((github "COMMENT" nil) (gitlab "COMMENT" nil) (azdo "COMMENT" nil)
                      (bitbucket "COMMENT" t)
                      (github "REQUEST_CHANGES" t) (gitlab "REQUEST_CHANGES" t)
                      (bitbucket "REQUEST_CHANGES" t) (azdo "REQUEST_CHANGES" t)
                      (github "APPROVE" nil) (gitlab "APPROVE" nil)
                      (bitbucket "APPROVE" nil) (azdo "APPROVE" nil)))
        (it (format "%s %s: %s" (car case) (nth 1 case) (if (nth 2 case) "required" "not required"))
          (let ((pr (code-review-forge-test--pr (car case))) messages)
            (spy-on 'code-review-db-get-pullreq :and-return-value pr)
            (spy-on 'code-review-send-review)
            (with-current-buffer (get-buffer-create code-review-buffer-name)
              (setq messages (code-review-forge-test--messages
                              (lambda () (code-review--submit (nth 1 case))))))
            (if (nth 2 case)
                (progn (expect 'code-review-send-review :not :to-have-been-called)
                       (expect messages :to-equal
                               '("You must provide a feedback msg before submit your Review.")))
              (expect 'code-review-send-review :to-have-been-called))))))))

;;; Not supported

(describe "Commands only some forges support"
  (let (pr)
    (before-each
      (spy-on 'code-review-comment--display)
      (spy-on 'code-review-comment-mode)
      (spy-on 'code-review-comment-add-or-edit)
      (spy-on 'code-review--build-buffer)
      (spy-on 'code-review-db-update)
      (spy-on 'code-review-get-milestones)
      (spy-on 'code-review-request-reviews)
      (spy-on 'magit-current-section :and-return-value (magit-section :type 'hunk))
      (spy-on 'code-review-db-get-pullreq :and-call-fake (lambda () pr)))

    (cl-flet ((run (forge command)
                (setq pr (code-review-forge-test--pr forge))
                (with-temp-buffer
                  (insert "- @someone")
                  (code-review-forge-test--messages command))))

      (describe "setting the title"
        (dolist (forge '(github gitlab azdo))
          (it (format "opens the comment buffer for %s" forge)
            (expect (run forge #'code-review-set-title) :to-equal nil)
            (expect 'code-review-comment-mode :to-have-been-called)))
        (it "is not supported in Bitbucket"
          (expect (run 'bitbucket #'code-review-set-title)
                  :to-equal '("Not supported in Bitbucket yet."))
          (expect 'code-review-comment-mode :not :to-have-been-called)))

      (describe "setting the milestone"
        (it "asks Github for them"
          (expect (run 'github #'code-review-set-milestone) :to-equal '("No milestone found."))
          (expect 'code-review-get-milestones :to-have-been-called))
        (dolist (case '((gitlab . "Gitlab") (bitbucket . "Bitbucket") (azdo . "Azure DevOps")))
          (it (format "is not supported in %s" (cdr case))
            (expect (run (car case) #'code-review-set-milestone)
                    :to-equal (list (format "Not supported in %s yet." (cdr case))))
            (expect 'code-review-get-milestones :not :to-have-been-called))))

      (describe "requesting a review at point"
        (it "works in Github"
          (expect (run 'github #'code-review-request-review-at-point) :to-equal nil)
          (expect 'code-review-request-reviews :to-have-been-called-with "someone"))
        (dolist (case '((gitlab . "Gitlab") (bitbucket . "Bitbucket") (azdo . "Azure DevOps")))
          (it (format "is not supported in %s" (cdr case))
            (expect (run (car case) #'code-review-request-review-at-point)
                    :to-equal (list (format "Not supported in %s yet." (cdr case))))
            (expect 'code-review-request-reviews :not :to-have-been-called))))

      (describe "setting the status of the thread at point"
        (it "asks Azure DevOps"
          (spy-on 'completing-read :and-return-value "fixed")
          (spy-on 'code-review-azdo--current-pr :and-call-fake (lambda () pr))
          (spy-on 'code-review-azdo--thread-at-point :and-return-value 7)
          (spy-on 'code-review-azdo--run-all)
          (run 'azdo #'code-review-set-thread-status)
          (expect 'completing-read :to-have-been-called)
          (expect 'code-review-azdo--run-all :to-have-been-called))
        (dolist (case '((github . "Github") (gitlab . "Gitlab") (bitbucket . "Bitbucket")))
          (it (format "is not supported in %s" (cdr case))
            (spy-on 'code-review-azdo-set-thread-status)
            (expect (run (car case) #'code-review-set-thread-status)
                    :to-equal (list (format "Not supported in %s yet." (cdr case))))
            (expect 'code-review-azdo-set-thread-status :not :to-have-been-called))))

      (describe "adding a code suggestion"
        (dolist (forge '(github azdo))
          (it (format "works in %s" forge)
            (expect (run forge #'code-review-comment-code-suggestion) :to-equal nil)
            (expect 'code-review-comment-add-or-edit :to-have-been-called-with t)))
        (dolist (case '((gitlab . "Gitlab") (bitbucket . "Bitbucket")))
          (it (format "is not supported in %s" (cdr case))
            (expect (run (car case) #'code-review-comment-code-suggestion)
                    :to-equal (list (format "Not supported in %s yet." (cdr case))))
            (expect 'code-review-comment-add-or-edit :not :to-have-been-called))))

      (describe "promoting a comment to an issue"
        (it "is not supported in Gitlab"
          (expect (run 'gitlab #'code-review-promote-comment-at-point-to-new-issue)
                  :to-equal '("Promote comment to issue not supported in Gitlab yet.")))
        (it "is not supported in Bitbucket"
          (expect (run 'bitbucket #'code-review-promote-comment-at-point-to-new-issue)
                  :to-equal '("Promote comment to issue not supported in Bitbucket yet.")))
        (it "is not supported in Azure DevOps"
          (expect (run 'azdo #'code-review-promote-comment-at-point-to-new-issue)
                  :to-equal '("Promote comment to issue not supported in Azure DevOps yet."))))

      (describe "merging"
        (dolist (strategy '(("merge" . code-review-merge-merge)
                            ("rebase" . code-review-merge-rebase)
                            ("squash" . code-review-merge-squash)))
          (it (format "with %s merges and refreshes a Github PR" (car strategy))
            (spy-on 'code-review-merge)
            (expect (run 'github (cdr strategy)) :to-equal nil)
            (expect 'code-review-merge :to-have-been-called-with pr (car strategy))
            (expect (oref pr state) :to-equal "MERGED")
            (expect 'code-review--build-buffer :to-have-been-called))
          (it (format "with %s only merges an Azure DevOps PR" (car strategy))
            (spy-on 'code-review-merge)
            (expect (run 'azdo (cdr strategy)) :to-equal nil)
            (expect 'code-review-merge :to-have-been-called-with pr (car strategy))
            (expect 'code-review--build-buffer :not :to-have-been-called))
          (it (format "with %s is not supported in Gitlab" (car strategy))
            (expect (run 'gitlab (cdr strategy))
                    :to-equal '("Not supported in Gitlab yet.")))
          (it (format "with %s is not supported in Bitbucket" (car strategy))
            (expect (run 'bitbucket (cdr strategy))
                    :to-equal '("Not supported in Bitbucket yet."))))))))

(describe "The interface methods a forge does not implement"
  (dolist (case '((gitlab "Gitlab") (bitbucket "Bitbucket")))
    (let ((forge (car case)) (name (cadr case)))
      (it (format "say so and return nil in %s" name)
        (let ((pr (code-review-forge-test--pr forge)))
          (dolist (call (list (lambda () (code-review-get-assignable-users pr))
                              (lambda () (code-review-get-assignees pr))
                              (lambda () (code-review-send-assignee pr #'ignore))
                              (lambda () (code-review-get-milestones pr))
                              (lambda () (code-review-send-milestone pr #'ignore))
                              (lambda () (code-review-send-description pr #'ignore))
                              (lambda () (code-review-send-reaction pr "comment" 1 "HEART"))
                              (lambda () (code-review-merge pr "merge"))))
            (let (value)
              (expect (code-review-forge-test--messages
                       (lambda () (setq value (funcall call))))
                      :to-equal (list (format "Not supported in %s yet." name)))
              (expect value :to-be nil)))))))
  (it "say so and return nil for what Bitbucket cannot do at all"
    (let ((pr (code-review-forge-test--pr 'bitbucket)))
      (dolist (call (list (lambda () (code-review-get-labels pr))
                          (lambda () (code-review-send-labels pr #'ignore))
                          (lambda () (code-review-send-title pr #'ignore))
                          (lambda () (code-review-new-issue-comment pr "body" #'ignore))
                          (lambda () (code-review-new-code-comment pr nil #'ignore))))
        (let (value)
          (expect (code-review-forge-test--messages
                   (lambda () (setq value (funcall call))))
                  :to-equal '("Not supported in Bitbucket yet."))
          (expect value :to-be nil)))))
  (it "signal a user error in Azure DevOps"
    (let ((pr (code-review-forge-test--pr 'azdo)))
      (expect (code-review-get-labels pr) :to-throw 'user-error)
      (expect (code-review-get-assignees pr) :to-throw 'user-error)
      (expect (code-review-get-milestones pr) :to-throw 'user-error)
      (expect (code-review-send-reaction pr "c" 1 "r") :to-throw 'user-error))))

;;; Building the buffer

(defun code-review-forge-test--said-p (regexp)
  "Return a predicate: was something matching REGEXP said so far?"
  (lambda ()
    (seq-some (lambda (m) (string-match-p regexp m)) code-review-forge-test--said)))

(describe "Fetching a review"
  :var (diff infos)
  (before-each
    (spy-on 'code-review--trigger-hooks)
    (spy-on 'code-review-azdo--refresh-people)
    (spy-on 'code-review-azdo--refresh-merge-policy)
    (spy-on 'code-review-azdo-local-repo :and-return-value "/tmp/")
    (spy-on 'code-review-diff-deferred :and-call-fake (lambda (_) (deferred:succeed diff)))
    (spy-on 'code-review-infos-deferred
            :and-call-fake (lambda (_obj &optional fallback?)
                             (deferred:succeed (if fallback? (cdr infos) (car infos))))))

  (cl-flet ((fetch (forge &optional until)
              ;; Open a review of FORGE, wait for UNTIL (default: the
              ;; buffer was drawn) and return what was said meanwhile.
              (let ((code-review-section-full-refresh? t)
                    (code-review-azdo-markdown-command nil))
                (code-review-utils-build-obj
                 `((forge . ,forge) (owner . ,(if (eq forge 'azdo) "o/p" "o")) (repo . "r") (num . "1")))
                (spy-on 'code-review-utils--log)
                (seq-remove
                 (lambda (m) (string-prefix-p "Fetch diff PR" m))
                 (code-review-forge-test--messages
                  (lambda ()
                    (code-review--build-buffer "*code-review-forge-test*")
                    (expect (code-review-forge-test--wait
                             (or until (lambda () (spy-calls-any 'code-review--trigger-hooks))))
                            :to-be-truthy)))))))

    (describe "from Github"
      (before-each
        (setq diff '((message . "diff --git a/f b/f\n--- a/f\n+++ b/f\n@@ -1 +1 @@\n-a\n+b\n")))
        (setq infos (cons '((data (repository (pullRequest (headRefOid . "abc") (title . "Full")
                                                           (state . "OPEN")))))
                          '((data (repository (pullRequest (headRefOid . "abc") (title . "Fallback")
                                                           (state . "OPEN"))))))))
      (it "stores the diff without prefixes and the complete infos"
        (expect (fetch 'github) :to-equal nil)
        (expect (code-review-db--pullreq-raw-diff)
                :to-equal "diff --git f f\n--- f\n+++ f\n@@ -1 +1 @@\n-a\n+b")
        (expect (alist-get 'title (code-review-db--pullreq-raw-infos)) :to-equal "Full"))
      (it "stores the fallback infos when the complete query failed"
        (setq infos (cons '((errors . "too much")) (cdr infos)))
        (expect (fetch 'github) :to-equal
                '("GraphQL Github data contains errors. See `code-review-log-file' for details."))
        (expect (alist-get 'title (code-review-db--pullreq-raw-infos)) :to-equal "Fallback"))
      (it "refuses infos without the head commit"
        (setq infos (cons '((data (repository (pullRequest (title . "x"))))) nil))
        (expect (fetch 'github (code-review-forge-test--said-p "^Got an error"))
                :to-equal '("Got an error from your VC provider. Check `code-review-log-file'."))
        (expect 'code-review--trigger-hooks :not :to-have-been-called))
      (it "asks for a token when it is missing"
        (setq diff '(error "Required Github token (set it)"))
        (expect (fetch 'github (code-review-forge-test--said-p "^Required"))
                :to-equal '("Required Github token. Look at the README for how to setup your Personal Access Token"))))

    (describe "from Gitlab"
      (it "stores the fixed diff and infos"
        (setq diff '((changes . (((old_path . "f") (new_path . "f") (new_file . nil)
                                  (renamed_file . nil) (deleted_file . nil)
                                  (diff . "@@ -1 +1 @@\n-a\n+b\n"))))))
        (setq infos (cons '((data (repository (pullRequest (title . "MR")
                                                           (comments (nodes))
                                                           (commitCount . 1)
                                                           (commitsWithoutMergeCommits (nodes))))))
                          nil))
        (expect (fetch 'gitlab) :to-equal nil)
        (expect (code-review-db--pullreq-raw-diff) :to-match "^diff --git f f$")
        (expect (alist-get 'title (code-review-db--pullreq-raw-infos)) :to-equal "MR")
        (expect (alist-get 'totalCount (alist-get 'commits (code-review-db--pullreq-raw-infos)))
                :to-equal 1)
        (expect (assoc "f" code-review-gitlab-line-diff-mapping) :to-be-truthy))
      (it "asks for a token when it is missing"
        (setq diff '(error "Required Gitlab token (set it)"))
        (expect (fetch 'gitlab (code-review-forge-test--said-p "^Required"))
                :to-equal '("Required Gitlab token. Look at the README for how to setup your Personal Access Token"))))

    (describe "from Bitbucket"
      (it "stores the diff without prefixes and the converted infos"
        (setq diff '((message . "diff --git a/f b/f\n--- a/f\n+++ b/f\n@@ -1 +1 @@\n-a\n+b\n")))
        (setq infos (cons '((title . "PR") (id . 3) (state . "OPEN")
                            (author (nickname . "nick"))
                            (source (commit (hash . "abc")) (branch (name . "feat")))
                            (destination (branch (name . "main")))
                            (comments (nodes)) (reviews (nodes)))
                          nil))
        (expect (fetch 'bitbucket) :to-equal nil)
        (expect (code-review-db--pullreq-raw-diff)
                :to-equal "diff --git f f\n--- f\n+++ f\n@@ -1 +1 @@\n-a\n+b")
        (let ((stored (code-review-db--pullreq-raw-infos)))
          (expect (alist-get 'title stored) :to-equal "PR")
          (expect (alist-get 'number stored) :to-equal 3)
          (expect (alist-get 'baseRefName stored) :to-equal "main")
          (expect (alist-get 'headRefName stored) :to-equal "feat")
          (expect (alist-get 'login (alist-get 'author stored)) :to-equal "nick")))
      (it "asks for a token when it is missing"
        (setq diff '(error "Required Bitbucket token (set it)"))
        (expect (fetch 'bitbucket (code-review-forge-test--said-p "^Required"))
                :to-equal '("Required Bitbucket token. Look at the README for how to setup your Personal Access Token"))))

    (describe "from Azure DevOps"
      (it "stores the diff and the normalized infos"
        (setq diff "diff --git f f\n--- f\n+++ f\n@@ -1 +1 @@\n-a\n+b\n")
        (setq infos (cons '((pr (pullRequestId . 1) (title . "AZ") (status . "active")
                                (sourceRefName . "refs/heads/h") (targetRefName . "refs/heads/m"))
                            (threads (value)))
                          nil))
        (fetch 'azdo)
        (expect (code-review-db--pullreq-raw-diff) :to-equal diff)
        (expect (alist-get 'title (code-review-db--pullreq-raw-infos)) :to-equal "AZ")))))

;;; Conversation

(describe "The conversation section"
  (cl-flet ((render (forge infos)
              (let ((pr (code-review-forge-test--pr forge infos))
                    (code-review-section-indent-width 2)
                    (code-review-fill-column 70))
                (with-temp-buffer
                  (magit-insert-section (code-review--root-section)
                    (code-review--insert-conversation-section pr))
                  ;; the time zone is the user's
                  (replace-regexp-in-string
                   " - [A-Z][a-z]+ [0-9]+, [0-9]+, [0-9:]+" " - <time>"
                   (buffer-substring-no-properties (point-min) (point-max)))))))

    (it "lists Github comments and non-empty reviews by date, with reactions"
      (expect (render 'github
                      '((comments (nodes ((author (login . "alice")) (bodyHTML . "hello")
                                          (databaseId . 1) (createdAt . "2021-01-02T10:00:00Z")
                                          (typename . "IssueComment")
                                          (reactions (nodes ((id . "x") (content . "THUMBS_UP")))))))
                        (reviews (nodes ((author (login . "bob")) (bodyHTML . "review")
                                         (databaseId . 2) (createdAt . "2021-01-01T10:00:00Z"))
                                        ((author (login . "eve")) (bodyHTML . "")
                                         (databaseId . 3) (createdAt . "2021-01-03T10:00:00Z"))))))
              :to-equal "@bob - <time>\n\n review\n\n@alice - <time>\n\n hello\n:+1: 1 \n\n\n\n"))
    (it "says when Github has none"
      (expect (render 'github '((comments (nodes)))) :to-equal "No conversation found.\n\n"))
    (it "groups Gitlab comments in threads"
      (expect (render 'gitlab
                      '((comments (nodes ((author (login . "alice")) (bodyHTML . "hello")
                                          (databaseId . 1) (createdAt . "2021-01-02T10:00:00Z")
                                          (discussion (id . "d1")))
                                         ((author (login . "bob")) (bodyHTML . "re")
                                          (databaseId . 2) (createdAt . "2021-01-03T10:00:00Z")
                                          (discussion (id . "d1")))
                                         ((author (login . "carol")) (bodyHTML . "other")
                                          (databaseId . 3) (createdAt . "2021-01-03T10:00:00Z")
                                          (discussion (id . "d2")))))))
              :to-equal (concat "New Thread\n@alice - <time>\n hello\n\n@bob - <time>\n re\n\n"
                                "New Thread\n@carol - <time>\n other\n\n")))
    (it "lists Bitbucket comments by date, and nothing when there are none"
      (expect (render 'bitbucket
                      '((comments (nodes ((author (login . "alice")) (bodyHTML . "second")
                                          (databaseId . 1) (createdAt . "2021-01-02T10:00:00Z"))
                                         ((author (login . "bob")) (bodyHTML . "first")
                                          (databaseId . 2) (createdAt . "2021-01-01T10:00:00Z"))))))
              :to-equal "@bob - <time>\n\n first\n\n@alice - <time>\n\n second\n\n")
      (expect (render 'bitbucket '((comments (nodes)))) :to-equal ""))
    (it "groups Azure DevOps comments in threads with their status"
      (expect (render 'azdo
                      '((comments (nodes ((author (login . "alice")) (bodyHTML . "hello")
                                          (databaseId . 1) (createdAt . "2021-01-02T10:00:00Z")
                                          (azdo-thread-id . 7) (azdo-thread-status . "active")
                                          (azdo-new . t))
                                         ((author (login . "bob")) (bodyHTML . "re")
                                          (databaseId . 2) (createdAt . "2021-01-03T10:00:00Z")
                                          (azdo-thread-id . 7))))))
              :to-equal "Thread #7 active NEW\n@alice - <time>\n hello\n\n@bob - <time>\n re\n\n\n")
      (expect (render 'azdo '((comments (nodes)))) :to-equal "No conversation found.\n\n"))))

(describe "The PR revisions in a local clone"
  (it "compares with the target branch of the PR's remote, not origin's"
    (let* ((dir (file-name-as-directory (make-temp-file "cr-revs" t)))
           (default-directory dir))
      (unwind-protect
          (cl-flet ((git (&rest args)
                      (with-temp-buffer
                        (unless (zerop (apply #'process-file "git" nil t nil args))
                          (error "git %S: %s" args (buffer-string)))
                        (string-trim (buffer-string)))))
            (git "init" "-q" "-b" "main")
            (git "config" "user.email" "t@t")
            (git "config" "user.name" "t")
            (git "commit" "-q" "--allow-empty" "-m" "stale")
            (let ((stale (git "rev-parse" "HEAD")))
              (git "commit" "-q" "--allow-empty" "-m" "base")
              (let ((base (git "rev-parse" "HEAD")))
                (git "commit" "-q" "--allow-empty" "-m" "head")
                (let ((head (git "rev-parse" "HEAD")))
                  (git "remote" "add" "origin" "https://example.com/me/fork.git")
                  (git "remote" "add" "upstream" "git@example.com:o/r.git")
                  (git "update-ref" "refs/remotes/origin/main" stale)
                  (git "update-ref" "refs/remotes/upstream/main" base)
                  (let ((pr (code-review-forge-test--pr
                             'github `((headRefOid . ,head) (baseRefName . "main")))))
                    (expect (code-review-revisions pr dir) :to-equal (cons base head)))
                  ;; no remote matches: origin, as before
                  (git "remote" "set-url" "upstream" "git@example.com:x/y.git")
                  (let ((pr (code-review-forge-test--pr
                             'github `((headRefOid . ,head) (baseRefName . "main")))))
                    (expect (code-review-revisions pr dir) :to-equal (cons stale head)))))))
        (delete-directory dir t)))))

(provide 'code-review-forge-test)
;;; code-review-forge-test.el ends here
