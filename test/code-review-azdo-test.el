;;; code-review-azdo-test.el --- Specs of the Azure DevOps backend -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(require 'code-review-azdo-test-util)

(describe "URL parsing"
  (it "is used by code-review-utils-pr-from-url"
    (let ((alist (code-review-utils-pr-from-url
                  "https://dev.azure.com/myorg/proj/_git/repo/pullrequest/42")))
      (expect (alist-get 'forge alist) :to-be 'azdo)
      (expect (alist-get 'owner alist) :to-equal "myorg/proj")
      (expect (alist-get 'num alist) :to-equal 42))))

(describe "Diff line mapping"
  (it "maps file lines to diff positions and back"
    (let* ((tables (code-review-azdo-diff-tables (code-review-azdo-test--diff)))
           (main (cdr (assoc "src/main.c" tables))))
      (expect (mapcar #'car tables) :to-equal '("src/main.c" "README.md"))
      (expect (code-review-azdo-line->position main 1) :to-be 1)
      (expect (code-review-azdo-line->position main 2 t) :to-be 2)
      (expect (code-review-azdo-line->position main 3) :to-be 4)
      (expect (code-review-azdo-line->position main 4) :to-be 5)
      (expect (code-review-azdo-line->position main 40) :to-be nil)
      (expect (code-review-azdo-position->line main 3 "ADDED") :to-equal '(right . 2))
      (expect (code-review-azdo-position->line main 2 "REMOVED") :to-equal '(left . 2))
      (expect (code-review-azdo-position->line main 5 "UNCHANGED") :to-equal '(right . 4))
      (expect (code-review-azdo-position->line main 99 "ADDED") :to-be nil)))
  (it "gives \"\\ No newline at end of file\" a position but no line"
    (let ((table (cdr (assoc "f.txt" (code-review-azdo-diff-tables
                                      (concat "diff --git f.txt f.txt\n--- f.txt\n+++ f.txt\n"
                                              "@@ -1,2 +1,2 @@\n a\n-b\n"
                                              "\\ No newline at end of file\n+c\n"))))))
      (expect (code-review-azdo-line->position table 2) :to-be 4)
      (expect (code-review-azdo-line->position table 2 t) :to-be 2)
      (expect (code-review-azdo-position->line table 4 "ADDED") :to-equal '(right . 2))
      (expect (code-review-azdo-position->line table 3 "ADDED") :to-be nil))))

(describe "Normalization"
  :var (infos)
  (before-all
    (let ((code-review-azdo-markdown-command nil))
      (setq infos (code-review-azdo-normalize (code-review-azdo-test--data)
                                              (code-review-azdo-test--diff)))))
  (it "maps the PR header"
    (let-alist infos
      (expect .title :to-equal "Add new things")
      (expect .state :to-equal "OPEN")
      (expect .baseRefName :to-equal "main")
      (expect .headRefName :to-equal "feature/x")
      (expect .headRefOid :to-equal "2222222222222222222222222222222222222222")
      (expect .author.login :to-equal "Alice Author")
      (expect .bodyText :to-equal "Some **bold** text\n\n- item")
      (expect .bodyHTML :to-match "<b>bold</b>")
      (expect (mapcar (lambda (l) (alist-get 'name l)) .labels.nodes) :to-equal '("backend"))))
  (it "maps votes to reviewer states"
    (let-alist infos
      (expect (mapcar (lambda (r) (alist-get 'state r)) .latestOpinionatedReviews.nodes)
              :to-equal '("APPROVED" "WAITING_FOR_AUTHOR"))
      (expect (mapcar (lambda (r) (azdo-core-get r 'requestedReviewer 'login))
                      .reviewRequests.nodes)
              :to-equal '("Carol"))))
  (it "lists commits oldest first"
    (expect (mapcar (lambda (c) (azdo-core-get c 'commit 'message))
                    (azdo-core-get infos 'commits 'nodes))
            :to-equal '("First commit\n\nbody" "Second commit")))
  (it "puts context-less threads in the conversation, skipping system and deleted"
    (let ((cs (azdo-core-get infos 'comments 'nodes)))
      (expect (length cs) :to-be 1)
      (expect (alist-get 'databaseId (car cs)) :to-equal "10:1")
      (expect (alist-get 'azdo-thread-status (car cs)) :to-equal "ACTIVE")
      (expect (alist-get 'bodyHTML (car cs)) :to-match "<b>good</b>")))
  (it "puts file threads on the right diff position"
    (let ((reviews (azdo-core-get infos 'reviews 'nodes)))
      (expect (mapcar (lambda (r) (alist-get 'state r)) reviews)
              :to-equal '("FIXED" "ACTIVE" "ACTIVE"))
      (let ((fixed (azdo-core-get (nth 0 reviews) 'comments 'nodes)))
        (expect (mapcar (lambda (c) (alist-get 'databaseId c)) fixed) :to-equal '("11:1" "11:2"))
        (expect (mapcar (lambda (c) (alist-get 'position c)) fixed) :to-equal '(4 4))
        (expect (alist-get 'path (car fixed)) :to-equal "src/main.c"))
      (expect (alist-get 'position (car (azdo-core-get (nth 1 reviews) 'comments 'nodes)))
              :to-be 2)
      (let ((old (car (azdo-core-get (nth 2 reviews) 'comments 'nodes))))
        (expect (alist-get 'outdated old) :to-be t)
        (expect (alist-get 'diffHunk old) :to-match "line 40"))))
  (it "groups comments with code-review's own grouping"
    (let ((groups (code-review-utils-make-group (azdo-core-get infos 'reviews 'nodes))))
      (expect (length (alist-get "src/main.c:4" groups nil nil #'equal)) :to-be 2)))
  (it "keeps status data for the status section"
    (let-alist (alist-get 'azdo infos)
      (expect .latest-iteration :to-be 2)
      (expect .merge-status :to-equal "succeeded")
      (expect .me-id :to-equal "u-me")
      (expect .project-id :to-equal "proj-guid")
      (expect (length .policies) :to-be 2)
      (expect (mapcar (lambda (s) (alist-get 'id s)) .statuses) :to-equal '(2 3)))))

(describe "Threads whose context has no file"
  (it "are conversation threads"
    (let* ((data (code-review-azdo-test--data))
           (threads (azdo-core-get data 'threads 'value)))
      (setf (alist-get 'threads data)
            `((value ,@threads
                     ((id . 30) (status . "active")
                      (threadContext (filePath))
                      (comments ((id . 1) (content . "No file") (commentType . "text")
                                 (author (displayName . "Bob") (id . "u-bob"))
                                 (publishedDate . "2026-12-03T10:00:00Z")))))))
      (let ((infos (code-review-azdo-normalize data (code-review-azdo-test--diff))))
        (expect (seq-find (lambda (c) (eql 30 (alist-get 'azdo-thread-id c)))
                          (azdo-core-get infos 'comments 'nodes))
                :to-be-truthy)))))

(describe "Markdown"
  (it "keeps single newlines as line breaks, like Azure DevOps"
    (expect (code-review-azdo--md->html-simple "TODO: a\nTODO: b")
            :to-equal "<p>TODO: a<br>TODO: b</p>")
    (if (not (executable-find "pandoc"))
        (assume nil "pandoc is not installed")
      (let ((code-review-azdo-markdown-command
             (eval (car (get 'code-review-azdo-markdown-command 'standard-value)) t)))
        (expect (car (code-review-azdo--md->html-list '("TODO: a\nTODO: b")))
                :to-match "TODO: a<br ?/?>\n?TODO: b"))))
  (it "converts the basics without an external command"
    (expect (code-review-azdo--md->html-simple "a `x` <b>\n\n```\n<y>\n```")
            :to-equal "<p>a <code>x</code> &lt;b&gt;</p>\n<pre>&lt;y&gt;</pre>"))
  (it "batches an external converter"
    (let ((code-review-azdo-markdown-command "cat"))
      (expect (code-review-azdo--md->html-list '("one" "two"))
              :to-equal '("one" "two")))))

(describe "Request logging"
  (before-each
    (code-review-azdo-test--valid-token)
    (setq code-review-azdo-test--requests nil))
  (it "never leaks credentials into errors or the log"
    (let* ((code-review-log-file (make-temp-file "code-review-azdo-log"))
           (azdo-core-request-function
            (code-review-azdo-test--fake-http
             (lambda (&rest _)
               '(500 . "{\"message\":\"boom, got Bearer SECRET-TOKEN\"}"))))
           err)
      (azdo-core-request "GET" "o" "x" :else (lambda (m) (setq err m)))
      (expect err :to-match "boom")
      (expect err :not :to-match "SECRET-TOKEN")
      (expect (with-temp-buffer (insert-file-contents code-review-log-file) (buffer-string))
              :not :to-match "SECRET-TOKEN")
      (delete-file code-review-log-file))))

(describe "Writing to Azure DevOps"
  :var (pr)
  (before-all
    (setq pr (code-review-azdo-repo :owner "myorg/proj" :repo "repo" :number 42))
    (oset pr raw-diff (code-review-azdo-test--diff))
    (oset pr raw-infos (let ((code-review-azdo-markdown-command nil))
                         (code-review-azdo-normalize (code-review-azdo-test--data)
                                                     (oref pr raw-diff)))))
  (before-each
    (code-review-azdo-test--valid-token)
    (puthash "myorg" '((id . "u-me")) code-review-azdo--me)
    (setq code-review-azdo-test--requests nil))

  (it "builds thread payloads on the right side of the diff"
    (let ((added (code-review-azdo-thread-payload pr "src/main.c" 3 "ADDED" "hi"))
          (removed (code-review-azdo-thread-payload pr "src/main.c" 2 "REMOVED" "hi"))
          (context (code-review-azdo-thread-payload pr "src/main.c" 5 "UNCHANGED" "hi")))
      (expect (azdo-core-get added 'threadContext 'filePath) :to-equal "/src/main.c")
      (expect (azdo-core-get added 'threadContext 'rightFileStart 'line) :to-be 2)
      (expect (azdo-core-get removed 'threadContext 'leftFileStart 'line) :to-be 2)
      (expect (azdo-core-get removed 'threadContext 'rightFileStart) :to-be nil)
      (expect (azdo-core-get context 'threadContext 'rightFileEnd 'line) :to-be 4)
      (expect (azdo-core-get added 'pullRequestThreadContext 'iterationContext
                                     'secondComparingIteration)
              :to-be 2)
      (expect (json-serialize added) :to-match "\"content\":\"hi\"")))

  (it "builds thread payloads over several lines of the same side"
    (let ((range (code-review-azdo-thread-payload pr "src/main.c" 5 "UNCHANGED" "hi" 3)))
      (expect (azdo-core-get range 'threadContext 'rightFileStart 'line) :to-be 2)
      (expect (azdo-core-get range 'threadContext 'rightFileEnd 'line) :to-be 4))
    ;; position 2 is a removed line, on the left side
    (expect (code-review-azdo-thread-payload pr "src/main.c" 5 "UNCHANGED" "hi" 2)
            :to-throw 'user-error))

  (it "sends the comments of a review over the lines they cover"
    (let ((azdo-core-request-function
           (code-review-azdo-test--fake-http (lambda (&rest _) '(200 . "{}"))))
          (review (code-review-submit-azdo-review))
          done)
      (oset review pr pr)
      (oset review state "COMMENTED")
      (oset review local-comments
            (list (code-review-submit-local-coment :path "src/main.c" :position 5
                                                   :start-position 3 :body "this"
                                                   :line-type "UNCHANGED")))
      (code-review-send-review review (lambda () (setq done t)))
      (expect (code-review-azdo-test--wait (lambda () done)) :to-be t)
      (let ((thread (plist-get (car (last code-review-azdo-test--requests)) :body)))
        (expect (azdo-core-get thread 'threadContext 'rightFileStart 'line) :to-be 2)
        (expect (azdo-core-get thread 'threadContext 'rightFileEnd 'line) :to-be 4))))

  (it "sends a review: threads, feedback and the vote"
    (let ((azdo-core-request-function
           (code-review-azdo-test--fake-http (lambda (&rest _) '(200 . "{}"))))
          (review (code-review-submit-azdo-review))
          done)
      (oset review pr pr)
      (oset review state "REQUEST_CHANGES")
      (oset review feedback "Please fix")
      (oset review local-comments
            (list (code-review-submit-local-coment :path "src/main.c" :position 3
                                                   :body "nit" :line-type "ADDED")))
      (code-review-send-review review (lambda () (setq done t)))
      (expect (code-review-azdo-test--wait (lambda () done)) :to-be t)
      (let ((reqs (reverse code-review-azdo-test--requests)))
        (expect (mapcar (lambda (r) (plist-get r :method)) reqs) :to-equal '("POST" "POST" "PUT"))
        (expect (plist-get (nth 0 reqs) :url) :to-match "pullRequests/42/threads\\?")
        (expect (azdo-core-get (plist-get (nth 0 reqs) :body) 'threadContext 'rightFileStart 'line)
                :to-be 2)
        (expect (plist-get (nth 1 reqs) :body)
                :to-equal '((comments ((content . "Please fix") (commentType . 1) (parentCommentId . 0)))
                            (status . "active")))
        (expect (plist-get (nth 2 reqs) :url) :to-match "pullRequests/42/reviewers/u-me\\?")
        (expect (plist-get (nth 2 reqs) :body) :to-equal '((vote . -5))))))

  (it "forgets each posted comment, so a failed review is not posted twice"
    (let* ((posts 0)
           (azdo-core-request-function
            (code-review-azdo-test--fake-http
             (lambda (method &rest _)
               (if (and (equal method "POST") (= 2 (cl-incf posts)))
                   '(500 . "{\"message\":\"boom\"}")
                 '(200 . "{}")))))
           (review (code-review-submit-azdo-review))
           built)
      (spy-on 'message)
      (spy-on 'code-review-db-delete-raw-comment)
      (spy-on 'code-review--build-buffer :and-call-fake (lambda (&rest _) (setq built t)))
      (oset review pr pr)
      (oset review state "APPROVE")
      ;; posted in reverse order: "one" first
      (oset review local-comments
            (list (code-review-submit-local-coment :path "src/main.c" :position 3 :body "two"
                                                   :line-type "ADDED" :internal-id "id-2")
                  (code-review-submit-local-coment :path "src/main.c" :position 3 :body "one"
                                                   :line-type "ADDED" :internal-id "id-1")))
      (code-review-send-review review (lambda () (error "Must not succeed")))
      (expect (code-review-azdo-test--wait (lambda () built)) :to-be t)
      (expect 'code-review-db-delete-raw-comment :to-have-been-called-times 1)
      (expect 'code-review-db-delete-raw-comment :to-have-been-called-with "id-1")
      ;; the vote is not cast after a failure
      (expect (seq-find (lambda (r) (equal (plist-get r :method) "PUT"))
                        code-review-azdo-test--requests)
              :to-be nil)))

  (it "approves with a vote of 10 and no feedback thread"
    (let ((azdo-core-request-function
           (code-review-azdo-test--fake-http (lambda (&rest _) '(200 . "{}"))))
          (review (code-review-submit-azdo-review))
          done)
      (oset review pr pr)
      (oset review state "APPROVE")
      (code-review-send-review review (lambda () (setq done t)))
      (code-review-azdo-test--wait (lambda () done))
      (expect (mapcar (lambda (r) (plist-get r :body)) code-review-azdo-test--requests)
              :to-equal '(((vote . 10))))))

  (it "sends replies to the parent comment"
    (let ((azdo-core-request-function
           (code-review-azdo-test--fake-http (lambda (&rest _) '(200 . "{}"))))
          (replies (code-review-submit-azdo-replies))
          done)
      (oset replies pr pr)
      (oset replies replies (list (code-review-submit-reply :reply-to-id "11:2" :body "ok")))
      (code-review-send-replies replies (lambda () (setq done t)))
      (code-review-azdo-test--wait (lambda () done))
      (let ((req (car code-review-azdo-test--requests)))
        (expect (plist-get req :url) :to-match "threads/11/comments\\?")
        (expect (plist-get req :body)
                :to-equal '((content . "ok") (commentType . 1) (parentCommentId . 2))))))

  (it "edits a posted comment"
    (let ((azdo-core-request-function
           (code-review-azdo-test--fake-http (lambda (&rest _) '(200 . "{}"))))
          done)
      (code-review-update-comment pr "11:1" "Renamed?" (lambda () (setq done t)))
      (code-review-azdo-test--wait (lambda () done))
      (let ((req (car code-review-azdo-test--requests)))
        (expect (plist-get req :method) :to-equal "PATCH")
        (expect (plist-get req :url) :to-match "threads/11/comments/1\\?")
        (expect (plist-get req :body) :to-equal '((content . "Renamed?"))))))

  (it "only lets you edit your own comments"
    (expect (code-review-comment-raw-body pr "11:1") :to-equal "Rename?")
    (expect (code-review-comment-raw-body pr "11:2") :to-throw 'user-error))

  (it "updates the title and description"
    (let ((azdo-core-request-function
           (code-review-azdo-test--fake-http (lambda (&rest _) '(200 . "{}"))))
          done)
      (oset pr title "New title")
      (code-review-send-title pr (lambda () (setq done t)))
      (code-review-azdo-test--wait (lambda () done))
      (expect (plist-get (car code-review-azdo-test--requests) :body)
              :to-equal '((title . "New title")))
      (setq done nil)
      (code-review-send-description pr (lambda () (setq done t)))
      (code-review-azdo-test--wait (lambda () done))
      (expect (plist-get (car code-review-azdo-test--requests) :body)
              :to-equal '((description . "Some **bold** text\n\n- item"))))))

(describe "Replies"
  (it "forgets each posted reply, so a failed batch is not posted twice"
    (let* ((posts 0)
           (pr (code-review-azdo-repo :owner "o/p" :repo "r" :number 42))
           (azdo-core-request-function
            (code-review-azdo-test--fake-http
             (lambda (&rest _)
               (if (= 2 (cl-incf posts)) '(500 . "{\"message\":\"boom\"}") '(200 . "{}")))))
           (replies (code-review-submit-azdo-replies))
           built)
      (spy-on 'message)
      (spy-on 'code-review-db-delete-raw-comment)
      (spy-on 'code-review--build-buffer :and-call-fake (lambda (&rest _) (setq built t)))
      (code-review-azdo-test--valid-token)
      (oset replies pr pr)
      (oset replies replies
            (list (code-review-submit-reply :reply-to-id "10:1" :body "one" :internal-id "i1")
                  (code-review-submit-reply :reply-to-id "11:1" :body "two" :internal-id "i2")))
      (code-review-send-replies replies #'ignore)
      (expect (code-review-azdo-test--wait (lambda () built)) :to-be t)
      (expect 'code-review-db-delete-raw-comment :to-have-been-called-times 1)
      (expect 'code-review-db-delete-raw-comment :to-have-been-called-with "i1"))))

(describe "Voting on a draft PR"
  (before-each
    (code-review-azdo-test--valid-token)
    (puthash "myorg" '((id . "u-me")) code-review-azdo--me)
    (setq code-review-azdo-test--requests nil))
  (it "refuses to send a review with a vote before posting any comment"
    (let ((azdo-core-request-function
           (code-review-azdo-test--fake-http (lambda (&rest _) '(200 . "{}"))))
          (review (code-review-submit-azdo-review)))
      (oset review pr (code-review-azdo-test--pr t))
      (oset review state "APPROVE")
      (oset review feedback "Looks good")
      (expect (code-review-send-review review #'ignore) :to-throw 'user-error)
      (expect code-review-azdo-test--requests :to-be nil)))
  (it "still lets a draft receive a comment-only review"
    (let ((azdo-core-request-function
           (code-review-azdo-test--fake-http (lambda (&rest _) '(200 . "{}"))))
          (review (code-review-submit-azdo-review))
          done)
      (oset review pr (code-review-azdo-test--pr t))
      (oset review state "COMMENT")
      (oset review feedback "A question")
      (code-review-send-review review (lambda () (setq done t)))
      (expect (code-review-azdo-test--wait (lambda () done)) :to-be t)
      (expect (mapcar (lambda (r) (plist-get r :method)) code-review-azdo-test--requests)
              :to-equal '("POST"))))
  (it "refuses a standalone vote"
    (let ((pr (code-review-azdo-test--pr t)))
      (cl-letf (((symbol-function 'code-review-azdo--current-pr) (lambda () pr)))
        (expect (code-review-azdo--do-vote 10) :to-throw 'user-error)))
    (expect code-review-azdo-test--requests :to-be nil)))

(describe "Description length"
  (before-each
    (code-review-azdo-test--valid-token)
    (setq code-review-azdo-test--requests nil))
  (it "refuses to send a description over 4000 characters"
    (let ((azdo-core-request-function
           (code-review-azdo-test--fake-http (lambda (&rest _) '(200 . "{}"))))
          (pr (code-review-azdo-test--pr)))
      (oset pr raw-infos (cons (cons 'bodyText (make-string 4001 ?x)) (oref pr raw-infos)))
      (expect (code-review-send-description pr #'ignore) :to-throw 'user-error)
      (expect code-review-azdo-test--requests :to-be nil)))
  (it "accepts exactly 4000 characters"
    (let ((azdo-core-request-function
           (code-review-azdo-test--fake-http (lambda (&rest _) '(200 . "{}"))))
          (pr (code-review-azdo-test--pr))
          done)
      (oset pr raw-infos (cons (cons 'bodyText (make-string 4000 ?x)) (oref pr raw-infos)))
      (code-review-send-description pr (lambda () (setq done t)))
      (expect (code-review-azdo-test--wait (lambda () done)) :to-be t)))
  (it "checks the description length before the editor closes"
    (let ((pr (code-review-azdo-repo :owner "o/p" :repo "r" :number 1)))
      (expect (code-review-check-description pr (make-string 4001 ?x)) :to-throw 'user-error)
      (expect (code-review-check-description pr "short") :not :to-throw))))

(describe "Rendering"
  :var (code-review-section-indent-width code-review-fill-column)
  (before-all
    (setq code-review-section-indent-width 2
          code-review-fill-column 70)
    (let ((pr (code-review-azdo-repo :owner "myorg/proj" :repo "repo" :number 42)))
      (code-review-db--pullreq-create pr)
      (code-review-db--pullreq-raw-diff-update (code-review-azdo-test--diff))
      (code-review-db--pullreq-raw-infos-update
       (let ((code-review-azdo-markdown-command nil))
         (code-review-azdo-normalize (code-review-azdo-test--data) (code-review-azdo-test--diff))))))
  (it "shows last update, merge status, policies and statuses"
    (with-temp-buffer
      (magit-insert-section (code-review-test-root)
        (code-review-azdo-section-insert-status))
      (let ((text (buffer-string)))
        (expect text :to-match "Last update: .*Alice Author, iteration 2 of 2 (push)")
        (expect text :to-match "Merge status: SUCCESS")
        (expect text :to-match "FAILURE PR build")
        (expect text :to-match "SUCCESS Minimum number of reviewers (optional)")
        (expect text :to-match "SUCCESS security/scan - Scan clean")
        (expect text :not :to-match "Scan queued"))
      (goto-char (point-min))
      (search-forward "PR build")
      (expect (oref (oref (magit-current-section) value) details)
              :to-equal "https://dev.azure.com/myorg/proj/_build/results?buildId=1234")))
  (it "renders conversation threads"
    (with-temp-buffer
      (magit-insert-section (code-review-test-root)
        (code-review--insert-conversation-section (code-review-db-get-pullreq)))
      (expect (buffer-string) :to-match "Thread #10 ACTIVE")
      (expect (buffer-string) :to-match "@Bob")
      (expect (buffer-string) :to-match "good")))
  (it "is a no-op for other forges"
    (cl-letf (((symbol-function 'code-review-db-get-pullreq)
               (lambda () (code-review-github-repo :owner "o" :repo "r" :number 1))))
      (with-temp-buffer
        (code-review-azdo-section-insert-status)
        (expect (buffer-string) :to-equal "")))))

(describe "Visiting files from the review buffer"
  :var (dir base head)
  (before-all
    (setq dir (file-name-as-directory (make-temp-file "code-review-azdo-repo" t)))
    (let ((git (lambda (&rest args) (apply #'code-review-azdo-test--git dir args)))
          (write (lambda (file text)
                   (make-directory (file-name-directory (expand-file-name file dir)) t)
                   (with-temp-file (expand-file-name file dir) (insert text)))))
      (funcall git "init" "-q" "-b" "main")
      (funcall git "config" "user.email" "t@example.com")
      (funcall git "config" "user.name" "T")
      (funcall git "remote" "add" "origin" "https://dev.azure.com/o/p/_git/r")
      (funcall write "src/a.c" "one\ntwo\nthree\nfour\n")
      (funcall write "src/old.c" "r1\nr2\nr3\nr4\nr5\nr6\n")
      (funcall git "add" ".")
      (funcall git "commit" "-q" "-m" "base")
      (setq base (funcall git "rev-parse" "HEAD"))
      (funcall write "src/a.c" "one\nTWO\n2b\nthree\nfour\n")
      (funcall write "src/new.c" "n1\nn2\nn3\n")
      (funcall git "mv" "src/old.c" "src/renamed.c")
      (funcall write "src/renamed.c" "r1\nR2\nr3\nr4\nr5\nr6\n")
      (funcall git "add" ".")
      (funcall git "commit" "-q" "-m" "head")
      (setq head (funcall git "rev-parse" "HEAD"))
      ;; like the bug report: the PR branch is not checked out
      (funcall git "checkout" "-q" base))
    (puthash (code-review-azdo--repo-key "o" "p" "r") dir code-review-azdo--known-dirs)
    (let* ((diff (code-review-azdo-test--git dir "diff" "--no-prefix" "--no-color"
                                             (format "%s...%s" base head)))
           (pr (code-review-azdo-repo :owner "o/p" :repo "r" :number 1))
           (data `((pr (pullRequestId . 1) (title . "t") (status . "active")
                       (sourceRefName . "refs/heads/h") (targetRefName . "refs/heads/main")
                       (lastMergeSourceCommit (commitId . ,head))
                       (lastMergeTargetCommit (commitId . ,base)))
                   (threads
                    (value ((id . 5) (status . "active")
                            (threadContext (filePath . "/src/new.c")
                                           (rightFileStart (line . 2) (offset . 1)))
                            (comments ((id . 1) (content . "about n2") (commentType . "text")
                                       (author (displayName . "Bob"))
                                       (publishedDate . "2026-12-01T00:00:00Z")))))))))
      (code-review-db--pullreq-create pr)
      (code-review-db--pullreq-raw-diff-update diff)
      (code-review-db--pullreq-raw-infos-update
       (let ((code-review-azdo-markdown-command nil))
         (code-review-azdo-normalize data diff)))
      (let ((code-review-new-buffer-window-strategy #'switch-to-buffer)
            (code-review-section-indent-width 2)
            (code-review-fill-column 70))
        (code-review--trigger-hooks "*code-review-azdo-visit-test*"))))
  (after-all
    (kill-buffer "*code-review-azdo-visit-test*")
    (delete-directory dir t))

  (defun code-review-azdo-test--visit-at (regexp &optional worktree)
    "Visit the file at the first REGEXP match; return (FILE-OR-NIL REV LINE-TEXT)."
    (with-current-buffer "*code-review-azdo-visit-test*"
      (goto-char (point-min))
      (re-search-forward regexp)
      (save-window-excursion
        (code-review-visit-file worktree)
        (prog1 (list buffer-file-name
                     (bound-and-true-p magit-buffer-revision)
                     (buffer-substring-no-properties (pos-bol) (pos-eol)))
          (kill-buffer)))))

  (it "renders the comment inside the hunk of the new file"
    (with-current-buffer "*code-review-azdo-visit-test*"
      (expect (buffer-string) :to-match "Reviewed by @Bob")))
  (it "opens a file missing from the working tree at the PR head"
    (pcase-let ((`(,file ,rev ,text) (code-review-azdo-test--visit-at "^\\+n3")))
      (expect file :to-be nil)
      (expect (string-prefix-p rev head) :to-be-truthy)
      (expect text :to-equal "n3")))
  (it "uses the diff line a comment is attached to"
    (pcase-let ((`(,_ ,rev ,text) (code-review-azdo-test--visit-at "Reviewed by @Bob")))
      (expect (string-prefix-p rev head) :to-be-truthy)
      (expect text :to-equal "n2")))
  (it "opens removed lines in the merge base"
    (pcase-let ((`(,_ ,rev ,text) (code-review-azdo-test--visit-at "^-two")))
      (expect (string-prefix-p rev base) :to-be-truthy)
      (expect text :to-equal "two")))
  (it "opens removed lines of a renamed file under its old name"
    (pcase-let ((`(,_ ,rev ,text) (code-review-azdo-test--visit-at "^-r2")))
      (expect (string-prefix-p rev base) :to-be-truthy)
      (expect text :to-equal "r2")))
  (it "counts context and added lines on the right side"
    (pcase-let ((`(,_ ,rev ,text) (code-review-azdo-test--visit-at "^ three")))
      (expect (string-prefix-p rev head) :to-be-truthy)
      (expect text :to-equal "three")))
  (it "falls back to the PR revision when the worktree file is missing"
    (pcase-let ((`(,file ,rev ,_) (code-review-azdo-test--visit-at "^\\+n1" t)))
      (expect file :to-be nil)
      (expect (string-prefix-p rev head) :to-be-truthy)))
  (it "visits the worktree file when asked and it exists"
    (pcase-let ((`(,file ,_ ,_) (code-review-azdo-test--visit-at "^ one" t)))
      (expect file :to-equal (expand-file-name "src/a.c" dir))))
  (describe "with code-review-comment-send-immediately"
    :var (sent)
    (before-each
      (setq sent nil)
      (delete-other-windows)
      (switch-to-buffer "*code-review-azdo-visit-test*")
      (spy-on 'code-review-new-code-comment
              :and-call-fake (lambda (_pr obj _cb) (setq sent obj)))
      (spy-on 'code-review-send-replies
              :and-call-fake (lambda (obj _cb) (setq sent obj)))
      (spy-on 'code-review-db--pullreq-raw-comments-update)
      (spy-on 'code-review-db-delete-raw-comment)
      (spy-on 'code-review--build-buffer))
    (after-each (code-review-comment-reset-global-vars))

    (cl-flet ((comment-at (regexp text)
                (let ((code-review-buffer-name "*code-review-azdo-visit-test*")
                      (code-review-comment-send-immediately t))
                  (with-current-buffer code-review-buffer-name
                    (goto-char (point-min))
                    (re-search-forward regexp)
                    (code-review-comment-add-or-edit))
                  (set-buffer (window-buffer (selected-window)))
                  (prog1 (eval (cadr header-line-format) t)
                    (erase-buffer)
                    (insert text)
                    (code-review-comment-commit)))))
      (it "posts a diff comment on C-c C-c"
        (expect (comment-at "^\\+n3" "now please") :to-match "C-c C-c post the comment now")
        (expect 'code-review-new-code-comment :to-have-been-called)
        ;; pending until posted: a failed post leaves it in the review
        (expect 'code-review-db--pullreq-raw-comments-update :to-have-been-called)
        (expect 'code-review-db-delete-raw-comment :not :to-have-been-called)
        (let ((id (alist-get 'internal-id
                             (car (alist-get 'nodes (alist-get 'comments
                                  (car (spy-calls-args-for 'code-review-db--pullreq-raw-comments-update 0))))))))
          (funcall (nth 2 (spy-calls-args-for 'code-review-new-code-comment 0)))
          (expect 'code-review-db-delete-raw-comment :to-have-been-called-with id))
        (expect (oref sent msg) :to-equal "now please")
        (expect (oref sent path) :to-equal "src/new.c")
        (expect (oref sent line-type) :to-equal "ADDED"))
      (it "posts a reply to a thread on C-c C-c"
        (expect (comment-at "Reviewed by @Bob" "agreed") :to-match "post the comment now")
        (expect 'code-review-send-replies :to-have-been-called)
        (expect 'code-review-db--pullreq-raw-comments-update :to-have-been-called)
        (expect 'code-review-db-delete-raw-comment :not :to-have-been-called)
        (expect (code-review-submit-azdo-replies-p sent) :to-be-truthy)
        (let ((reply (car (oref sent replies))))
          (expect (oref reply reply-to-id) :to-equal "5:1")
          (expect (oref reply body) :to-equal "agreed")
          (funcall (nth 1 (spy-calls-args-for 'code-review-send-replies 0)))
          (expect 'code-review-db-delete-raw-comment
                  :to-have-been-called-with (oref reply internal-id))))))

  (describe "Ediff"
    :var (buffers)
    (before-each
      (setq buffers nil)
      (spy-on 'magit-ediff-buffers :and-call-fake (lambda (a b) (setq buffers (list a b)))))
    (after-each
      (setq ediff-startup-hook nil)
      (dolist (b buffers) (when (buffer-live-p b) (kill-buffer b))))
    (cl-flet ((ediff-at (regexp &optional worktree)
                (with-current-buffer "*code-review-azdo-visit-test*"
                  (goto-char (point-min))
                  (re-search-forward regexp)
                  (code-review-ediff-dwim worktree))
                (mapcar (lambda (b) (with-current-buffer b (buffer-string))) buffers)))
      (it "compares the PR's merge base and head, ready to jump to the line"
        (expect (ediff-at "^-two") :to-equal '("one\ntwo\nthree\nfour\n"
                                               "one\nTWO\n2b\nthree\nfour\n"))
        (expect (length ediff-startup-hook) :to-equal 1))
      (it "compares the base with the working tree file with a prefix argument"
        (ediff-at "^ three" t)
        (expect (buffer-file-name (cadr buffers))
                :to-equal (expand-file-name "src/a.c" dir)))
      (it "compares an added file with an empty buffer, as magit does"
        (expect (ediff-at "^\\+n3") :to-equal '("" "n1\nn2\nn3\n")))))
  (describe "suggesting a change"
    :var (sent)
    (before-each
      (setq sent nil)
      (delete-other-windows)
      (switch-to-buffer "*code-review-azdo-visit-test*")
      (spy-on 'code-review-new-code-comment
              :and-call-fake (lambda (_pr obj _cb) (setq sent obj)))
      (spy-on 'code-review-db--pullreq-raw-comments-update)
      (spy-on 'code-review--build-buffer))
    (after-each
      (when (get-buffer code-review-comment-buffer-name)
        (with-current-buffer code-review-comment-buffer-name (code-review-comment-quit)))
      (code-review-comment-reset-global-vars))
    (cl-flet ((suggest (from to)
                ;; the region of whole lines FROM to TO, as evil's V selects it
                (let ((code-review-buffer-name "*code-review-azdo-visit-test*")
                      (code-review-comment-send-immediately t)
                      (transient-mark-mode t))
                  (with-current-buffer code-review-buffer-name
                    (goto-char (point-min))
                    (re-search-forward from)
                    (goto-char (pos-bol))
                    (push-mark (point) t t)
                    (re-search-forward to)
                    (forward-line)
                    (code-review-comment-code-suggestion))
                  (when-let* ((editor (get-buffer code-review-comment-buffer-name)))
                    (with-current-buffer editor
                      (prog1 (list (buffer-string)
                                   (buffer-substring-no-properties (pos-bol) (pos-eol))
                                   (with-current-buffer code-review-comment--context-buffer-name
                                     (buffer-string)))
                        (code-review-comment-commit)))))))
      (it "replaces the lines of the new version in the region, which the thread covers"
        (pcase-let ((`(,text ,line ,context) (suggest "^ one" "^\\+2b")))
          (expect text :to-match "```suggestion\none\nTWO\n2b\n```")
          (expect line :to-equal "one")
          (expect context :to-match "^>  one\n> -two\n> \\+TWO\n> \\+2b\n   three"))
        (expect (oref sent start-position) :to-be 1)
        (expect (oref sent position) :to-be 4)
        (let ((payload (code-review-azdo-thread-payload
                        (code-review-db-get-pullreq) (oref sent path) (oref sent position)
                        (oref sent line-type) (oref sent msg) (oref sent start-position))))
          (expect (azdo-core-get payload 'threadContext 'rightFileStart 'line) :to-be 1)
          (expect (azdo-core-get payload 'threadContext 'rightFileEnd 'line) :to-be 3)))
      (it "leaves out the comments drawn in the region"
        (expect (car (suggest "^\\+n1" "^\\+n3")) :to-match "```suggestion\nn1\nn2\nn3\n```")
        (expect (oref sent start-position) :to-be 1)
        (expect (oref sent position) :to-be 3))
      (it "keeps the comment on one line when the region has one line of the new version"
        (expect (car (suggest "^-two" "^\\+TWO")) :to-match "```suggestion\nTWO\n```")
        (expect (oref sent start-position) :to-be nil)
        (expect (oref sent position) :to-be 3))
      (it "refuses a region of removed lines only"
        (expect (suggest "^-two" "^-two") :to-throw 'user-error))
      (it "refuses a region over two files"
        (expect (suggest "^\\+TWO" "^\\+n1") :to-throw 'user-error))
      (it "keeps the region on forges without comments on several lines"
        (spy-on 'code-review-supports-p :and-call-fake (lambda (_pr f) (eq f 'suggestion)))
        (spy-on 'message)
        (expect (suggest "^ one" "^\\+2b") :to-be nil)
        (expect 'message :to-have-been-called-with
                "Suggestions on several lines are not supported in %s yet." "Azure DevOps"))))
  (it "shows the Azure DevOps commands in the dispatch for Azure DevOps PRs only"
    (with-current-buffer "*code-review-azdo-visit-test*"
      (expect (code-review--azdo-p) :to-be-truthy))
    (spy-on 'code-review-db-get-pullreq :and-return-value (code-review-github-repo))
    (expect (code-review--azdo-p) :not :to-be-truthy))

  (it "jumps to the status, which imenu lists first"
    (with-current-buffer "*code-review-azdo-visit-test*"
      (goto-char (point-max))
      (code-review-jump-to-status)
      (expect (buffer-substring-no-properties (pos-bol) (pos-eol)) :to-match "^Status")
      (let ((index (code-review--imenu-index)))
        (expect (caar index) :to-equal "Status")
        (expect (caar (cdr (assoc "Threads" index))) :to-match "src/new.c: @Bob - ACTIVE")))))

(describe "Upstream commands on Azure DevOps PRs"
  (before-each
    (code-review-db--pullreq-create (code-review-azdo-repo :owner "o/p" :repo "r" :number 1)))
  (it "promote to issue says it is not supported instead of calling GitHub"
    (spy-on 'code-review-github-promote-comment-to-new-issue-data)
    (spy-on 'message)
    (code-review-promote-comment-at-point-to-new-issue)
    (expect 'code-review-github-promote-comment-to-new-issue-data :not :to-have-been-called)
    (expect 'message :to-have-been-called-with
            "Promote comment to issue not supported in %s yet." "Azure DevOps"))
  (it "names Azure DevOps in unsupported messages"
    (spy-on 'message)
    (code-review-set-milestone)
    (expect 'message :to-have-been-called-with "Not supported in %s yet." "Azure DevOps"))
  (it "generated unsupported methods raise a readable error"
    (expect (code-review-get-labels (code-review-db-get-pullreq))
            :to-throw 'user-error '("Labels: not supported for Azure DevOps"))))

(describe "Several PRs open"
  :var (b1 b2)
  (before-each
    (spy-on 'code-review-azdo-local-repo :and-return-value temporary-file-directory)
    (spy-on 'code-review-azdo--refresh-people)
    (spy-on 'code-review-azdo--refresh-merge-policy)
    (spy-on 'code-review-diff-deferred
            :and-call-fake (lambda (_obj) (deferred:succeed (code-review-azdo-test--diff))))
    (spy-on 'code-review-infos-deferred
            :and-call-fake (lambda (obj &optional fallback)
                             (deferred:succeed
                              (unless fallback
                                (code-review-azdo-test--data-for (oref obj number)))))))
  (after-each
    (dolist (b (list b1 b2)) (when (buffer-live-p b) (kill-buffer b)))
    (delete-other-windows))

  (cl-flet ((open (n)
              (let ((name (code-review-azdo-buffer-name "o" "p" "r" n))
                    (code-review-azdo-markdown-command nil)
                    (code-review-new-buffer-window-strategy #'switch-to-buffer))
                (code-review-azdo--open "o" "p" "r" n)
                (expect (code-review-azdo-test--wait
                         (lambda () (code-review-azdo-test--title-of name))))
                (get-buffer name)))
            (number-in (buffer)
              (with-current-buffer buffer (oref (code-review-db-get-pullreq) number))))

    (it "gives each PR its own buffer, pinned to it"
      (code-review-azdo-test--fresh
        (setq b1 (open 1) b2 (open 2))
        (expect (buffer-name b1) :to-equal "*Code Review: r#1*")
        (expect (code-review-azdo-test--title-of b1) :to-equal "Title 1")
        (expect (code-review-azdo-test--title-of b2) :to-equal "Title 2")
        (expect (number-in b1) :to-equal 1)
        (expect (number-in b2) :to-equal 2)
        (expect (buffer-local-value 'code-review-buffer-name b1) :to-equal (buffer-name b1))))

    (it "shows an open PR again instead of refetching it"
      (code-review-azdo-test--fresh
        (setq b1 (open 1) b2 (open 2))
        (spy-on 'code-review--build-buffer)
        (code-review-azdo--open "o" "p" "r" 1)
        (expect 'code-review--build-buffer :not :to-have-been-called)
        (expect (window-buffer (selected-window)) :to-be b1)))

    (it "reloads the right PR while another review is current"
      (code-review-azdo-test--fresh
        (setq b1 (open 1) b2 (open 2))
        (with-current-buffer b1
          (let ((inhibit-read-only t)) (erase-buffer))
          (let ((code-review-section-full-refresh? t)
                (code-review-azdo-markdown-command nil))
            (code-review--build-buffer)))
        ;; the fetch completes while PR 2's buffer is current
        (with-current-buffer b2
          (expect (code-review-azdo-test--wait
                   (lambda () (code-review-azdo-test--title-of b1)))))
        (expect (code-review-azdo-test--title-of b1) :to-equal "Title 1")
        (expect (code-review-azdo-test--title-of b2) :to-equal "Title 2")
        (expect (number-in b2) :to-equal 2)))

    (it "sends an edit to the PR of the buffer it was started from"
      (code-review-azdo-test--fresh
        (setq b1 (open 1) b2 (open 2))
        (setq-default code-review-db--pullreq-id
                      (buffer-local-value 'code-review-db--pullreq-id b1))
        (let (sent)
          (spy-on 'code-review-send-title
                  :and-call-fake (lambda (pr _cb) (setq sent (oref pr number))))
          (delete-other-windows)
          (switch-to-buffer b2)
          (code-review-set-title)
          (set-buffer (window-buffer (selected-window)))
          (erase-buffer)
          (insert "New title")
          (code-review-comment-commit)
          (expect sent :to-equal 2)
          (code-review-comment-reset-global-vars))))

    (it "runs asynchronous callbacks on the PR that started them"
      (code-review-azdo-test--fresh
        (setq b1 (open 1) b2 (open 2))
        (let ((fn (with-current-buffer b1
                    (code-review-utils-bind-pr
                     (lambda () (oref (code-review-db-get-pullreq) number))))))
          (expect (with-current-buffer b2 (funcall fn)) :to-equal 1))))

    (it "opens Azure DevOps URLs given to code-review-start in their own buffer"
      (spy-on 'code-review-azdo-start)
      (code-review-start "https://dev.azure.com/o/p/_git/r/pullrequest/3")
      (expect 'code-review-azdo-start :to-have-been-called-with
              "https://dev.azure.com/o/p/_git/r/pullrequest/3"))))

(describe "Next to the shared review buffer"
  (it "opens other forges' reviews in the shared buffer, even from an Azure DevOps one"
    (let ((code-review--shared-buffer-name "*Code Review*")
          (azdo (get-buffer-create "*Code Review: r#12*"))
          seen)
      (unwind-protect
          (with-current-buffer azdo
            (setq-local code-review-db--pullreq-id "azdo-id"
                        code-review-buffer-name (buffer-name))
            (spy-on 'code-review--build-buffer
                    :and-call-fake (lambda (name &rest _)
                                     (setq seen (list name code-review-buffer-name
                                                      code-review-db--pullreq-id))))
            (code-review--open-shared
             (lambda () (setq code-review-db--pullreq-id "github-id")))
            (expect (car seen) :to-equal "*Code Review*")
            (expect (cadr seen) :to-equal "*Code Review*")
            (expect (nth 2 seen) :to-equal "github-id")
            (expect code-review-db--pullreq-id :to-equal "azdo-id"))
        (kill-buffer azdo)
        (when (get-buffer "*Code Review*") (kill-buffer "*Code Review*")))))

  (it "draws a stored unfinished review in its own buffer, not the current review's"
    (let ((code-review--shared-buffer-name "*Code Review*")
          (azdo (get-buffer-create "*Code Review: r#12*"))
          seen)
      (unwind-protect
          (with-current-buffer azdo
            (setq-local code-review-db--pullreq-id "azdo-id"
                        code-review-buffer-name (buffer-name))
            (spy-on 'code-review--build-buffer
                    :and-call-fake (lambda (name &rest _)
                                     (push (list name code-review-buffer-name
                                                 code-review-db--pullreq-id
                                                 code-review-section-full-refresh?)
                                           seen)))
            (let ((github (code-review-github-repo :owner "o" :repo "r" :number "3"))
                  (other (code-review-azdo-repo :owner "o/p" :repo "r" :number 7)))
              (oset github id "github-id")
              (oset other id "other-id")
              (code-review--show-stored-pr github)
              (code-review--show-stored-pr other))
            (expect (reverse seen)
                    :to-equal '(("*Code Review*" "*Code Review*" "github-id" nil)
                                ("*Code Review: r#7*" "*Code Review: r#7*" "other-id" nil)))
            (expect code-review-db--pullreq-id :to-equal "azdo-id")
            (expect code-review-buffer-name :to-equal "*Code Review: r#12*"))
        (kill-buffer azdo)))))

(describe "Paging"
  (before-each
    (code-review-azdo-test--valid-token)
    (setq code-review-azdo-test--requests nil))
  (defun code-review-azdo-test--pager (total)
    "Responder serving TOTAL items by $top and $skip."
    (lambda (_m url _b)
      (let ((top (and (string-match "%24top=\\([0-9]+\\)" url) (string-to-number (match-string 1 url))))
            (skip (and (string-match "%24skip=\\([0-9]+\\)" url) (string-to-number (match-string 1 url)))))
        (cons 200 (json-serialize
                   `((value . ,(vconcat (number-sequence (min skip total) (1- (min total (+ skip top))))))))))))
  (it "lists every active PR of a repository across pages"
    (let ((azdo-core-request-function
           (code-review-azdo-test--fake-http (code-review-azdo-test--pager 120)))
          (plist '(:org "o" :project "p" :repo "r")))
      (cl-letf (((symbol-function 'code-review-azdo-db-put-prs) #'ignore)
                ((symbol-function 'code-review-azdo-db-put-pr) #'ignore))
        (expect (length (code-review-azdo--search-prs plist nil)) :to-be 120))
      (expect (car (code-review-azdo-test--urls)) :to-match "searchCriteria.status=active"))))

(describe "Loading"
  (it "loads code-review when an autoloaded entry point runs first"
    (let* ((form
            '(progn
               (require 'code-review-azdo)
               (setq code-review-db-database-file (make-temp-file "cr" nil ".sqlite"))
               (defun code-review-azdo-local-repo (&rest _) default-directory)
               (defun code-review-utils-build-obj (&rest _) nil)
               (defun code-review--build-buffer (&rest _) nil)
               (princ (format "before=%s " (featurep 'code-review)))
               (code-review-azdo--open "o" "p" "r" 1)
               (princ (format "after=%s hook=%s" (featurep 'code-review)
                              (boundp 'code-review-sections-hook)))))
           (out (with-temp-buffer
                  (apply #'call-process (expand-file-name invocation-name invocation-directory)
                         nil t nil "-Q" "--batch"
                         (append (mapcan (lambda (d) (list "-L" d)) load-path)
                                 (list "--eval" (prin1-to-string form))))
                  (buffer-string))))
      (expect out :to-match "before=nil after=t hook=t"))))

(provide 'code-review-azdo-test)
;;; code-review-azdo-test.el ends here
