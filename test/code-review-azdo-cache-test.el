;;; code-review-azdo-cache-test.el --- Specs of the backend's use of the cache -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(require 'code-review-azdo-test-util)

(defun code-review-azdo-cache-test--repo ()
  "Create a git repository whose origin is the o/p/r Azure DevOps repo."
  (let ((dir (file-name-as-directory (make-temp-file "code-review-azdo-clone" t))))
    (code-review-azdo-test--git dir "init" "-q")
    (code-review-azdo-test--git dir "remote" "add" "origin"
                                "https://dev.azure.com/o/p/_git/r")
    dir))

(describe "Remembering local clones"
  (it "asks once, then finds the clone in later sessions from anywhere"
    (code-review-azdo-test--fresh
      (let ((clone (code-review-azdo-cache-test--repo)))
        (unwind-protect
            (let ((default-directory temporary-file-directory))
              (spy-on 'read-directory-name :and-return-value clone)
              (expect (code-review-azdo-local-repo "o" "p" "r") :to-equal clone)
              ;; a new session: nothing in memory, no prompt allowed
              (clrhash code-review-azdo--known-dirs)
              (code-review-azdo-db-close)
              (expect (code-review-azdo-local-repo "o" "p" "r" t) :to-equal clone)
              (expect 'read-directory-name :to-have-been-called-times 1))
          (delete-directory clone t)))))

  (it "remembers clones found from the current directory"
    (code-review-azdo-test--fresh
      (let ((clone (code-review-azdo-cache-test--repo)))
        (unwind-protect
            (progn
              (let ((default-directory clone))
                (code-review-azdo-local-repo "o" "p" "r" t))
              (expect (code-review-azdo-db-repo-dir "o/p/r") :to-equal clone))
          (delete-directory clone t)))))

  (it "ignores a remembered clone that no longer exists"
    (code-review-azdo-test--fresh
      (code-review-azdo-db-set-repo-dir "o/p/r" "/nonexistent/clone/")
      (let ((default-directory temporary-file-directory))
        (expect (code-review-azdo-local-repo "o" "p" "r" t) :to-be nil)))))

(describe "Caching what a PR load tells"
  (before-each (spy-on 'code-review-azdo--refresh-people))
  (it "stores the PR, its repository ids and the people in it"
    (code-review-azdo-test--fresh
      (let ((pr (code-review-azdo-repo :owner "o/p" :repo "r" :number 42)))
        (code-review-azdo--remember pr (code-review-azdo-test--data))
        (expect (mapcar (lambda (p) (alist-get 'pullRequestId p))
                        (code-review-azdo-db-prs "o/p/r"))
                :to-equal '(42))
        (let ((names (mapcar (lambda (i) (alist-get 'display-name i))
                             (code-review-azdo-db-identities "o"))))
          (expect names :to-contain "Alice Author")
          (expect names :to-contain "Bob")
          (expect names :to-contain "Me Myself"))
        (expect (code-review-azdo-db-identity-name "o" "u-bob") :to-equal "Bob")
        (expect 'code-review-azdo--refresh-people :to-have-been-called-with pr))))

  (it "never breaks a load when the cache fails"
    (code-review-azdo-test--fresh
      (spy-on 'code-review-azdo-db-put-pr :and-throw-error 'error)
      (expect (code-review-azdo--remember
               (code-review-azdo-repo :owner "o/p" :repo "r" :number 42)
               (code-review-azdo-test--data))
              :not :to-throw))))

(defun code-review-azdo-cache-test--pr (id &optional branch)
  "Minimal API PR ID from BRANCH."
  `((pullRequestId . ,id) (title . ,(format "PR %s" id)) (status . "active")
    (createdBy (displayName . "Ann") (id . "a1"))
    (sourceRefName . ,(concat "refs/heads/" (or branch (format "b%s" id))))
    (targetRefName . "refs/heads/main") (creationDate . "2026-12-01T00:00:00Z")))

(defun code-review-azdo-cache-test--list-response (prs)
  "HTTP response listing PRS."
  (cons 200 (json-serialize `((value . ,(vconcat prs)) (count . ,(length prs))))))

(describe "Instant PR lists"
  :var (clone opened)
  (before-each
    (setq code-review-azdo-test--requests nil opened nil)
    (code-review-azdo-test--valid-token)
    (setq clone (code-review-azdo-cache-test--repo))
    (code-review-azdo-test--git clone "checkout" "-q" "-b" "b7")
    (spy-on 'code-review-azdo--open
            :and-call-fake (lambda (_org _project _repo id &rest _) (setq opened id)))
    (spy-on 'message))
  (after-each (delete-directory clone t))

  (cl-flet ((serve (prs)
              (setq azdo-core-request-function
                    (code-review-azdo-test--fake-http
                     (lambda (&rest _) (code-review-azdo-cache-test--list-response prs)))))
            (in-clone (fn) (let ((default-directory clone)) (funcall fn))))
    (it "picks from the cache at once and refreshes it behind"
      (code-review-azdo-test--fresh
        (let ((azdo-core-request-function nil)
              candidates)
          (code-review-azdo-db-put-prs "o/p/r" (list (code-review-azdo-cache-test--pr 1)))
          (serve (list (code-review-azdo-cache-test--pr 1) (code-review-azdo-cache-test--pr 2)))
          (spy-on 'completing-read
                  :and-call-fake (lambda (_prompt cands &rest _)
                                   (setq candidates (mapcar #'car cands))
                                   (car candidates)))
          (in-clone #'code-review-azdo-list-prs)
          (expect candidates :to-equal '("#1 PR 1"))
          (expect opened :to-equal 1)
          (expect (code-review-azdo-test--wait
                   (lambda () (= 2 (length (code-review-azdo-db-prs "o/p/r"))))))
          (expect 'message :to-have-been-called-with
                  "Azure DevOps: %s%s%s since the cached list; run the command again to see them"
                  "1 new PR" "" ""))))

    (it "fetches and caches when nothing is cached"
      (code-review-azdo-test--fresh
        (let ((azdo-core-request-function nil))
          (serve (list (code-review-azdo-cache-test--pr 5)))
          (spy-on 'completing-read :and-return-value "#5 PR 5")
          (in-clone #'code-review-azdo-list-prs)
          (expect opened :to-equal 5)
          (expect (code-review-azdo--pr-ids (code-review-azdo-db-prs "o/p/r")) :to-equal '(5)))))

    (it "opens the current branch's cached PR without searching first"
      (code-review-azdo-test--fresh
        (let ((azdo-core-request-function nil))
          (code-review-azdo-db-put-prs "o/p/r" (list (code-review-azdo-cache-test--pr 7)
                                                     (code-review-azdo-cache-test--pr 8)))
          (serve (list (code-review-azdo-cache-test--pr 7) (code-review-azdo-cache-test--pr 8)))
          (spy-on 'completing-read)
          (in-clone #'code-review-azdo-current-branch)
          (expect opened :to-equal 7)
          (expect 'completing-read :not :to-have-been-called)
          ;; the only request is the background refresh of the whole list
          (expect (code-review-azdo-test--wait (lambda () code-review-azdo-test--requests)))
          (expect (plist-get (car code-review-azdo-test--requests) :url)
                  :not :to-match "sourceRefName"))))

    (it "searches the branch when its PR is not cached"
      (code-review-azdo-test--fresh
        (let ((azdo-core-request-function nil))
          (code-review-azdo-db-put-prs "o/p/r" (list (code-review-azdo-cache-test--pr 8)))
          (serve (list (code-review-azdo-cache-test--pr 9 "b7")))
          (in-clone #'code-review-azdo-current-branch)
          (expect opened :to-equal 9)
          (expect (plist-get (car code-review-azdo-test--requests) :url)
                  :to-match "sourceRefName=refs%2Fheads%2Fb7")
          (expect (code-review-azdo--pr-ids (code-review-azdo-db-prs "o/p/r"))
                  :to-have-same-items-as '(8 9)))))))

(defconst code-review-azdo-cache-test--bob "0a1b2c3d-1111-2222-3333-444455556666")

(describe "People"
  :var (pr)
  (before-each
    (setq code-review-azdo-test--requests nil)
    (code-review-azdo-test--valid-token)
    (setq pr (code-review-azdo-repo :owner "o/p" :repo "r" :number 42)))

  (it "fetches the project's teams and their members once a day"
    (code-review-azdo-test--fresh
      (let ((azdo-core-request-function
             (code-review-azdo-test--fake-http
              (lambda (_method url _body)
                (cons 200
                      (json-serialize
                       (if (string-match-p "/members" url)
                           `((value . [((identity (id . ,code-review-azdo-cache-test--bob)
                                                  (displayName . "Bob")
                                                  (uniqueName . "bob@x")))]))
                         '((value . [((id . "T1") (name . "Core"))])))))))))
        (code-review-azdo--refresh-people pr)
        (expect (code-review-azdo-test--wait
                 (lambda () (code-review-azdo-db-identity-name "o" code-review-azdo-cache-test--bob))))
        (expect (plist-get (car (last code-review-azdo-test--requests)) :url)
                :to-match "_apis/projects/p/teams\\?.*api-version=7.1-preview.3")
        (expect (code-review-azdo-db-identity-name "o" "T1") :to-equal "Core")
        (setq code-review-azdo-test--requests nil)
        (code-review-azdo--refresh-people pr)
        (expect code-review-azdo-test--requests :to-be nil))))

  (it "fetches the people again after a failed fetch"
    (code-review-azdo-test--fresh
      (let* ((fail t)
             (azdo-core-request-function
              (code-review-azdo-test--fake-http
               (lambda (_method url _body)
                 (cond (fail '(403 . "{\"message\":\"denied\"}"))
                       ((string-match-p "/members" url) '(200 . "{\"value\":[]}"))
                       (t '(200 . "{\"value\":[]}")))))))
        (spy-on 'message)
        (code-review-azdo--refresh-people pr)
        (expect (code-review-azdo-test--wait
                 (lambda () (null code-review-azdo--people-in-flight))))
        (expect (code-review-azdo-db-stale-p "people:o/p" 3600) :to-be-truthy)
        (setq fail nil code-review-azdo-test--requests nil)
        (code-review-azdo--refresh-people pr)
        (expect code-review-azdo-test--requests :not :to-be nil)
        (expect (code-review-azdo-db-stale-p "people:o/p" 3600) :not :to-be-truthy))))

  (it "offers cached people and teams as assignable users"
    (code-review-azdo-test--fresh
      (spy-on 'code-review-azdo--refresh-people)
      (code-review-azdo-db-put-identities
       "o" `(((id . ,code-review-azdo-cache-test--bob) (displayName . "Bob") (uniqueName . "bob@x"))
             ((id . "T1") (displayName . "Core") (isContainer . t))))
      (let ((users (code-review-get-assignable-users pr)))
        (expect (mapcar (lambda (u) (alist-get 'login u)) users) :to-equal '("Bob" "Core"))
        (expect (alist-get 'name (car users)) :to-equal "bob@x")
        (expect (alist-get 'team (cadr users)) :to-be t))
      (expect 'code-review-azdo--refresh-people :to-have-been-called)))

  (it "mentions with @<ID>, which notifies on Azure DevOps"
    (expect (code-review-mention-string pr `((login . "Bob") (id . ,code-review-azdo-cache-test--bob)))
            :to-equal (concat "@<" (upcase code-review-azdo-cache-test--bob) ">"))
    (expect (code-review-mention-string (code-review-github-repo) '((login . "bob")))
            :to-equal "@bob"))

  (it "inserts the forge's mention in the comment editor"
    (spy-on 'code-review-db-get-pullreq :and-return-value pr)
    (spy-on 'code-review-get-assignable-users
            :and-return-value `(((login . "Bob") (id . ,code-review-azdo-cache-test--bob))))
    (spy-on 'completing-read :and-return-value "Bob")
    (with-temp-buffer
      (code-review-input-mention-user-at-point)
      (expect (buffer-string)
              :to-equal (concat "@<" (upcase code-review-azdo-cache-test--bob) "> "))))

  (it "shows mentions by name, from the PR or the cache"
    (code-review-azdo-test--fresh
      (code-review-azdo-db-put-identities "o" '(((id . "0a1b2c3d-0000-0000-0000-000000000009")
                                                  (displayName . "Zoe"))))
      (let ((names (code-review-azdo--names
                    `(((id . ,(upcase code-review-azdo-cache-test--bob)) (displayName . "Bob"))))))
        (expect (code-review-azdo--resolve-mentions
                 (format "hi @<%s> and @<0A1B2C3D-0000-0000-0000-000000000009>, not @<%s>"
                         (upcase code-review-azdo-cache-test--bob)
                         "ffffffff-0000-0000-0000-000000000000")
                 names "o")
                :to-equal "hi @Bob and @Zoe, not @<ffffffff-0000-0000-0000-000000000000>"))))

  (it "shows mentions in the comment editor by name and id, keeping the text"
    (code-review-azdo-test--fresh
      (code-review-azdo-db-put-identities
       "o" `(((id . ,code-review-azdo-cache-test--bob) (displayName . "Bob Builder"))))
      (let* ((bob (concat "@<" (upcase code-review-azdo-cache-test--bob) ">"))
             (unknown "@<FFFFFFFF-0000-0000-0000-000000000000>")
             (text (format "ping %s and %s" bob unknown)))
        (with-temp-buffer
          (spy-on 'code-review-db-get-pullreq :and-return-value pr)
          (setq-local code-review-db--pullreq-id 42)
          (code-review-comment-mode)
          (insert text)
          (font-lock-ensure)
          (goto-char (point-min))
          (search-forward bob)
          (expect (get-text-property (match-beginning 0) 'display)
                  :to-equal (format "@Bob Builder <%s>" (upcase code-review-azdo-cache-test--bob)))
          (expect (get-text-property (match-beginning 0) 'face) :to-equal 'code-review-mention-face)
          (search-forward unknown)
          (expect (get-text-property (match-beginning 0) 'display) :to-be nil)
          (expect (get-text-property (match-beginning 0) 'face) :to-equal 'code-review-mention-face)
          ;; what is sent
          (expect (buffer-substring-no-properties (point-min) (point-max)) :to-equal text)
          ;; and the name goes away with the mention
          (goto-char (point-min))
          (search-forward bob)
          (delete-char -1)
          (font-lock-ensure)
          (expect (text-property-not-all (point-min) (point-max) 'display nil) :to-be nil)))))

  (it "leaves mentions as they are in the comment editor of other forges"
    (spy-on 'code-review-db-get-pullreq :and-return-value (code-review-github-repo))
    (with-temp-buffer
      (setq-local code-review-db--pullreq-id 1)
      (code-review-comment-mode)
      (expect code-review-comment--mention-keyword :to-be nil)))

  (it "renders mentions by name in normalized comments"
    (code-review-azdo-test--fresh
      (let* ((data (code-review-azdo-test--data))
             (thread (car (azdo-core-get data 'threads 'value)))
             (comment (car (alist-get 'comments thread)))
             (bob (car (azdo-core-get data 'pr 'reviewers))))
        (expect (alist-get 'displayName bob) :to-equal "Bob")
        (setf (alist-get 'id bob) code-review-azdo-cache-test--bob)
        (setf (alist-get 'content comment)
              (format "ping @<%s>" (upcase code-review-azdo-cache-test--bob)))
        (let* ((code-review-azdo-markdown-command nil)
               (out (prin1-to-string
                     (code-review-azdo-normalize data (code-review-azdo-test--diff)))))
          (expect (string-match-p "ping @Bob" out) :to-be-truthy)))))

  (it "adds reviewers, optional or required, then reloads"
    (spy-on 'code-review-azdo--reload)
    (spy-on 'code-review-db-get-pullreq :and-return-value pr)
    (let ((azdo-core-request-function
           (code-review-azdo-test--fake-http (lambda (&rest _) '(200 . "{}")))))
      (code-review-azdo-add-reviewer (list code-review-azdo-cache-test--bob) t)
      (expect (code-review-azdo-test--wait (lambda () (spy-calls-any 'code-review-azdo--reload))))
      (let ((req (car code-review-azdo-test--requests)))
        (expect (plist-get req :method) :to-equal "PUT")
        (expect (plist-get req :url)
                :to-match (concat "pullRequests/42/reviewers/" code-review-azdo-cache-test--bob))
        (expect (plist-get req :body) :to-equal '((isRequired . t))))
      (setq code-review-azdo-test--requests nil)
      (code-review-request-review pr (list "T1") #'ignore)
      (expect (code-review-azdo-test--wait
               (lambda () (= 2 (spy-calls-count 'code-review-azdo--reload)))))
      (expect (plist-get (car code-review-azdo-test--requests) :body)
              :to-equal '((isRequired . :false)))))

  (it "completes names that contain commas"
    (expect (code-review-azdo--crm-safe "Doe, Jane") :to-equal "Doe Jane")))

(describe "Adding reviewers"
  (before-each
    (code-review-azdo-test--valid-token)
    (setq code-review-azdo-test--requests nil))
  (it "sends no vote and skips people already on the PR"
    (let ((azdo-core-request-function
           (code-review-azdo-test--fake-http (lambda (&rest _) '(200 . "{}"))))
          (pr (code-review-azdo-test--pr))
          done)
      (cl-letf (((symbol-function 'code-review-azdo--reload) (lambda (&rest _) (setq done t))))
        (code-review-azdo--add-reviewers pr '("u-bob" "u-new" "U-NEW") t)
        (code-review-azdo-test--wait (lambda () done)))
      (expect (length code-review-azdo-test--requests) :to-be 1)
      (let ((req (car code-review-azdo-test--requests)))
        (expect (plist-get req :method) :to-equal "PUT")
        (expect (plist-get req :url) :to-match "reviewers/u-new\\?")
        (expect (plist-get req :body) :to-equal '((isRequired . t))))))
  (it "does nothing when everyone is already a reviewer"
    (let ((azdo-core-request-function
           (code-review-azdo-test--fake-http (lambda (&rest _) '(200 . "{}"))))
          (pr (code-review-azdo-test--pr)))
      (cl-letf (((symbol-function 'message) #'ignore))
        (code-review-azdo--add-reviewers pr '("u-carol") nil))
      (expect code-review-azdo-test--requests :to-be nil))))

(defun code-review-azdo-cache-test--threads-by-new (infos)
  "Thread ids of INFOS split as (NEW . OLD)."
  (let (new old)
    (dolist (c (azdo-core-get infos 'comments 'nodes))
      (cl-pushnew (alist-get 'azdo-thread-id c) (if (alist-get 'azdo-new c) new old)))
    (dolist (r (azdo-core-get infos 'reviews 'nodes))
      (cl-pushnew (alist-get 'azdo-thread-id r)
                  (if (string-suffix-p " NEW" (alist-get 'state r)) new old)))
    (cons (sort new #'<) (sort old #'<))))

(describe "Unread threads"
  :var (data)
  (before-each
    (setq data (code-review-azdo-test--data)))
  (cl-flet ((normalize (seen)
              (let ((code-review-azdo-markdown-command nil))
                (code-review-azdo-normalize data (code-review-azdo-test--diff) seen))))
    (it "marks nothing on the first visit"
      (expect (car (code-review-azdo-cache-test--threads-by-new (normalize (make-hash-table))))
              :to-be nil))

    (it "marks threads created or updated since the last visit"
      (let* ((infos (normalize nil))
             (activity (azdo-core-get infos 'azdo 'thread-activity))
             (seen (make-hash-table))
             (ids (mapcar #'car activity)))
        (expect (length ids) :to-be-greater-than 1)
        (puthash 0 "2026-01-01T00:00:00Z" seen)
        ;; first thread seen as is, second seen before its last activity,
        ;; the others never seen
        (puthash (car ids) (cdr (assq (car ids) activity)) seen)
        (puthash (cadr ids) "2000-01-01T00:00:00Z" seen)
        (let ((split (code-review-azdo-cache-test--threads-by-new (normalize seen))))
          (expect (car split) :to-equal (sort (copy-sequence (cdr ids)) #'<))
          (expect (cdr split) :to-equal (list (car ids))))
        (expect (azdo-core-get (normalize seen) 'azdo 'new-threads)
                :to-equal (1- (length ids)))))

    (it "records what was seen, including the visit itself"
      (code-review-azdo-test--fresh
        (let ((pr (code-review-azdo-repo :owner "o/p" :repo "r" :number 42)))
          (oset pr raw-infos (normalize nil))
          (code-review-azdo--mark-seen pr)
          (let ((seen (code-review-azdo--seen pr)))
            (expect (gethash 0 seen) :to-be-truthy)
            (expect (car (code-review-azdo-cache-test--threads-by-new (normalize seen)))
                    :to-be nil)))))

    (it "shows NEW on conversation threads"
      (let* ((seen (make-hash-table))
             (pr (code-review-azdo-repo :owner "o/p" :repo "r" :number 42)))
        (puthash 0 "2026-01-01T00:00:00Z" seen)
        (oset pr raw-infos (normalize seen))
        (with-temp-buffer
          (let ((code-review-section-indent-width 2) (code-review-fill-column 70))
            (magit-insert-section (code-review-test-root)
              (code-review--insert-conversation-section pr)))
          (expect (buffer-string) :to-match "Thread #[0-9]+ ACTIVE NEW")))))

  (it "jumps to the next thread marked NEW, wrapping around"
    (with-temp-buffer
      (insert "Thread #1 ACTIVE\nThread #2 ACTIVE NEW\nReviewed by @Bob - FIXED NEW - Dec 01\n")
      (goto-char (point-min))
      (code-review-azdo-jump-to-new-thread)
      (expect (line-number-at-pos) :to-equal 2)
      (code-review-azdo-jump-to-new-thread)
      (expect (line-number-at-pos) :to-equal 3)
      (code-review-azdo-jump-to-new-thread)
      (expect (line-number-at-pos) :to-equal 2))))

(describe "Opening from the last load"
  :var (b1 fetches)
  (before-each
    (setq fetches nil)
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
    (when (buffer-live-p b1) (kill-buffer b1))
    (delete-other-windows))

  (cl-flet* ((name () (code-review-azdo-buffer-name "o" "p" "r" 1))
             (open ()
               (let ((code-review-azdo-markdown-command nil)
                     (code-review-new-buffer-window-strategy #'switch-to-buffer))
                 (code-review-azdo--open "o" "p" "r" 1)
                 (setq b1 (get-buffer (name)))))
             (load-once ()
               ;; a first open fetches and stores the load; then the buffer is closed
               (open)
               (expect (code-review-azdo-test--wait
                        (lambda () (code-review-azdo-test--title-of (name)))))
               (kill-buffer (name))
               (spy-calls-reset 'code-review-infos-deferred))
             (serve (fn)
               ;; the background refresh gets what FN returns, (DATA . DIFF)
               (spy-on 'code-review-azdo--fetch-load-deferred
                       :and-call-fake (lambda (_pr)
                                        (push t fetches)
                                        (funcall fn))))
             (fresh (title)
               (let ((data (code-review-azdo-test--data-for 1)))
                 (setf (alist-get 'title (alist-get 'pr data)) title)
                 (cons data (code-review-azdo-test--diff)))))

    (it "stores what a full load fetched"
      (code-review-azdo-test--fresh
        (load-once)
        (expect (code-review-azdo-db-load "o/p/r" 1)
                :to-equal (cons (code-review-azdo-test--data-for 1)
                                (code-review-azdo-test--diff)))))

    (it "draws the last load at once and leaves it when nothing changed"
      (code-review-azdo-test--fresh
        (load-once)
        (serve (lambda () (deferred:succeed (fresh "Title 1"))))
        (spy-on 'code-review-azdo--redraw :and-call-through)
        (open)
        ;; drawn without waiting for any fetch
        (expect (code-review-azdo-test--title-of b1) :to-equal "Title 1")
        (expect 'code-review-infos-deferred :not :to-have-been-called)
        (expect (code-review-azdo-test--wait (lambda () fetches)))
        (deferred:flush-queue!)
        (expect 'code-review-azdo--redraw :not :to-have-been-called)))

    (it "redraws when the PR changed since its last load"
      (code-review-azdo-test--fresh
        (load-once)
        (serve (lambda () (deferred:succeed (fresh "Changed"))))
        (open)
        (expect (code-review-azdo-test--wait
                 (lambda () (equal (code-review-azdo-test--title-of b1) "Changed"))))
        (expect (alist-get 'title (alist-get 'pr (car (code-review-azdo-db-load "o/p/r" 1))))
                :to-equal "Changed")))

    (it "does not draw over a reload made meanwhile"
      (code-review-azdo-test--fresh
        (load-once)
        (let ((d (deferred:new #'identity)))
          (serve (lambda () d))
          (spy-on 'code-review-azdo--redraw)
          (open)
          (expect (code-review-azdo-test--wait (lambda () fetches)))
          ;; a reload draws the PR again before the refresh answers
          (with-current-buffer b1
            (let ((code-review-section-full-refresh? t)
                  (code-review-azdo-markdown-command nil))
              (code-review--build-buffer (name))))
          (expect (code-review-azdo-test--wait
                   (lambda () (spy-calls-any 'code-review-infos-deferred))))
          (deferred:flush-queue!)
          (deferred:callback-post d (fresh "Stale"))
          (deferred:flush-queue!)
          (expect 'code-review-azdo--redraw :not :to-have-been-called))))

    (it "keeps showing the last load when the refresh fails"
      (code-review-azdo-test--fresh
        (load-once)
        (serve (lambda () (deferred:fail "offline")))
        (spy-on 'message)
        (open)
        (expect (code-review-azdo-test--wait
                 (lambda () (spy-calls-any 'message))))
        (deferred:flush-queue!)
        (expect (code-review-azdo-test--title-of b1) :to-equal "Title 1")))

    (it "fetches before drawing when opening from the cache is off"
      (code-review-azdo-test--fresh
        (load-once)
        (let ((code-review-azdo-open-from-cache nil))
          (serve (lambda () (deferred:succeed (fresh "Title 1"))))
          (open)
          (expect (code-review-azdo-test--wait
                   (lambda () (code-review-azdo-test--title-of (name)))))
          (expect 'code-review-infos-deferred :to-have-been-called)
          (expect fetches :to-be nil))))))

(provide 'code-review-azdo-cache-test)
;;; code-review-azdo-cache-test.el ends here
