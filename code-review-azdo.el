;;; code-review-azdo.el --- Azure DevOps backend for code-review -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Victor Lattaro Volpini
;;
;; Author: Victor Lattaro Volpini
;; Homepage: https://github.com/doomelpa/code-review
;; Package-Requires: ((emacs "31.1") (plz "0.9") (azdo-core "0.1") (markdown-mode "2.6"))
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; Azure DevOps has no unified-diff endpoint, so the diff is computed
;; with the local git clone of the repository.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-util)
(require 'format-spec)
(require 'auth-source)
(require 'transient)
(require 'plz)
(require 'azdo-core)
(require 'deferred)
(require 'magit-git)
(require 'magit-ediff)
(require 'markdown-mode)
(require 'code-review-db)
(require 'code-review-interfaces)
(require 'code-review-parse-hunk)
(require 'code-review-section)
(require 'code-review-comment)
(require 'code-review-actions)

(declare-function code-review--build-buffer "code-review-section")
(declare-function code-review-utils-build-obj "code-review-utils")
(defvar code-review-buffer-name)

(setq azdo-core-log-function #'code-review-utils--log)

;;; Customization

(defgroup code-review-azdo nil
  "Azure DevOps backend for `code-review'."
  :group 'code-review
  :prefix "code-review-azdo-")

(defcustom code-review-azdo-repository-directories nil
  "Alist of (\"org/project/repo\" . DIRECTORY) mapping repos to local clones."
  :type '(alist :key-type string :value-type directory))

(defcustom code-review-azdo-buffer-name-format "*Code Review: %r#%n*"
  "Name of the review buffer of an Azure DevOps PR; each PR gets its own.
%o is replaced by the organization, %p the project, %r the
repository and %n the PR number."
  :type 'string)

(defcustom code-review-azdo-request-changes-vote -5
  "Vote cast when submitting a review with \"Request Changes\".
-5 is \"Waiting for author\", -10 is \"Rejected\"."
  :type '(choice (const :tag "Waiting for author" -5)
                 (const :tag "Rejected" -10)))

(defcustom code-review-azdo-markdown-command
  (when (executable-find "pandoc") "pandoc -f gfm+hard_line_breaks -t html --wrap=none")
  "Shell command converting Markdown on stdin to HTML on stdout.
Azure DevOps renders a single newline in descriptions and comments as
a line break, hence `hard_line_breaks'.  When nil, a small built-in
converter is used."
  :type '(choice (const :tag "Built-in converter" nil) string))

(defconst code-review-azdo-thread-statuses
  '("active" "fixed" "wontFix" "closed" "byDesign" "pending")
  "Statuses a pull request thread can be set to.")

(defconst code-review-azdo-votes
  '((10 . "APPROVED")
    (5 . "APPROVED_WITH_SUGGESTIONS")
    (0 . "NO_VOTE")
    (-5 . "WAITING_FOR_AUTHOR")
    (-10 . "REJECTED"))
  "Azure DevOps reviewer votes and their display names.")

(defconst code-review-azdo--description-limit 4000
  "Longest PR description Azure DevOps accepts, in characters.")

(defun code-review-azdo--check-description-length (description)
  "Signal a `user-error' when DESCRIPTION is longer than Azure DevOps accepts."
  (when (> (length description) code-review-azdo--description-limit)
    (user-error "The description has %d characters; Azure DevOps accepts %d"
                (length description) code-review-azdo--description-limit)))

;;; Class

(defclass code-review-azdo-repo (code-review-db-pullreq)
  ((callback :initform nil))
  "An Azure DevOps pull request.
OWNER is \"org/project\", REPO the repository name, NUMBER the PR id.")

(cl-defmethod code-review-forge-name ((_pr code-review-azdo-repo))
  "Name of the forge of an Azure DevOps PR."
  "Azure DevOps")

(cl-defmethod code-review-review-buffer-name ((pr code-review-azdo-repo))
  "Each Azure DevOps PR has a review buffer of its own."
  (code-review-azdo-buffer-name (code-review-azdo--org pr) (code-review-azdo--project pr)
                                (oref pr repo) (oref pr number)))

(cl-defmethod code-review-make-review-obj ((_pr code-review-azdo-repo))
  "Return an empty review to submit to Azure DevOps."
  (code-review-submit-azdo-review))

(cl-defmethod code-review-make-replies-obj ((_pr code-review-azdo-repo))
  "Return empty replies to submit to Azure DevOps."
  (code-review-submit-azdo-replies))

(cl-defmethod code-review-supports-p ((_pr code-review-azdo-repo) feature)
  "Non-nil if Azure DevOps supports FEATURE."
  (and (memq feature '(comment-review-without-feedback title suggestion)) t))

(cl-defmethod code-review-azdo--org ((pr code-review-azdo-repo))
  "Organization of PR."
  (car (split-string (oref pr owner) "/")))

(cl-defmethod code-review-azdo--project ((pr code-review-azdo-repo))
  "Project of PR."
  (cadr (split-string (oref pr owner) "/")))

;;; Small helpers

(defun code-review-azdo--relative-time (iso)
  "Return a human relative time for ISO timestamp, e.g. \"2h ago\"."
  (if (not iso)
      "?"
    (let ((secs (float-time (time-subtract nil (date-to-time iso)))))
      (cond ((< secs 60) "just now")
            ((< secs 3600) (format "%dm ago" (/ secs 60)))
            ((< secs 86400) (format "%dh ago" (/ secs 3600)))
            (t (format "%dd ago" (/ secs 86400)))))))

(defun code-review-azdo--deferred (method org path &rest args)
  "Like `azdo-core-request' with METHOD ORG PATH ARGS, but deferred."
  (let ((d (deferred:new #'identity)))
    (apply #'azdo-core-request method org path
           :then (lambda (v) (deferred:callback-post d v))
           :else (lambda (msg)
                   (message "Azure DevOps: %s" msg)
                   (deferred:errorback-post d msg))
           args)
    d))

(defun code-review-azdo--pr-path (pr &optional suffix)
  "API path of PR (relative to the organization) with optional SUFFIX."
  (format "%s/_apis/git/repositories/%s/pullRequests/%s%s"
          (azdo-core-hex (code-review-azdo--project pr))
          (azdo-core-hex (oref pr repo))
          (oref pr number)
          (or suffix "")))

(defvar code-review-azdo--me (make-hash-table :test #'equal)
  "Cache of the authenticated user per organization.")

(defun code-review-azdo--me-deferred (org)
  "Deferred returning the authenticated user (id, displayName) in ORG."
  (if-let* ((me (gethash org code-review-azdo--me)))
      (deferred:succeed me)
    (deferred:nextc
     (code-review-azdo--deferred "GET" org "_apis/connectionData" :api-version nil)
     (lambda (data)
       (let ((me (alist-get 'authenticatedUser data)))
         (puthash org me code-review-azdo--me)
         me)))))

;;; Markdown

(defun code-review-azdo--escape-html (s)
  "Escape HTML special characters in S."
  (thread-last s
               (string-replace "&" "&amp;")
               (string-replace "<" "&lt;")
               (string-replace ">" "&gt;")))

(defun code-review-azdo--md-inline (s)
  "Convert inline markdown in escaped string S."
  (thread-last s
               (replace-regexp-in-string "`\\([^`\n]+\\)`" "<code>\\1</code>")
               (replace-regexp-in-string "\\*\\*\\([^*\n]+\\)\\*\\*" "<b>\\1</b>")
               (replace-regexp-in-string "\\[\\([^]\n]+\\)\\](\\([^)\n ]+\\))"
                                         "<a href=\"\\2\">\\1</a>")))

(defun code-review-azdo--md->html-simple (md)
  "Tiny Markdown to HTML converter for MD: paragraphs, lists, code."
  (let ((blocks nil) (para nil) (code nil) (in-code nil))
    (cl-flet ((flush ()
                (when para
                  (push (concat "<p>" (string-join (nreverse para) "<br>") "</p>") blocks)
                  (setq para nil))))
      (dolist (line (split-string (or md "") "\n"))
        (cond
         ((string-match-p "^[ \t]*```" line)
          (if in-code
              (progn (push (concat "<pre>" (string-join (nreverse code) "\n") "</pre>") blocks)
                     (setq code nil in-code nil))
            (flush)
            (setq in-code t)))
         (in-code (push (code-review-azdo--escape-html line) code))
         ((string-blank-p line) (flush))
         ((string-match "^[ \t]*[-*] +\\(.*\\)" line)
          (flush)
          (push (concat "<li>" (code-review-azdo--md-inline
                                (code-review-azdo--escape-html (match-string 1 line)))
                        "</li>")
                blocks))
         (t (push (code-review-azdo--md-inline (code-review-azdo--escape-html line)) para))))
      (when in-code
        (push (concat "<pre>" (string-join (nreverse code) "\n") "</pre>") blocks))
      (flush))
    (let ((html (string-join (nreverse blocks) "\n")))
      (if (string-empty-p html) "<p></p>" html))))

(defconst code-review-azdo--md-separator "<!-- code-review-azdo-separator -->")

(defun code-review-azdo--md->html-list (mds)
  "Convert the list of markdown strings MDS to HTML strings.
Uses `code-review-azdo-markdown-command' once for the whole batch."
  (or (when (and code-review-azdo-markdown-command mds)
        (ignore-errors
          (with-temp-buffer
            (insert (mapconcat (lambda (s) (or s ""))
                               mds
                               (concat "\n\n" code-review-azdo--md-separator "\n\n")))
            (when (zerop (shell-command-on-region (point-min) (point-max)
                                                  code-review-azdo-markdown-command
                                                  t t))
              (let ((parts (mapcar #'string-trim
                                   (split-string (buffer-string)
                                                 (regexp-quote code-review-azdo--md-separator)))))
                (when (= (length parts) (length mds))
                  (mapcar (lambda (p) (if (string-empty-p p) "<p></p>" p)) parts)))))))
      (mapcar #'code-review-azdo--md->html-simple mds)))

;;; Diff and line mapping

(defalias 'code-review-azdo-diff-tables #'code-review-parse-hunk-diff-tables)
(defalias 'code-review-azdo-line->position #'code-review-parse-hunk-line->position)
(defalias 'code-review-azdo-position->line #'code-review-parse-hunk-position->line)

(defvar code-review-azdo--tables-cache nil
  "Cache (DIFF . TABLES) to avoid re-parsing the same diff.")

(defun code-review-azdo--tables (diff)
  "Hunk tables of DIFF, cached."
  (unless (eq (car code-review-azdo--tables-cache) diff)
    (setq code-review-azdo--tables-cache (cons diff (code-review-azdo-diff-tables diff))))
  (cdr code-review-azdo--tables-cache))

;;; Local repository

(defvar code-review-azdo--known-dirs (make-hash-table :test #'equal)
  "Directories chosen for \"org/project/repo\" keys in this session.")

(defun code-review-azdo--repo-key (org project repo)
  "Key of ORG PROJECT REPO."
  (downcase (format "%s/%s/%s" org project repo)))

(defun code-review-azdo--remotes (&optional directory)
  "Return alist (REMOTE . PLIST) of Azure DevOps remotes in DIRECTORY."
  (let ((default-directory (or directory default-directory)))
    (when (magit-toplevel)
      (cl-loop for remote in (magit-list-remotes)
               for parsed = (azdo-core-parse-url
                             (magit-get "remote" remote "url"))
               when parsed collect (cons remote parsed)))))

(defun code-review-azdo--matching-remote (org project repo &optional directory)
  "Name of the remote in DIRECTORY pointing at ORG/PROJECT/REPO, or nil."
  (let ((key (code-review-azdo--repo-key org project repo)))
    (car (cl-find-if (lambda (r)
                       (equal key (code-review-azdo--repo-key
                                   (plist-get (cdr r) :org)
                                   (plist-get (cdr r) :project)
                                   (plist-get (cdr r) :repo))))
                     (code-review-azdo--remotes directory)))))

(defun code-review-azdo--remember-dir (key dir)
  "Record DIR as the local clone of repository KEY; return it."
  (let ((dir (file-name-as-directory (expand-file-name dir))))
    (puthash key dir code-review-azdo--known-dirs)))

(defun code-review-azdo-local-repo (org project repo &optional no-prompt)
  "Return the local clone directory of ORG/PROJECT/REPO.
Look at earlier answers in this session, `default-directory' and
`code-review-azdo-repository-directories', then prompt unless NO-PROMPT."
  (let ((key (code-review-azdo--repo-key org project repo)))
    (or (gethash key code-review-azdo--known-dirs)
        (when-let* ((top (magit-toplevel))
                    ((code-review-azdo--matching-remote org project repo top)))
          (code-review-azdo--remember-dir key top))
        (when-let* ((dir (cdr (cl-find key code-review-azdo-repository-directories
                                       :key (lambda (k) (downcase (car k)))
                                       :test #'equal))))
          (code-review-azdo--remember-dir key dir))
        (unless no-prompt
          (let ((dir (read-directory-name
                      (format "Local clone of %s/%s/%s: " org project repo))))
            (unless (code-review-azdo--matching-remote org project repo dir)
              (user-error "No remote of %s points at %s/%s/%s" dir org project repo))
            (code-review-azdo--remember-dir key dir))))))

(defun code-review-azdo--git (dir args callback errback)
  "Run git ARGS in DIR asynchronously; CALLBACK gets stdout, ERRBACK a message."
  (azdo-core-process magit-git-executable
                             (append '("--no-pager" "-c" "core.quotePath=false") args)
                             callback errback dir))

(defun code-review-azdo--have-commits-p (dir &rest shas)
  "Non-nil when every commit in SHAS exists in the repo at DIR."
  (let ((default-directory dir))
    (cl-every (lambda (sha)
                (zerop (process-file magit-git-executable nil nil nil
                                     "cat-file" "-e" (concat sha "^{commit}"))))
              shas)))

(defun code-review-azdo--diff-deferred (pr pr-data)
  "Deferred producing the diff of PR described by PR-DATA."
  (let* ((d (deferred:new #'identity))
         (org (code-review-azdo--org pr))
         (dir (code-review-azdo-local-repo org (code-review-azdo--project pr)
                                           (oref pr repo) t))
         (base (azdo-core-get pr-data 'lastMergeTargetCommit 'commitId))
         (head (azdo-core-get pr-data 'lastMergeSourceCommit 'commitId))
         (fail (lambda (msg)
                 (message "Azure DevOps diff: %s" msg)
                 (deferred:errorback-post d msg)))
         (diff (lambda ()
                 (code-review-azdo--git
                  dir (list "diff" "--no-prefix" "--no-color" "--no-ext-diff"
                            "--no-textconv" (format "%s...%s" base head))
                  (lambda (out) (deferred:callback-post d out))
                  fail))))
    (cond
     ((not dir) (funcall fail (format "No local clone known for %s" (oref pr owner))))
     ((not (and base head)) (funcall fail "PR has no merge commits yet"))
     ((code-review-azdo--have-commits-p dir base head) (funcall diff))
     (t
      (let ((remote (code-review-azdo--matching-remote
                     org (code-review-azdo--project pr) (oref pr repo) dir)))
        (code-review-azdo--git
         dir (list "fetch" "--no-tags" remote
                   (alist-get 'sourceRefName pr-data)
                   (alist-get 'targetRefName pr-data))
         (lambda (_) (funcall diff))
         ;; the source branch may be gone (completed PR): try the merge ref
         (lambda (_)
           (code-review-azdo--git
            dir (list "fetch" "--no-tags" remote
                      (format "refs/pull/%s/merge" (oref pr number)))
            (lambda (_) (funcall diff))
            fail))))))
    d))

;;; Fetching

(cl-defmethod code-review-pullreq-diff ((pr code-review-azdo-repo) callback)
  "Fetch the diff of PR and call CALLBACK with it."
  (deferred:nextc (code-review-diff-deferred pr) callback))

(cl-defmethod code-review-diff-deferred ((pr code-review-azdo-repo))
  "Deferred diff of PR, computed with the local clone."
  (deferred:nextc
   (code-review-azdo--deferred "GET" (code-review-azdo--org pr) (code-review-azdo--pr-path pr))
   (lambda (pr-data) (code-review-azdo--diff-deferred pr pr-data))))

(defun code-review-azdo--fetch-all-deferred (pr)
  "Deferred alist with every API resource needed to render PR."
  (let ((org (code-review-azdo--org pr)))
    (deferred:$
      (deferred:parallel
        (list
         (cons 'pr (lambda () (code-review-azdo--deferred "GET" org (code-review-azdo--pr-path pr))))
         (cons 'threads (lambda () (code-review-azdo--deferred "GET" org (code-review-azdo--pr-path pr "/threads"))))
         (cons 'iterations (lambda () (code-review-azdo--deferred "GET" org (code-review-azdo--pr-path pr "/iterations"))))
         (cons 'commits (lambda () (code-review-azdo--deferred "GET" org (code-review-azdo--pr-path pr "/commits")
                                                            :query '(("$top" . 500)))))
         (cons 'statuses (lambda () (code-review-azdo--deferred "GET" org (code-review-azdo--pr-path pr "/statuses"))))
         (cons 'me (lambda () (code-review-azdo--me-deferred org)))))
      (deferred:nextc it
        (lambda (res)
          (let ((project-id (azdo-core-get (alist-get 'pr res) 'repository 'project 'id)))
            (deferred:$
              (code-review-azdo--deferred
               "GET" org (format "%s/_apis/policy/evaluations"
                                 (azdo-core-hex (code-review-azdo--project pr)))
               :api-version "7.1-preview.1"
               :query `(("artifactId" . ,(format "vstfs:///CodeReview/CodeReviewId/%s/%s"
                                                  project-id (oref pr number)))))
              ;; policies are informative: never fail the whole build for them
              (deferred:error it (lambda (_) nil))
              (deferred:nextc it
                (lambda (policies)
                  (cons (cons 'policies policies) res))))))))))

(cl-defmethod code-review-pullreq-infos ((pr code-review-azdo-repo) _fallback? callback)
  "Fetch the infos of PR and call CALLBACK with them."
  (deferred:nextc (code-review-azdo--fetch-all-deferred pr) callback))

(cl-defmethod code-review-infos-deferred ((pr code-review-azdo-repo) &optional fallback?)
  "Deferred infos of PR.  FALLBACK? requests are answered with nil."
  (if fallback?
      (deferred:succeed nil)
    (code-review-azdo--fetch-all-deferred pr)))

;;; Normalization to code-review's (GitHub shaped) alists

(defun code-review-azdo--state (status)
  "Map an Azure DevOps PR STATUS to code-review's state."
  (pcase status
    ("active" "OPEN")
    ("completed" "MERGED")
    ("abandoned" "CLOSED")
    (_ (upcase (or status "UNKNOWN")))))

(defun code-review-azdo--author (identity)
  "Login alist of an Azure DevOps IDENTITY."
  `((login . ,(or (alist-get 'displayName identity) (alist-get 'uniqueName identity) "unknown"))
    (url . ,(or (alist-get 'uniqueName identity) ""))))

(defun code-review-azdo--comment-visible-p (comment)
  "Non-nil when COMMENT is a human, non deleted comment."
  (and (not (alist-get 'isDeleted comment))
       (member (alist-get 'commentType comment) '("text" nil))
       (stringp (alist-get 'content comment))))

(defun code-review-azdo--thread-comments (thread)
  "Visible comments of THREAD."
  (unless (alist-get 'isDeleted thread)
    (seq-filter #'code-review-azdo--comment-visible-p (alist-get 'comments thread))))

(defun code-review-azdo--comment-id (thread comment)
  "Composite id \"THREAD:COMMENT\"."
  (format "%s:%s" (alist-get 'id thread) (alist-get 'id comment)))

(defun code-review-azdo-split-id (id)
  "Return (THREAD-ID . COMMENT-ID) from a composite ID."
  (when (and (stringp id) (string-match "\\`\\([0-9]+\\):\\([0-9]+\\)\\'" id))
    (cons (string-to-number (match-string 1 id))
          (string-to-number (match-string 2 id)))))

(defun code-review-azdo--thread-position (thread tables)
  "Return (PATH POSITION OUTDATED) for THREAD given diff TABLES."
  (let* ((ctx (alist-get 'threadContext thread))
         (path (string-remove-prefix "/" (alist-get 'filePath ctx)))
         (right (azdo-core-get ctx 'rightFileStart 'line))
         (left (azdo-core-get ctx 'leftFileStart 'line))
         (table (cdr (assoc path tables)))
         (pos (cond ((and table right) (code-review-azdo-line->position table right))
                    ((and table left) (code-review-azdo-line->position table left t)))))
    (if pos
        (list path pos nil)
      ;; not in the current diff: show it as outdated at the top of the file
      (list path 1 t))))

(defun code-review-azdo-normalize (data diff)
  "Turn fetched Azure DevOps DATA and DIFF into code-review raw infos."
  (let* ((pr (alist-get 'pr data))
         (threads (azdo-core-get data 'threads 'value))
         (tables (code-review-azdo-diff-tables diff))
         (me (alist-get 'me data))
         (iterations (azdo-core-get data 'iterations 'value))
         (visible (seq-filter #'code-review-azdo--thread-comments threads))
         (all-comments (mapcan (lambda (th) (copy-sequence (code-review-azdo--thread-comments th)))
                               visible))
         (html (code-review-azdo--md->html-list
                (cons (or (alist-get 'description pr) "")
                      (mapcar (lambda (c) (alist-get 'content c)) all-comments))))
         (desc-html (car html))
         (html-of (let ((tbl (make-hash-table :test #'eq)))
                    (cl-mapc (lambda (c h) (puthash c h tbl)) all-comments (cdr html))
                    tbl))
         (reviewers (alist-get 'reviewers pr))
         conversation reviews)
    (dolist (th visible)
      (let* ((comments (code-review-azdo--thread-comments th))
             (status (upcase (or (alist-get 'status th) "unknown")))
             (tid (alist-get 'id th)))
        ;; a context without a file (or none) makes a conversation thread
        (if (not (stringp (azdo-core-get th 'threadContext 'filePath)))
            (dolist (c comments)
              (push `((databaseId . ,(code-review-azdo--comment-id th c))
                      (azdo-thread-id . ,tid)
                      (azdo-thread-status . ,status)
                      (azdo-content . ,(alist-get 'content c))
                      (azdo-author-id . ,(azdo-core-get c 'author 'id))
                      (author . ,(code-review-azdo--author (alist-get 'author c)))
                      (bodyHTML . ,(gethash c html-of))
                      (bodyText . ,(alist-get 'content c))
                      (createdAt . ,(alist-get 'publishedDate c))
                      (updatedAt . ,(alist-get 'lastUpdatedDate c))
                      (typename . "AzdoComment"))
                    conversation))
          (pcase-let ((`(,path ,pos ,outdated) (code-review-azdo--thread-position th tables)))
            (push `((author . ,(code-review-azdo--author (alist-get 'author (car comments))))
                    (state . ,status)
                    (azdo-thread-id . ,tid)
                    (comments
                     (nodes
                      ,@(mapcar
                         (lambda (c)
                           `((databaseId . ,(code-review-azdo--comment-id th c))
                             (azdo-thread-id . ,tid)
                             (azdo-content . ,(alist-get 'content c))
                             (azdo-author-id . ,(azdo-core-get c 'author 'id))
                             (author . ,(code-review-azdo--author (alist-get 'author c)))
                             (bodyHTML . ,(gethash c html-of))
                             (bodyText . ,(alist-get 'content c))
                             (path . ,path)
                             (position . ,pos)
                             (outdated . ,outdated)
                             (diffHunk . ,(if outdated
                                              (format "(line %s of %s is not in the current diff)"
                                                      (or (azdo-core-get th 'threadContext 'rightFileStart 'line)
                                                          (azdo-core-get th 'threadContext 'leftFileStart 'line))
                                                      path)
                                            ""))
                             (reactions (nodes))
                             (createdAt . ,(alist-get 'publishedDate c))
                             (updatedAt . ,(alist-get 'lastUpdatedDate c))))
                         comments))))
                  reviews)))))
    `((title . ,(or (alist-get 'title pr) ""))
      (number . ,(alist-get 'pullRequestId pr))
      (databaseId . ,(alist-get 'pullRequestId pr))
      (state . ,(code-review-azdo--state (alist-get 'status pr)))
      (isDraft . ,(alist-get 'isDraft pr))
      (author . ,(code-review-azdo--author (alist-get 'createdBy pr)))
      (createdAt . ,(alist-get 'creationDate pr))
      (baseRefName . ,(or (azdo-core-strip-ref (alist-get 'targetRefName pr)) ""))
      (headRefName . ,(or (azdo-core-strip-ref (alist-get 'sourceRefName pr)) ""))
      (headRefOid . ,(azdo-core-get pr 'lastMergeSourceCommit 'commitId))
      (bodyText . ,(or (alist-get 'description pr) ""))
      (bodyHTML . ,(if (string-empty-p (or (alist-get 'description pr) "")) "" desc-html))
      (labels (nodes ,@(mapcar (lambda (l) `((name . ,(alist-get 'name l)) (color . "#6c7a89")))
                               (seq-filter (lambda (l) (alist-get 'active l)) (alist-get 'labels pr)))))
      (assignees (nodes))
      (reviewRequests
       (nodes ,@(mapcar (lambda (r)
                          (let ((who (code-review-azdo--author r)))
                            (when (alist-get 'isRequired r)
                              (setf (alist-get 'login who)
                                    (concat (alist-get 'login who) " (required)")))
                            `((asCodeOwner) (requestedReviewer . ,who))))
                        (seq-filter (lambda (r) (eql 0 (alist-get 'vote r))) reviewers))))
      (latestOpinionatedReviews
       (nodes ,@(mapcar (lambda (r)
                          `((state . ,(alist-get (alist-get 'vote r) code-review-azdo-votes))
                            (author . ,(code-review-azdo--author r))
                            (createdAt . ,(alist-get 'creationDate pr))))
                        (seq-remove (lambda (r) (eql 0 (alist-get 'vote r))) reviewers))))
      (commits
       (nodes ,@(mapcar (lambda (c)
                          `((commit (abbreviatedOid . ,(substring (alist-get 'commitId c) 0 8))
                                    (message . ,(or (alist-get 'comment c) "")))))
                        (reverse (azdo-core-get data 'commits 'value)))))
      (comments (nodes ,@(sort conversation
                               :key (lambda (c) (or (alist-get 'createdAt c) "")))))
      (reviews (nodes ,@(nreverse reviews)))
      (azdo (org . ,(azdo-core-get pr 'repository 'project 'name))
            (project-id . ,(azdo-core-get pr 'repository 'project 'id))
            (repository-id . ,(azdo-core-get pr 'repository 'id))
            (web-url . ,(azdo-core-get pr 'repository 'webUrl))
            (merge-status . ,(alist-get 'mergeStatus pr))
            (status . ,(alist-get 'status pr))
            (is-draft . ,(alist-get 'isDraft pr))
            (target-commit . ,(azdo-core-get pr 'lastMergeTargetCommit 'commitId))
            (me-id . ,(alist-get 'id me))
            (me-name . ,(alist-get 'providerDisplayName me))
            (iterations . ,iterations)
            (latest-iteration . ,(when iterations
                                   (apply #'max (mapcar (lambda (i) (alist-get 'id i)) iterations))))
            (policies . ,(azdo-core-get data 'policies 'value))
            (statuses . ,(code-review-azdo--latest-statuses
                          (azdo-core-get data 'statuses 'value)))))))

(defun code-review-azdo--latest-statuses (statuses)
  "Keep the newest status of each genre/name in STATUSES."
  (let ((seen (make-hash-table :test #'equal)) res)
    (dolist (s (sort (copy-sequence statuses)
                     :key (lambda (s) (or (alist-get 'creationDate s) ""))
                     :reverse t))
      (let ((key (format "%s/%s" (azdo-core-get s 'context 'genre)
                         (azdo-core-get s 'context 'name))))
        (unless (gethash key seen)
          (puthash key t seen)
          (push s res))))
    (nreverse res)))

;;; Building the buffer

(cl-defmethod code-review--auth-token-set? ((_pr code-review-azdo-repo) _res)
  "Authentication errors are reported by the request layer."
  nil)

(cl-defmethod code-review--internal-diff ((_pr code-review-azdo-repo) res)
  "Diff of the PR in RES."
  (or (nth 0 res) ""))

(cl-defmethod code-review--internal-infos ((_pr code-review-azdo-repo) res)
  "Infos of the PR in RES, normalized."
  (code-review-azdo-normalize (nth 1 res) (or (nth 0 res) "")))

(cl-defmethod code-review--insert-conversation-section ((pr code-review-azdo-repo))
  "Insert the conversation threads of PR."
  (let* ((comments (azdo-core-get (oref pr raw-infos) 'comments 'nodes))
         (threads (seq-group-by (lambda (c) (alist-get 'azdo-thread-id c)) comments)))
    (if (not threads)
        (insert (propertize "No conversation found.\n" 'font-lock-face 'magit-dimmed))
      (pcase-dolist (`(,tid . ,cs) (sort threads :key #'car))
        (magit-insert-section (code-review-comment-thread-section tid)
          (insert (propertize (format "Thread #%s " tid) 'font-lock-face 'code-review-thread-face)
                  (code-review--propertize-keyword
                   (or (alist-get 'azdo-thread-status (car cs)) "")))
          (magit-insert-heading)
          (dolist (c cs)
            (let ((obj (code-review-comment-section
                        :author (azdo-core-get c 'author 'login)
                        :msg (or (alist-get 'bodyHTML c) "")
                        :id (alist-get 'databaseId c)
                        :typename "AzdoComment")))
              (code-review--insert-conversation-comment
               obj (alist-get 'createdAt c))))))))
  (insert ?\n))

;;; Status section

(defclass code-review-azdo-status-section (magit-section) ())

(defun code-review-azdo--status-keyword (state)
  "Map an Azure DevOps STATE onto a `code-review--propertize-keyword' word."
  (code-review--propertize-keyword
   (pcase (and state (downcase state))
     ((or "approved" "succeeded" "completed") "SUCCESS")
     ((or "rejected" "failed" "error" "broken" "conflicts" "failure") "FAILURE")
     ((or "running" "queued" "pending" "notset" "queued") "PENDING")
     (_ (upcase (or state "UNKNOWN"))))))

(defun code-review-azdo--insert-link-line (text url)
  "Insert TEXT as a section line whose RET visits URL."
  (let ((obj (code-review-commit-check-detail-section :details url :check nil)))
    (magit-insert-section (code-review-commit-check-detail-section obj)
      (insert text)
      (when url
        (insert " " (propertize "Details"
                                'font-lock-face 'code-review-checker-detail-face
                                'mouse-face 'highlight
                                'help-echo url
                                'keymap code-review-commit-check-detail-section-map)))
      (insert ?\n))))

(defun code-review-azdo-section-insert-status ()
  "Insert the Azure DevOps status: last update, merge status and CI."
  (when-let* ((pr (code-review-db-get-pullreq))
              ((code-review-azdo-repo-p pr))
              (infos (oref pr raw-infos)))
    (let* ((azdo (alist-get 'azdo infos))
           (org (code-review-azdo--org pr))
           (project (code-review-azdo--project pr))
           (iterations (alist-get 'iterations azdo))
           (last (car (last (sort (copy-sequence iterations)
                                  :key (lambda (i) (alist-get 'id i))))))
           (indent (make-string code-review-section-indent-width ?\s)))
      (magit-insert-section (code-review-azdo-status-section)
        (insert (propertize "Status" 'font-lock-face 'magit-section-heading))
        (magit-insert-heading)
        (insert indent
                (propertize "Last update: " 'font-lock-face 'code-review-checker-name-face)
                (if last
                    (let ((date (or (alist-get 'createdDate last) (alist-get 'updatedDate last))))
                      (format "%s (%s) by %s, iteration %s of %s%s"
                              (code-review-azdo--relative-time date)
                              (code-review-utils--format-timestamp date)
                              (azdo-core-get last 'author 'displayName)
                              (alist-get 'id last) (length iterations)
                              (if-let* ((r (alist-get 'reason last))) (format " (%s)" r) "")))
                  "unknown")
                "\n")
        (insert indent
                (propertize "Merge status: " 'font-lock-face 'code-review-checker-name-face)
                (code-review-azdo--status-keyword (alist-get 'merge-status azdo))
                "\n")
        (let ((policies (alist-get 'policies azdo))
              (statuses (alist-get 'statuses azdo)))
          (if (not (or policies statuses))
              (insert indent (propertize "No policies or checks.\n" 'font-lock-face 'magit-dimmed))
            (dolist (p policies)
              (let* ((cfg (alist-get 'configuration p))
                     (build-id (azdo-core-get p 'context 'buildId))
                     (name (or (azdo-core-get cfg 'settings 'displayName)
                               (azdo-core-get p 'context 'buildDefinitionName)
                               (azdo-core-get cfg 'type 'displayName)
                               "Policy")))
                (code-review-azdo--insert-link-line
                 (format "%s%s %s%s"
                         indent
                         (code-review-azdo--status-keyword (alist-get 'status p))
                         (propertize name 'font-lock-face 'code-review-checker-name-face)
                         (if (alist-get 'isBlocking cfg) "" (propertize " (optional)" 'font-lock-face 'magit-dimmed)))
                 (when build-id
                   (format "https://%s/%s/%s/_build/results?buildId=%s" azdo-core-host
                           (azdo-core-hex org) (azdo-core-hex project) build-id)))))
            (dolist (s statuses)
              (code-review-azdo--insert-link-line
               (format "%s%s %s%s"
                       indent
                       (code-review-azdo--status-keyword (alist-get 'state s))
                       (propertize (format "%s/%s" (azdo-core-get s 'context 'genre)
                                           (azdo-core-get s 'context 'name))
                                   'font-lock-face 'code-review-checker-name-face)
                       (if-let* ((desc (alist-get 'description s)))
                           (propertize (concat " - " desc) 'font-lock-face 'magit-dimmed)
                         ""))
               (alist-get 'targetUrl s))))))
      (insert ?\n))))

;;; Sending

(defclass code-review-submit-azdo-review ()
  ((state :initform nil)
   (pr :initform nil)
   (local-comments :initform nil)
   (feedback :initform nil))
  "A review to submit to Azure DevOps.")

(defclass code-review-submit-azdo-replies ()
  ((pr :initform nil)
   (replies :initform nil))
  "Replies to submit to Azure DevOps.")

(defun code-review-azdo--text-comment (content &optional parent)
  "JSON comment object with CONTENT replying to PARENT."
  `((content . ,content) (commentType . 1) (parentCommentId . ,(or parent 0))))

(defun code-review-azdo-thread-payload (pr path position line-type body)
  "Payload creating a thread on PR at PATH/POSITION (LINE-TYPE) with BODY."
  (let* ((table (cdr (assoc path (code-review-azdo--tables (oref pr raw-diff)))))
         (side-line (and table (code-review-azdo-position->line table position line-type)))
         (iteration (azdo-core-get (oref pr raw-infos) 'azdo 'latest-iteration)))
    (unless side-line
      (user-error "Cannot map diff position %s of %s to a line" position path))
    (pcase-let* ((`(,side . ,line) side-line)
                 (start (if (eq side 'left) 'leftFileStart 'rightFileStart))
                 (end (if (eq side 'left) 'leftFileEnd 'rightFileEnd)))
      `((comments . [,(code-review-azdo--text-comment body)])
        (status . "active")
        (threadContext
         (filePath . ,(concat "/" path))
         (,start (line . ,line) (offset . 1))
         (,end (line . ,line) (offset . 1)))
        ,@(when iteration
            `((pullRequestThreadContext
               (iterationContext (firstComparingIteration . 1)
                                 (secondComparingIteration . ,iteration)))))))))

(defun code-review-azdo--post-thread-deferred (pr payload)
  "Deferred POST of thread PAYLOAD on PR."
  (code-review-azdo--deferred "POST" (code-review-azdo--org pr)
                              (code-review-azdo--pr-path pr "/threads")
                              :body payload))

(defun code-review-azdo--check-votable (pr)
  "Signal a `user-error' when PR is a draft: Azure DevOps refuses votes on drafts."
  (when (eq (azdo-core-get (oref pr raw-infos) 'azdo 'is-draft) t)
    (user-error "PR #%s is a draft: publish it before voting" (oref pr number))))

(defun code-review-azdo--vote-deferred (pr vote)
  "Deferred casting VOTE on PR as the current user."
  (let ((org (code-review-azdo--org pr)))
    (deferred:nextc (code-review-azdo--me-deferred org)
      (lambda (me)
        (code-review-azdo--deferred
         "PUT" org (code-review-azdo--pr-path pr (format "/reviewers/%s" (alist-get 'id me)))
         :body `((vote . ,vote)))))))

(defun code-review-azdo--run-all (thunks callback what &optional on-error)
  "Run THUNKS returning deferreds in sequence, then CALLBACK.
CALLBACK, and ON-ERROR called with the error when one fails, run on the
PR and review buffer current now.  WHAT names the operation in messages."
  (setq callback (code-review-utils-bind-pr callback))
  (when on-error (setq on-error (code-review-utils-bind-pr on-error)))
  (deferred:$
    (deferred:loop thunks (lambda (th) (funcall th)))
    (deferred:nextc it (lambda (_) (funcall callback)))
    (deferred:error it
      (lambda (err)
        (message "Azure DevOps %s failed: %s" what err)
        (when on-error (funcall on-error err))))))

(defun code-review-azdo--then-forget (post forget)
  "Thunk running POST, a thunk returning a deferred, then FORGET once it succeeded.
FORGET removes what was posted from the pending review, so that
submitting again after a later step failed does not post it twice.  It
runs on the PR and review buffer current now."
  (let ((forget (code-review-utils-bind-pr forget)))
    (lambda ()
      (deferred:nextc (funcall post)
        (lambda (v)
          ;; what was posted is posted: failing to forget it must not
          ;; stop the rest of the review
          (condition-case err
              (funcall forget)
            (error (message "Azure DevOps: posted, but could not drop it from the pending review: %s"
                            (error-message-string err))))
          v)))))

(defun code-review-azdo--forget-raw-comment (obj)
  "Function deleting the pending comment or reply OBJ from the database."
  (lambda ()
    (when-let* (((slot-boundp obj 'internal-id))
                (id (oref obj internal-id)))
      (code-review-db-delete-raw-comment id))))

(defun code-review-azdo--review-comment-thunk (pr comment)
  "Thunk posting the local COMMENT of a review on PR.
Once posted, COMMENT leaves the pending review."
  (let ((payload (code-review-azdo-thread-payload
                  pr (oref comment path) (oref comment position)
                  (oref comment line-type) (oref comment body))))
    (code-review-azdo--then-forget
     (lambda () (code-review-azdo--post-thread-deferred pr payload))
     (code-review-azdo--forget-raw-comment comment))))

(cl-defmethod code-review-send-review ((review code-review-submit-azdo-review) callback)
  "Send REVIEW comments, feedback and vote, then call CALLBACK."
  (let* ((pr (oref review pr))
         (vote (pcase (oref review state)
                 ("APPROVE" 10)
                 ("REQUEST_CHANGES" code-review-azdo-request-changes-vote)))
         (_ (when vote (code-review-azdo--check-votable pr)))
         (thunks
          (append
           (mapcar (lambda (c) (code-review-azdo--review-comment-thunk pr c))
                   (reverse (oref review local-comments)))
           (when-let* ((fb (oref review feedback))
                       ((not (string-blank-p fb))))
             (list (code-review-azdo--then-forget
                    (lambda ()
                      (code-review-azdo--post-thread-deferred
                       pr `((comments . [,(code-review-azdo--text-comment fb)])
                            (status . "active"))))
                    (lambda () (code-review-db--pullreq-feedback-update nil)))))
           (when vote
             (list (lambda () (code-review-azdo--vote-deferred pr vote)))))))
    (code-review-azdo--run-all
     thunks callback "review"
     (lambda (_err)
       ;; redraw from the database: the posted comments are no longer
       ;; pending, and submitting reads them from the buffer
       (let ((code-review-section-full-refresh? t))
         (code-review--build-buffer
          code-review-buffer-name nil
          "Review failed partway: comments already posted are no longer pending; submit again to finish"))))))

(cl-defmethod code-review-send-replies ((replies code-review-submit-azdo-replies) callback)
  "Send REPLIES to their threads, then call CALLBACK."
  (let ((pr (oref replies pr)))
    (code-review-azdo--run-all
     (mapcar (lambda (r)
               (pcase-let ((`(,tid . ,cid) (code-review-azdo-split-id (oref r reply-to-id))))
                 (code-review-azdo--then-forget
                  (lambda ()
                    (code-review-azdo--deferred
                     "POST" (code-review-azdo--org pr)
                     (code-review-azdo--pr-path pr (format "/threads/%s/comments" tid))
                     :body (code-review-azdo--text-comment (oref r body) cid)))
                  (code-review-azdo--forget-raw-comment r))))
             (oref replies replies))
     callback "replies"
     (lambda (_err)
       ;; redraw from the database: the posted replies are no longer
       ;; pending, and submitting reads them from the buffer
       (let ((code-review-section-full-refresh? t))
         (code-review--build-buffer
          code-review-buffer-name nil
          "Replies failed partway: those already posted are no longer pending; submit again to finish"))))))

(cl-defmethod code-review-new-issue-comment ((pr code-review-azdo-repo) comment-msg callback)
  "Create a top level thread on PR with COMMENT-MSG, then call CALLBACK."
  (code-review-azdo--run-all
   (list (lambda ()
           (code-review-azdo--post-thread-deferred
            pr `((comments . [,(code-review-azdo--text-comment comment-msg)])
                 (status . "active")))))
   callback "comment"))

(cl-defmethod code-review-new-code-comment ((pr code-review-azdo-repo) local-comment callback)
  "Create a thread on PR from LOCAL-COMMENT, then call CALLBACK."
  (let ((payload (code-review-azdo-thread-payload
                  pr (oref local-comment path) (oref local-comment position)
                  (oref local-comment line-type) (oref local-comment msg))))
    (code-review-azdo--run-all
     (list (lambda () (code-review-azdo--post-thread-deferred pr payload)))
     callback "comment")))

(defun code-review-azdo--patch-pr (pr body callback)
  "PATCH PR with BODY then call CALLBACK."
  (code-review-azdo--run-all
   (list (lambda () (code-review-azdo--deferred "PATCH" (code-review-azdo--org pr)
                                                (code-review-azdo--pr-path pr)
                                                :body body)))
   callback "update"))

(cl-defmethod code-review-send-title ((pr code-review-azdo-repo) callback)
  "Send the title of PR, then call CALLBACK."
  (code-review-azdo--patch-pr pr `((title . ,(oref pr title))) callback))

(cl-defmethod code-review-check-description ((_pr code-review-azdo-repo) description)
  "Refuse a DESCRIPTION over the 4000 characters Azure DevOps accepts."
  (code-review-azdo--check-description-length description))

(cl-defmethod code-review-send-description ((pr code-review-azdo-repo) callback)
  "Send the description of PR, then call CALLBACK.
Refuse a description over the 4000 characters Azure DevOps accepts."
  (let ((description (or (alist-get 'bodyText (oref pr raw-infos)) "")))
    (code-review-azdo--check-description-length description)
    (code-review-azdo--patch-pr pr `((description . ,description)) callback)))

(cl-defmethod code-review-update-comment ((pr code-review-azdo-repo) comment-id body callback)
  "Replace the content of COMMENT-ID on PR by BODY, then call CALLBACK."
  (pcase-let ((`(,tid . ,cid) (or (code-review-azdo-split-id comment-id)
                                  (user-error "Not an Azure DevOps comment: %S" comment-id))))
    (code-review-azdo--run-all
     (list (lambda ()
             (code-review-azdo--deferred
              "PATCH" (code-review-azdo--org pr)
              (code-review-azdo--pr-path pr (format "/threads/%s/comments/%s" tid cid))
              :body `((content . ,body)))))
     callback "comment edit")))

(defun code-review-azdo--find-comment (pr comment-id)
  "Return the normalized comment alist of COMMENT-ID in PR."
  (let ((infos (oref pr raw-infos)))
    (or (cl-find comment-id (azdo-core-get infos 'comments 'nodes)
                 :key (lambda (c) (alist-get 'databaseId c)) :test #'equal)
        (cl-loop for review in (azdo-core-get infos 'reviews 'nodes)
                 thereis (cl-find comment-id (azdo-core-get review 'comments 'nodes)
                                  :key (lambda (c) (alist-get 'databaseId c)) :test #'equal)))))

(cl-defmethod code-review-comment-raw-body ((pr code-review-azdo-repo) comment-id)
  "Markdown source of COMMENT-ID in PR, or signal if not yours."
  (let ((c (code-review-azdo--find-comment pr comment-id))
        (me (azdo-core-get (oref pr raw-infos) 'azdo 'me-id)))
    (unless c (user-error "Comment %s not found" comment-id))
    (when (and me (not (equal me (alist-get 'azdo-author-id c))))
      (user-error "You can only edit your own comments"))
    (alist-get 'azdo-content c)))

(defmacro code-review-azdo--unsupported (generic args what)
  "Define GENERIC with ARGS for Azure DevOps PRs as an unsupported WHAT."
  (declare (indent defun))
  `(cl-defmethod ,generic ((_pr code-review-azdo-repo) ,@args)
     ,(format "Not supported for Azure DevOps: %s." (downcase what))
     (user-error "%s: not supported for Azure DevOps" ,what)))

(code-review-azdo--unsupported code-review-get-labels () "Labels")
(code-review-azdo--unsupported code-review-get-assignees () "Assignees")
(code-review-azdo--unsupported code-review-get-milestones () "Milestones")
(code-review-azdo--unsupported code-review-send-labels (_callback) "Labels")
(code-review-azdo--unsupported code-review-send-assignee (_callback) "Assignees")
(code-review-azdo--unsupported code-review-send-milestone (_callback) "Milestones")
(code-review-azdo--unsupported code-review-send-reaction (_context _id _reaction) "Reactions")

;;; Commands

(defun code-review-azdo--current-pr ()
  "The Azure DevOps PR of the current review buffer."
  (let ((pr (code-review-db-get-pullreq)))
    (unless (code-review-azdo-repo-p pr)
      (user-error "Not reviewing an Azure DevOps pull request"))
    pr))

(defun code-review-azdo--reload (&optional msg)
  "Fully reload the review buffer, showing MSG at the end."
  (let ((code-review-section-full-refresh? t))
    (code-review--build-buffer code-review-buffer-name nil msg)))

(defun code-review-azdo--thread-at-point ()
  "Thread id of the comment at point."
  (let ((section (magit-current-section)) found)
    (while (and section (not found))
      (let ((v (oref section value)))
        (setq found
              (cond ((integerp v)
                     (and (eq (oref section type) 'code-review-comment-thread-section) v))
                    ((and (eieio-object-p v) (slot-exists-p v 'id) (slot-boundp v 'id))
                     (car (code-review-azdo-split-id (oref v id))))))
        (setq section (oref section parent))))
    (or found (user-error "No Azure DevOps thread at point"))))

;;;###autoload
(cl-defmethod code-review-set-thread-status-at-point ((_pr code-review-azdo-repo))
  "Ask for and set the status of the Azure DevOps thread at point."
  (call-interactively #'code-review-azdo-set-thread-status))

(defun code-review-azdo-set-thread-status (status)
  "Set the STATUS of the thread at point."
  (interactive
   (progn (code-review-azdo--current-pr)
          (list (completing-read "Thread status: " code-review-azdo-thread-statuses nil t))))
  (let ((pr (code-review-azdo--current-pr))
        (tid (code-review-azdo--thread-at-point)))
    (setq code-review-comment-cursor-pos (point))
    (code-review-azdo--run-all
     (list (lambda ()
             (code-review-azdo--deferred "PATCH" (code-review-azdo--org pr)
                                         (code-review-azdo--pr-path pr (format "/threads/%s" tid))
                                         :body `((status . ,status)))))
     (lambda () (code-review-azdo--reload (format "Thread #%s is now %s" tid status)))
     "thread status")))

(defun code-review-azdo--do-vote (vote)
  "Cast VOTE on the current PR."
  (let ((pr (code-review-azdo--current-pr)))
    (code-review-azdo--check-votable pr)
    (code-review-azdo--run-all
     (list (lambda () (code-review-azdo--vote-deferred pr vote)))
     (lambda () (code-review-azdo--reload
                 (format "Voted %s" (alist-get vote code-review-azdo-votes))))
     "vote")))

(transient-define-suffix code-review-azdo-vote-approve ()
  "Approve the PR (10)." (interactive) (code-review-azdo--do-vote 10))
(transient-define-suffix code-review-azdo-vote-suggestions ()
  "Approve with suggestions (5)." (interactive) (code-review-azdo--do-vote 5))
(transient-define-suffix code-review-azdo-vote-reset ()
  "Reset your vote (0)." (interactive) (code-review-azdo--do-vote 0))
(transient-define-suffix code-review-azdo-vote-wait ()
  "Wait for author (-5)." (interactive) (code-review-azdo--do-vote -5))
(transient-define-suffix code-review-azdo-vote-reject ()
  "Reject the PR (-10)." (interactive) (code-review-azdo--do-vote -10))

;;;###autoload (autoload 'code-review-azdo-vote "code-review-azdo" nil t)
(transient-define-prefix code-review-azdo-vote ()
  "Vote on the current Azure DevOps pull request."
  ["Vote"
   ("a" "Approve" code-review-azdo-vote-approve)
   ("s" "Approve with suggestions" code-review-azdo-vote-suggestions)
   ("w" "Wait for author" code-review-azdo-vote-wait)
   ("r" "Reject" code-review-azdo-vote-reject)
   ("0" "Reset vote" code-review-azdo-vote-reset)])

;;;###autoload
(defun code-review-azdo-browse ()
  "Open the current PR, or the file of the comment at point, in a browser."
  (interactive)
  (let* ((pr (code-review-azdo--current-pr))
         (org (code-review-azdo--org pr))
         (project (code-review-azdo--project pr))
         (value (oref (magit-current-section) value))
         (path (and (eieio-object-p value) (slot-exists-p value 'path)
                    (slot-boundp value 'path) (oref value path))))
    (browse-url
     (if path
         (azdo-core-file-url org project (oref pr repo) path nil
                                    (alist-get 'headRefName (oref pr raw-infos)))
       (azdo-core-pr-url org project (oref pr repo) (oref pr number))))))

;;; Visiting files

(cl-defmethod code-review-local-repo ((pr code-review-azdo-repo))
  "Local clone of PR's repository; signal if none is known."
  (or (code-review-azdo-local-repo (code-review-azdo--org pr)
                                   (code-review-azdo--project pr)
                                   (oref pr repo) t)
      (user-error "No local clone known for %s/%s" (oref pr owner) (oref pr repo))))

(cl-defmethod code-review-revisions ((pr code-review-azdo-repo) dir)
  "Return (BASE . HEAD) commits of PR, BASE being the merge base, in DIR."
  (let* ((infos (oref pr raw-infos))
         (head (alist-get 'headRefOid infos))
         (target (azdo-core-get infos 'azdo 'target-commit))
         (default-directory dir))
    (cons (or (and target head (magit-git-string "merge-base" target head)) target)
          head)))

(defalias 'code-review-azdo-visit-file #'code-review-visit-file)
(defalias 'code-review-azdo-visit-worktree-file #'code-review-visit-worktree-file)

;;; Entry points

(defun code-review-azdo-buffer-name (org project repo id)
  "Name of the review buffer of PR ID in ORG/PROJECT/REPO."
  (format-spec code-review-azdo-buffer-name-format
               `((?o . ,org) (?p . ,project) (?r . ,repo) (?n . ,id))))

(defun code-review-azdo--show-buffer (buffer)
  "Select BUFFER's window, or display it like a new review buffer."
  (if-let* ((window (get-buffer-window buffer)))
      (select-window window)
    (funcall code-review-new-buffer-window-strategy buffer)))

(defun code-review-azdo--open (org project repo id &optional directory)
  "Open the review buffer for PR ID of ORG/PROJECT/REPO.
DIRECTORY is the local clone; it is asked for when unknown.  A PR
already open is shown as it is; \\[code-review-reload] reloads it."
  ;; The entry points are autoloaded, so this file can be loaded on its
  ;; own; `code-review' (which requires us) defines the buffer's hooks
  ;; and keymaps.
  (require 'code-review)
  (let ((name (code-review-azdo-buffer-name org project repo id))
        (key (code-review-azdo--repo-key org project repo)))
    (if-let* ((buffer (get-buffer name))
              ((buffer-local-value 'code-review-db--pullreq-id buffer)))
        (progn (code-review-azdo--show-buffer buffer)
               (message "%s is already open; %s reloads it" name
                        (substitute-command-keys "\\[code-review-reload]")))
      (let ((dir (if directory
                     (code-review-azdo--remember-dir key directory)
                   (code-review-azdo-local-repo org project repo))))
        ;; From a neutral buffer: the current one may be another review
        ;; whose buffer-local PR must not be used or replaced.
        (with-current-buffer (code-review-utils--neutral-buffer)
          (let ((default-directory dir)
                (code-review-section-full-refresh? t))
            (code-review-utils-build-obj
             `((num . ,id) (owner . ,(format "%s/%s" org project)) (repo . ,repo)
               (forge . azdo)))
            (code-review--build-buffer name)))))))

(defun code-review-azdo--select-review-h (&rest _)
  "Make the selected review buffer's PR the default one.
For code that runs outside of review buffers, like upstream commands
called from elsewhere."
  (when (and (derived-mode-p 'code-review-mode)
             (eq (window-buffer (selected-window)) (current-buffer))
             (local-variable-p 'code-review-db--pullreq-id))
    ;; the name the other forges share, before it is first replaced
    (unless code-review--shared-buffer-name
      (setq code-review--shared-buffer-name (default-value 'code-review-buffer-name)))
    (setq-default code-review-db--pullreq-id code-review-db--pullreq-id
                  code-review-buffer-name code-review-buffer-name)))

(defun code-review-azdo--pin-pr-h ()
  "Pin the PR shown in this review buffer to it.
Runs on every render of a review.  Each Azure DevOps PR has a buffer of
its own; the other forges share one, pinned to the PR it shows last, so
that selecting it after an Azure DevOps review makes its PR current
again."
  (when (ignore-errors (code-review-db-get-pullreq))
    (setq-local code-review-db--pullreq-id code-review-db--pullreq-id
                code-review-buffer-name (buffer-name))
    (add-hook 'window-selection-change-functions
              #'code-review-azdo--select-review-h nil t)))

(add-hook 'code-review-mode-hook #'code-review-azdo--pin-pr-h)

;;;###autoload
(defun code-review-azdo-start (url)
  "Review the Azure DevOps pull request at URL."
  (interactive "sAzure DevOps PR URL: ")
  (let ((parsed (azdo-core-parse-url url)))
    (unless (plist-get parsed :id)
      (user-error "Not an Azure DevOps pull request URL: %s" url))
    (code-review-azdo--open (plist-get parsed :org) (plist-get parsed :project)
                            (plist-get parsed :repo) (plist-get parsed :id))))

(defun code-review-azdo--repo-here ()
  "Return (REMOTE . PLIST) of the Azure DevOps remote of the current repository.
Prefers the upstream remote of the current branch, then origin."
  (let* ((remotes (or (code-review-azdo--remotes)
                      (user-error "No Azure DevOps remote in %s" default-directory)))
         (upstream (magit-get-upstream-remote)))
    (or (assoc upstream remotes) (assoc "origin" remotes) (car remotes))))

(defun code-review-azdo--prs-path (plist)
  "Path of the pull requests of the repository in PLIST."
  (format "%s/_apis/git/repositories/%s/pullrequests"
          (azdo-core-hex (plist-get plist :project))
          (azdo-core-hex (plist-get plist :repo))))

(defconst code-review-azdo--active-prs-query
  '(("searchCriteria.status" . "active"))
  "Query listing active pull requests; `$top' and `$skip' are added by paging.")

(defconst code-review-azdo--prs-page-size 100
  "Pull requests asked for per page.")

(defun code-review-azdo--search-prs (plist query)
  "Synchronously search active PRs of the repo in PLIST with extra QUERY."
  (alist-get 'value
             (azdo-core-sync-paged
              (plist-get plist :org) (code-review-azdo--prs-path plist)
              :page-size code-review-azdo--prs-page-size
              :query (append code-review-azdo--active-prs-query query))))

(defun code-review-azdo--choose-pr (prs)
  "Let the user pick one of PRS; return its id."
  (let* ((cands (mapcar (lambda (p)
                          (cons (format "#%s %s" (alist-get 'pullRequestId p) (alist-get 'title p)) p))
                        prs))
         (completion-extra-properties
          `(:annotation-function
            ,(lambda (cand)
               (let ((p (cdr (assoc cand cands))))
                 (format "  %s → %s  %s%s"
                         (azdo-core-get p 'createdBy 'displayName)
                         (azdo-core-strip-ref (alist-get 'targetRefName p))
                         (code-review-azdo--relative-time (alist-get 'creationDate p))
                         (if (alist-get 'isDraft p) "  [draft]" ""))))))
         (choice (completing-read "Pull request: " cands nil t)))
    (alist-get 'pullRequestId (cdr (assoc choice cands)))))

;;;###autoload
(defun code-review-azdo-current-branch ()
  "Review the active pull request whose source is the current branch."
  (interactive)
  (let* ((branch (or (magit-get-current-branch) (user-error "Not on a branch")))
         (plist (cdr (code-review-azdo--repo-here)))
         (prs (code-review-azdo--search-prs
               plist `(("searchCriteria.sourceRefName" . ,(concat "refs/heads/" branch))))))
    (pcase prs
      ('nil (user-error "No active pull request for branch %s" branch))
      (`(,p) (code-review-azdo--open (plist-get plist :org) (plist-get plist :project)
                                     (plist-get plist :repo) (alist-get 'pullRequestId p)
                                     (magit-toplevel)))
      (_ (code-review-azdo--open (plist-get plist :org) (plist-get plist :project)
                                 (plist-get plist :repo) (code-review-azdo--choose-pr prs)
                                 (magit-toplevel))))))

;;;###autoload
(defun code-review-azdo-list-prs ()
  "Pick one of the active pull requests of the current repository and review it."
  (interactive)
  (let* ((plist (cdr (code-review-azdo--repo-here)))
         (prs (or (code-review-azdo--search-prs plist nil)
                  (user-error "No active pull requests"))))
    (code-review-azdo--open (plist-get plist :org) (plist-get plist :project)
                            (plist-get plist :repo) (code-review-azdo--choose-pr prs)
                            (magit-toplevel))))

(provide 'code-review-azdo)
;;; code-review-azdo.el ends here
