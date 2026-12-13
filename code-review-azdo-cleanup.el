;;; code-review-azdo-cleanup.el --- Clean up after merged or abandoned PRs -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Nothing here polls: the cleanup piggy-backs on requests and fetches
;; that happen anyway, and a failure only logs a message, so that it never
;; breaks the operation that triggered it.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'code-review-azdo)

(defgroup code-review-azdo-cleanup nil
  "Cleaning up after merged or abandoned Azure DevOps PRs."
  :group 'code-review)

(defcustom code-review-azdo-delete-local-branch 'ask
  "Whether to delete the local source branch of a completed PR.
Only branches with no commit beyond the PR's merged source commit
qualify (squash merges included), and never one checked out in any
worktree.  With `ask', a \"no\" is remembered for that branch."
  :type '(choice (const :tag "Ask" ask)
                 (const :tag "Always" always)
                 (const :tag "Never" never)))

(defconst code-review-azdo-cleanup--closed-statuses '("completed" "abandoned")
  "Statuses of PRs that are over.")

(defmacro code-review-azdo-cleanup--safely (what &rest body)
  "Run BODY, only reporting an error while doing WHAT.
Cleaning up must never break the operation that triggered it."
  (declare (indent 1) (debug t))
  `(condition-case err
       (progn ,@body)
     (error (message "code-review-azdo: cleaning up %s failed: %s"
                     ,what (error-message-string err))
            nil)))

;;;; Review buffer

(defvar-local code-review-azdo-cleanup--status nil
  "Status of the PR of this review buffer when it is over, else nil.")
(put 'code-review-azdo-cleanup--status 'permanent-local t)

(defun code-review-azdo-cleanup--buffer (org project repo id)
  "The open review buffer of PR ID of ORG/PROJECT/REPO, or nil."
  (when-let* ((buffer (get-buffer (code-review-azdo-buffer-name org project repo id)))
              ((buffer-local-value 'code-review-db--pullreq-id buffer)))
    buffer))

(defun code-review-azdo-cleanup-mark-buffer (buffer status)
  "Show in BUFFER's mode line that its PR has STATUS, or clear it if not over."
  (with-current-buffer buffer
    (let ((over (car (member status code-review-azdo-cleanup--closed-statuses))))
      (setq code-review-azdo-cleanup--status over
            mode-line-process
            (and over
                 (propertize (if (equal over "completed") " MERGED" " ABANDONED")
                             'face (if (equal over "completed") 'success 'error))))
      (force-mode-line-update))))

(defun code-review-azdo-kill-review ()
  "Kill the review buffer, restoring the window layout it replaced.
Like `code-review-quit', but the buffer goes.  When its PR is over,
the copy of it that was kept for the buffer is deleted too."
  (interactive)
  (unless (derived-mode-p 'code-review-mode)
    (user-error "Not in a review buffer"))
  (let* ((buffer (current-buffer))
         (pr (ignore-errors (code-review-db-get-pullreq)))
         (over code-review-azdo-cleanup--status)
         (id code-review-db--pullreq-id)
         (config code-review--window-config))
    (setq code-review--window-config nil)
    (if (and config (window-configuration-p config))
        (set-window-configuration config)
      (quit-window))
    (kill-buffer buffer)
    (when (and pr over)
      (when (equal (default-value 'code-review-db--pullreq-id) id)
        (setq-default code-review-db--pullreq-id nil))
      (code-review-azdo-cleanup--safely "the database"
        (code-review-db-delete-pr (oref pr owner) (oref pr repo) (oref pr number))))))

;;;; Local branch

(defun code-review-azdo-cleanup--git (dir &rest args)
  "Run git ARGS in DIR; return (EXIT-CODE . OUTPUT)."
  (let ((default-directory dir))
    (with-temp-buffer
      (let ((code (apply #'process-file magit-git-executable nil t nil
                         "--no-pager" args)))
        (cons code (string-trim (buffer-string)))))))

(defun code-review-azdo-cleanup--checked-out (dir)
  "Branches (\"refs/heads/...\") checked out in any worktree of the repo at DIR."
  (pcase (code-review-azdo-cleanup--git dir "worktree" "list" "--porcelain")
    (`(0 . ,out)
     (cl-loop for line in (split-string out "\n")
              when (string-prefix-p "branch " line)
              collect (substring line (length "branch "))))
    (`(,_ . ,out) (error "git worktree list failed: %s" out))))

(defun code-review-azdo-cleanup--branch-merged-p (dir ref merged)
  "Non-nil when branch REF in DIR has no commit beyond commit MERGED.
Unknown when MERGED is not in the clone: then nil."
  (and merged
       (zerop (car (code-review-azdo-cleanup--git
                    dir "cat-file" "-e" (concat merged "^{commit}"))))
       (equal "0" (cdr (code-review-azdo-cleanup--git
                        dir "rev-list" "--count" (format "%s..%s" merged ref))))))

(defun code-review-azdo-cleanup-local-branch (org project repo api-pr &optional dir)
  "Delete the local source branch of completed PR API-PR if it is safe and wanted.
ORG, PROJECT and REPO identify the repository; DIR is its local clone,
looked up when nil.  See `code-review-azdo-delete-local-branch'.
Return non-nil when the branch was deleted."
  (let* ((source (alist-get 'sourceRefName api-pr))
         (branch (and (stringp source) (string-prefix-p "refs/heads/" source)
                      (substring source (length "refs/heads/"))))
         (key (code-review-azdo--repo-key org project repo))
         (dir (and branch (equal (alist-get 'status api-pr) "completed")
                   (not (eq code-review-azdo-delete-local-branch 'never))
                   (or dir (code-review-azdo-local-repo org project repo t)))))
    (when (and dir
               (not (equal "no" (code-review-azdo--cache-safely
                                  (code-review-azdo-db-branch-answer key branch))))
               (zerop (car (code-review-azdo-cleanup--git
                            dir "rev-parse" "--verify" "--quiet" source)))
               (not (member source (code-review-azdo-cleanup--checked-out dir)))
               (code-review-azdo-cleanup--branch-merged-p
                dir source (azdo-core-get api-pr 'lastMergeSourceCommit 'commitId)))
      (cond
       ((or (eq code-review-azdo-delete-local-branch 'always)
            (y-or-n-p (format "PR #%s was merged.  Delete local branch %s? "
                              (alist-get 'pullRequestId api-pr) branch)))
        (pcase (code-review-azdo-cleanup--git dir "branch" "-D" "--" branch)
          (`(0 . ,_) (message "Deleted local branch %s" branch) t)
          (`(,_ . ,out) (error "git branch -D failed: %s" out))))
       (t (code-review-azdo--cache-safely
            (code-review-azdo-db-set-branch-answer key branch "no"))
          nil)))))

;;;; Cleanup

(defun code-review-azdo-cleanup-pr (org project repo api-pr)
  "Clean up after PR API-PR of ORG/PROJECT/REPO when it is completed or abandoned.
API-PR is the pullRequest alist Azure DevOps returned.  Return non-nil
when the PR is over."
  (let ((status (alist-get 'status api-pr))
        (id (alist-get 'pullRequestId api-pr)))
    (when (and id (member status code-review-azdo-cleanup--closed-statuses))
      (let ((key (code-review-azdo--repo-key org project repo)))
        (code-review-azdo-cleanup--safely "the Azure DevOps cache"
          (code-review-azdo-db-forget-pr key id (alist-get 'sourceRefName api-pr)
                                         (alist-get 'targetRefName api-pr)))
        (code-review-azdo-cleanup--safely "code-review's database"
          (code-review-db-delete-pr (format "%s/%s" org project) repo id))
        (code-review-azdo-cleanup--safely "the review buffer"
          (when-let* ((buffer (code-review-azdo-cleanup--buffer org project repo id)))
            (code-review-azdo-cleanup-mark-buffer buffer status)))
        (if (eq code-review-azdo-delete-local-branch 'ask)
            (code-review-azdo-cleanup--ask-when-idle org project repo api-pr)
          (code-review-azdo-cleanup--safely "the local branch"
            (code-review-azdo-cleanup-local-branch org project repo api-pr))))
      t)))

;;;; Asking only when idle

;; Cleanups mostly run from HTTP callbacks.  A question asked there pops
;; up while you type elsewhere, and your next key would answer it, so
;; the question waits until Emacs is idle and no minibuffer is active.

(defcustom code-review-azdo-cleanup-idle-delay 2
  "Seconds of idleness before asking whether to delete a merged branch."
  :type 'number)

(defvar code-review-azdo-cleanup--pending nil
  "Queued (ORG PROJECT REPO API-PR) whose local branch is yet to be asked about.")

(defvar code-review-azdo-cleanup--timer nil
  "Idle timer asking about the queued branches, while one is scheduled.")

(defun code-review-azdo-cleanup--ask-when-idle (org project repo api-pr)
  "Queue the branch question for API-PR of ORG/PROJECT/REPO until Emacs is idle."
  (let ((key (list org project repo (alist-get 'pullRequestId api-pr))))
    (unless (cl-find key code-review-azdo-cleanup--pending
                     :key (pcase-lambda (`(,o ,p ,r ,pr)) (list o p r (alist-get 'pullRequestId pr)))
                     :test #'equal)
      (setq code-review-azdo-cleanup--pending
            (append code-review-azdo-cleanup--pending (list (list org project repo api-pr))))))
  (code-review-azdo-cleanup--schedule))

(defun code-review-azdo-cleanup--schedule ()
  "Arm the idle timer asking about queued branches, unless already armed."
  (unless (timerp code-review-azdo-cleanup--timer)
    (setq code-review-azdo-cleanup--timer
          (run-with-idle-timer code-review-azdo-cleanup-idle-delay nil
                               #'code-review-azdo-cleanup--ask-pending))))

(defun code-review-azdo-cleanup--ask-pending ()
  "Ask about the queued branches, one at a time; wait if a minibuffer is busy."
  (setq code-review-azdo-cleanup--timer nil)
  (if (or (active-minibuffer-window) executing-kbd-macro)
      (code-review-azdo-cleanup--schedule)
    (while code-review-azdo-cleanup--pending
      (pcase-let ((`(,org ,project ,repo ,api-pr) (pop code-review-azdo-cleanup--pending)))
        ;; everything is checked again: the branch may have moved meanwhile
        (code-review-azdo-cleanup--safely "the local branch"
          (code-review-azdo-cleanup-local-branch org project repo api-pr))))))

;;;; Triggers that need Azure DevOps to confirm

(defun code-review-azdo-cleanup-confirm (org project repo id)
  "Fetch PR ID of ORG/PROJECT/REPO and clean up after it if it is over.
For callers that only suspect it: a PR missing from the active list, a
source branch deleted on the remote.  One request, made in the
background; a failure only reports."
  (azdo-core-request
   "GET" org
   (format "%s/_apis/git/repositories/%s/pullRequests/%s"
           (azdo-core-hex project) (azdo-core-hex repo) id)
   :then (lambda (api-pr)
           (code-review-azdo-cleanup--safely (format "PR #%s" id)
             (code-review-azdo-cleanup-pr org project repo api-pr)))
   :else (lambda (msg)
           (message "code-review-azdo: could not check PR #%s for cleanup: %s" id msg))))

(defun code-review-azdo-cleanup-dropped (org project repo ids)
  "Confirm and clean up the PRs IDS that dropped off the active list.
Only call this with a complete list: not one cut at the page limit."
  (dolist (id ids)
    (code-review-azdo-cleanup-confirm org project repo id)))

(defun code-review-azdo-cleanup-remote-branches (dir remote)
  "Names of the remote-tracking branches of REMOTE in the repo at DIR."
  (let ((prefix (format "refs/remotes/%s/" remote)))
    (pcase (code-review-azdo-cleanup--git dir "for-each-ref" "--format=%(refname)" prefix)
      (`(0 . ,out)
       (cl-loop for ref in (split-string out "\n" t)
                for name = (substring ref (length prefix))
                unless (equal name "HEAD") collect name))
      (`(,_ . ,out) (error "git for-each-ref failed: %s" out)))))

(defun code-review-azdo-cleanup-deleted-branches (org project repo branches)
  "Confirm and clean up the cached active PRs whose source is in BRANCHES.
BRANCHES are names of remote branches that `git fetch --prune' deleted:
Azure DevOps deletes a source branch when its PR is completed."
  (let ((key (code-review-azdo--repo-key org project repo)))
    (dolist (branch branches)
      (dolist (api-pr (code-review-azdo--cache-safely
                        (code-review-azdo-db-prs key (concat "refs/heads/" branch))))
        (code-review-azdo-cleanup-confirm org project repo (alist-get 'pullRequestId api-pr))))))

(provide 'code-review-azdo-cleanup)
;;; code-review-azdo-cleanup.el ends here
