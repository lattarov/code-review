;;; code-review-azdo-complete.el --- Complete Azure DevOps pull requests -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The merge types offered are those the target branch's "Limit merge
;; types" policies allow, known before completing (see
;; `code-review-azdo-merge-policy').

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'transient)
(require 'code-review-azdo)
(require 'code-review-azdo-cleanup)

(defgroup code-review-azdo-complete nil
  "Completing Azure DevOps pull requests."
  :group 'code-review)

(defcustom code-review-azdo-merge-strategy nil
  "Merge strategy preselected when completing a PR.
nil means the first one the target branch allows."
  :type '(choice (const :tag "First allowed" nil)
                 (const :tag "Merge commit" "noFastForward")
                 (const :tag "Squash" "squash")
                 (const :tag "Rebase and fast-forward" "rebase")
                 (const :tag "Semi-linear merge" "rebaseMerge")))

(defcustom code-review-azdo-delete-source-branch t
  "Whether completing a PR deletes its source branch by default."
  :type 'boolean)

(defcustom code-review-azdo-transition-work-items t
  "Whether completing a PR completes its linked work items by default."
  :type 'boolean)

(defcustom code-review-azdo-complete-poll-seconds 60
  "How long to wait for Azure DevOps to merge a completed PR."
  :type 'natnum)

(defconst code-review-azdo-complete--nobody "00000000-0000-0000-0000-000000000000"
  "Identity that cancels auto-complete.")

(defvar code-review-azdo-complete--preselect nil
  "Strategy to preselect when the menu opens, from `code-review-merge'.")

;;;; Current PR

(defun code-review-azdo-complete--infos (key)
  "KEY of the azdo infos of the current PR."
  (azdo-core-get (oref (code-review-db-get-pullreq) raw-infos) 'azdo key))

(defun code-review-azdo-complete--draft-p ()
  "Non-nil when the current PR is a draft."
  (ignore-errors (code-review-azdo-complete--infos 'is-draft)))

(defun code-review-azdo-complete--auto-complete-p ()
  "Non-nil when auto-complete is set on the current PR."
  (ignore-errors (code-review-azdo-complete--infos 'auto-complete)))

;;;; Menu

(defun code-review-azdo-complete--choices (&rest _)
  "Merge strategies allowed for the current PR."
  (car (code-review-azdo-merge-policy (code-review-db-get-pullreq))))

(defun code-review-azdo-complete--initial-args ()
  "Initial arguments of the menu: the auto-complete options, or defaults."
  (let* ((options (and (code-review-azdo-complete--auto-complete-p)
                       (code-review-azdo-complete--infos 'completion-options)))
         (allowed (code-review-azdo-complete--choices))
         (strategy (seq-find (lambda (s) (member s allowed))
                             (delq nil (list code-review-azdo-complete--preselect
                                             (alist-get 'mergeStrategy options)
                                             code-review-azdo-merge-strategy
                                             (car allowed))))))
    (delq nil
          (list (when strategy (concat "--strategy=" strategy))
                (when (if options
                          (eq (alist-get 'deleteSourceBranch options) t)
                        code-review-azdo-delete-source-branch)
                  "--delete-source-branch")
                (when (if options
                          (eq (alist-get 'transitionWorkItems options) t)
                        code-review-azdo-transition-work-items)
                  "--transition-work-items")
                (when-let* ((m (alist-get 'mergeCommitMessage options)))
                  (concat "--message=" m))))))

;;;###autoload (autoload 'code-review-azdo-complete "code-review-azdo-complete" nil t)
(transient-define-prefix code-review-azdo-complete ()
  "Complete the PR, set auto-complete, or change its draft state.
Merge types are limited to what the target branch's policies allow."
  :init-value (lambda (obj)
                (oset obj value (code-review-azdo-complete--initial-args))
                (setq code-review-azdo-complete--preselect nil))
  ["Merge type"
   ("-s" "Strategy" "--strategy=" :choices code-review-azdo-complete--choices)]
  ["Options"
   ("-d" "Delete source branch" "--delete-source-branch")
   ("-w" "Complete linked work items" "--transition-work-items")
   ("-m" "Merge commit message" "--message=")
   ("-b" "Bypass policies, with this reason" "--bypass=")]
  ["Actions"
   ("c" "Complete now" code-review-azdo-complete-now)
   ("a" "Set auto-complete" code-review-azdo-set-auto-complete
    :if-not code-review-azdo-complete--draft-p)
   ("A" "Cancel auto-complete" code-review-azdo-cancel-auto-complete
    :if code-review-azdo-complete--auto-complete-p)
   ("p" "Publish draft" code-review-azdo-publish-draft
    :if code-review-azdo-complete--draft-p)
   ("D" "Mark as draft" code-review-azdo-mark-as-draft
    :if-not code-review-azdo-complete--draft-p)])

(cl-defmethod code-review-merge ((_pr code-review-azdo-repo) strategy)
  "Open the completion menu of an Azure DevOps PR with STRATEGY preselected.
STRATEGY is upstream's \"merge\", \"rebase\" or \"squash\"."
  (setq code-review-azdo-complete--preselect
        (pcase strategy ("merge" "noFastForward") ("rebase" "rebase") ("squash" "squash")))
  (transient-setup 'code-review-azdo-complete))

;;;; Options

(defun code-review-azdo-complete--args ()
  "Arguments of the menu."
  (transient-args 'code-review-azdo-complete))

(defun code-review-azdo-complete--options (args)
  "Azure DevOps completionOptions for menu ARGS."
  (let ((strategy (transient-arg-value "--strategy=" args))
        (message (transient-arg-value "--message=" args))
        (bypass (transient-arg-value "--bypass=" args)))
    `(,@(when strategy `((mergeStrategy . ,strategy)))
      (deleteSourceBranch . ,(if (member "--delete-source-branch" args) t :false))
      (transitionWorkItems . ,(if (member "--transition-work-items" args) t :false))
      ,@(when (and message (not (string-blank-p message)))
          `((mergeCommitMessage . ,message)))
      ,@(when (and bypass (not (string-blank-p bypass)))
          `((bypassPolicy . t) (bypassReason . ,bypass))))))

(defun code-review-azdo-complete--describe (pr api-pr options)
  "Sentence describing completing PR (API-PR) with OPTIONS."
  (format "Complete PR #%s into %s with %s%s%s%s?"
          (oref pr number)
          (azdo-core-strip-ref (alist-get 'targetRefName api-pr))
          (code-review-azdo--strategy-names (list (alist-get 'mergeStrategy options)))
          (if (eq (alist-get 'deleteSourceBranch options) t)
              (format ", deleting %s"
                      (azdo-core-strip-ref (alist-get 'sourceRefName api-pr)))
            "")
          (if (eq (alist-get 'transitionWorkItems options) t) ", completing work items" "")
          (if (alist-get 'bypassPolicy options) ", BYPASSING POLICIES" "")))

;;;; Checks

(defun code-review-azdo-complete--fetch-pr (pr)
  "The current state of PR on Azure DevOps."
  (azdo-core-sync "GET" (code-review-azdo--org pr) (code-review-azdo--pr-path pr)))

(defun code-review-azdo-complete--evaluations (pr api-pr)
  "Current policy evaluations of PR (API-PR)."
  (alist-get 'value
             (azdo-core-sync
              "GET" (code-review-azdo--org pr)
              (format "%s/_apis/policy/evaluations"
                      (azdo-core-hex (code-review-azdo--project pr)))
              :query `(("artifactId" . ,(format "vstfs:///CodeReview/CodeReviewId/%s/%s"
                                                 (azdo-core-get api-pr 'repository 'project 'id)
                                                 (oref pr number))))
              :api-version "7.1-preview.1")))

(defun code-review-azdo-complete--blocking (evaluations)
  "Names of the blocking policies in EVALUATIONS that are not approved."
  (cl-loop for e in evaluations
           for cfg = (alist-get 'configuration e)
           when (and (eq (alist-get 'isBlocking cfg) t)
                     ;; JSON false is parsed as nil; an absent flag means enabled
                     (or (not (assq 'isEnabled cfg)) (eq (alist-get 'isEnabled cfg) t))
                     (not (member (alist-get 'status e) '("approved" "notApplicable")))
                     ;; enforced by the strategy choice itself
                     (not (equal (azdo-core-get cfg 'type 'id)
                                 code-review-azdo--merge-type-policy)))
           collect (or (azdo-core-get cfg 'settings 'displayName)
                       (azdo-core-get cfg 'type 'displayName)
                       "a policy")))

(defun code-review-azdo-complete--check (pr api-pr options &optional evaluations)
  "Signal a `user-error' when PR (API-PR) cannot be completed with OPTIONS.
EVALUATIONS are its policy evaluations."
  (let ((strategy (alist-get 'mergeStrategy options))
        (allowed (car (code-review-azdo-merge-policy pr t))))
    (unless (equal (alist-get 'status api-pr) "active")
      (user-error "PR #%s is %s, not active" (oref pr number) (alist-get 'status api-pr)))
    (when (eq (alist-get 'isDraft api-pr) t)
      (user-error "PR #%s is a draft: publish it first (p)" (oref pr number)))
    (when (member (alist-get 'mergeStatus api-pr) '("conflicts" "failure" "rejectedByPolicy"))
      (user-error "PR #%s cannot be merged (%s)%s" (oref pr number)
                  (alist-get 'mergeStatus api-pr)
                  (if-let* ((m (alist-get 'mergeFailureMessage api-pr))) (concat ": " m) "")))
    (unless (member strategy allowed)
      (user-error "%s is not allowed into %s; allowed: %s"
                  (code-review-azdo--strategy-names (list strategy))
                  (azdo-core-strip-ref (alist-get 'targetRefName api-pr))
                  (code-review-azdo--strategy-names allowed)))
    (when-let* (((not (alist-get 'bypassPolicy options)))
                (blocking (code-review-azdo-complete--blocking evaluations)))
      (user-error "Blocking policies not approved: %s.  Set auto-complete (a) or bypass them (-b)"
                  (string-join blocking ", ")))))

;;;; Completing

(defun code-review-azdo-complete--fetch-prune (pr)
  "Fetch PR's remote with --prune in its local clone, if known.
Remote branches the fetch deleted lead to a cleanup of their PRs."
  (let* ((org (code-review-azdo--org pr))
         (project (code-review-azdo--project pr))
         (repo (oref pr repo))
         (dir (ignore-errors (code-review-azdo-local-repo org project repo t)))
         (remote (and dir (code-review-azdo--matching-remote org project repo dir)))
         (before (and remote (code-review-azdo-cleanup--safely "the branch list"
                               (code-review-azdo-cleanup-remote-branches dir remote)))))
    (if (not remote)
        (message "No local clone of %s to fetch" repo)
      (code-review-azdo--git
       dir (list "fetch" "--prune" remote)
       (lambda (_)
         (message "Fetched %s with --prune in %s" remote dir)
         (code-review-azdo-cleanup--safely "deleted branches"
           (code-review-azdo-cleanup-deleted-branches
            org project repo
            (seq-difference before (code-review-azdo-cleanup-remote-branches dir remote)
                            #'equal))))
       (lambda (err) (message "git fetch --prune %s failed: %s" remote err))))))

(defun code-review-azdo-complete--poll (pr deadline done &optional stale-failure)
  "Poll PR until Azure DevOps merged it or DEADLINE passed, then call DONE.
DONE gets `completed', `failed' with a message, or `timeout'.
STALE-FAILURE is the `mergeFailureMessage' PR had before this attempt:
still there, it tells nothing about this one, whose failure the merge
status shows anyway."
  (azdo-core-request
   "GET" (code-review-azdo--org pr) (code-review-azdo--pr-path pr)
   :then (lambda (api-pr)
           (let ((failure (alist-get 'mergeFailureMessage api-pr)))
             (cond ((equal (alist-get 'status api-pr) "completed")
                    (funcall done 'completed api-pr))
                   ((or (and failure (not (equal failure stale-failure)))
                        (member (alist-get 'mergeStatus api-pr)
                                '("conflicts" "failure" "rejectedByPolicy")))
                    (funcall done 'failed api-pr))
                   ((> (float-time) deadline)
                    (funcall done 'timeout api-pr))
                   (t (run-at-time 2 nil #'code-review-azdo-complete--poll
                                   pr deadline done stale-failure)))))
   :else (lambda (msg) (funcall done 'failed `((mergeFailureMessage . ,msg))))))

(defun code-review-azdo-complete-now (&optional args)
  "Complete the current PR now with the menu's ARGS."
  (interactive (list (code-review-azdo-complete--args)))
  (let* ((pr (code-review-azdo--current-pr))
         (options (code-review-azdo-complete--options args))
         (api-pr (code-review-azdo-complete--fetch-pr pr)))
    (code-review-azdo-complete--check
     pr api-pr options
     (unless (alist-get 'bypassPolicy options)
       (code-review-azdo-complete--evaluations pr api-pr)))
    (when (y-or-n-p (code-review-azdo-complete--describe pr api-pr options))
      (let* ((target (azdo-core-strip-ref (alist-get 'targetRefName api-pr)))
             (finish
             (code-review-utils-bind-pr
              (lambda (outcome result)
                (pcase outcome
                  ('completed
                   (code-review-azdo-cleanup-pr (code-review-azdo--org pr)
                                                (code-review-azdo--project pr)
                                                (oref pr repo) result)
                   (code-review-azdo-complete--fetch-prune pr)
                   (code-review-azdo--reload
                    (format "PR #%s merged into %s%s" (oref pr number) target
                            (if-let* ((c (azdo-core-get result 'lastMergeCommit 'commitId)))
                                (format " (%s)" (substring c 0 (min 8 (length c))))
                              ""))))
                  ('failed
                   (code-review-azdo--reload)
                   (message "Completing PR #%s failed: %s" (oref pr number)
                            (or (alist-get 'mergeFailureMessage result)
                                (alist-get 'mergeStatus result))))
                  ('timeout
                   (code-review-azdo--reload
                    (format "PR #%s is still being merged; reload later" (oref pr number)))))))))
        (message "Completing PR #%s..." (oref pr number))
        (azdo-core-request
         "PATCH" (code-review-azdo--org pr) (code-review-azdo--pr-path pr)
         :body `((status . "completed")
                 (lastMergeSourceCommit
                  (commitId . ,(azdo-core-get api-pr 'lastMergeSourceCommit 'commitId)))
                 (completionOptions . ,options))
         :then (lambda (_)
                 (code-review-azdo-complete--poll
                  pr (+ (float-time) code-review-azdo-complete-poll-seconds) finish
                  (alist-get 'mergeFailureMessage api-pr)))
         :else (lambda (msg) (message "Completing PR #%s failed: %s" (oref pr number) msg)))))))

;;;; Auto-complete and drafts

(defun code-review-azdo-set-auto-complete (&optional args)
  "Complete the current PR automatically once its policies pass, with ARGS."
  (interactive (list (code-review-azdo-complete--args)))
  (let ((pr (code-review-azdo--current-pr))
        (options (code-review-azdo-complete--options args)))
    (when (code-review-azdo-complete--draft-p)
      (user-error "PR #%s is a draft: publish it first (p)" (oref pr number)))
    (unless (member (alist-get 'mergeStrategy options)
                    (car (code-review-azdo-merge-policy pr)))
      (user-error "%s is not allowed for this PR"
                  (code-review-azdo--strategy-names (list (alist-get 'mergeStrategy options)))))
    (code-review-azdo--patch-pr
     pr `((autoCompleteSetBy (id . ,(or (code-review-azdo-complete--infos 'me-id)
                                         (user-error "Your Azure DevOps identity is unknown; reload"))))
          (completionOptions . ,options))
     (lambda () (code-review-azdo--reload (format "Auto-complete set on PR #%s" (oref pr number)))))))

(defun code-review-azdo-cancel-auto-complete ()
  "Cancel auto-complete on the current PR."
  (interactive)
  (let ((pr (code-review-azdo--current-pr)))
    (code-review-azdo--patch-pr
     pr `((autoCompleteSetBy (id . ,code-review-azdo-complete--nobody)))
     (lambda () (code-review-azdo--reload (format "Auto-complete cancelled on PR #%s"
                                                  (oref pr number)))))))

(defun code-review-azdo-publish-draft ()
  "Publish the current draft PR."
  (interactive)
  (let ((pr (code-review-azdo--current-pr)))
    (code-review-azdo--patch-pr
     pr '((isDraft . :false))
     (lambda () (code-review-azdo--reload (format "PR #%s published" (oref pr number)))))))

(defun code-review-azdo-mark-as-draft ()
  "Turn the current PR back into a draft, which resets its votes."
  (interactive)
  (let ((pr (code-review-azdo--current-pr)))
    (when (y-or-n-p (format "Its votes will be reset.  Mark PR #%s as draft?" (oref pr number)))
      (code-review-azdo--patch-pr
       pr '((isDraft . t))
       (lambda () (code-review-azdo--reload (format "PR #%s is a draft" (oref pr number))))))))

(provide 'code-review-azdo-complete)
;;; code-review-azdo-complete.el ends here
