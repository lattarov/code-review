;;; code-review-interfaces.el --- Main APIs you need to provide to add a new forge -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2021 Wanderson Ferreira
;;
;; Author: Wanderson Ferreira <https://github.com/wandersoncferreira>
;; Maintainer: Wanderson Ferreira <wand@hey.com>
;; Version: 0.0.7
;; Homepage: https://github.com/wandersoncferreira/code-review
;; This file is not part of GNU Emacs.

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; For a full copy of the GNU General Public License
;; see <http://www.gnu.org/licenses/>.

;;; Commentary:
;;
;;  Description
;;
;;; Code:

(require 'a)
(require 'magit-git)

(cl-defgeneric code-review-pullreq-infos (obj fallback? callback)
  "Return infos Pull Request from a OBJ, use FALLBACK? to minimal query, run CALLBACK.")

(cl-defgeneric code-review-infos-deferred (obj fallback?)
  "Run OBJ and set if minimal query should be run using FALLBACK?.")

(cl-defgeneric code-review-pullreq-diff (obj callback)
  "Return diff for OBJ running CALLBACK with results.")

(cl-defgeneric code-review-diff-deferred (obj)
  "Run OBJ with deferred.")

(cl-defgeneric code-review-commit-diff (obj callback)
  "Return diff for OBJ running CALLBACK with results.")

(cl-defgeneric code-review-commit-comments (obj callback)
  "Return commit comments for OBJ running CALLBACK with results.")

(cl-defgeneric code-review-commit-comments-deferred (obj)
  "Run OBJ with deferred.")

(cl-defgeneric code-review-commit-diff-deferred (obj)
  "Run OBJ with deferred.")

(cl-defgeneric code-review-send-review (obj callback)
  "Send review stored in OBJ and call CALLBACK afterward.")

(cl-defgeneric code-review-send-comments (obj callback)
  "Send comments stored in OBJ and call CALLBACK afterward.")

(cl-defgeneric code-review-send-replies (obj callback)
  "Send review comment replies stored in OBJ and call CALLBACK afterward.")

(cl-defgeneric code-review-get-labels (obj)
  "Sync call to get a list of labels from OBJ.")

(cl-defgeneric code-review-send-labels (obj callback)
  "Sync call to set a list of labels for an OBJ and call CALLBACK afterward..")

(cl-defgeneric code-review-get-assignees (obj)
  "Sync call to get a list of assignees from OBJ.")

(cl-defgeneric code-review-send-assignee (obj callback)
  "Set an assignee for an OBJ and call CALLBACK afterward..")

(cl-defgeneric code-review-get-milestones (obj)
  "Sync call to get a list of milestones from OBJ.")

(cl-defgeneric code-review-send-milestone (obj callback)
  "Set a milestone for an OBJ and call CALLBACK afterward.")

(cl-defgeneric code-review-send-title (obj callback)
  "Set a pullrequest title for an OBJ and call CALLBACK afterward.")

(cl-defgeneric code-review-send-description (obj callback)
  "Set a pullrequest description for an OBJ and call CALLBACK afterward.")

(cl-defgeneric code-review-merge (obj strategy)
  "Merge a PR for an OBJ using a given STRATEGY.")

(cl-defgeneric code-review-send-reaction (obj context-name comment-id reaction)
  "Set a REACTION to a COMMENT-ID in OBJ given a CONTEXT-NAME.")

(cl-defgeneric code-review-delete-reaction (obj context-name comment-id reaction-id)
  "Delete a REACTION to a COMMENT-ID in OBJ given a CONTEXT-NAME.")

(cl-defgeneric code-review-get-assignable-users (obj)
  "Get users that can review a PR for OBJ.")

(cl-defgeneric code-review-forge-name (obj)
  "Name of the forge that OBJ's PR lives in, as shown to the user.")

(cl-defgeneric code-review-make-review-obj (obj)
  "Return an empty review submission object for the forge of OBJ.")

(cl-defgeneric code-review-make-replies-obj (obj)
  "Return an empty replies submission object for the forge of OBJ.")

(cl-defgeneric code-review-supports-p (obj feature)
  "Non-nil if the forge of OBJ supports FEATURE.
FEATURE is one of `comment-review-without-feedback' (a review with
the COMMENT verdict does not need a feedback message), `title',
`milestone', `request-review', `suggestion' (code suggestions in
comments), `suggestion-range' (comments on several lines, so that a
suggestion replaces them all) and `promote-comment-to-issue'.")

(cl-defmethod code-review-supports-p (_obj _feature)
  "Nothing is supported by default."
  nil)


(cl-defgeneric code-review-ediff (obj worktree)
  "Compare the file at point of OBJ's review with Ediff.
Compare the PR's base and head, or the base and the WORKTREE file.")

(cl-defgeneric code-review-local-repo (obj)
  "Return the directory of the local clone of OBJ's repository, or nil.")

(cl-defmethod code-review-local-repo (_obj)
  "The repository of the current directory."
  (magit-toplevel))

(cl-defgeneric code-review-revisions (obj dir)
  "Return the (BASE . HEAD) commits of OBJ's PR in the repository at DIR.
BASE is the merge base.  Return nil when they are not known.")

(defun code-review--pr-remote (owner repo)
  "Remote of the current repository whose URL points at OWNER/REPO.
Fall back to `origin', then to the upstream remote of the current branch."
  (let ((re (concat "[/:]" (regexp-quote owner) "/" (regexp-quote repo)
                    "\\(?:\\.git\\)?/?\\'"))
        (remotes (magit-list-remotes)))
    (or (let ((case-fold-search t))
          (seq-find (lambda (r)
                      (when-let* ((url (magit-get "remote" r "url")))
                        (string-match-p re url)))
                    remotes))
        (car (member "origin" remotes))
        (magit-get-upstream-remote))))

(cl-defmethod code-review-revisions (obj dir)
  "Compare the head commit in OBJ's infos with its target branch in DIR.
The target branch is taken from the remote of OBJ's repository, else
from the local branch of that name."
  (let* ((infos (oref obj raw-infos))
         (head (or (a-get infos 'headRefOid)
                   (a-get-in infos (list 'headRef 'target 'oid))))
         (branch (a-get infos 'baseRefName))
         (default-directory dir)
         (remote (and head branch
                      (code-review--pr-remote (oref obj owner) (oref obj repo))))
         (target (and head branch
                      (or (and remote (magit-rev-verify (concat remote "/" branch)))
                          (magit-rev-verify branch)))))
    (when (and target (magit-commit-p head))
      (cons (magit-git-string "merge-base" target head) head))))

(cl-defgeneric code-review-mention-string (obj user)
  "Text mentioning USER, an element of `code-review-get-assignable-users' of OBJ.")

(cl-defmethod code-review-mention-string (_obj user)
  "Mention USER by login: @login."
  (concat "@" (alist-get 'login user)))

(cl-defgeneric code-review-mention-names (obj)
  "How the comment editor of OBJ's PR names the people mentioned.
Nil when mentions already read as names, or (REGEXP . FUNCTION): the
mentions match REGEXP, and FUNCTION returns the name of the person
whose id is its group 1, or nil.")

(cl-defmethod code-review-mention-names (_obj)
  "Mentions read as names."
  nil)

(cl-defgeneric code-review-set-thread-status-at-point (obj)
  "Ask for and set the status of the comment thread at point in OBJ's review.")

(cl-defgeneric code-review-request-review (obj user-ids callback)
  "Request for OBJ a list of USER-IDS to review a PR and call CALLBACK afterward.")

(cl-defgeneric code-review-new-issue (obj body title callback)
  "Create new issue in OBJ with BODY and TITLE and call CALLBACK.")

(cl-defgeneric code-review-new-issue-comment (obj comment-msg callback)
  "Create a new comment issue for OBJ sending the COMMENT-MSG and call CALLBACK.")

(cl-defgeneric code-review-new-code-comment (obj local-comment callback)
  "Create a new diff comment for OBJ given a LOCAL-COMMENT and call CALLBACK.")

(cl-defgeneric code-review-check-description (obj description)
  "Signal a `user-error' when the forge of OBJ would refuse DESCRIPTION.
Called before the editor holding DESCRIPTION is closed.")

(cl-defmethod code-review-check-description (_obj _description)
  "Default: every description is accepted."
  nil)

(cl-defgeneric code-review-update-comment (obj comment-id body callback)
  "Replace the body of the posted COMMENT-ID in OBJ by BODY and call CALLBACK.")

(cl-defmethod code-review-update-comment (_obj _comment-id _body _callback)
  "Default: editing posted comments is not supported."
  (user-error "Editing posted comments is not supported for this forge"))

(cl-defgeneric code-review-comment-raw-body (obj comment-id)
  "Return the raw (markdown) body of the posted COMMENT-ID in OBJ.")

(cl-defmethod code-review-comment-raw-body (_obj _comment-id)
  "Default: editing posted comments is not supported."
  (user-error "Editing posted comments is not supported for this forge"))

(defun code-review--not-supported (obj)
  "Tell that the forge of OBJ does not support the command and return nil."
  (message "Not supported in %s yet." (code-review-forge-name obj))
  nil)

(defmacro code-review--define-not-supported (&rest generics)
  "Define a default method for each of GENERICS saying it is not supported.
Forges implement the ones they support."
  (declare (indent 0))
  `(progn
     ,@(mapcar
        (lambda (generic)
          `(cl-defmethod ,generic (obj &rest _)
             ,(format "Default: tell that the forge of OBJ cannot `%s'." generic)
             (code-review--not-supported obj)))
        generics)))

(code-review--define-not-supported
  code-review-get-labels
  code-review-send-labels
  code-review-get-assignees
  code-review-send-assignee
  code-review-get-milestones
  code-review-send-milestone
  code-review-send-title
  code-review-send-description
  code-review-merge
  code-review-send-reaction
  code-review-get-assignable-users
  code-review-new-issue-comment
  code-review-new-code-comment
  code-review-set-thread-status-at-point)

(provide 'code-review-interfaces)
;;; code-review-interfaces.el ends here
