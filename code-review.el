;;; code-review.el --- Perform code review from Github, Gitlab, and Bitbucket Cloud -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2021 Wanderson Ferreira
;;
;; Author: Wanderson Ferreira <https://github.com/wandersoncferreira>
;; Maintainer: Wanderson Ferreira <wand@hey.com>
;; Created: October 14, 2021
;; Version: 0.0.7
;; Keywords: git, tools, vc
;; Homepage: https://github.com/wandersoncferreira/code-review
;; Package-Requires: ((emacs "31.1") (closql "1.2.0") (magit "4.6.0") (transient "0.3.7") (a "1.0.0") (ghub "3.5.1") (uuidgen "1.2") (deferred "0.5.1") (markdown-mode "2.6") (plz "0.9") (azdo-core "0.1") (forge "0.3.0") (emojify "1.2"))

;; This file is not part of GNU Emacs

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
;;
;;; Commentary:
;;
;; Review Pull Request in Emacs using a modern interface based on Magit Section
;; and Transient.  Currently supports Github, Gitlab, Bitbucket Cloud, and
;; Azure DevOps.
;;

;;; Code:

(require 'closql)
(require 'magit-section)
(require 'code-review-github)
(require 'code-review-gitlab)
(require 'code-review-section)
(require 'code-review-comment)
(require 'code-review-utils)
(require 'code-review-db)
(require 'code-review-interfaces)
(require 'code-review-faces)
(require 'code-review-actions)
(require 'code-review-azdo)
(require 'code-review-azdo-complete)
(require 'code-review-azdo-cleanup)
(require 'code-review-azdo-new-pr)

(defgroup code-review nil
  "Code Review tool for VC forges."
  :group 'tools
  :link '(custom-group-link 'code-review-github)
  :link '(custom-group-link 'code-review-gitlab))

(defcustom code-review-headers-hook
  '(code-review-section-insert-header-title
    code-review-section-insert-author
    code-review-section-insert-title
    code-review-section-insert-state
    code-review-section-insert-ref
    code-review-section-insert-milestone
    code-review-section-insert-labels
    code-review-section-insert-project
    code-review-section-insert-is-draft
    code-review-section-insert-assignee
    code-review-section-insert-suggested-reviewers
    code-review-section-insert-reviewers)
  "Hook run to insert headers into the code review buffer."
  :group 'code-review
  :type 'hook)

(defcustom code-review-sections-hook
  '(code-review-section-insert-headers
    code-review-azdo-section-insert-status
    code-review-section-insert-commits
    code-review-section-insert-pr-description
    code-review-section-insert-feedback-heading
    code-review-section-insert-top-level-comments)
  "Hook run to insert sections into a code review buffer."
  :group 'code-review
  :type 'hook)

(defcustom code-review-sections-commit-hook
  '(code-review-section-insert-headers)
  "Hook run to insert sections into a code review commit buffer."
  :group 'code-review
  :type 'hook)

(defun code-review-auth-source-debug ()
  "Do not warn on auth source search because it messes with progress reporter."
  (setq-local auth-source-debug (lambda (&rest _))))

(defcustom code-review-auth-login-marker
  'code-review
  "Symbol for looking up the github, gitlab and bitbucket login
data in auth-sources (e.g. ~/.authinfo.gpg). By default, it is
set to 'code-review, but if you have already configured the
logins for magit forge, you can use these by setting this option
to 'forge."
  :group 'code-review
  :type 'symbol)

;;; Entrypoint

;;;###autoload
(defun code-review-forge-pr-at-point ()
  "Review the forge pull request at point.
OUTDATED."
  (interactive)
  (let ((pr-alist (code-review-utils--alist-forge-at-point)))
    (code-review-auth-source-debug)
    (code-review--open-shared
     (lambda () (code-review-utils-build-obj pr-alist)))))

(defun code-review--open-shared (build)
  "Call BUILD to store a new PR, then draw it in the shared review buffer.
BUILD runs from a neutral buffer: the current one may be a review that
keeps its own PR and buffer name, which must not be used."
  (let ((name (code-review--shared-buffer-name))
        (dir default-directory))
    (with-current-buffer (get-buffer-create name)
      (setq default-directory dir))
    (with-current-buffer (code-review-utils--neutral-buffer)
      (let ((default-directory dir)
            (code-review-section-full-refresh? t)
            (code-review-buffer-name name))
        (funcall build)
        (code-review--build-buffer name)))))

;;;###autoload
(defun code-review-start (url)
  "Start review given PR URL."
  (interactive "sURL to review: ")
  (if (plist-get (azdo-core-parse-url url) :id)
      (code-review-azdo-start url)
    (code-review-auth-source-debug)
    (code-review--open-shared
     (lambda () (code-review-utils-build-obj-from-url url)))))

;;; Commit buffer

(define-minor-mode code-review-commit-minor-mode
  "Code Review Commit."
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map (kbd "b") 'code-review-commit-buffer-back)
            map))

;;; Transient

;;; Doing as magit does

(defun code-review-not-here ()
  "Refuse a magit command that makes no sense in a review buffer.
Some configurations bind magit's commands (push, reset, revert...)
in review buffers too, where they would act on whatever repository
the buffer happens to be in."
  (interactive)
  (user-error "%s is not available in a review buffer"
              (key-description (this-command-keys))))

;;;###autoload
(defun code-review-ediff-dwim (&optional worktree)
  "Compare the file at point between the PR's base and head with Ediff.
With a prefix argument, compare the base with the WORKTREE file."
  (interactive "P")
  (code-review-ediff (code-review-db-get-pullreq) worktree))

(defun code-review--goto-section-type (type what)
  "Go to the first section of TYPE in the review buffer; WHAT names it."
  (if-let* ((section (let (found)
                       ;; the outermost one: some sections nest their own type
                       (magit-map-sections
                        (lambda (s)
                          (when (and (eq (oref s type) type)
                                     (or (null found) (< (oref s start) (oref found start))))
                            (setq found s))))
                       found)))
      (progn (push-mark nil t)
             (goto-char (oref section start))
             (when (oref section hidden)
               (magit-section-show section)))
    (user-error "No %s section" what)))

(defmacro code-review--define-jump (name type what)
  "Define `code-review-jump-to-NAME', going to the section of TYPE named WHAT."
  (declare (indent defun))
  `(defun ,(intern (format "code-review-jump-to-%s" name)) ()
     ,(format "Jump to the %s section." what)
     (interactive)
     (code-review--goto-section-type ',type ,what)))

(code-review--define-jump status code-review-azdo-status-section "Status")
(code-review--define-jump commits code-review-commits-header-section "Commits")
(code-review--define-jump description code-review-description-section "Description")
(code-review--define-jump feedback code-review-feedback-section "Your Review Feedback")
(code-review--define-jump conversation code-review-comment-header-section "Conversation")
(code-review--define-jump files code-review-files-report-section "Files changed")

(defun code-review--azdo-p ()
  "Non-nil when the current review is an Azure DevOps PR."
  (ignore-errors (code-review-azdo-repo-p (code-review-db-get-pullreq))))

;;; Folding

(defun code-review--file-sections (section)
  "File sections under SECTION, not looking inside them."
  (if (eq (oref section type) 'file)
      (list section)
    (mapcan #'code-review--file-sections (oref section children))))

(defun code-review--fold-units ()
  "Sections folded by `code-review-fold-close-all', in buffer order.
The sections above the diff (Status, Commits, Description...) and each
changed file."
  (mapcan (lambda (top)
            (if (eq (oref top type) 'code-review-files-report-section)
                (code-review--file-sections top)
              (seq-filter #'magit-section-content-p
                          (if (eq (oref top type) 'code-review)
                              (oref top children)
                            (list top)))))
          (and magit-root-section (oref magit-root-section children))))

(defun code-review-fold-close-all ()
  "Fold every section to its heading, leaving an outline of the review.
Each changed file shows as one line.  Like vim's zM."
  (interactive)
  (let ((units (code-review--fold-units))
        (here (magit-current-section)))
    (dolist (s units) (magit-section-hide s))
    (while (and here (not (memq here units)))
      (setq here (oref here parent)))
    (when here
      (goto-char (oref here start)))))

(defun code-review-fold-open-all ()
  "Unfold every section, diff hunks and comments included.  Like vim's zR."
  (interactive)
  (when magit-root-section
    (cl-labels ((open (s)
                  (when (magit-section-content-p s)
                    (magit-section-show s))
                  (mapc #'open (oref s children))))
      (mapc #'open (oref magit-root-section children)))))

;;; Imenu

(defconst code-review--imenu-sections
  '((code-review-azdo-status-section . "Status")
    (code-review-commits-header-section . "Commits")
    (code-review-description-section . "Description")
    (code-review-feedback-section . "Your review feedback")
    (code-review-comment-header-section . "Conversation")
    (code-review-files-report-section . "Files changed"))
  "Section types listed at the top of the imenu index, with their names.")

(defun code-review--section-heading (section)
  "Heading text of SECTION."
  (string-trim
   (buffer-substring-no-properties
    (oref section start)
    (max (oref section start)
         (1- (or (oref section content) (oref section end)))))))

(defun code-review--imenu-goto (_name position &rest _)
  "Go to the section at POSITION, showing the sections that hide it.
For `imenu-default-goto-function', as magit does in its own buffers."
  (goto-char position)
  (let ((section (magit-current-section)))
    (while (and section (setq section (oref section parent)))
      (when (oref section hidden)
        (magit-section-show section)))))

(defun code-review--imenu-index ()
  "Imenu index of a review buffer: its sections, files and threads."
  ;; nil while the buffer has no sections yet, as when
  ;; `which-function-mode' indexes it as the mode starts
  (when magit-root-section
    (let (top files threads)
      (magit-map-sections
       (lambda (s)
         (let ((type (oref s type))
               ;; a position: `sort' cannot compare numbers and markers
               (start (let ((m (oref s start))) (if (markerp m) (marker-position m) m))))
           (cond
            ((assq type code-review--imenu-sections)
             (let* ((name (cdr (assq type code-review--imenu-sections)))
                    (entry (assoc name top)))
               ;; the outermost one: some sections nest their own type
               (if entry
                   (setcdr entry (min (cdr entry) start))
                 (push (cons name start) top))))
            ((eq type 'file)
             (push (cons (substring-no-properties (format "%s" (oref s value))) start) files))
            ((eq type 'code-review-comment-thread-section)
             (push (cons (code-review--section-heading s) start) threads))
            ((eq type 'code-review-code-comment-section)
             (let ((heading (code-review--section-heading s))
                   (value (oref s value)))
               (when (string-prefix-p "Reviewed by" heading)
                 (push (cons (format "%s: %s"
                                     (if (and (eieio-object-p value) (slot-exists-p value 'path)
                                              (slot-boundp value 'path))
                                         (oref value path)
                                       "?")
                                     (replace-regexp-in-string
                                      "\\`Reviewed by \\| - [A-Z][a-z][a-z] [0-9].*\\'" "" heading))
                             start)
                       threads)))))))
       magit-root-section)
      (append (seq-sort-by #'cdr #'< top)
              (when files `(("Files" ,@(seq-sort-by #'cdr #'< files))))
              (when threads `(("Threads" ,@(seq-sort-by #'cdr #'< threads))))))))

;;;###autoload (autoload 'code-review-jump "code-review" nil t)
(transient-define-prefix code-review-jump ()
  "In a review buffer, jump to a section, like `magit-status-jump'."
  [["Jump to"
    ("s" "Status" code-review-jump-to-status :if code-review--azdo-p)
    ("c" "Commits" code-review-jump-to-commits)
    ("d" "Description" code-review-jump-to-description)
    ("f" "Your review feedback" code-review-jump-to-feedback)
    ("o" "Conversation" code-review-jump-to-conversation)
    ("F" "Files changed" code-review-jump-to-files)]
   [""
    ("n" "Next thread marked NEW" code-review-azdo-jump-to-new-thread :if code-review--azdo-p)
    ("j" "Imenu" imenu)]])

;;;###autoload (autoload 'code-review-dispatch "code-review" nil t)
(transient-define-prefix code-review-dispatch ()
  "Show the commands of the review buffer and their keys, like `magit-dispatch'.
Each key is the one that runs the command directly in the review
buffer.  In the comment editor, \\<code-review-comment-mode-map>\\[code-review-comment-commit] sends, \\[code-review-comment-quit] cancels and \\[code-review-input-mention-user-at-point] mentions someone."
  [["Transient and dwim commands"
    ("r" "Review actions" code-review-transient-api)
    ("e" "Ediff (dwim)" code-review-ediff-dwim)
    ("E" "Ediff (C-u: with worktree)" code-review-ediff-dwim)
    ("f" "Visit file at PR revision" code-review-visit-file)
    ("j" "Jump to section" code-review-jump)]
   ["Comments"
    ("RET" "Comment, reply or edit at point" code-review-comment-add-or-edit)
    ("C-c RET" "Single diff comment, sent now" code-review-submit-single-diff-comment-at-point)
    ("C-c C-s" "Code suggestion" code-review-comment-code-suggestion)]
   ["Sections"
    ("TAB" "Toggle" magit-section-toggle)
    ("z o" "Open" magit-section-show)
    ("z c" "Close" magit-section-hide)
    ("z m" "Close all" code-review-fold-close-all)
    ("z R" "Open all" code-review-fold-open-all)]
   ["Buffer"
    ("G" "Reload" code-review-reload)
    ("q" "Quit" code-review-quit)
    ("H" "Section info" magit-describe-section)]]
  ["Azure DevOps"
   :if code-review--azdo-p
   [("v" "Vote" code-review-azdo-vote)
    ("t" "Thread status at point" code-review-set-thread-status)
    ("R" "Add reviewers (C-u: required)" code-review-azdo-add-reviewer)
    ("C" "Complete / auto-complete / draft" code-review-azdo-complete)]
   [("u" "Mark threads read" code-review-azdo-mark-read)
    ("b" "Browse PR / file" code-review-azdo-browse)
    ("K" "Kill review of a merged / abandoned PR" code-review-azdo-kill-review)]])

(transient-define-prefix code-review-transient-api ()
  "Code Review."
  [["Review"
    ("a" "Approve" code-review-submit-approve)
    ("r" "Request Changes" code-review-submit-request-changes)
    ("c" "Comment" code-review-submit-comments)
    ("C-c C-s" "Save Unfinished Review" code-review-save-unfinished-review)
    ("C-c C-r" "Open Unfinished Review" code-review-open-unfinished-review)]
   ["Merge"
    ("m m" "Merge" code-review-merge-merge)
    ("m r" "Merge Rebase" code-review-merge-rebase)
    ("m s" "Merge Squash" code-review-merge-squash)]]
  ["Fast track"
   ("l" "LGTM - Approved" code-review-submit-lgtm)
   ("p" "Submit Replies" code-review-submit-only-replies)
   ("s c" "Single Comment, immediately sent" code-review-submit-single-top-level-comment)
   ("s C" "Single Diff Comment, immediately sent" code-review-submit-single-diff-comment-at-point)]
  ["Setters"
   ("s f" "Feedback" code-review-set-feedback)
   ("s r" "Reviewers" code-review-request-reviews)
   ("s y" "Yourself as Assignee" code-review-set-yourself-assignee)
   ("s a" "Assignee" code-review-set-assignee)
   ("s m" "Milestone" code-review-set-milestone)
   ("s l" "Labels" code-review-set-label)
   ("s t" "Title" code-review-set-title)
   ("s d" "Description" code-review-set-description)
   ("s e" "Edit posted comment at point" code-review-comment-edit-remote)]
  ["Azure DevOps"
   :if code-review--azdo-p
   ("v" "Vote" code-review-azdo-vote)
   ("R" "Add reviewers (C-u: required)" code-review-azdo-add-reviewer)
   ("C" "Complete / auto-complete / draft" code-review-azdo-complete)
   ("u" "Mark threads read" code-review-azdo-mark-read)
   ("s s" "Thread status at point" code-review-set-thread-status)
   ("b" "Browse PR / file" code-review-azdo-browse)]
  ["Buffer"
   ("f" "Visit file at point (PR revision)" code-review-visit-file)
   ("G" "Full reload" code-review-reload)
   ("q" "Quit" transient-quit-one)])

(defvar code-review-mode-map
  (let ((map (copy-keymap magit-section-mode-map)))
    (suppress-keymap map t)
    (define-key map (kbd "r") 'code-review-transient-api)
    (define-key map (kbd "RET") 'code-review-comment-add-or-edit)
    (define-key map (kbd "C-c RET") 'code-review-submit-single-diff-comment-at-point)
    (define-key map (kbd "C-c C-s") 'code-review-comment-code-suggestion)
    (define-key map (kbd "G") 'code-review-reload)
    (define-key map (kbd "?") 'code-review-dispatch)
    (define-key map (kbd "h") 'code-review-dispatch)
    (define-key map (kbd "j") 'code-review-jump)
    (define-key map (kbd "e") 'code-review-ediff-dwim)
    (define-key map (kbd "E") 'code-review-ediff-dwim)
    ;; Remaps also apply to keys bound by evil-collection's magit list.
    (define-key map [remap magit-dispatch] 'code-review-dispatch)
    (define-key map [remap magit-status-jump] 'code-review-jump)
    (define-key map [remap magit-ediff-dwim] 'code-review-ediff-dwim)
    (define-key map [remap magit-ediff] 'code-review-ediff-dwim)
    (define-key map [remap magit-refresh] 'code-review-reload)
    (define-key map [remap magit-refresh-all] 'code-review-reload)
    (define-key map [remap magit-jump-to-diffstat-or-diff] 'code-review-jump-to-files)
    ;; magit's level commands would fold the untitled container holding
    ;; everything above the diff
    (define-key map [remap magit-section-show-level-1-all] 'code-review-fold-close-all)
    (define-key map [remap magit-section-show-level-4-all] 'code-review-fold-open-all)
    (define-key map [remap evil-close-folds] 'code-review-fold-close-all)
    (define-key map [remap evil-open-folds] 'code-review-fold-open-all)
    (define-key map [remap +fold/close-all] 'code-review-fold-close-all)
    (define-key map [remap +fold/open-all] 'code-review-fold-open-all)
    (define-key map [remap evil-close-fold] 'magit-section-hide)
    (define-key map [remap evil-open-fold] 'magit-section-show)
    (define-key map [remap evil-toggle-fold] 'magit-section-toggle)
    (define-key map [remap +fold/close] 'magit-section-hide)
    (define-key map [remap +fold/open] 'magit-section-show)
    (define-key map [remap +fold/toggle] 'magit-section-toggle)
    ;; evil's normal state binds RET to move a line down
    (define-key map [remap evil-ret] 'code-review-comment-add-or-edit)
    (dolist (cmd '(magit-push magit-reset-quickly magit-reset magit-delete-thing
                   magit-file-untrack magit-revert-no-commit magit-revert
                   magit-submodule magit-subtree magit-git-command
                   magit-jump-to-staged magit-jump-to-unstaged
                   magit-diff-less-context))
      (define-key map (vector 'remap cmd) 'code-review-not-here))
    (define-key map (kbd "q") 'code-review-quit)
    ;; evil-collection binds q to magit's bury command in normal state
    (define-key map [remap quit-window] 'code-review-quit)
    (define-key map [remap magit-mode-bury-buffer] 'code-review-quit)
    ;; magit's visit commands only know the working tree here; visit the
    ;; reviewed revisions instead
    (define-key map [remap magit-diff-visit-file] 'code-review-visit-file)
    (define-key map [remap magit-diff-visit-file-other-window] 'code-review-visit-file)
    (define-key map [remap magit-diff-visit-file-other-frame] 'code-review-visit-file)
    (define-key map [remap magit-diff-visit-worktree-file] 'code-review-visit-worktree-file)
    (define-key map [remap magit-diff-visit-worktree-file-other-window] 'code-review-visit-worktree-file)
    (set-keymap-parent map magit-section-mode-map)
    map))

(define-derived-mode code-review-mode magit-section-mode "Code Review"
  "Code Review mode."
  (setq-local imenu-create-index-function #'code-review--imenu-index
              imenu-default-goto-function #'code-review--imenu-goto))

(provide 'code-review)
;;; code-review.el ends here
