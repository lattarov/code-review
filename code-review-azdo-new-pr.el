;;; code-review-azdo-new-pr.el --- Open Azure DevOps pull requests -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Like Azure DevOps, the description starts from the repository's PR
;; template (branch-specific, else default, read from the default
;; branch), else from the commit messages.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'transient)
(require 'magit-git)
(require 'magit-process)
(require 'markdown-mode)
(require 'code-review-azdo)
(require 'code-review-azdo-complete)

(defgroup code-review-azdo-new-pr nil
  "Opening Azure DevOps pull requests."
  :group 'code-review)

(defcustom code-review-azdo-new-pr-target 'upstream
  "Default target branch of new pull requests.
`upstream': the source branch's upstream when it is another branch of
the Azure DevOps remote (a topic branch tracking the feature branch it
was started from), else the repository's default branch.
`default-branch': the repository's default branch.
A string: that branch."
  :type '(choice (const :tag "Upstream of the source, else the default branch" upstream)
                 (const :tag "The repository's default branch" default-branch)
                 (string :tag "This branch")))

(defcustom code-review-azdo-new-pr-draft nil
  "Whether new pull requests are drafts by default."
  :type 'boolean)

(defconst code-review-azdo-new-pr--buffer-name "*Azure DevOps New PR*"
  "Name of the buffer where the title and description are written.")

;;;; Templates

(defconst code-review-azdo-new-pr--template-folders '(".azuredevops/" ".vsts/" "docs/" "")
  "Folders searched for PR templates, in Azure DevOps' order.")

(defun code-review-azdo-new-pr--template-candidates (target)
  "Template paths for a PR into branch TARGET, the preferred first.
Branch-specific templates, the most specific branch level first, then
the default template, each searched in Azure DevOps' folder order."
  (let* ((parts (split-string target "/" t))
         (levels (cl-loop for n from (length parts) downto 1
                          collect (string-join (seq-take parts n) "/"))))
    (append
     (cl-loop for level in levels
              append (cl-loop for folder in code-review-azdo-new-pr--template-folders
                              append (cl-loop for ext in '(".md" ".txt")
                                              collect (concat folder "pull_request_template/branches/"
                                                              level ext))))
     (cl-loop for folder in code-review-azdo-new-pr--template-folders
              append (cl-loop for ext in '(".md" ".txt")
                              collect (concat folder "pull_request_template" ext))))))

(defun code-review-azdo-new-pr--pick-template (files target)
  "The template among FILES (repository paths) for a PR into TARGET, or nil.
Names are compared case-insensitively, as Azure DevOps does."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (f files) (puthash (downcase f) f table))
    (seq-some (lambda (c) (gethash (downcase c) table))
              (code-review-azdo-new-pr--template-candidates target))))

(defun code-review-azdo-new-pr--template (dir rev target)
  "Text of the PR template for TARGET in revision REV of the clone in DIR, or nil."
  (let* ((default-directory dir)
         (files (seq-filter (lambda (f) (string-match-p "pull_request_template" (downcase f)))
                            (magit-git-lines "ls-tree" "-r" "--name-only" rev)))
         (file (code-review-azdo-new-pr--pick-template files target)))
    (when file
      (string-trim (with-temp-buffer
                     (magit-git-insert "show" (concat rev ":" file))
                     (buffer-string))))))

;;;; Prefill

(defun code-review-azdo-new-pr--commits (dir range)
  "Commits of RANGE in the clone in DIR, oldest first, as (SUBJECT . BODY)."
  (let ((default-directory dir))
    (with-temp-buffer
      (magit-git-insert "log" "--reverse" "--format=%x1e%s%x1f%b" range)
      (cl-loop for entry in (split-string (buffer-string) "\x1e" t)
               for (subject body) = (split-string entry "\x1f")
               collect (cons (string-trim subject) (string-trim (or body "")))))))

(defun code-review-azdo-new-pr--humanize (branch)
  "A title from BRANCH: its last component, with _ and - as spaces."
  (let ((name (car (last (split-string branch "/" t)))))
    (string-trim (replace-regexp-in-string "[-_]+" " " (or name branch)))))

(defun code-review-azdo-new-pr--prefill (commits template source)
  "Return (TITLE . DESCRIPTION) from COMMITS, TEMPLATE and branch SOURCE."
  (cons (if (= (length commits) 1)
            (caar commits)
          (code-review-azdo-new-pr--humanize source))
        (or template
            (mapconcat (pcase-lambda (`(,subject . ,body))
                         (concat "- " subject
                                 (if (string-empty-p body)
                                     ""
                                   (concat "\n\n" (replace-regexp-in-string
                                                   "^" "  " body)))))
                       commits "\n"))))

;;;; Context

(defvar code-review-azdo-new-pr--repositories (make-hash-table :test #'equal)
  "Repository id and default branch per repository key, for this session.")

(defun code-review-azdo-new-pr--repository (org project repo)
  "Return (ID . DEFAULT-BRANCH) of ORG/PROJECT/REPO, asking Azure DevOps once."
  (let ((key (code-review-azdo--repo-key org project repo)))
    (or (gethash key code-review-azdo-new-pr--repositories)
        (let* ((info (azdo-core-sync
                      "GET" org (format "%s/_apis/git/repositories/%s"
                                        (azdo-core-hex project)
                                        (azdo-core-hex repo))))
               (value (cons (alist-get 'id info)
                            (azdo-core-strip-ref (alist-get 'defaultBranch info)))))
          (code-review-azdo--cache-safely
            (code-review-azdo-db-set-repo-ids key (car value)
                                              (azdo-core-get info 'project 'id)))
          (puthash key value code-review-azdo-new-pr--repositories)))))

(defun code-review-azdo-new-pr--here ()
  "Plist describing the Azure DevOps repository of the current clone."
  (pcase-let* ((`(,remote . ,plist) (code-review-azdo--repo-here))
               (org (plist-get plist :org))
               (project (plist-get plist :project))
               (repo (plist-get plist :repo)))
    (list :dir (magit-toplevel) :remote remote :org org :project project :repo repo)))

(defun code-review-azdo-new-pr--pr-object (ctx)
  "An unsaved PR object for the repository of CTX, for repository-level helpers."
  (code-review-azdo-repo :owner (format "%s/%s" (plist-get ctx :org) (plist-get ctx :project))
                         :repo (plist-get ctx :repo)))

(defun code-review-azdo-new-pr--people (ctx)
  "Cached people and teams of CTX's organization, as alists."
  (code-review-azdo--refresh-people (code-review-azdo-new-pr--pr-object ctx))
  (code-review-azdo--cache-safely (code-review-azdo-db-identities (plist-get ctx :org) t)))

(defun code-review-azdo-new-pr--ids (ctx names)
  "Identity ids of NAMES (comma separated) among CTX's people.
NAMES are display names without commas, see `code-review-azdo--crm-safe'."
  (let ((people (code-review-azdo-new-pr--people ctx)))
    (cl-loop for name in (split-string (or names "") "," t "[ \t]+")
             for person = (seq-find (lambda (p)
                                      (equal (code-review-azdo--crm-safe (alist-get 'display-name p))
                                             name))
                                    people)
             unless person do (user-error "Unknown reviewer %S" name)
             collect (alist-get 'id person))))

(defun code-review-azdo-new-pr--default-target (remote source default-branch)
  "Default target for a PR from SOURCE, following `code-review-azdo-new-pr-target'.
REMOTE is the Azure DevOps remote, DEFAULT-BRANCH the repository's."
  (pcase code-review-azdo-new-pr-target
    ((pred stringp) code-review-azdo-new-pr-target)
    ('default-branch default-branch)
    (_ (or (when-let* ((upstream (and source (magit-get-upstream-branch source)))
                       ((string-prefix-p (concat remote "/") upstream))
                       (branch (substring upstream (1+ (length remote))))
                       ((not (equal branch source))))
             branch)
           default-branch))))

(defun code-review-azdo-new-pr--context (args)
  "Resolve the menu ARGS into a plist describing the PR to open."
  (let* ((here (code-review-azdo-new-pr--here))
         (repository (code-review-azdo-new-pr--repository
                      (plist-get here :org) (plist-get here :project) (plist-get here :repo)))
         (source (or (transient-arg-value "--source=" args) (magit-get-current-branch)
                     (user-error "No source branch")))
         (target (or (transient-arg-value "--target=" args)
                     (code-review-azdo-new-pr--default-target
                      (plist-get here :remote) source (cdr repository)))))
    (when (equal source target)
      (user-error "Source and target are both %s" source))
    (append here
            (list :repo-id (car repository) :default (cdr repository)
                  :source source :target target
                  :draft (and (member "--draft" args) t)
                  :reviewers (transient-arg-value "--reviewers=" args)
                  :required (transient-arg-value "--required=" args)
                  :work-items (split-string (or (transient-arg-value "--work-items=" args) "")
                                            "[, ]+" t)
                  :auto-complete (and (member "--auto-complete" args) t)))))

;;;; Menu

(defun code-review-azdo-new-pr--read-source (prompt initial-input history)
  "Read a local branch with PROMPT, INITIAL-INPUT and HISTORY."
  (completing-read prompt (magit-list-local-branch-names) nil t initial-input history
                   (magit-get-current-branch)))

(defun code-review-azdo-new-pr--read-target (prompt initial-input history)
  "Read a branch of the Azure DevOps remote with PROMPT, INITIAL-INPUT and HISTORY."
  (let* ((here (code-review-azdo-new-pr--here))
         (default (code-review-azdo-new-pr--default-target
                   (plist-get here :remote)
                   (or (transient-arg-value "--source=" (transient-args 'code-review-azdo-new-pr))
                       (magit-get-current-branch))
                   (cdr (code-review-azdo-new-pr--repository
                         (plist-get here :org) (plist-get here :project) (plist-get here :repo))))))
    (completing-read prompt (magit-list-remote-branch-names (plist-get here :remote) t)
                     nil nil initial-input history default)))

(defun code-review-azdo-new-pr--read-people (prompt initial-input _history)
  "Read people or teams of the organization with PROMPT and INITIAL-INPUT."
  ;; without commas: they separate the chosen names, here and in the value
  (let ((names (mapcar (lambda (p) (code-review-azdo--crm-safe (alist-get 'display-name p)))
                       (code-review-azdo-new-pr--people (code-review-azdo-new-pr--here)))))
    (string-join (completing-read-multiple prompt names nil t initial-input) ", ")))

(defun code-review-azdo-new-pr--initial-args ()
  "Initial arguments of the menu."
  (delq nil (list (when-let* ((b (magit-get-current-branch))) (concat "--source=" b))
                  (when code-review-azdo-new-pr-draft "--draft"))))

;;;###autoload (autoload 'code-review-azdo-new-pr "code-review-azdo-new-pr" nil t)
(transient-define-prefix code-review-azdo-new-pr ()
  "Open a pull request on Azure DevOps from a branch of this clone.
The target defaults to `code-review-azdo-new-pr-target': the source's
upstream branch, else the repository's default branch."
  :init-value (lambda (obj) (oset obj value (code-review-azdo-new-pr--initial-args)))
  ["Branches"
   ("-s" "Source" "--source=" :reader code-review-azdo-new-pr--read-source)
   ("-t" "Target (default: upstream, else default branch)" "--target="
    :reader code-review-azdo-new-pr--read-target)]
  ["Options"
   ("-d" "Draft" "--draft")
   ("-r" "Reviewers" "--reviewers=" :reader code-review-azdo-new-pr--read-people)
   ("-R" "Required reviewers" "--required=" :reader code-review-azdo-new-pr--read-people)
   ("-w" "Work items (ids)" "--work-items=")
   ("-a" "Set auto-complete" "--auto-complete")]
  ["Actions"
   ("c" "Write title and description" code-review-azdo-new-pr-edit)])

;;;; Checks before writing

(defun code-review-azdo-new-pr--existing (ctx)
  "Active PR from CTX's source into its target, or nil."
  (car (code-review-azdo--search-prs
        (list :org (plist-get ctx :org) :project (plist-get ctx :project)
              :repo (plist-get ctx :repo))
        `(("searchCriteria.sourceRefName" . ,(concat "refs/heads/" (plist-get ctx :source)))
          ("searchCriteria.targetRefName" . ,(concat "refs/heads/" (plist-get ctx :target)))))))

(defun code-review-azdo-new-pr--push-state (ctx)
  "Whether CTX's source must be pushed: `pushed', `missing' or `ahead'.
Signal a `user-error' when the remote branch has commits the local one
does not."
  (let* ((default-directory (plist-get ctx :dir))
         (source (plist-get ctx :source))
         (remote-sha (car (split-string (or (magit-git-string "ls-remote" (plist-get ctx :remote)
                                                              (concat "refs/heads/" source))
                                            ""))))
         (local-sha (magit-rev-parse source)))
    (cond ((or (null remote-sha) (string-empty-p remote-sha)) 'missing)
          ((equal remote-sha local-sha) 'pushed)
          ((and (magit-rev-verify remote-sha)
                (magit-git-success "merge-base" "--is-ancestor" remote-sha local-sha))
           'ahead)
          (t (user-error "%s on %s has commits you do not have; pull or push it first"
                         source (plist-get ctx :remote))))))

(defun code-review-azdo-new-pr--push (ctx then)
  "Push CTX's source to its remote with magit, then call THEN on success."
  (let* ((default-directory (plist-get ctx :dir))
         (process (magit-run-git-async "push" "-u" (plist-get ctx :remote)
                                       (plist-get ctx :source))))
    (set-process-sentinel
     process
     (lambda (proc event)
       (magit-process-sentinel proc event)
       (when (memq (process-status proc) '(exit signal))
         (if (zerop (process-exit-status proc))
             (funcall then)
           (message "Pushing %s failed; see %s" (plist-get ctx :source)
                    (substitute-command-keys "\\[magit-process-buffer]"))))))))

(defun code-review-azdo-new-pr-edit (&optional args)
  "Check the branches of the menu ARGS, then write the PR's title and description."
  (interactive (list (transient-args 'code-review-azdo-new-pr)))
  (let ((ctx (code-review-azdo-new-pr--context args)))
    (if-let* ((pr (code-review-azdo-new-pr--existing ctx)))
        (if (y-or-n-p (format "PR #%s from %s into %s already exists.  Open it?"
                              (alist-get 'pullRequestId pr) (plist-get ctx :source)
                              (plist-get ctx :target)))
            (code-review-azdo--open (plist-get ctx :org) (plist-get ctx :project)
                                    (plist-get ctx :repo) (alist-get 'pullRequestId pr)
                                    (plist-get ctx :dir))
          (message "Azure DevOps allows one active PR per source and target"))
      (pcase (code-review-azdo-new-pr--push-state ctx)
        ('pushed (code-review-azdo-new-pr--prepare ctx))
        (state
         (if (y-or-n-p (format "%s %s.  Push it to %s first?"
                               (plist-get ctx :source)
                               (if (eq state 'missing) "is not on Azure DevOps"
                                 "has commits Azure DevOps does not have")
                               (plist-get ctx :remote)))
             (code-review-azdo-new-pr--push
              ctx (lambda () (code-review-azdo-new-pr--prepare ctx)))
           (message "Azure DevOps needs the branch to open a PR from it")))))))

;;;; Editor

(defvar-local code-review-azdo-new-pr--ctx nil
  "The PR being written in this buffer.")

(defvar-keymap code-review-azdo-new-pr-mode-map
  :doc "Keymap of `code-review-azdo-new-pr-mode'."
  "C-c C-c" #'code-review-azdo-new-pr-create
  "C-c C-k" #'code-review-azdo-new-pr-cancel
  "C-c @" #'code-review-azdo-new-pr-mention)

(define-minor-mode code-review-azdo-new-pr-mode
  "Write a new pull request: the first line is its title, the rest its description.
\\<code-review-azdo-new-pr-mode-map>\\[code-review-azdo-new-pr-create] creates it, \
\\[code-review-azdo-new-pr-cancel] cancels."
  :lighter " New-PR")

(defun code-review-azdo-new-pr--header-line (ctx)
  "Header line of the editor for CTX."
  (substitute-command-keys
   (format "\\<code-review-azdo-new-pr-mode-map>\\[code-review-azdo-new-pr-create] create the PR%s into %s   \\[code-review-azdo-new-pr-cancel] cancel   \\[code-review-azdo-new-pr-mention] mention someone"
           (if (plist-get ctx :draft) " (draft)" "") (plist-get ctx :target))))

(defun code-review-azdo-new-pr--context-pane (ctx)
  "Show CTX's branches, options and commits above the editor."
  (let ((pane (get-buffer-create code-review-comment--context-buffer-name)))
    (with-current-buffer pane
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize (plist-get ctx :source) 'face 'magit-branch-local)
                " → "
                (propertize (plist-get ctx :target) 'face 'magit-branch-remote)
                (if (plist-get ctx :draft) "  (draft)" "")
                (if (plist-get ctx :auto-complete) "  (auto-complete)" "")
                "\n")
        (dolist (field '((:reviewers . "Reviewers") (:required . "Required")))
          (when-let* ((v (plist-get ctx (car field))))
            (insert (cdr field) ": " v "\n")))
        (when-let* ((items (plist-get ctx :work-items)))
          (insert "Work items: " (string-join items ", ") "\n"))
        (insert (format "%d commit%s:\n" (length (plist-get ctx :commits))
                        (if (= 1 (length (plist-get ctx :commits))) "" "s")))
        (dolist (c (plist-get ctx :commits))
          (insert "  " (car c) "\n"))
        (when (> (buffer-size) 0) (delete-char -1)))
      (special-mode)
      (setq-local truncate-lines t))
    (let* ((height (max window-min-height
                        (min (+ 1 (with-current-buffer pane (count-lines (point-min) (point-max))))
                             (/ (window-total-height) 3))))
           (window (ignore-errors (split-window (selected-window) (- height) 'above))))
      (when window
        (set-window-buffer window pane)
        (set-window-dedicated-p window t)
        (set-window-parameter window 'no-other-window t)))))

(defun code-review-azdo-new-pr--prepare (ctx)
  "Fetch what CTX needs, then open the editor, prefilled."
  (let* ((remote (plist-get ctx :remote))
         (target (plist-get ctx :target))
         (default (plist-get ctx :default)))
    (message "Fetching %s and %s from %s..." default target remote)
    (code-review-azdo--git
     (plist-get ctx :dir) (delete-dups (list "fetch" remote default target))
     (lambda (_)
       (let* ((commits (code-review-azdo-new-pr--commits
                        (plist-get ctx :dir)
                        (format "%s/%s..%s" remote target (plist-get ctx :source))))
              (template (code-review-azdo-new-pr--template
                         (plist-get ctx :dir) (format "%s/%s" remote default) target))
              (ctx (append (list :commits commits) ctx)))
         (unless commits
           (user-error "%s has no commits that %s does not have" (plist-get ctx :source) target))
         (code-review-azdo-new-pr--open-editor
          ctx (code-review-azdo-new-pr--prefill commits template (plist-get ctx :source)))
         (message "%s" (if template "Description from the repository's PR template"
                         "Description from the commit messages"))))
     (lambda (err) (message "Fetching from %s failed: %s" remote err)))))

(defun code-review-azdo-new-pr--open-editor (ctx prefill)
  "Open the editor for CTX with PREFILL, a cons (TITLE . DESCRIPTION)."
  (let ((buffer (get-buffer-create code-review-azdo-new-pr--buffer-name)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (car prefill) "\n\n" (cdr prefill) "\n"))
      (goto-char (point-min))
      (gfm-mode)
      (code-review-comment-show-mentions
       code-review-azdo--mention-regexp
       (code-review-azdo--mention-name-function (plist-get ctx :org)))
      (code-review-azdo-new-pr-mode)
      (setq code-review-azdo-new-pr--ctx ctx
            header-line-format (code-review-azdo-new-pr--header-line ctx)))
    (code-review-comment--display buffer)
    (code-review-azdo-new-pr--context-pane ctx)))

(defun code-review-azdo-new-pr-cancel ()
  "Cancel the new PR and restore the windows."
  (interactive)
  (code-review-comment--close)
  (message "No PR opened"))

(defun code-review-azdo-new-pr-mention ()
  "Insert a mention (@<id>) of someone of the organization, which notifies them."
  (interactive)
  (let* ((people (code-review-azdo-new-pr--people code-review-azdo-new-pr--ctx))
         (name (completing-read "Mention: " (mapcar (lambda (p) (alist-get 'display-name p)) people)
                                nil t))
         (person (seq-find (lambda (p) (equal (alist-get 'display-name p) name)) people)))
    (insert (format "@<%s> " (upcase (alist-get 'id person))))))

(defun code-review-azdo-new-pr--title-and-description ()
  "Return (TITLE . DESCRIPTION) from the editor, checked."
  (let* ((lines (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n"))
         (title (string-trim (car lines)))
         (description (string-trim (string-join (cdr lines) "\n"))))
    (when (string-empty-p title)
      (user-error "The first line, the title, is empty"))
    (code-review-azdo--check-description-length description)
    (cons title description)))

(defun code-review-azdo-new-pr--payload (ctx title description)
  "Body creating the PR of CTX with TITLE and DESCRIPTION."
  (let ((reviewers (append (mapcar (lambda (id) `((id . ,id) (isRequired . :false)))
                                   (code-review-azdo-new-pr--ids ctx (plist-get ctx :reviewers)))
                           (mapcar (lambda (id) `((id . ,id) (isRequired . t)))
                                   (code-review-azdo-new-pr--ids ctx (plist-get ctx :required))))))
    `((sourceRefName . ,(concat "refs/heads/" (plist-get ctx :source)))
      (targetRefName . ,(concat "refs/heads/" (plist-get ctx :target)))
      (title . ,title)
      (description . ,description)
      (isDraft . ,(if (plist-get ctx :draft) t :false))
      ,@(when reviewers `((reviewers . ,(vconcat reviewers))))
      ,@(when-let* ((items (plist-get ctx :work-items)))
          `((workItemRefs . ,(vconcat (mapcar (lambda (id) `((id . ,id))) items))))))))

(defun code-review-azdo-new-pr--strategy (ctx)
  "Merge strategy for auto-completing CTX's PR.
`code-review-azdo-merge-strategy' when the branches' policies allow it,
else the first strategy they allow, as the completion menu preselects.
Without one, Azure DevOps would use its default merge commit, which a
\"Limit merge types\" policy may refuse once the PR is ready."
  (let ((pr (code-review-azdo-new-pr--pr-object ctx)))
    (oset pr raw-infos
          `((azdo (repository-id . ,(plist-get ctx :repo-id))
                  (target-ref . ,(concat "refs/heads/" (plist-get ctx :target)))
                  (source-ref . ,(concat "refs/heads/" (plist-get ctx :source))))))
    (let ((allowed (car (code-review-azdo-merge-policy pr))))
      (if (member code-review-azdo-merge-strategy allowed)
          code-review-azdo-merge-strategy
        (car allowed)))))

(defun code-review-azdo-new-pr--auto-complete (ctx id strategy then)
  "Set auto-complete as yourself on PR ID of CTX, then call THEN.
STRATEGY is the merge strategy; the other completion options are the
defaults of the completion menu."
  (let ((org (plist-get ctx :org)))
    (deferred:$
      (code-review-azdo--me-deferred org)
      (deferred:nextc it
        (lambda (me)
          (azdo-core-request
           "PATCH" org (format "%s/_apis/git/repositories/%s/pullRequests/%s"
                               (azdo-core-hex (plist-get ctx :project))
                               (plist-get ctx :repo-id) id)
           :body `((autoCompleteSetBy (id . ,(alist-get 'id me)))
                   (completionOptions
                    . ,(code-review-azdo-complete--options
                        (delq nil (list (when strategy (concat "--strategy=" strategy))
                                        (when code-review-azdo-delete-source-branch
                                          "--delete-source-branch")
                                        (when code-review-azdo-transition-work-items
                                          "--transition-work-items"))))))
           :then (lambda (_) (funcall then))
           :else (lambda (msg)
                   (message "PR #%s created, but setting auto-complete failed: %s" id msg)
                   (funcall then))))))))

(defun code-review-azdo-new-pr-create ()
  "Create the pull request written in this buffer, then open its review."
  (interactive)
  (pcase-let* ((ctx (or code-review-azdo-new-pr--ctx (user-error "Not writing a new PR")))
               (editor (current-buffer))
               (`(,title . ,description) (code-review-azdo-new-pr--title-and-description))
               (payload (code-review-azdo-new-pr--payload ctx title description))
               ;; now, while a synchronous policy request may run: not
               ;; from the callback of the request creating the PR
               (strategy (and (plist-get ctx :auto-complete)
                              (code-review-azdo-new-pr--strategy ctx))))
    (message "Creating the PR...")
    (azdo-core-request
     "POST" (plist-get ctx :org)
     (format "%s/_apis/git/repositories/%s/pullrequests"
             (azdo-core-hex (plist-get ctx :project)) (plist-get ctx :repo-id))
     :body payload
     :then
     (lambda (pr)
       (let* ((id (alist-get 'pullRequestId pr))
              (open (lambda ()
                      (when (buffer-live-p editor)
                        (with-current-buffer editor (code-review-comment--close editor)))
                      (code-review-azdo--cache-safely
                        (code-review-azdo-db-put-pr
                         (code-review-azdo--repo-key (plist-get ctx :org) (plist-get ctx :project)
                                                     (plist-get ctx :repo))
                         pr))
                      (code-review-azdo--open (plist-get ctx :org) (plist-get ctx :project)
                                              (plist-get ctx :repo) id (plist-get ctx :dir))
                      (message "Created PR #%s: %s" id title))))
         (if (plist-get ctx :auto-complete)
             (code-review-azdo-new-pr--auto-complete ctx id strategy open)
           (funcall open))))
     ;; the editor stays open: nothing written is lost
     :else (lambda (msg) (message "Creating the PR failed: %s" msg)))))

(provide 'code-review-azdo-new-pr)
;;; code-review-azdo-new-pr.el ends here
