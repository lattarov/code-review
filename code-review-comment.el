;;; code-review-comment.el --- Manage comments -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2021 Wanderson Ferreira
;;
;; Author: Wanderson Ferreira <https://github.com/wandersoncferreira>
;; Maintainer: Wanderson Ferreira <wand@hey.com>
;; Version: 0.0.7
;; Homepage: https://github.com/wandersoncferreira/code-review
;;
;; This file is not part of GNU Emacs.
;;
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
;;  This library implements support functions to manage code review comments.
;;
;;; Code:

(require 'cl-lib)
(require 'map)
(require 'code-review-section)
(require 'code-review-utils)
(require 'markdown-mode)

(defcustom code-review-comment-buffer-name "*Code Review Comment*"
  "Name of comment buffer."
  :group 'code-review
  :type 'string)

(defcustom code-review-comment-buffer-msg ";;; Type C-c C-c to include your comment locally\n;;; After that check the transient menu (press r) to see possible actions"
  "Helper text on top of comment buffer."
  :group 'code-review
  :type 'string)

(defcustom code-review-comment-feedback-msg ";;; Leave a comment here."
  "Default text to feedback slot."
  :group 'code-review
  :type 'string)

(defcustom code-review-comment-single-comment-msg ";;; Equivalent to add a simple comment to the PR without a review."
  "Default text to single comment section e.g. conversation."
  :group 'code-review
  :type 'string)

(defcustom code-review-comment-suggestion-msg ";;; Type C-c C-c to include your comment locally\n;;; Type C-c C-k to abort"
  "Default text to suggestion code in comment buffer."
  :group 'code-review
  :type 'string)

;;; internal vars

(defvar code-review-comment-cursor-pos nil
  "Variable to hold the cursor position where the comment will be added.
For internal usage only.")

(defvar code-review-comment-feedback? nil
  "Differentiate between a regular comment from the main feedback comment.
For internal usage only.")

(defvar code-review-comment-title? nil
  "Are you writing a title?.
For internal usage only.")

(defvar code-review-promote-comment-to-issue? nil
  "Are you promoting a comment to a new issue?.
For internal usage only.")

(defvar code-review-comment-description? nil
  "Are you writing a description?.
For internal usage only.")

(defvar code-review-comment-single-comment? nil
  "Include a single new comment to the PR without a Review.
For internal usage only.")

(defvar code-review-comment-uncommitted nil
  "Hold uncommitted comment.
For internal usage only.")

(defvar code-review-comment-commit-buffer? nil
  "Toggle if we are at the commit review buffer.
For internal usage only.")

(defvar code-review-comment-send? nil
  "Toggle if we should send the local comment immediately.
For internal usage only.")

(defvar code-review-comment-suggestion? nil
  "Are you writing a code suggestion?.
For internal usage only.")

(declare-function code-review--replies-object "code-review-actions" (pr))
(declare-function code-review-submit-reply "code-review-actions" (&rest slots))

;; remove free variable warnings
(defvar code-review-comment-buffer-name)
(defvar code-review-commit-buffer-name)
(defvar code-review-buffer-name)

;;; general functons

(defun code-review-comment-reset-global-vars ()
  "Reset all stateful vars."
  (setq code-review-comment-cursor-pos nil
        code-review-comment-feedback? nil
        code-review-comment-title? nil
        code-review-promote-comment-to-issue? nil
        code-review-comment-description? nil
        code-review-comment-uncommitted nil
        code-review-comment-commit-buffer? nil
        code-review-comment-single-comment? nil
        code-review-comment-send? nil
        code-review-comment-suggestion? nil))

;;; Edit buffer display

(defvar code-review-comment--window-config nil
  "Window configuration to restore when the edit buffer is closed.")

(defcustom code-review-comment-send-immediately nil
  "Non-nil means committing a diff comment or a reply posts it at once.
Otherwise it is kept locally and sent with the review."
  :group 'code-review
  :type 'boolean)

(defcustom code-review-comment-context-lines '(8 . 3)
  "Diff lines shown above the edit buffer of a diff comment.
A cons (BEFORE . AFTER) of lines kept around the commented line."
  :group 'code-review
  :type '(cons (natnum :tag "Before") (natnum :tag "After")))

(defvar code-review-comment--context-buffer-name "*Code Review Context*"
  "Name of the read-only buffer showing the commented diff lines.")

(defvar code-review-comment--pending-context nil
  "Diff context for the next edit buffer, shown by `code-review-comment--display'.
See `code-review-comment--diff-context' for its form.")

(defvar code-review-comment--suggestion-lines nil
  "The lines a suggestion replaces, when it is on several lines.
A list of (BOL . TEXT) for each line of the new version, TEXT as in
the file (see `code-review-comment--file-text'), bound around
`code-review-comment-add-or-edit' with point on the last line.  Nil
for a suggestion on the line at point.")

(defun code-review-comment--enclosing-section (type &optional section)
  "Return the innermost section of TYPE containing SECTION or point."
  (let ((s (or section (magit-current-section))))
    (while (and s (not (eq (oref s type) type)))
      (setq s (oref s parent)))
    s))

(defun code-review-comment--hunk-target-bol (hunk)
  "Beginning of the diff line of HUNK at point.
On a comment inside HUNK, the diff line the comment is attached to.
Before the first diff line (on the @@ heading), a position before
the content of HUNK."
  (save-excursion
    (while (and (not (eq (magit-section-at) hunk))
                (> (point) (oref hunk content)))
      (forward-line -1))
    (pos-bol)))

(defun code-review-comment--hunk-lines (hunk)
  "Diff lines of HUNK, comments excluded, as (BOL TEXT OLD NEW).
OLD and NEW are the line numbers in the old and new file, nil on the
side a line does not exist or when HUNK has no ranges."
  (let ((old (and (slot-boundp hunk 'from-range) (car-safe (oref hunk from-range))))
        (new (and (slot-boundp hunk 'to-range) (car-safe (oref hunk to-range))))
        lines)
    (save-excursion
      (goto-char (oref hunk content))
      (while (< (point) (oref hunk end))
        (when (eq (magit-section-at) hunk)
          (let ((c (char-after)))
            (push (list (pos-bol)
                        (buffer-substring-no-properties (pos-bol) (pos-eol))
                        (and old (not (eq c ?+)) old)
                        (and new (not (eq c ?-)) new))
                  lines)
            (pcase c
              (?\s (when old (cl-incf old)) (when new (cl-incf new)))
              (?- (when old (cl-incf old)))
              (?+ (when new (cl-incf new))))))
        (forward-line)))
    (nreverse lines)))

(defun code-review-comment--diff-context ()
  "Return the diff lines around the line commented at point.
The value is a plist (:path PATH :lines LINES :first FIRST :target
INDEX), LINES being the hunk's diff lines (comments excluded) and INDEX
the position of the commented line in it.  Point may be on a diff line
or on a comment attached to one.  FIRST is the position of the first
line of a suggestion on several lines, ending at INDEX (see
`code-review-comment--suggestion-lines'), and INDEX otherwise.  Return
nil outside of a hunk."
  (when-let* ((hunk (code-review-comment--enclosing-section 'hunk))
              ((oref hunk content))
              (target (code-review-comment--hunk-target-bol hunk))
              (lines (code-review-comment--hunk-lines hunk))
              (index (cl-position target lines :key #'car)))
    (list :path (ignore-errors (alist-get 'path (oref hunk value)))
          :lines (mapcar #'cadr lines)
          :first (or (and code-review-comment--suggestion-lines
                          (cl-position (caar code-review-comment--suggestion-lines)
                                       lines :key #'car))
                     index)
          :target index)))

(defun code-review-comment--context-buffer (context)
  "Fill and return the context buffer for CONTEXT."
  (pcase-let* (((map :path :lines :first :target) context)
               (first (or first target))
               (`(,before . ,after) code-review-comment-context-lines)
               (from (max 0 (- first before)))
               (to (min (length lines) (+ target after 1)))
               (buffer (get-buffer-create code-review-comment--context-buffer-name)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (cl-loop for i from from below to
                 for line = (nth i lines)
                 for face = (pcase (and (> (length line) 0) (aref line 0))
                              (?+ 'magit-diff-added)
                              (?- 'magit-diff-removed)
                              (_ 'magit-diff-context))
                 for marked = (<= first i target)
                 do (insert (propertize (if marked "> " "  ")
                                        'face (if marked 'warning 'shadow))
                            (propertize line 'face (if marked
                                                       (pcase face
                                                         ('magit-diff-added 'magit-diff-added-highlight)
                                                         ('magit-diff-removed 'magit-diff-removed-highlight)
                                                         (_ 'magit-diff-context-highlight))
                                                     face))
                            "\n"))
        (when (> (buffer-size) 0) (delete-char -1)))
      (special-mode)
      (setq-local truncate-lines t)
      (setq header-line-format
            (concat (propertize "Commenting on " 'face 'shadow)
                    (propertize (or path "this diff") 'face 'magit-filename)
                    (propertize (if (< first target)
                                    "  (the lines marked >)"
                                  "  (the line marked >)")
                                'face 'shadow))))
    buffer))

(defun code-review-comment--display (buffer)
  "Show BUFFER alone in the selected frame.
The window layout is restored by `code-review-comment--close'.
`switch-to-buffer' bypasses `display-buffer-alist', so popup rules do
not shrink the buffer into a side window."
  ;; Only `code-review-submit-single-top-level-comment' sets it, once its
  ;; editor is open: a flag left by an editor closed some other way
  ;; than C-c C-k must not turn this comment into a single one.
  (setq code-review-comment-single-comment? nil)
  (unless (and code-review-comment--window-config
               (eq (get-buffer-window buffer) (selected-window)))
    (setq code-review-comment--window-config (current-window-configuration)))
  (when (window-minibuffer-p) (select-window (get-mru-window nil nil t)))
  ;; The editor works on the PR of the review buffer it was opened from.
  (let ((origin (window-buffer (selected-window))))
    (unless (eq origin (get-buffer buffer))
      (let ((id (buffer-local-value 'code-review-db--pullreq-id origin))
            (name (buffer-local-value 'code-review-buffer-name origin)))
        (with-current-buffer buffer
          (setq-local code-review-db--pullreq-id id
                      code-review-buffer-name name)))))
  (let ((context code-review-comment--pending-context))
    (setq code-review-comment--pending-context nil)
    (switch-to-buffer buffer)
    (delete-other-windows (get-buffer-window buffer))
    (when context
      (let* ((ctx (code-review-comment--context-buffer context))
             (height (max window-min-height
                          (min (+ 2 (with-current-buffer ctx (count-lines (point-min) (point-max))))
                               (/ (window-total-height) 3))))
             ;; A frame too small to split simply gets no context pane.
             (window (ignore-errors (split-window (selected-window) (- height) 'above))))
        (when window
          (set-window-buffer window ctx)
          (set-window-dedicated-p window t)
          (set-window-parameter window 'no-other-window t))))))

(defun code-review-comment--close (&optional buffer)
  "Kill BUFFER (default: the current one) and restore the window layout.
Never deletes a frame, so it is safe in an emacsclient frame."
  (let ((config code-review-comment--window-config)
        (review (with-current-buffer (or buffer (current-buffer))
                  code-review-buffer-name)))
    (setq code-review-comment--window-config nil
          code-review-comment--pending-context nil)
    (when-let* ((ctx (get-buffer code-review-comment--context-buffer-name)))
      (kill-buffer ctx))
    (when (buffer-live-p (or buffer (current-buffer)))
      (let ((kill-buffer-query-functions nil))
        (kill-buffer (or buffer (current-buffer)))))
    (when config
      (set-window-configuration config))
    (when (get-buffer review)
      (set-buffer review))))

(defun code-review-comment--action ()
  "Describe what committing the edit buffer does."
  (cond (code-review-comment-description? "update the PR description")
        (code-review-comment-title? "update the PR title")
        (code-review-comment-feedback? "save your review feedback")
        (code-review-promote-comment-to-issue? "create the issue")
        ((or code-review-comment-send? code-review-comment-single-comment?
             (and (code-review-local-comment-section-p code-review-comment-uncommitted)
                  (slot-boundp code-review-comment-uncommitted 'send?)
                  (oref code-review-comment-uncommitted send?))
             (and code-review-comment-send-immediately
                  (code-review-reply-comment-section-p code-review-comment-uncommitted)))
         "post the comment now")
        (t "add the comment to your review (sent when you submit it)")))

(defun code-review-comment--header-line ()
  "Header line listing the keys of `code-review-comment-mode'."
  (substitute-command-keys
   (concat "\\<code-review-comment-mode-map>"
           "\\[code-review-comment-commit] " (code-review-comment--action)
           "   \\[code-review-comment-quit] cancel"
           "   \\[code-review-input-mention-user-at-point] mention someone")))

;;; Comment C_UD

(defun code-review-comment-add (&optional msg)
  "Add comment.
Optionally define a MSG."
  (let ((buffer (get-buffer-create code-review-comment-buffer-name)))
    (with-current-buffer buffer
      (erase-buffer)
      (insert (if msg msg code-review-comment-buffer-msg))
      (insert ?\n)
      (code-review-comment--display buffer)
      (code-review-comment-mode))))

(defun code-review-comment-edit ()
  "Edit comment."
  (with-slots (value) (magit-current-section)
    (let ((buffer (get-buffer-create code-review-comment-buffer-name)))
      (with-current-buffer buffer
        (erase-buffer)
        (insert (oref value msg))
        (insert ?\n)
        (goto-char (point-min)))
      (code-review-comment--display buffer)
      (code-review-comment-mode))))

;;; handlers ADD or EDIT

(cl-defmethod code-review-comment-handler-add-or-edit ((obj code-review-code-comment-section))
  "Reply to comment OBJ."
  (let ((reply-comment (code-review-reply-comment-section
                        :state (oref obj state)
                        :author (oref obj author)
                        :path (oref obj path)
                        :position (oref obj position)
                        :diffHunk (oref obj diffHunk)
                        :id (oref obj id))))
    (setq code-review-comment-uncommitted reply-comment)
    (code-review-comment-add)))

(cl-defmethod code-review-comment-handler-add-or-edit ((obj code-review-local-comment-section))
  "Edit local comment in OBJ."
  (oset obj edit? t)
  (setq code-review-comment-uncommitted obj)
  (code-review-comment-edit))

(cl-defmethod code-review-comment-handler-add-or-edit ((obj code-review-title-section))
  "Change title in OBJ."
  (setq code-review-comment-uncommitted obj
        code-review-comment-title? t)
  (code-review-comment-add))

(defclass code-review-comment-promote-to-issue ()
  ((reference-link :initarg :reference-link)
   (author :initarg :author)
   (title :initarg :title)
   (body :initarg :body)
   (buffer-text :initform nil)))

(cl-defmethod code-review-comment-handler-add-or-edit ((obj code-review-comment-promote-to-issue))
  "Edit msg and title before promoting OBJ comment to new issue."
  (setq code-review-comment-uncommitted obj
        code-review-promote-comment-to-issue? t)
  (code-review-comment-add
   (format "<!-- Do not remove the Title and Body placeholders.  -->
<!-- You can add multi-line segments in the body section. -->\n\nTitle: %s\n\nBody:\n> %s"
           (oref obj title)
           (oref obj body))))

(defun code-review-comment--file-text (line)
  "Diff LINE as it is in the file.
Without its diff marker (+, - or space), nor the carriage return that
a file with CRLF line ends leaves at the end of each line."
  (string-remove-suffix "\r" (if (string-empty-p line) line (substring line 1))))

(defun code-review-comment--diff-position (head-pos)
  "Diff position of the line at point, in a file whose diff starts at HEAD-POS.
The lines of the comments drawn above it in the file are not counted."
  (let ((current-line (line-number-at-pos))
        (amount-loc 0))
    (save-excursion
      (while (and (not (looking-at
                        "Comment by\\|Reviewed by\\|Reply by\\|modified\\|new file\\|deleted"))
                  (not (equal (point) (point-min))))
        (forward-line -1))
      (when-let* ((section (magit-current-section)))
        (with-slots (type value) section
          (unless (equal type 'file)
            (setq amount-loc (or (oref value amount-loc) 0))))))
    (+ 1 (- current-line amount-loc head-pos))))

(defun code-review-comment--region-lines (beg end)
  "Lines of the new version between BEG and END, in one hunk of the diff.
A list of (BOL . TEXT), see `code-review-comment--suggestion-lines'.
Removed lines and comments are left out: a suggestion replaces lines of
the new version.  END at the beginning of a line, as a region of whole
lines ends, leaves that line out."
  (let* ((last (if (and (> end beg) (save-excursion (goto-char end) (bolp)))
                   (1- end)
                 end))
         (hunk (save-excursion
                 (goto-char beg)
                 (code-review-comment--enclosing-section 'hunk)))
         (from (save-excursion (goto-char beg) (pos-bol)))
         (to (save-excursion (goto-char last) (pos-bol))))
    (unless (and hunk
                 (eq hunk (save-excursion
                            (goto-char last)
                            (code-review-comment--enclosing-section 'hunk))))
      (user-error "Select lines of a single hunk of the diff"))
    (or (cl-loop for (bol text) in (code-review-comment--hunk-lines hunk)
                 when (and (<= from bol to)
                           (or (string-empty-p text)
                               (memq (aref text 0) '(?\s ?+))))
                 collect (cons bol (code-review-comment--file-text text)))
        (user-error "Select lines of the new version: a suggestion replaces them"))))

(cl-defmethod code-review-comment-handler-add-or-edit (obj)
  "Add a comment in the OBJ."
  ;;; only hunks allowed here
  (with-slots (type) (magit-current-section)
    (if (not (equal type 'hunk))
        (message "You can't add text over unspecified region.")
      (let* ((line (buffer-substring-no-properties
                    (line-beginning-position)
                    (line-end-position)))
             (line-type (cond
                         ((string-prefix-p "-" line)
                          "REMOVED")
                         ((string-prefix-p "+" line)
                          "ADDED")
                         (t
                          "UNCHANGED")))
             (head-pos (a-get obj 'head-pos))
             (range (and code-review-comment-suggestion?
                         code-review-comment--suggestion-lines))
             (suggestion
              (format "%s\n\n```suggestion\n%s\n```\n"
                      code-review-comment-suggestion-msg
                      (if range
                          (mapconcat #'cdr range "\n")
                        (code-review-comment--file-text line))))
             (local-comment (code-review-local-comment-section
                             :state "LOCAL COMMENT"
                             :author (code-review-utils--git-get-user)
                             :path (a-get obj 'path)
                             :position (code-review-comment--diff-position head-pos)
                             :start-position (when range
                                               (save-excursion
                                                 (goto-char (caar range))
                                                 (code-review-comment--diff-position head-pos)))
                             :line-type line-type
                             :send? (or code-review-comment-send?
                                        code-review-comment-send-immediately))))
        (setq code-review-comment-uncommitted local-comment)
        (if code-review-comment-suggestion?
            (progn
              (code-review-comment-add suggestion)
              (with-current-buffer (get-buffer code-review-comment-buffer-name)
                ;; on the first line suggested
                (goto-char (point-max))
                (when (re-search-backward "^```suggestion\n" nil t)
                  (forward-line))))
          (code-review-comment-add))))))


;;;###autoload
(defun code-review-comment-add-or-edit (&optional suggestion-code?)
  "Add or edit comment depending on context.
Inform if a SUGGESTION-CODE? is being proposed."
  (interactive)
  (let ((section (magit-current-section)))
    (with-current-buffer (get-buffer code-review-buffer-name)
      (setq code-review-comment-cursor-pos (point)
            code-review-comment-suggestion? suggestion-code?)
      ;; Bound, not set: a handler that opens no editor must not leave it
      ;; behind for the next one.
      (let ((code-review-comment--pending-context (code-review-comment--diff-context)))
        (with-slots (value) section
          (if (code-review-reactions-section-p section)
              (code-review-reactions-reaction-at-point)
            (code-review-comment-handler-add-or-edit value)))))))

;;; handlers COMMIT

(cl-defmethod code-review-comment-handler-commit ((obj code-review-reply-comment-section) default-buff-msg)
  "Commit the reply OBJ and clean the DEFAULT-BUFF-MSG from the text if any."
  (let* ((reply-pos (- (+ (oref obj position)
                          (length (split-string (oref obj msg) "\n")))
                       2))
         (clean-msg (code-review-utils--comment-clean-msg
                     (oref obj msg)
                     default-buff-msg))
         (internal-id (uuidgen-4))
         (raw-comment `((author (login . ,(oref obj author)))
                        (state . ,(oref obj state))
                        (comments (nodes ((internal-id . ,internal-id)
                                          (bodyText . ,clean-msg)
                                          (path . ,(oref obj path))
                                          (position . ,reply-pos)
                                          (databaseId . ,(oref obj id))
                                          (diffHunk . ,(oref obj diffHunk))
                                          (outdated)
                                          (local?)
                                          (reply? . t)))))))
    ;; Saved as pending first, even when sent at once: if the post
    ;; fails, the reply stays in the review instead of being lost.
    (code-review-db--pullreq-raw-comments-update raw-comment)
    (code-review--build-buffer)
    (when code-review-comment-send-immediately
      (let* ((pr (code-review-db-get-pullreq))
             (replies (code-review--replies-object pr)))
        (oset replies replies
              (list (code-review-submit-reply :reply-to-id (oref obj id)
                                              :body clean-msg
                                              :internal-id internal-id)))
        (code-review-send-replies
         replies
         (lambda (&rest _)
           (code-review-db-delete-raw-comment internal-id)
           (let ((code-review-section-full-refresh? t))
             (code-review--build-buffer code-review-buffer-name nil "Reply posted"))))))
    (setq code-review-comment-uncommitted nil)))

(cl-defmethod code-review-comment-handler-commit ((obj code-review-local-comment-section) default-buff-msg)
  "Commit the local comment OBJ and clean the DEFAULT-BUFF-MSG from the text if any."
  (let* ((buff-name (if code-review-comment-commit-buffer?
                        code-review-commit-buffer-name
                      code-review-buffer-name))
         (clean-msg (code-review-utils--comment-clean-msg
                     (oref obj msg)
                     default-buff-msg))
         (internal-id (uuidgen-4))
         (raw-comment `((author (login . ,(oref obj author)))
                        (state . ,(oref obj state))
                        (comments (nodes ((internal-id . ,internal-id)
                                          (bodyText . ,clean-msg)
                                          (path . ,(oref obj path))
                                          (position . ,(oref obj position))
                                          (databaseId)
                                          (diffHunk)
                                          (outdated)
                                          (reply?)
                                          (line-type . ,(oref obj line-type))
                                          (start-position . ,(oref obj start-position))
                                          (local? . t)))))))

    (when (oref obj edit?)
      ;;; delete old comment from raw
      (code-review-db-delete-raw-comment (oref obj internalId)))

    ;; Saved as pending first, even when sent at once: if the post
    ;; fails, the comment stays in the review instead of being lost.
    (code-review-db--pullreq-raw-comments-update raw-comment)
    (code-review--build-buffer buff-name)
    (when (oref obj send?)
      (oset obj msg clean-msg)
      (code-review-new-code-comment
       (code-review-db-get-pullreq)
       obj
       (lambda (&rest _)
         (code-review-db-delete-raw-comment internal-id)
         (let ((code-review-section-full-refresh? t))
           (code-review--build-buffer buff-name)))))))

(cl-defmethod code-review-comment-handler-commit ((obj code-review-comment-promote-to-issue) _default-buff-msg)
  "Commit the promotion of comment OBJ to new issue and clean the DEFAULT-BUFF-MSG from the text if any."
  (save-match-data
    (let ((text (oref obj buffer-text))
          (regex (rx "Title:"
                     (group-n 1 (* any) "\n")
                     (one-or-more "\n")
                     "Body:"
                     (group-n 2 (zero-or-more anything))))
          (title)
          (body))
      (and (string-match regex text)
           (setq title (match-string 1 text))
           (setq body (match-string 2 text)))
      (let* ((pr (code-review-db-get-pullreq))
             (body (concat (string-trim body)
                           "\n\n"
                           (format "_Originally posted by @%s in %s_"
                                   (oref obj author)
                                   (oref obj reference-link)))))
        (setq code-review-promote-comment-to-issue? nil)
        (code-review-new-issue
         pr body title
         (lambda (&rest _) (message "New issue created.")))))))

;;;###autoload
(defun code-review-comment-commit ()
  "Commit comment."
  (interactive)
  (unwind-protect
      (let* ((buffer (get-buffer code-review-comment-buffer-name))
             (comment-text (string-trim
                            (with-current-buffer buffer
                              (save-excursion
                                (buffer-substring-no-properties (point-min) (point-max))))))
             (pr (code-review-db-get-pullreq)))

        ;; Checked while the editor still holds the text, and the text
        ;; kept in the kill ring: once it is closed, a failed update would
        ;; lose what was written.
        (when code-review-comment-description?
          (code-review-check-description pr comment-text))
        (when (or code-review-comment-description? code-review-comment-title?)
          (kill-new comment-text))

        (code-review-comment--close buffer)

        (cond

         (code-review-comment-description?
          (oset pr raw-infos (-> (oref pr raw-infos)
                                 (a-assoc 'bodyText comment-text)
                                 (a-assoc 'bodyHTML nil)))
          (code-review-send-description
           pr
           (lambda ()
             (code-review-db-update pr)
             (code-review--build-buffer)
             (code-review-comment-reset-global-vars))))

         (code-review-comment-title?
          (oset pr title comment-text)
          (code-review-send-title
           pr
           (lambda ()
             (code-review-db-update pr)
             (code-review--build-buffer)
             (code-review-comment-reset-global-vars))))

         (code-review-comment-feedback?
          (let ((msg
                 (code-review-utils--comment-clean-msg
                  comment-text
                  code-review-comment-feedback-msg)))
            (code-review-db--pullreq-feedback-update msg)
            (code-review--build-buffer)
            (code-review-comment-reset-global-vars)))

         (code-review-promote-comment-to-issue?
          (progn
            (oset code-review-comment-uncommitted buffer-text comment-text)
            (code-review-comment-handler-commit
             code-review-comment-uncommitted
             code-review-comment-buffer-msg)
            (code-review-comment-reset-global-vars)))

         (code-review-comment-send?
          (progn
            (oset code-review-comment-uncommitted msg comment-text)
            (code-review-comment-handler-commit
             code-review-comment-uncommitted
             code-review-comment-single-comment-msg)
            (code-review-comment-reset-global-vars)))

         (code-review-comment-single-comment?
          (let ((msg
                 (code-review-utils--comment-clean-msg
                  comment-text
                  code-review-comment-single-comment-msg))
                (callback (lambda (&rest _)
                            (let ((code-review-section-full-refresh? t))
                              (code-review--build-buffer)
                              (code-review-comment-reset-global-vars)))))
            (code-review-new-issue-comment pr msg callback)
            ;; now, not only on success: a failed post must not turn the
            ;; next comment into a single comment
            (setq code-review-comment-single-comment? nil)))
         (t
          (progn
            (oset code-review-comment-uncommitted msg comment-text)
            (code-review-comment-handler-commit
             code-review-comment-uncommitted
             (if code-review-comment-suggestion?
                 code-review-comment-suggestion-msg
               code-review-comment-buffer-msg))
            (code-review-comment-reset-global-vars)))))))

;;; Edit a comment that was already posted

(defvar-local code-review-comment--remote-edit nil
  "Plist (:pr PR :id ID :buffer REVIEW-BUFFER) of the posted comment being edited.")

(defvar-keymap code-review-comment-remote-edit-mode-map
  :doc "Keymap of `code-review-comment-remote-edit-mode'."
  "C-c C-c" #'code-review-comment-remote-edit-commit
  "C-c C-k" #'code-review-comment-remote-edit-abort)

(define-minor-mode code-review-comment-remote-edit-mode
  "Minor mode to edit a comment already posted to the forge.
\\<code-review-comment-remote-edit-mode-map>\
Send with \\[code-review-comment-remote-edit-commit], abort with \
\\[code-review-comment-remote-edit-abort]."
  :lighter " CR-Edit")

;;;###autoload
(defun code-review-comment-edit-remote ()
  "Edit the posted comment at point and send the new text to the forge."
  (interactive)
  (let* ((section (magit-current-section))
         (value (and section (oref section value)))
         (id (and (eieio-object-p value) (slot-exists-p value 'id)
                  (slot-boundp value 'id) (oref value id)))
         (pr (code-review-db-get-pullreq)))
    (unless id
      (user-error "No posted comment at point"))
    (let ((body (code-review-comment-raw-body pr id))
          (review-buffer (current-buffer))
          (buffer (get-buffer-create "*Code Review Edit Comment*")))
      (setq code-review-comment-cursor-pos (point))
      (with-current-buffer buffer
        (erase-buffer)
        (insert body)
        (goto-char (point-min))
        (gfm-mode)
        (code-review-comment-remote-edit-mode)
        (setq code-review-comment--remote-edit
              (list :pr pr :id id :buffer review-buffer))
        (setq header-line-format
              (substitute-command-keys
               "\\<code-review-comment-remote-edit-mode-map>\\[code-review-comment-remote-edit-commit] update the posted comment   \\[code-review-comment-remote-edit-abort] cancel")))
      (code-review-comment--display buffer))))

(defun code-review-comment-remote-edit-abort ()
  "Abort editing a posted comment."
  (interactive)
  (code-review-comment--close))

(defun code-review-comment-remote-edit-commit ()
  "Send the edited comment to the forge."
  (interactive)
  (let ((state code-review-comment--remote-edit)
        (body (string-trim (buffer-substring-no-properties (point-min) (point-max)))))
    (when (string-empty-p body)
      (user-error "Empty comment; use C-c C-k to abort"))
    ;; the editor is closed before the request: keep the text in case
    ;; the update fails
    (kill-new body)
    (message "Updating the comment (your text is also in the kill ring)...")
    (code-review-comment--close)
    (code-review-update-comment
     (plist-get state :pr) (plist-get state :id) body
     (lambda (&rest _)
       (let ((code-review-section-full-refresh? t))
         (code-review--build-buffer code-review-buffer-name nil "Comment updated"))))))

;;; ----

;;;###autoload
(defun code-review-input-mention-user-at-point ()
  "Insert @USERNAME at current point to mention an user."
  (interactive)
  (let* ((pr (code-review-db-get-pullreq))
         (users (code-review-get-assignable-users pr))
         (user (completing-read
                "Mention user: "
                (-map
                 (lambda (it)
                   (a-get it 'login))
                 users)
                nil 'require-match)))
    (insert (code-review-mention-string
             pr (seq-find (lambda (u) (equal (a-get u 'login) user)) users))
            " ")))

;;;###autoload
(defun code-review-comment-quit ()
  "Quit the comment window."
  (interactive)
  (code-review-comment--close)
  (when-let* ((review (get-buffer code-review-buffer-name)))
    (with-current-buffer review
      (when code-review-comment-cursor-pos
        (goto-char code-review-comment-cursor-pos))))
  (code-review-comment-reset-global-vars))

(defvar code-review-comment-mode-map
  (let ((map (copy-keymap markdown-mode-map)))
    (define-key map (kbd "C-c C-c") 'code-review-comment-commit)
    (define-key map (kbd "C-c C-k") 'code-review-comment-quit)
    (define-key map (kbd "C-c @") 'code-review-input-mention-user-at-point)
    (set-keymap-parent map markdown-mode-map)
    map))

(defvar-local code-review-comment--mention-keyword nil
  "The font-lock keyword of `code-review-comment-show-mentions', or nil.")

(defun code-review-comment--mention-face (name-function)
  "Face and display of the mention just matched, named by NAME-FUNCTION."
  (let* ((id (match-string-no-properties 1))
         (name (funcall name-function id)))
    (if name
        `(face code-review-mention-face display ,(format "@%s <%s>" name id))
      'code-review-mention-face)))

(defun code-review-comment-show-mentions (regexp name-function)
  "Show the mentions matching REGEXP in the current buffer as @NAME <ID>.
Only shown so: the text, which notifies the person, is kept.  ID is
group 1 of REGEXP, and NAME-FUNCTION returns the name of the person
with that ID, or nil to show the mention as it is."
  (when code-review-comment--mention-keyword
    (font-lock-remove-keywords nil (list code-review-comment--mention-keyword)))
  (setq code-review-comment--mention-keyword
        `(,regexp (0 (code-review-comment--mention-face ',name-function) t)))
  ;; markdown-mode lets font-lock manage `display', so the name goes
  ;; away with the mention
  (font-lock-add-keywords nil (list code-review-comment--mention-keyword) 'append)
  (font-lock-flush))

(define-derived-mode code-review-comment-mode markdown-mode "Code Review Comment"
  "Edit a comment, the review feedback, or the PR title or description.
\\<code-review-comment-mode-map>\\[code-review-comment-commit] sends, \\[code-review-comment-quit] cancels.

\\{code-review-comment-mode-map}"
  (setq-local header-line-format '(:eval (code-review-comment--header-line)))
  (when-let* ((pr (and code-review-db--pullreq-id (code-review-db-get-pullreq)))
              (mentions (code-review-mention-names pr)))
    (code-review-comment-show-mentions (car mentions) (cdr mentions))))

(provide 'code-review-comment)
;;; code-review-comment.el ends here
