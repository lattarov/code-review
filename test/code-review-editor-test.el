;;; code-review-editor-test.el --- Specs of the comment editor -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(require 'code-review-test-util)

(describe "Edit buffers"
  :var (review)
  (before-each
    (delete-other-windows)
    (setq review (get-buffer-create "*code-review-edit-test*"))
    (switch-to-buffer review)
    (split-window-below)
    (code-review-comment-reset-global-vars)
    (setq code-review-comment--window-config nil))
  (after-each
    (code-review-comment-reset-global-vars)
    (kill-buffer review)
    (delete-other-windows))

  (it "take the whole frame and restore the layout when closed"
    (let ((edit (get-buffer-create code-review-comment-buffer-name))
          (frame (selected-frame)))
      (code-review-comment--display edit)
      (expect (window-buffer (selected-window)) :to-be edit)
      (expect (length (window-list)) :to-equal 1)
      (code-review-comment--close edit)
      (expect (buffer-live-p edit) :to-be nil)
      (expect (frame-live-p frame) :to-be-truthy)
      (expect (length (window-list)) :to-equal 2)
      (expect (window-buffer (selected-window)) :to-be review)))

  (it "never deletes the frame, even with a single window"
    (delete-other-windows)
    (let ((edit (get-buffer-create code-review-comment-buffer-name))
          (frame (selected-frame)))
      (spy-on 'delete-frame)
      (code-review-comment--display edit)
      (code-review-comment--close edit)
      (expect 'delete-frame :not :to-have-been-called)
      (expect (frame-live-p frame) :to-be-truthy)
      (expect (window-buffer (selected-window)) :to-be review)))

  (it "ignore popup rules that would shrink the buffer"
    (let ((display-buffer-alist
           '(("\\*Code Review" (display-buffer-in-side-window) (side . bottom) (window-height . 5)))))
      (code-review-comment--display (get-buffer-create code-review-comment-buffer-name))
      (expect (length (window-list)) :to-equal 1)
      (code-review-comment--close)))

  (it "edit the description full frame and send it with C-c C-c"
    (let ((pr (code-review-github-repo :owner "o" :repo "r" :number "1"))
          sent)
      (code-review-db--pullreq-create pr)
      (oset pr raw-infos '((bodyText . "old")))
      (code-review-db-update pr)
      (spy-on 'code-review-send-description
              :and-call-fake (lambda (p _cb) (setq sent (alist-get 'bodyText (oref p raw-infos)))))
      (with-current-buffer review (code-review-set-description))
      ;; like the command loop: the selected window's buffer is current
      (set-buffer (window-buffer (selected-window)))
      (expect (buffer-name) :to-equal code-review-comment-buffer-name)
      ;; `format-mode-line' needs a display; evaluate the :eval form instead
      (expect (car header-line-format) :to-be :eval)
      (expect (length (window-list)) :to-equal 1)
      (expect (eval (cadr header-line-format) t) :to-match "C-c C-c update the PR description")
      (expect (eval (cadr header-line-format) t) :to-match "C-c C-k cancel")
      (erase-buffer)
      (insert "new description")
      (spy-on 'delete-frame)
      (code-review-comment-commit)
      (expect sent :to-equal "new description")
      (expect 'delete-frame :not :to-have-been-called)
      (expect (length (window-list)) :to-equal 2)
      (expect (get-buffer code-review-comment-buffer-name) :to-be nil)))

  (it "forget a single-comment flag left behind by an editor closed otherwise"
    (let ((code-review-comment-single-comment? t))
      (code-review-comment--display (get-buffer-create code-review-comment-buffer-name))
      (expect code-review-comment-single-comment? :to-be nil)
      (code-review-comment--close)))

  (it "cancel restores the layout"
    (let ((pr (code-review-github-repo :owner "o" :repo "r" :number "1")))
      (code-review-db--pullreq-create pr)
      (oset pr title "t")
      (code-review-db-update pr)
      (with-current-buffer review (code-review-set-title))
      (set-buffer (window-buffer (selected-window)))
      (expect (eval (cadr header-line-format) t) :to-match "update the PR title")
      (code-review-comment-quit)
      (expect (length (window-list)) :to-equal 2)
      (expect (window-buffer (selected-window)) :to-be review))))

(defun code-review-editor-test--goto (regexp)
  "Go to the first match of REGEXP in the current buffer."
  (goto-char (point-min))
  (re-search-forward regexp))

(describe "The commented diff lines"
  (before-each
    (delete-other-windows)
    (let ((code-review-new-buffer-window-strategy #'switch-to-buffer))
      (code-review-test-render)))
  (after-each
    (code-review-comment-reset-global-vars)
    (code-review-test-clean-up))
  (it "are those around the line at point"
    (with-current-buffer code-review-buffer-name
      (code-review-editor-test--goto "^-two")
      (let ((ctx (code-review-comment--diff-context)))
        (expect (plist-get ctx :path) :to-equal "src/a.c")
        (expect (plist-get ctx :lines) :to-equal '(" one" "-two" "+TWO" " three"))
        (expect (plist-get ctx :target) :to-be 1))))
  (it "are those of the commented line on a comment"
    (with-current-buffer code-review-buffer-name
      (code-review-editor-test--goto "Reviewed by @bob")
      (let ((ctx (code-review-comment--diff-context)))
        (expect (plist-get ctx :path) :to-equal "src/a.c")
        (expect (nth (plist-get ctx :target) (plist-get ctx :lines)) :to-equal "+TWO"))))
  (it "are missing outside of the diff"
    (with-current-buffer code-review-buffer-name
      (goto-char (point-min))
      (expect (code-review-comment--diff-context) :to-be nil)))
  (it "show above the editor"
    (let ((review (get-buffer code-review-buffer-name)))
      (split-window-right)
      (set-buffer review)
      (code-review-editor-test--goto "^\\+ten and")
      (code-review-comment-add-or-edit)
      (set-buffer (window-buffer (selected-window)))
      (expect (buffer-name) :to-equal code-review-comment-buffer-name)
      (expect (eval (cadr header-line-format) t) :to-match "C-c C-c add the comment to your review")
      (let ((ctx-window (seq-find (lambda (w) (equal (buffer-name (window-buffer w))
                                                     code-review-comment--context-buffer-name))
                                  (window-list))))
        (expect (length (window-list)) :to-equal 2)
        (expect ctx-window :to-be-truthy)
        (expect (window-dedicated-p ctx-window) :to-be-truthy)
        (expect (with-current-buffer (window-buffer ctx-window) (buffer-string))
                :to-equal "   ten\n> +ten and a half\n   eleven")
        (expect (with-current-buffer (window-buffer ctx-window) header-line-format)
                :to-match "src/a.c"))
      (code-review-comment-quit)
      (expect (get-buffer code-review-comment--context-buffer-name) :to-be nil)
      (expect (length (window-list)) :to-equal 2)
      (expect (window-buffer (selected-window)) :to-be review)))
  (it "do not carry over to the next editor"
    (with-current-buffer code-review-buffer-name
      (code-review-editor-test--goto "^\\+TWO")
      ;; a handler that opens no editor
      (spy-on 'code-review-comment-handler-add-or-edit)
      (code-review-comment-add-or-edit)
      (expect code-review-comment--pending-context :to-be nil))))

(describe "With code-review-comment-send-immediately"
  :var (sent)
  (before-each
    (setq sent nil)
    (delete-other-windows)
    (let ((code-review-new-buffer-window-strategy #'switch-to-buffer))
      (code-review-test-render))
    (spy-on 'code-review-utils--git-get-user :and-return-value "me")
    (spy-on 'code-review-new-code-comment
            :and-call-fake (lambda (_pr obj _cb) (setq sent obj)))
    (spy-on 'code-review-send-replies
            :and-call-fake (lambda (obj _cb) (setq sent obj)))
    (spy-on 'code-review-db--pullreq-raw-comments-update)
    (spy-on 'code-review-db-delete-raw-comment)
    (spy-on 'code-review--build-buffer))
  (after-each
    (code-review-comment-reset-global-vars)
    (code-review-test-clean-up))

  (cl-flet ((comment-at (regexp text &optional later)
              ;; Comment the line matching REGEXP; return the key hints.
              (let ((code-review-comment-send-immediately (not later)))
                (with-current-buffer code-review-buffer-name
                  (code-review-editor-test--goto regexp)
                  (code-review-comment-add-or-edit))
                (set-buffer (window-buffer (selected-window)))
                (prog1 (eval (cadr header-line-format) t)
                  (erase-buffer)
                  (insert text)
                  (code-review-comment-commit)))))
    (it "posts a diff comment on C-c C-c"
      (expect (comment-at "^\\+TWO" "now please") :to-match "C-c C-c post the comment now")
      (expect 'code-review-new-code-comment :to-have-been-called)
      (expect (oref sent msg) :to-equal "now please")
      (expect (oref sent path) :to-equal "src/a.c")
      (expect (oref sent line-type) :to-equal "ADDED"))
    (it "posts a reply on C-c C-c, pending until it is posted"
      (expect (comment-at "Reviewed by @bob" "agreed") :to-match "post the comment now")
      (expect 'code-review-send-replies :to-have-been-called)
      (expect 'code-review-db--pullreq-raw-comments-update :to-have-been-called)
      (expect 'code-review-db-delete-raw-comment :not :to-have-been-called)
      (expect (code-review-submit-github-replies-p sent) :to-be-truthy)
      (let ((reply (car (oref sent replies))))
        (expect (oref reply reply-to-id) :to-equal 9)
        (expect (oref reply body) :to-equal "agreed")
        (funcall (nth 1 (spy-calls-args-for 'code-review-send-replies 0)))
        (expect 'code-review-db-delete-raw-comment
                :to-have-been-called-with (oref reply internal-id))))
    (it "keeps comments local when off"
      (expect (comment-at "^\\+TWO" "later" t) :to-match "add the comment to your review")
      (expect 'code-review-new-code-comment :not :to-have-been-called)
      (expect 'code-review-db--pullreq-raw-comments-update :to-have-been-called))))

(provide 'code-review-editor-test)
;;; code-review-editor-test.el ends here
