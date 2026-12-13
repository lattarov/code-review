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

(provide 'code-review-editor-test)
;;; code-review-editor-test.el ends here
