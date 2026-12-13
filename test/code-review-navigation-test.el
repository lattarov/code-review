;;; code-review-navigation-test.el --- Specs of moving around a review -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(require 'code-review-test-util)

(describe "Review buffer window"
  (after-each (delete-other-windows))
  (it "takes the whole frame and quitting restores the layout"
    (delete-other-windows)
    (let ((a (get-buffer-create "*cr-a*")) (b (get-buffer-create "*cr-b*"))
          (review (get-buffer-create "*cr-review*"))
          (display-buffer-alist '(("\\*cr-review" (display-buffer-in-side-window) (side . bottom)))))
      (switch-to-buffer a)
      (set-window-buffer (split-window-right) b)
      (code-review-display-buffer-full-frame review)
      (expect (length (window-list)) :to-equal 1)
      (expect (window-buffer (selected-window)) :to-be review)
      ;; a reload while shown does not forget the layout to restore
      (code-review-display-buffer-full-frame review)
      (with-current-buffer review
        (code-review-mode)
        (expect (key-binding [remap magit-mode-bury-buffer]) :to-be 'code-review-quit)
        (expect (key-binding [remap quit-window]) :to-be 'code-review-quit)
        (code-review-quit))
      (expect (mapcar #'window-buffer (window-list)) :to-have-same-items-as (list a b))
      (mapc #'kill-buffer (list a b review)))))

(defun code-review-navigation-test--line ()
  "The line at point."
  (buffer-substring-no-properties (pos-bol) (pos-eol)))

(describe "Review buffers"
  (before-each
    (let ((code-review-new-buffer-window-strategy #'switch-to-buffer))
      (code-review-test-render)))
  (after-each (code-review-test-clean-up))
  (it "bind magit's keys to their review equivalents"
    (with-current-buffer code-review-buffer-name
      (expect (key-binding "?") :to-be 'code-review-dispatch)
      (expect (key-binding "j") :to-be 'code-review-jump)
      (expect (key-binding "E") :to-be 'code-review-ediff-dwim)
      (expect (key-binding "e") :to-be 'code-review-ediff-dwim)
      (dolist (cmd '(magit-dispatch magit-status-jump magit-ediff magit-refresh))
        (expect (command-remapping cmd) :not :to-be nil))
      (expect (command-remapping 'magit-jump-to-diffstat-or-diff) :to-be 'code-review-jump-to-files)
      (dolist (cmd '(magit-push magit-reset-quickly magit-reset magit-revert magit-delete-thing))
        (expect (command-remapping cmd) :to-be 'code-review-not-here))))
  (it "refuse magit's repository commands"
    (expect (code-review-not-here) :to-throw 'user-error))
  (it "jump to their sections like magit-status-jump"
    (with-current-buffer code-review-buffer-name
      (dolist (case '((code-review-jump-to-commits . "Commits")
                      (code-review-jump-to-description . "Description")
                      (code-review-jump-to-feedback . "Your Review Feedback")
                      (code-review-jump-to-conversation . "Conversation")
                      (code-review-jump-to-files . "Files changed")))
        (goto-char (point-max))
        (funcall (car case))
        (expect (code-review-navigation-test--line)
                :to-match (concat "^" (regexp-quote (cdr case)))))))
  (it "say when a section is missing"
    (with-temp-buffer
      (code-review-mode)
      (let ((inhibit-read-only t))
        (magit-insert-section (code-review-test-root) (insert "x\n")))
      (expect (code-review-jump-to-commits) :to-throw 'user-error '("No Commits section")))))

(provide 'code-review-navigation-test)
;;; code-review-navigation-test.el ends here
