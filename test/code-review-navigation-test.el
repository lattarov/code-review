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
  (it "comment on RET in the diff, even when evil-collection makes it visit the file"
    (let ((evil-collection-ret (lookup-key magit-hunk-section-map (kbd "RET"))))
      (unwind-protect
          (progn
            ;; what `evil-collection-magit-adjust-section-bindings' does
            (define-key magit-hunk-section-map (kbd "RET") 'magit-diff-visit-worktree-file)
            (define-key magit-hunk-section-map (kbd "S-<return>") 'magit-diff-visit-file)
            (with-current-buffer code-review-buffer-name
              (dolist (line '("^@@ -1,3" "^ one" "^-two" "^\\+TWO"))
                (goto-char (point-min))
                (re-search-forward line)
                (expect (key-binding (kbd "RET")) :to-be 'code-review-comment-add-or-edit))
              ;; the rest of magit's hunk keys still work, remapped as usual
              (expect (key-binding (kbd "S-<return>")) :to-be 'code-review-visit-file)))
        (define-key magit-hunk-section-map (kbd "RET") evil-collection-ret)
        (define-key magit-hunk-section-map (kbd "S-<return>") nil))))
  (it "comment on RET where evil's normal state moves a line down"
    (with-current-buffer code-review-buffer-name
      (expect (command-remapping 'evil-ret) :to-be 'code-review-comment-add-or-edit)))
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

(describe "Folding"
  (before-each
    (let ((code-review-new-buffer-window-strategy #'switch-to-buffer))
      (code-review-test-render)))
  (after-each (code-review-test-clean-up))
  (it "closes everything to an outline and opens it all again"
    (with-current-buffer code-review-buffer-name
      (goto-char (point-min))
      (re-search-forward "^\\+TWO")
      (code-review-fold-close-all)
      (let ((units (code-review--fold-units)))
        (expect (mapcar (lambda (s) (oref s type)) units)
                :to-contain 'code-review-description-section)
        (expect (seq-count (lambda (s) (eq (oref s type) 'file)) units) :to-equal 2)
        (expect (seq-every-p (lambda (s) (oref s hidden)) units) :to-be-truthy))
      ;; point moved to the heading of the folded file it was in
      (expect (code-review-navigation-test--line) :to-match "src/a.c")
      (code-review-fold-open-all)
      (let (hidden)
        (magit-map-sections (lambda (s) (when (oref s hidden) (push s hidden))))
        (expect hidden :to-be nil))))
  (it "replaces magit's level commands, which would fold everything"
    (with-current-buffer code-review-buffer-name
      (expect (command-remapping 'magit-section-show-level-1-all) :to-be 'code-review-fold-close-all)
      (expect (command-remapping 'magit-section-show-level-4-all) :to-be 'code-review-fold-open-all)
      (expect (command-remapping 'evil-close-folds) :to-be 'code-review-fold-close-all)
      (expect (command-remapping 'evil-open-folds) :to-be 'code-review-fold-open-all)
      (expect (command-remapping 'evil-close-fold) :to-be 'magit-section-hide))))

(describe "Imenu"
  (before-each
    (let ((code-review-new-buffer-window-strategy #'switch-to-buffer))
      (code-review-test-render)))
  (after-each (code-review-test-clean-up))
  (it "lists sections, files and threads"
    (with-current-buffer code-review-buffer-name
      (expect imenu-create-index-function :to-be 'code-review--imenu-index)
      (let ((index (code-review--imenu-index)))
        (expect (mapcar #'car index)
                :to-equal '("Commits" "Description" "Your review feedback" "Conversation"
                            "Files changed" "Files" "Threads"))
        (expect (mapcar #'car (cdr (assoc "Files" index))) :to-equal '("src/a.c" "README.md"))
        (expect (caar (cdr (assoc "Threads" index))) :to-match "src/a.c: @bob - COMMENTED")
        (goto-char (cdr (assoc "Description" index)))
        (expect (code-review-navigation-test--line) :to-equal "Description"))))
  (it "shows the thread it goes to inside a folded file"
    (with-current-buffer code-review-buffer-name
      (expect imenu-default-goto-function :to-be 'code-review--imenu-goto)
      (let ((thread (cdar (cdr (assoc "Threads" (code-review--imenu-index)))))
            (file (code-review-test-section 'file)))
        (magit-section-hide file)
        (code-review--imenu-goto "thread" thread)
        (expect (point) :to-equal thread)
        (expect (oref file hidden) :to-be nil)))))

(provide 'code-review-navigation-test)
;;; code-review-navigation-test.el ends here
