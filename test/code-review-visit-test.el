;;; code-review-visit-test.el --- Specs of visiting the files of a PR -*- lexical-binding: t; -*-
;;; Commentary:
;; A review of a PR whose branch is not checked out, in a real clone.
;;; Code:

(require 'code-review-test-util)

(defconst code-review-visit-test--buffer "*code-review-visit-test*"
  "Name of the review buffer of these specs.")

(defun code-review-visit-test--git (dir &rest args)
  "Run git ARGS in DIR and return trimmed stdout."
  (let ((default-directory dir))
    (with-temp-buffer
      (unless (zerop (apply #'process-file "git" nil t nil args))
        (error "git %S failed: %s" args (buffer-string)))
      (string-trim (buffer-string)))))

(defun code-review-visit-test--goto (regexp)
  "Go to the first match of REGEXP in the current buffer."
  (goto-char (point-min))
  (re-search-forward regexp))

(describe "In the review of a PR that is not checked out"
  :var (dir base head)
  (before-all
    (setq dir (file-name-as-directory (make-temp-file "code-review-visit" t)))
    (let ((git (lambda (&rest args) (apply #'code-review-visit-test--git dir args)))
          (write (lambda (file text)
                   (make-directory (file-name-directory (expand-file-name file dir)) t)
                   (with-temp-file (expand-file-name file dir) (insert text)))))
      (funcall git "init" "-q" "-b" "main")
      (funcall git "config" "user.email" "t@example.com")
      (funcall git "config" "user.name" "T")
      (funcall write "src/a.c" "one\ntwo\nthree\nfour\n")
      (funcall write "src/old.c" "r1\nr2\nr3\nr4\nr5\nr6\n")
      (funcall git "add" ".")
      (funcall git "commit" "-q" "-m" "base")
      (setq base (funcall git "rev-parse" "HEAD"))
      (funcall git "checkout" "-q" "-b" "feature")
      (funcall write "src/a.c" "one\nTWO\n2b\nthree\nfour\n")
      (funcall write "src/new.c" "n1\nn2\nn3\n")
      (funcall git "mv" "src/old.c" "src/renamed.c")
      (funcall write "src/renamed.c" "r1\nR2\nr3\nr4\nr5\nr6\n")
      (funcall git "add" ".")
      (funcall git "commit" "-q" "-m" "head")
      (setq head (funcall git "rev-parse" "HEAD"))
      (funcall git "checkout" "-q" "main")
      (with-current-buffer (get-buffer-create code-review-visit-test--buffer)
        (setq default-directory dir))
      (let ((code-review-buffer-name code-review-visit-test--buffer)
            (code-review-new-buffer-window-strategy #'switch-to-buffer))
        (code-review-test-render
         `((headRefOid . ,head) (baseRefName . "main")
           (reviews (nodes ((author (login . "bob")) (state . "COMMENTED") (bodyHTML . "")
                            (createdAt . "2021-01-03T10:00:00Z") (databaseId . 8)
                            (comments (nodes ((createdAt . "2021-01-03T10:00:00Z")
                                              (bodyHTML . "about n2") (bodyText . "about n2")
                                              (position . 2) (originalPosition . 2)
                                              (path . "src/new.c") (databaseId . 9))))))))
         (funcall git "diff" "--no-prefix" "--no-color" (format "%s...%s" base head))))))
  (after-all
    (kill-buffer code-review-visit-test--buffer)
    (delete-directory dir t))

  (describe "visiting the file"
    (cl-flet ((visit-at (regexp &optional worktree)
                ;; Visit the file at REGEXP; return (FILE-OR-NIL REV LINE-TEXT).
                (with-current-buffer code-review-visit-test--buffer
                  (code-review-visit-test--goto regexp)
                  (save-window-excursion
                    (code-review-visit-file worktree)
                    (prog1 (list buffer-file-name
                                 (bound-and-true-p magit-buffer-revision)
                                 (buffer-substring-no-properties (pos-bol) (pos-eol)))
                      (kill-buffer))))))
      (it "opens one missing from the working tree at the PR head"
        (pcase-let ((`(,file ,rev ,text) (visit-at "^\\+n3")))
          (expect file :to-be nil)
          (expect (string-prefix-p rev head) :to-be-truthy)
          (expect text :to-equal "n3")))
      (it "uses the diff line a comment is attached to"
        (pcase-let ((`(,_ ,rev ,text) (visit-at "Reviewed by @bob")))
          (expect (string-prefix-p rev head) :to-be-truthy)
          (expect text :to-equal "n2")))
      (it "opens removed lines in the merge base"
        (pcase-let ((`(,_ ,rev ,text) (visit-at "^-two")))
          (expect (string-prefix-p rev base) :to-be-truthy)
          (expect text :to-equal "two")))
      (it "opens removed lines of a renamed file under its old name"
        (pcase-let ((`(,_ ,rev ,text) (visit-at "^-r2")))
          (expect (string-prefix-p rev base) :to-be-truthy)
          (expect text :to-equal "r2")))
      (it "counts context and added lines on the right side"
        (pcase-let ((`(,_ ,rev ,text) (visit-at "^ three")))
          (expect (string-prefix-p rev head) :to-be-truthy)
          (expect text :to-equal "three")))
      (it "falls back to the PR revision when the worktree file is missing"
        (pcase-let ((`(,file ,rev ,_) (visit-at "^\\+n1" t)))
          (expect file :to-be nil)
          (expect (string-prefix-p rev head) :to-be-truthy)))
      (it "visits the worktree file when asked and it exists"
        (pcase-let ((`(,file ,_ ,_) (visit-at "^ one" t)))
          (expect file :to-equal (expand-file-name "src/a.c" dir))))
      (it "lets magit guess when the head is not available"
        (let ((pr (code-review-github-repo :owner "o" :repo "r" :number "1")))
          (oset pr raw-infos '((headRefOid . "0000000000000000000000000000000000000000")
                               (baseRefName . "main")))
          (spy-on 'code-review-db-get-pullreq :and-return-value pr))
        (spy-on 'magit-diff-visit-file)
        (with-current-buffer code-review-visit-test--buffer
          (code-review-visit-file))
        (expect 'magit-diff-visit-file :to-have-been-called))
      (it "replaces magit's visit commands"
        (with-current-buffer code-review-visit-test--buffer
          (expect (command-remapping 'magit-diff-visit-file) :to-be 'code-review-visit-file)))))

  (describe "comparing with Ediff"
    :var (buffers)
    (before-each
      (setq buffers nil)
      (spy-on 'magit-ediff-buffers :and-call-fake (lambda (a b) (setq buffers (list a b)))))
    (after-each
      (setq ediff-startup-hook nil)
      (dolist (b buffers) (when (buffer-live-p b) (kill-buffer b))))
    (cl-flet ((ediff-at (regexp &optional worktree)
                (with-current-buffer code-review-visit-test--buffer
                  (code-review-visit-test--goto regexp)
                  (code-review-ediff-dwim worktree))
                (mapcar (lambda (b) (with-current-buffer b (buffer-string))) buffers)))
      (it "shows the merge base and the head, ready to jump to the line"
        (expect (ediff-at "^-two") :to-equal '("one\ntwo\nthree\nfour\n"
                                               "one\nTWO\n2b\nthree\nfour\n"))
        (expect (length ediff-startup-hook) :to-equal 1))
      (it "shows the base and the working tree file with a prefix argument"
        (ediff-at "^ three" t)
        (expect (buffer-file-name (cadr buffers))
                :to-equal (expand-file-name "src/a.c" dir)))
      (it "shows an added file next to an empty buffer, as magit does"
        (expect (ediff-at "^\\+n3") :to-equal '("" "n1\nn2\nn3\n")))
      (it "lets magit guess when the PR's revisions are not known"
        (spy-on 'magit-ediff-dwim)
        (code-review-ediff (code-review-github-repo) nil)
        (expect 'magit-ediff-dwim :to-have-been-called)))))

(provide 'code-review-visit-test)
;;; code-review-visit-test.el ends here
