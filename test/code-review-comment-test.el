;;; code-review-comment-test.el --- Test our utility functions -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(require 'a)
(require 'buttercup)
(require 'forge-pullreq)
(require 'code-review-comment)
(require 'code-review-test-util)

(defconst sample-raw-comments
  `(;; comment 1
    ((author (login . "wandersoncferreira"))
     (bodyHTML . "<p>This PR looks great</p>")
     (state . "COMMENTED")
     (createdAt . "2021-11-08T00:24:09Z")
     (updatedAt . "2021-11-08T00:24:09Z")
     (comments
      (nodes ((createdAt . "2021-11-08T00:24:09Z")
              (updatedAt . "2021-11-08T00:24:09Z")
              (bodyHTML . "<p>Why keep everything in Emacs?</p>")
              (originalPosition . 3)
              (diffHunk . "@@ -5,3 +5,5 @@ All I can save about my current computer setup:
 - [archlinux](https://archlinux.org)
 - [macos](https://www.apple.com/macbook-pro-13/)
 - [emacs](https://www.gnu.org/software/emacs/)")
              (position . 3)
              (outdated)
              (path . "README.md")
              (databaseId . 735203147)))))

    ;; comment 2
    ((author (login . "another_user"))
     (bodyHTML . "<p>This can be improved a lot!</p>")
     (state . "REQUEST_CHANGES")
     (createdAt . "2021-11-08T00:24:09Z")
     (updatedAt . "2021-11-08T00:24:09Z")
     (comments
      (nodes ((createdAt . "2021-11-08T00:24:09Z")
              (updatedAt . "2021-11-08T00:24:09Z")
              (bodyHTML . "")
              (originalPosition . 3)
              (diffHunk . "@@ -5,3 +5,5 @@ All I can save about my current computer setup:
 - [archlinux](https://archlinux.org)
 - [macos](https://www.apple.com/macbook-pro-13/)
 - [emacs](https://www.gnu.org/software/emacs/)")
              (position . 3)
              (outdated)
              (path . "README.md")
              (databaseId . 735203148)))))))

(defconst sample-grouped-raw-comments
  (a-alist "README.md:3"
           (list
            (code-review-code-comment-section
             :createdAt "2021-11-08T00:24:09Z"
             :updatedAt "2021-11-08T00:24:09Z"
             :state "COMMENTED"
             :author "wandersoncferreira"
             :msg "<p>Why keep everything in Emacs?</p>"
             :position 3
             :reactions nil
             :path "README.md"
             :diffHunk "@@ -5,3 +5,5 @@ All I can save about my current computer setup:
 - [archlinux](https://archlinux.org)
 - [macos](https://www.apple.com/macbook-pro-13/)
 - [emacs](https://www.gnu.org/software/emacs/)"
             :internalId nil
             :id 735203147)

            ;; comment 2
            (code-review-code-comment-section
             :createdAt "2021-11-08T00:24:09Z"
             :updatedAt "2021-11-08T00:24:09Z"
             :state "REQUEST_CHANGES"
             :author "another_user"
             :msg ""
             :position 3
             :reactions nil
             :path "README.md"
             :diffHunk "@@ -5,3 +5,5 @@ All I can save about my current computer setup:
 - [archlinux](https://archlinux.org)
 - [macos](https://www.apple.com/macbook-pro-13/)
 - [emacs](https://www.gnu.org/software/emacs/)"
             :internalId nil
             :id 735203148))))

(describe "GROUPING"
  (it "should use PATH + `position' or `originalPosition' fields as key."
    (let ((group (code-review-utils-make-group sample-raw-comments)))
      (expect (a-keys group)
              :to-equal `("README.md:3"))))

  (it "should keep all the comments under the key value"
    (let ((group (code-review-utils-make-group sample-raw-comments)))
      (expect (length (alist-get "README.md:3" group nil nil 'equal))
              :to-equal 2)))

  (it "should flat the structure, add state and login to the comment level."
    (let ((group (code-review-utils-make-group sample-raw-comments)))
      (expect group :to-have-same-items-as sample-grouped-raw-comments)))

  (it "keeps where a local comment on several lines starts"
    (let* ((raw '(((author (login . "me")) (state . "LOCAL COMMENT")
                   (comments (nodes ((internal-id . "x") (bodyText . "this")
                                     (path . "src/a.c") (position . 5)
                                     (line-type . "UNCHANGED") (start-position . 2)
                                     (local? . t)))))))
           (comment (car (alist-get "src/a.c:5" (code-review-utils-make-group raw)
                                    nil nil #'equal))))
      (expect (code-review-local-comment-section-p comment) :to-be-truthy)
      (expect (oref comment start-position) :to-be 2))))

(describe "A suggestion"
  (it "copies diff lines as they are in the file"
    (expect (code-review-comment--file-text "+\tfoo\r") :to-equal "\tfoo")
    (expect (code-review-comment--file-text " bar") :to-equal "bar")
    (expect (code-review-comment--file-text "-baz") :to-equal "baz")
    (expect (code-review-comment--file-text "") :to-equal ""))
  (it "of the line at point drops the carriage returns of CRLF line ends"
    (let ((code-review-new-buffer-window-strategy #'switch-to-buffer))
      (code-review-test-render
       nil (concat "diff --git src/a.c src/a.c\n--- src/a.c\n+++ src/a.c\n"
                   "@@ -1,2 +1,2 @@\n one\r\n-two\r\n+TWO\r\n")))
    (unwind-protect
        (with-current-buffer code-review-buffer-name
          (goto-char (point-min))
          (re-search-forward "^\\+TWO")
          (code-review-comment-code-suggestion)
          (with-current-buffer code-review-comment-buffer-name
            (expect (buffer-string) :to-match "```suggestion\nTWO\n```")
            (expect (buffer-substring-no-properties (pos-bol) (pos-eol)) :to-equal "TWO")
            (code-review-comment-quit)))
      (code-review-comment-reset-global-vars)
      (code-review-test-clean-up))))

(describe "Single top-level comment"
  (after-each (delete-other-windows))
  (it "is posted on C-c C-c, after the command that opened the editor returned"
    (let (sent)
      (code-review-test-render)
      (spy-on 'code-review-new-issue-comment
              :and-call-fake (lambda (_pr msg _cb) (setq sent msg)))
      (code-review-submit-single-top-level-comment)
      (with-current-buffer code-review-comment-buffer-name
        (expect (eval (cadr header-line-format) t) :to-match "post the comment now")
        (goto-char (point-max))
        (insert "hello")
        (code-review-comment-commit))
      (expect sent :to-equal "hello")
      ;; a failed post must not turn the next comment into a single one
      (expect code-review-comment-single-comment? :to-be nil))))

(describe "A post that fails"
  (after-each (delete-other-windows) (code-review-comment-reset-global-vars))
  (it "leaves a diff comment sent at once in the review"
    (code-review-test-render)
    (spy-on 'code-review-new-code-comment)
    (spy-on 'code-review--build-buffer)
    (code-review-comment-handler-commit
     (code-review-local-comment-section
      :author "me" :state "LOCAL COMMENT" :path "src/a.c" :position 3
      :line-type "ADDED" :msg "too loud" :send? t)
     code-review-comment-buffer-msg)
    (cl-flet ((pending ()
                (seq-filter (lambda (c)
                              (equal "too loud" (a-get (car (a-get-in c '(comments nodes)))
                                                       'bodyText)))
                            (code-review-db--pullreq-raw-comments))))
      (expect (length (pending)) :to-be 1)
      ;; it succeeded after all
      (funcall (nth 2 (spy-calls-args-for 'code-review-new-code-comment 0)))
      (expect (pending) :to-be nil)))
  (it "leaves a new title in the kill ring"
    (let ((kill-ring nil))
      (code-review-test-render)
      (spy-on 'code-review-send-title)
      (code-review-set-title)
      (with-current-buffer code-review-comment-buffer-name
        (erase-buffer)
        (insert "A better title")
        (code-review-comment-commit))
      (expect 'code-review-send-title :to-have-been-called)
      (expect (car kill-ring) :to-equal "A better title"))))

(describe "Editing a posted comment"
  (it "keeps the new text in the kill ring before sending it"
    (let ((kill-ring nil) sent)
      (spy-on 'message)
      (spy-on 'code-review-comment--close)
      (spy-on 'code-review-update-comment
              :and-call-fake (lambda (_pr id body _cb) (setq sent (cons id body))))
      (with-temp-buffer
        (insert "  new text \n")
        (setq code-review-comment--remote-edit (list :pr 'pr :id "5:1"))
        (code-review-comment-remote-edit-commit))
      (expect sent :to-equal '("5:1" . "new text"))
      (expect (car kill-ring) :to-equal "new text"))))

(provide 'code-review-comment-test)
;;; code-review-comment-test.el ends here
