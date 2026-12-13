;;; code-review-bitbucket-test.el --- Specs of the Bitbucket backend -*- lexical-binding: t; -*-
;;; Commentary:
;; HTTP is faked at `ghub-request'.
;;; Code:

(require 'code-review-test-util)

(defun code-review-bitbucket-test--respond (_method url &rest args)
  "Answer the GET of URL; ARGS are those of `ghub-request'."
  (let ((answer
         (cond
          ((string-suffix-p "/diff" url)
           `((message . ,(concat "diff --git a/src/a.c b/src/a.c\n--- a/src/a.c\n+++ b/src/a.c\n"
                                 "@@ -1,3 +1,3 @@ int main\n one\n-two\n+TWO\n three\n"))))
          ((string-match-p "/commits" url)
           '(((hash . "0123456789") (summary (raw . "Be louder")) (author (raw . "Alice <a@example.com>"))
              (date . "2021-01-01T10:00:00Z"))))
          ((string-match-p "/comments" url)
           '(((id . 5) (content (raw . "why?") (html . "why?")) (user (nickname . "bob"))
              (created_on . "2021-01-02T10:00:00Z") (updated_on . "2021-01-02T10:00:00Z"))))
          (t '((id . 1) (title . "Be loud") (state . "OPEN")
               (author (nickname . "alice"))
               (rendered (description (html . "It was too quiet")))
               (links (diff (href . "https://api.bitbucket.org/2.0/repositories/o/r/diff")))
               (source (commit (hash . "0123456789")) (branch (name . "loud")))
               (destination (branch (name . "main")))))))
        (callback (plist-get (cdr args) :callback)))
    (if callback (funcall callback answer nil nil nil) answer)))

(describe "A Bitbucket review"
  (before-each
    (spy-on 'ghub-request :and-call-fake #'code-review-bitbucket-test--respond)
    (spy-on 'prin1)
    (spy-on 'message)
    (code-review-db--pullreq-create
     (code-review-bitbucket-repo :owner "o" :repo "r" :number "1"))
    (when (get-buffer code-review-buffer-name) (kill-buffer code-review-buffer-name))
    (let ((code-review-section-full-refresh? t)
          (end (+ (float-time) 5)))
      (code-review--build-buffer)
      (while (and (not (get-buffer code-review-buffer-name)) (< (float-time) end))
        (accept-process-output nil 0.01))))
  (after-each (delete-other-windows))
  (it "opens"
    (expect (get-buffer code-review-buffer-name) :to-be-truthy)
    (with-current-buffer code-review-buffer-name
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        (expect text :to-match "^Title: +Be loud$")
        (expect text :to-match "^-two\n\\+TWO$")
        (expect text :to-match "^@bob")))
    ;; no second round of requests for a fallback Bitbucket does not have
    (expect (seq-count (lambda (call) (string-match-p "/comments" (nth 1 (spy-context-args call))))
                       (spy-calls-all 'ghub-request))
            :to-be 1))
  (it "sends comments on added and removed lines"
    (let ((review (code-review-submit-bitbucket-review)) done)
      (spy-on 'sit-for)
      (oset review pr (code-review-db-get-pullreq))
      (oset review state "COMMENT")
      (oset review local-comments
            (list (code-review-submit-local-coment
                   :path "src/a.c" :position 3 :body "too loud" :line-type "ADDED")
                  (code-review-submit-local-coment
                   :path "src/a.c" :position 2 :body "keep it" :line-type "REMOVED")))
      (spy-calls-reset 'ghub-request)
      (code-review-send-review review (lambda () (setq done t)))
      (expect done :to-be t)
      (expect (mapcar (lambda (args) (plist-get (nthcdr 3 args) :payload))
                      (spy-calls-all-args 'ghub-request))
              :to-equal '(((content (raw . "too loud")) (inline (path . "src/a.c") (to . 2)))
                          ((content (raw . "keep it")) (inline (path . "src/a.c") (from . 2))))))))

(provide 'code-review-bitbucket-test)
;;; code-review-bitbucket-test.el ends here
