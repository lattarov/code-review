;;; code-review-azdo-test-util.el --- Shared helpers of the Azure DevOps specs -*- lexical-binding: t; -*-
;;; Commentary:
;; HTTP is faked at the `azdo-core-request-function' boundary and
;; authentication at `azdo-core-auth-function'.
;;; Code:

(require 'buttercup)
(require 'code-review)
(require 'code-review-azdo)

(defconst code-review-azdo-test--dir
  (expand-file-name "fixtures/azdo/"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun code-review-azdo-test--json (name)
  "Parse fixture NAME.json."
  (with-temp-buffer
    (insert-file-contents (expand-file-name (concat name ".json") code-review-azdo-test--dir))
    (json-parse-buffer :object-type 'alist :array-type 'list
                       :null-object nil :false-object nil)))

(defun code-review-azdo-test--diff ()
  "Fixture diff."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "diff.patch" code-review-azdo-test--dir))
    (buffer-string)))

(defun code-review-azdo-test--data ()
  "Fixture data as returned by `code-review-azdo--fetch-all-deferred'."
  `((pr . ,(code-review-azdo-test--json "pr"))
    (threads . ,(code-review-azdo-test--json "threads"))
    (iterations . ,(code-review-azdo-test--json "iterations"))
    (commits . ,(code-review-azdo-test--json "commits"))
    (statuses . ,(code-review-azdo-test--json "statuses"))
    (policies . ,(code-review-azdo-test--json "policies"))
    (me (id . "u-me") (providerDisplayName . "Me Myself"))))

(defun code-review-azdo-test--wait (pred &optional timeout)
  "Spin the event loop until PRED is non-nil or TIMEOUT seconds pass."
  (let ((end (+ (float-time) (or timeout 5))))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.01))
    (funcall pred)))

(defvar code-review-azdo-test--requests nil
  "Requests captured by the fake HTTP layer, newest first.")

(defun code-review-azdo-test--fake-http (responder)
  "Return a request function answering with RESPONDER.
RESPONDER gets (METHOD URL BODY) and returns (STATUS . TEXT)."
  (lambda (method url headers body then else)
    (push (list :method method :url url :headers headers
                :body (and body (json-parse-string body :object-type 'alist
                                                   :array-type 'list)))
          code-review-azdo-test--requests)
    (let ((resp (funcall responder method url body)))
      (if (and (>= (car resp) 200) (< (car resp) 300))
          (funcall then resp)
        (funcall else resp)))))

(defun code-review-azdo-test--valid-token ()
  "Authenticate every request with a fake token."
  (setq azdo-core-auth-function
        (lambda (_org callback _errback) (funcall callback "Bearer SECRET-TOKEN"))))

(defun code-review-azdo-test--git (dir &rest args)
  "Run git ARGS in DIR and return trimmed stdout."
  (let ((default-directory dir))
    (with-temp-buffer
      (unless (zerop (apply #'process-file "git" nil t nil args))
        (error "git %S failed: %s" args (buffer-string)))
      (string-trim (buffer-string)))))

(defun code-review-azdo-test--pr (&optional draft)
  "A PR built from the fixtures, a DRAFT when non-nil."
  (let* ((pr (code-review-azdo-repo :owner "myorg/proj" :repo "repo" :number 42))
         (data (code-review-azdo-test--data)))
    (when draft
      (setf (alist-get 'isDraft (alist-get 'pr data)) t))
    (oset pr raw-diff (code-review-azdo-test--diff))
    (oset pr raw-infos (let ((code-review-azdo-markdown-command nil))
                         (code-review-azdo-normalize data (oref pr raw-diff))))
    pr))

(defun code-review-azdo-test--urls ()
  "URLs requested so far, oldest first."
  (mapcar (lambda (r) (plist-get r :url)) (reverse code-review-azdo-test--requests)))

(defun code-review-azdo-test--data-for (n)
  "Fixture data for PR number N, titled \"Title N\"."
  (let ((data (code-review-azdo-test--data)))
    (setf (alist-get 'pullRequestId (alist-get 'pr data)) n
          (alist-get 'title (alist-get 'pr data)) (format "Title %s" n))
    data))

(defun code-review-azdo-test--title-of (buffer)
  "Title line shown in BUFFER, nil when it does not exist yet."
  (when-let* ((buffer (get-buffer buffer)))
    (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (when (re-search-forward "^Title: +\\(.*\\)$" nil t)
        (match-string-no-properties 1))))))

(defmacro code-review-azdo-test--fresh (&rest body)
  "Run BODY with an empty cache and no session state."
  (declare (indent 0))
  `(let* ((cache-dir (make-temp-file "code-review-azdo-cache" t))
          (code-review-azdo-db-file (expand-file-name "cache.sqlite" cache-dir))
          (code-review-azdo-repository-directories nil))
     (clrhash code-review-azdo--known-dirs)
     (unwind-protect (progn ,@body)
       (code-review-azdo-db-close)
       (clrhash code-review-azdo--known-dirs)
       (delete-directory cache-dir t))))

(provide 'code-review-azdo-test-util)
;;; code-review-azdo-test-util.el ends here
