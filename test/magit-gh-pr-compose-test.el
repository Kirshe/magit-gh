;;; magit-gh-pr-compose-test.el --- PR composition tests -*- lexical-binding: t -*-

;;; Commentary:

;; Run after package-initialize with the checkout on load-path:
;; emacs --batch -L . -l test/magit-gh-pr-compose-test.el
;;       -f ert-run-tests-batch-and-exit
;; Tests use a fake gh executable and never access GitHub.

;;; Code:

(require 'ert)
(require 'magit-gh)

(defun magit-gh-test--read-file (file)
  "Return the contents of FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun magit-gh-test--wait (process)
  "Wait up to five seconds for PROCESS and its sentinel."
  (let ((deadline (+ (float-time) 5))
        (pending (lambda ()
                   (or (process-live-p process)
                       (cl-some
                        (lambda (buffer)
                          (eq (buffer-local-value 'magit-gh-pr-compose--process buffer)
                              process))
                        (buffer-list))))))
    (while (and (funcall pending) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (should-not (funcall pending))))

(defmacro magit-gh-test--with-cli (&rest body)
  "Run BODY in a composition buffer with a fake gh executable."
  (declare (indent 0) (debug t))
  `(let* ((directory (make-temp-file "magit-gh-test-" t))
          (exec-path (cons directory exec-path))
          (process-environment (copy-sequence process-environment))
          (original-buffers (buffer-list)))
     (unwind-protect
         (progn
           (with-temp-file (expand-file-name "gh" directory)
             (insert "#!/bin/sh\n"
                     "printf '%s\\n' \"$@\" > \"$GH_TEST_DIR/args\"\n"
                     "pwd > \"$GH_TEST_DIR/cwd\"\n"
                     "printf '%s' \"$GH_PROMPT_DISABLED\" > \"$GH_TEST_DIR/prompt\"\n"
                     "cat > \"$GH_TEST_DIR/body\"\n"
                     "if [ \"$GH_TEST_FAIL\" = 1 ]; then\n"
                     "  echo 'branch must be pushed first' >&2\n"
                     "  exit 1\n"
                     "fi\n"
                     "echo 'https://github.com/example/repo/pull/42'\n"))
           (set-file-modes (expand-file-name "gh" directory) #o700)
           (setenv "GH_TEST_DIR" directory)
           (setenv "GH_TEST_FAIL" "0")
           (with-temp-buffer
             (magit-gh-pr-compose-mode)
             (setq default-directory (file-name-as-directory directory)
                   magit-gh-pr-compose--head "alice:feature"
                   magit-gh-pr-compose--base "main")
             ,@body))
       (dolist (buffer (buffer-list))
         (unless (memq buffer original-buffers)
           (with-current-buffer buffer
             (let ((kill-buffer-query-functions nil))
               (dolist (process (process-list))
                 (when (eq (process-buffer process) buffer)
                   (set-process-sentinel process #'ignore)
                   (delete-process process)))
               (set-buffer-modified-p nil)
               (kill-buffer buffer)))))
       (delete-directory directory t))))

(ert-deftest magit-gh-compose-submit-preserves-arguments-and-body ()
  (magit-gh-test--with-cli
    (let ((source (current-buffer))
          (title "Fix 'quotes' $(touch NEVER) — café")
          (body "## Description\nUnicode: λ\n\nLiteral `code` and $HOME.\n"))
      (insert title "\n\n" body)
      (magit-gh-pr-compose-toggle-draft)
      (magit-gh-pr-compose-submit)
      (should buffer-read-only)
      (should-error (magit-gh-pr-compose-submit) :type 'user-error)
      (should-not (magit-gh-pr-compose--kill-query))
      (magit-gh-test--wait magit-gh-pr-compose--process)
      (should (equal (magit-gh-test--read-file (expand-file-name "args" directory))
                     (concat "pr\ncreate\n--head\nalice:feature\n--base\nmain\n"
                             "--title\n" title "\n--body-file\n-\n--draft\n")))
      (should (equal (magit-gh-test--read-file (expand-file-name "body" directory)) body))
      (should (equal (string-trim (magit-gh-test--read-file
                                  (expand-file-name "cwd" directory))) directory))
      (should (equal (magit-gh-test--read-file (expand-file-name "prompt" directory)) "1"))
      (should-not (buffer-live-p source)))))

(ert-deftest magit-gh-compose-success-closes-composer-window ()
  (save-window-excursion
    (magit-gh-test--with-cli
      (let ((source (current-buffer))
            (previous (window-buffer (selected-window))))
        (pop-to-buffer source)
        (insert "Title\n\nDescription")
        (magit-gh-pr-compose-submit)
        (magit-gh-test--wait magit-gh-pr-compose--process)
        (should-not (buffer-live-p source))
        (should-not (get-buffer-window source t))
        (should (get-buffer-window previous t))))))

(ert-deftest magit-gh-compose-failure-preserves-draft-and-allows-retry ()
  (magit-gh-test--with-cli
    (insert "My title\n\nOriginal description\n")
    (let ((source (current-buffer))
          (original (buffer-string)))
      (setenv "GH_TEST_FAIL" "1")
      (magit-gh-pr-compose-submit)
      (magit-gh-test--wait magit-gh-pr-compose--process)
      (should-not buffer-read-only)
      (should (buffer-live-p source))
      (should-not magit-gh-pr-compose--url)
      (should (equal (buffer-string) original))
      (should (cl-some (lambda (buffer)
                         (and (string-prefix-p "*magit-gh: PR creation*" (buffer-name buffer))
                              (with-current-buffer buffer
                                (string-match-p "branch must be pushed first" (buffer-string)))))
                       (buffer-list)))
      (setenv "GH_TEST_FAIL" "0")
      (magit-gh-pr-compose-submit)
      (magit-gh-test--wait magit-gh-pr-compose--process)
      (should-not (buffer-live-p source)))))

(ert-deftest magit-gh-compose-validates-title-and-branches ()
  (magit-gh-test--with-cli
    (insert "\n\nDescription without title")
    (should-error (magit-gh-pr-compose-submit) :type 'user-error)
    (should-not (file-exists-p (expand-file-name "args" directory)))
    (erase-buffer)
    (insert "Title")
    (magit-gh-pr-compose-set-head "main")
    (should-error (magit-gh-pr-compose-submit) :type 'user-error)
    (should-error (magit-gh-pr-compose-set-base " ") :type 'user-error)
    (should-error (magit-gh-pr-compose-set-head "") :type 'user-error)
    (magit-gh-pr-compose-set-base "develop")
    (magit-gh-pr-compose-submit)
    (magit-gh-test--wait magit-gh-pr-compose--process)
    (should (equal (magit-gh-test--read-file (expand-file-name "body" directory)) ""))))

(ert-deftest magit-gh-compose-start-error-keeps-buffer-editable ()
  (magit-gh-test--with-cli
    (insert "Title\n\nDescription")
    (cl-letf (((symbol-function 'make-process) (lambda (&rest _) (error "Cannot start gh"))))
      (should-error (magit-gh-pr-compose-submit))
      (should-not buffer-read-only)
      (should-not magit-gh-pr-compose--process)
      (should (equal (buffer-string) "Title\n\nDescription")))))

(ert-deftest magit-gh-compose-reopens-without-losing-edits ()
  (let* ((directory (make-temp-file "magit-gh-repo-" t))
         (default-directory (file-name-as-directory directory))
         composition)
    (unwind-protect
        (cl-letf (((symbol-function 'magit-gh--check-gh) #'ignore)
                  ((symbol-function 'magit-gh--repo-dir) (lambda () default-directory))
                  ((symbol-function 'magit-get-current-branch) (lambda () "feature"))
                  ((symbol-function 'magit-gh--default-branch) (lambda () "main"))
                  ((symbol-function 'magit-list-branch-names) (lambda () '("main" "feature")))
                  ((symbol-function 'completing-read) (lambda (&rest _) "main"))
                  ((symbol-function 'magit-git-string) (lambda (&rest _) "Latest commit"))
                  ((symbol-function 'pop-to-buffer) (lambda (buffer &rest _) (setq composition buffer))))
          (make-directory (expand-file-name ".github" directory))
          (with-temp-file (expand-file-name ".github/PULL_REQUEST_TEMPLATE.md" directory)
            (insert "## Template\n"))
          (magit-gh-pr-create)
          (with-current-buffer composition
            (should (equal default-directory (file-name-as-directory directory)))
            (should (equal (buffer-string) "Latest commit\n\n## Template\n"))
            (goto-char (point-max))
            (insert "My changes"))
          (magit-gh-pr-create)
          (with-current-buffer composition
            (should (string-suffix-p "My changes" (buffer-string)))))
      (when (buffer-live-p composition)
        (with-current-buffer composition (set-buffer-modified-p nil))
        (kill-buffer composition))
      (delete-directory directory t))))

(ert-deftest magit-gh-compose-rejects-detached-head ()
  (cl-letf (((symbol-function 'magit-gh--check-gh) #'ignore)
            ((symbol-function 'magit-gh--repo-dir) (lambda () default-directory))
            ((symbol-function 'magit-get-current-branch) (lambda () nil)))
    (should-error (magit-gh-pr-create) :type 'user-error)))

(provide 'magit-gh-pr-compose-test)
;;; magit-gh-pr-compose-test.el ends here
