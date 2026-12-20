;;; forge-guard-test.el --- Tests of forge-guard -*- lexical-binding: t -*-

;;; Code:

(require 'ert)
(require 'forge-guard)

(defun forge-guard-test--submit (post upstream answer)
  "Check POST against UPSTREAM, a title and a body, answering ANSWER, and return `sent' or `declined'."
  (cl-letf (((symbol-function 'forge-github-repository-p) #'always)
            ((symbol-function 'forge-guard--upstream-text) (lambda (_) upstream))
            ((symbol-function 'display-buffer) #'ignore)
            ((symbol-function 'forge-guard--overwrite-p) (lambda () answer)))
    (condition-case nil
        (progn (forge-guard--check-upstream nil post) 'sent)
      (user-error 'declined))))

(ert-deftest forge-guard-test-sends-an-unchanged-post ()
  (with-temp-buffer
    (setq forge-guard--edit-base (cons "T" "body"))
    (should (eq (forge-guard-test--submit (make-instance 'forge-issue) (cons "T" "body") nil) 'sent))))

(ert-deftest forge-guard-test-asks-until-y ()
  "A post changed upstream is sent only on y, and each submit asks again until then."
  (with-temp-buffer
    (setq forge-guard--edit-base (cons "T" "body"))
    (let ((post (make-instance 'forge-issue))
          (upstream (cons "T" "body\nchanged upstream")))
      (should (eq (forge-guard-test--submit post upstream nil) 'declined))
      (should (eq (forge-guard-test--submit post upstream nil) 'declined))
      (should (eq (forge-guard-test--submit post upstream t) 'sent)))))

(ert-deftest forge-guard-test-overwrite-p-drops-typed-keys ()
  "Keys typed while the post was fetched don't answer."
  (let ((unread-command-events (list ?y)))
    (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) (if unread-command-events "y" ""))))
      (should-not (forge-guard--overwrite-p)))))

(defvar forge-guard-test--answer ?r
  "The answer to Forge's question whether to resume a draft.")

(defun forge-guard-test--edit (post draft)
  "Start editing POST in the file DRAFT as Forge does, and return the draft's buffer."
  (cl-letf (((symbol-function 'forge-get-repository) (lambda (&rest _) 'repo))
            ((symbol-function 'forge--format) (lambda (_obj format) format))
            ((symbol-function 'forge--post-expand-file-name) (lambda (&rest _) draft))
            ((symbol-function 'forge-set-buffer-repository) #'ignore)
            ((symbol-function 'forge--display-post-buffer) (lambda (buffer) (set-buffer buffer)))
            ((symbol-function 'read-char-choice) (lambda (&rest _) forge-guard-test--answer)))
    (forge--setup-post-buffer post #'forge--submit-edit-post "%i" "Edit" nil
      (lambda () (insert "# " (oref post title) "\n\n" (oref post body))))
    (find-buffer-visiting draft)))

(ert-deftest forge-guard-test-keeps-the-starting-text ()
  "A resumed draft compares against the text it started from, even after a restart and a pull that changed the post."
  (let ((forge-guard-directory (make-temp-file "forge-guard" t))
        (draft (make-temp-file "forge-guard-draft"))
        (post (make-instance 'forge-issue :title "T" :body "body"))
        (was forge-guard-mode))
    (delete-file draft)
    (unwind-protect
        (progn
          (forge-guard-mode 1)
          (with-current-buffer (forge-guard-test--edit post draft)
            (should (equal forge-guard--edit-base '("T" . "body")))
            (goto-char (point-max))
            (insert "\nmy edit")
            (let ((inhibit-message t)) (save-buffer))
            (kill-buffer))
          (oset post body "body\nchanged upstream")
          (let ((forge-guard-test--answer ?r))
            (with-current-buffer (forge-guard-test--edit post draft)
              (should (equal forge-guard--edit-base '("T" . "body")))))
          (let ((forge-guard-test--answer ?d))
            (with-current-buffer (forge-guard-test--edit post draft)
              (should (equal forge-guard--edit-base '("T" . "body\nchanged upstream")))
              (delete-file draft)
              (kill-buffer)))
          (should-not (directory-files forge-guard-directory nil "\\`[^.]")))
      (forge-guard-mode (if was 1 -1)))))

(ert-deftest forge-guard-test-fetch-fails ()
  "When the post cannot be fetched, the guard asks whether to send without the check, rather than failing."
  (with-temp-buffer
    (setq forge-guard--edit-base (cons "T" "body"))
    (dolist (answer '(nil t))
      (let (asked)
        (cl-letf (((symbol-function 'forge-github-repository-p) #'always)
                  ((symbol-function 'forge-guard--upstream-text) (lambda (_) (error "Not Found")))
                  ((symbol-function 'forge-guard--send-unchecked-p) (lambda (_) (setq asked t) answer)))
          (should (eq (condition-case nil
                          (progn (forge-guard--check-upstream nil (make-instance 'forge-issue)) 'sent)
                        (user-error 'declined))
                      (if answer 'sent 'declined)))
          (should asked))))))

(ert-deftest forge-guard-test-unsaved-discard-keeps-the-base ()
  "A draft discarded for a new one but left unsaved keeps the old text in its file, and the text that started from."
  (let ((forge-guard-directory (make-temp-file "forge-guard" t))
        (draft (make-temp-file "forge-guard-draft"))
        (post (make-instance 'forge-issue :title "T" :body "body"))
        (was forge-guard-mode))
    (delete-file draft)
    (unwind-protect
        (progn
          (forge-guard-mode 1)
          (with-current-buffer (forge-guard-test--edit post draft)
            (goto-char (point-max))
            (insert "\nmy edit")
            (let ((inhibit-message t)) (save-buffer))
            (kill-buffer))
          (oset post body "body\nchanged upstream")
          (let ((forge-guard-test--answer ?d))
            (with-current-buffer (forge-guard-test--edit post draft)
              (set-buffer-modified-p nil)
              (kill-buffer)))
          (let ((forge-guard-test--answer ?r))
            (with-current-buffer (forge-guard-test--edit post draft)
              (should (equal forge-guard--edit-base '("T" . "body")))
              (set-buffer-modified-p nil)
              (kill-buffer))))
      (forge-guard-mode (if was 1 -1)))))

(ert-deftest forge-guard-test-diff-labels ()
  "The upstream change shows as a diff under its own labels, whichever diff runs, and reverting it does not fail."
  (cl-letf (((symbol-function 'display-buffer) #'ignore))
    (let ((diff-use-labels t))
      (forge-guard--show-upstream-change '("T" . "body") '("T" . "body\nchanged upstream")))
    (with-current-buffer "*Forge upstream change*"
      (should (string-search "+++ upstream" (buffer-string)))
      (revert-buffer t t)
      (kill-buffer))))

;;; forge-guard-test.el ends here
