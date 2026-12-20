;;; forge-guard.el --- Keep Forge edits from overwriting upstream changes -*- lexical-binding: t -*-

;; Author: toyboot4e
;; SPDX-License-Identifier: CC0-1.0
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (forge "0.4"))
;; Keywords: vc, tools
;; URL: https://github.com/toyboot4e/dotfiles

;;; Commentary:

;; Forge sends an edited issue, pull request or comment as is, so it overwrites any change made upstream since the last
;; pull, such as one made in the browser (magit/forge#146), as GitHub can't refuse a stale write.
;;
;; With `forge-guard-mode', submitting an edit on GitHub first fetches the post again.  If its title or body differs
;; from what the edit started from, the upstream change shows as a diff, and Forge asks before overwriting it.  Only y
;; does, and any other key declines and keeps the draft, to merge the change into and submit again, which asks again.  A
;; change made between that fetch and the write is still lost.  A resumed draft, even after a restart, compares against
;; the text it started from, which `forge-guard-directory' keeps.

;;; Code:

(require 'forge)
(require 'forge-post)
(require 'diff)

(defgroup forge-guard nil
  "Keep Forge edits from overwriting upstream changes."
  :group 'forge)

(defcustom forge-guard-directory (locate-user-emacs-file "forge-guard/")
  "Where the text that each draft of an edit started from is kept, for when the draft is resumed."
  :type 'directory)

(defvar-local forge-guard--edit-base nil
  "Title and body of the post being edited, as they were when the edit began.")

(defun forge-guard--post-text (title body)
  (cons (and title (string-trim title))
        (string-trim (forge--sanitize-string body))))

(defun forge-guard--post-text-string (text)
  (concat (and (car text) (concat "# " (car text) "\n\n")) (cdr text) "\n"))

(defun forge-guard--base-file ()
  "The file that keeps the text that the draft in the current buffer started from."
  (expand-file-name (sha1 buffer-file-name) forge-guard-directory))

(defun forge-guard--fresh-text (post)
  "The text that Forge puts in a new draft of an edit of POST."
  (if (forge--childp post 'forge-topic)
      (concat "# " (oref post title) "\n\n" (oref post body))
    (oref post body)))

(defun forge-guard--record-edit-base ()
  "Record the text that the edit starts from, or that a resumed draft started from.
A new draft starts from the post as Forge knows it, which may be newer than what a resumed draft started from, so that
text is kept in `forge-guard-directory' along with the saved draft."
  (when (eq forge--submit-post-function #'forge--submit-edit-post)
    (let ((post forge--buffer-post-object)
          (file (forge-guard--base-file)))
      (cond
       ((or (equal (buffer-substring-no-properties (point-min) (point-max)) (forge-guard--fresh-text post))
            (not (or forge-guard--edit-base (file-readable-p file))))
        (setq forge-guard--edit-base
              (forge-guard--post-text (and (forge--childp post 'forge-topic) (oref post title)) (oref post body))))
       ((file-readable-p file)
        (setq forge-guard--edit-base (with-temp-buffer
                                       (insert-file-contents file)
                                       (read (current-buffer))))))
      ;; A draft that is discarded for a new one but left unsaved keeps the old text, whose base must stay too
      (add-hook 'after-save-hook #'forge-guard--save-edit-base nil t)
      (add-hook 'kill-buffer-hook #'forge-guard--forget-edit-base nil t))))

(defun forge-guard--save-edit-base ()
  "Keep the text that the draft started from in `forge-guard-directory', as the draft is saved."
  (let ((base forge-guard--edit-base)
        (file (forge-guard--base-file)))
    (make-directory forge-guard-directory t)
    (with-temp-file file
      (prin1 base (current-buffer)))))

(defun forge-guard--forget-edit-base ()
  "Delete the text that the draft started from once the draft is gone, after a submit or a discard."
  (when (and buffer-file-name (not (file-exists-p buffer-file-name)))
    (let ((file (forge-guard--base-file)))
      (when (file-exists-p file)
        (delete-file file)))))

(defun forge-guard--upstream-text (post)
  (let ((topic-p (forge--childp post 'forge-topic)))
    (let-alist (forge-rest post "GET" (if topic-p
                                          "/repos/:owner/:repo/issues/:number"
                                        "/repos/:owner/:repo/issues/comments/:number"))
      (forge-guard--post-text (and topic-p .title) .body))))

(defun forge-guard--show-upstream-change (base upstream)
  (let ((old (generate-new-buffer " *forge edit base*"))
        (new (generate-new-buffer " *forge upstream*")))
    (unwind-protect
        (progn
          (with-current-buffer old (insert (forge-guard--post-text-string base)))
          (with-current-buffer new (insert (forge-guard--post-text-string upstream)))
          ;; GNU diff would get diff's labels of the buffers on top of these, and refuse them
          (with-current-buffer (let ((diff-use-labels nil))
                                 (diff-no-select old new '("-u" "-L" "edit-began" "-L" "upstream") t
                                                 (get-buffer-create "*Forge upstream change*")))
            ;; Reverting would diff the buffers again, which are gone
            (setq-local revert-buffer-function #'ignore)
            (setq header-line-format
                  " Changed upstream since the edit began.  y overwrites it, and any other key keeps the draft")
            (display-buffer (current-buffer))))
      (kill-buffer old)
      (kill-buffer new))))

(defun forge-guard--y-p (prompt)
  "Ask PROMPT, to which only y says yes, and any other key no.
Keys typed while the post was fetched are dropped, and the question waits in the minibuffer, where messages don't
replace it."
  (discard-input)
  (let ((map (make-sparse-keymap))
        (yes (lambda () (interactive) (insert "y") (exit-minibuffer))))
    (keymap-set map "y" yes)
    (keymap-set map "Y" yes)
    (define-key map [t] #'exit-minibuffer)
    (condition-case nil
        (equal (read-from-minibuffer prompt nil map) "y")
      (quit nil))))

(defun forge-guard--overwrite-p ()
  "Ask whether to overwrite the upstream change."
  (forge-guard--y-p "This post changed upstream since the edit began.  Overwrite it? (y/N) "))

(defun forge-guard--send-unchecked-p (reason)
  "Ask whether to send the edit unchecked, as fetching the post failed for REASON."
  (forge-guard--y-p (format "Could not fetch the post to check it (%s).  Send anyway? (y/N) " reason)))

(defun forge-guard--check-upstream (repo post)
  "Before REPO gets the edit of POST, ask whether to overwrite a change made upstream since the edit began."
  (when (and forge-guard--edit-base
             (forge-github-repository-p repo)
             (seq-some (lambda (class) (object-of-class-p post class))
                       '(forge-issue forge-pullreq forge-issue-post forge-pullreq-post)))
    (let ((upstream (condition-case err
                        (forge-guard--upstream-text post)
                      (error (if (forge-guard--send-unchecked-p (error-message-string err))
                                 'unchecked
                               (user-error "Not sent, as the post could not be checked"))))))
      (unless (or (eq upstream 'unchecked) (equal upstream forge-guard--edit-base))
        (forge-guard--show-upstream-change forge-guard--edit-base upstream)
        (unless (forge-guard--overwrite-p)
          (user-error "Not sent.  Merge the upstream change into the draft, then submit again and answer y"))))))

;;;###autoload
(define-minor-mode forge-guard-mode
  "Ask before an edit sent from Forge overwrites a change made upstream since the edit began."
  :global t
  :group 'forge
  (if forge-guard-mode
      (progn
        (add-hook 'forge-edit-post-hook #'forge-guard--record-edit-base)
        (advice-add 'forge--submit-edit-post :before #'forge-guard--check-upstream))
    (remove-hook 'forge-edit-post-hook #'forge-guard--record-edit-base)
    (advice-remove 'forge--submit-edit-post #'forge-guard--check-upstream)))

(provide 'forge-guard)

;;; forge-guard.el ends here
