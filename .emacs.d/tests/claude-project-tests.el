;;; claude-project-tests.el --- Starting Claude in a chosen project -*- lexical-binding: t -*-

;;; Commentary:

;; The failure this guards against looks fine on screen: a session that
;; starts, but in the project you invoked from rather than the one you chose.
;; So the tests ask where each command *would* start, with the start stubbed.

;;; Code:

(require 'ert)
(load (expand-file-name "test-helper"
                        (file-name-directory (or load-file-name buffer-file-name))))

(defvar claude-project-tests--loaded nil)

(defun claude-project-tests--setup ()
  (unless claude-project-tests--loaded
    (cfg-test-require-package "claude-code" 'claude-code)
    (cfg-test-eval-init-region
     ";; Select which Claude Code account a session runs under"
     "(define-key claude-code-command-map (kbd \"A\") #'my/claude-account-show)))")
    (cfg-test-eval-init-region
     ";; Run a Claude Code command in a chosen project without visiting it."
     "(kbd \"P\") #'my/claude-code-in-project))")
    (setq claude-project-tests--loaded t)))

(defmacro claude-project-tests--with-projects (&rest body)
  "Run BODY with `here' and `there' bound to two temporary project roots.
The current buffer visits a file in `here', as it would when you invoke
the command from your work."
  (declare (indent 0))
  `(let* ((base (file-name-as-directory (make-temp-file "proj-test" t)))
          (here (file-name-as-directory (expand-file-name "here" base)))
          (there (file-name-as-directory (expand-file-name "there" base)))
          (project-find-functions
           (list (lambda (dir)
                   (cond ((string-prefix-p here (expand-file-name dir))
                          (cons 'transient here))
                         ((string-prefix-p there (expand-file-name dir))
                          (cons 'transient there)))))))
     (unwind-protect
         (progn
           (make-directory here t)
           (make-directory there t)
           (with-temp-buffer
             (setq buffer-file-name (expand-file-name "work.el" here)
                   default-directory here)
             ,@body))
       (delete-directory base t))))

(defmacro claude-project-tests--capturing-start (keys &rest body)
  "Run BODY with KEYS as the command key and `claude-code--start' stubbed.
Binds `started' to a list of (DIRECTORY SWITCHES ARG) for each start."
  (declare (indent 1))
  `(let ((started nil)
         (keys ,keys))
     (cl-letf (((symbol-function 'claude-code--start)
                (lambda (arg switches &rest _)
                  (push (list (claude-code--directory) switches arg) started)))
               ((symbol-function 'claude-code--term-send-string) #'ignore)
               ;; `kbd' returns a string for plain keys; the real function
               ;; always returns a vector, so the stub must too.
               ((symbol-function 'read-key-sequence-vector)
                (lambda (&rest _) (vconcat (pop keys)))))
       ,@body)))

(ert-deftest project/start-runs-in-the-chosen-project-not-the-current-one ()
  (claude-project-tests--setup)
  (claude-project-tests--with-projects
    (claude-project-tests--capturing-start (list (kbd "c"))
      (my/claude-code-in-project there)
      (should (equal (mapcar #'car started) (list there))))))

(ert-deftest project/return-means-start ()
  (claude-project-tests--setup)
  (claude-project-tests--with-projects
    (dolist (key (list [return] [?\r]))
      (claude-project-tests--capturing-start (list key)
        (my/claude-code-in-project there)
        (should (equal started (list (list there nil nil))))))))

(ert-deftest project/continue-and-resume-carry-their-switches ()
  (claude-project-tests--setup)
  (claude-project-tests--with-projects
    (claude-project-tests--capturing-start (list (kbd "C"))
      (my/claude-code-in-project there)
      (should (equal (car started) (list there '("--continue") nil))))
    (claude-project-tests--capturing-start (list (kbd "R"))
      (my/claude-code-in-project there)
      (should (equal (car started) (list there '("--resume") nil))))))

(ert-deftest project/prefix-argument-reaches-the-command ()
  "C-u must still mean switch-to-buffer, as it does on C-c C c."
  (claude-project-tests--setup)
  (claude-project-tests--with-projects
    (claude-project-tests--capturing-start (list (kbd "c"))
      (let ((current-prefix-arg '(4)))
        (my/claude-code-in-project there))
      (should (equal (car started) (list there nil '(4)))))))

(ert-deftest project/directory-override-ends-with-the-command ()
  "The override must not leak: afterwards the current buffer's project rules."
  (claude-project-tests--setup)
  (claude-project-tests--with-projects
    (claude-project-tests--capturing-start (list (kbd "c"))
      (my/claude-code-in-project there))
    (should (equal (claude-code--directory) here))
    (should (equal default-directory here))))

(ert-deftest project/account-is-read-from-the-chosen-project ()
  "C-c C P proj a c must default the account from proj's .dir-locals.el."
  (claude-project-tests--setup)
  (claude-project-tests--with-projects
    (with-temp-file (expand-file-name ".dir-locals.el" there)
      (insert "((nil . ((my/claude-account . \"team\"))))"))
    (let ((my/claude-account-choices '("max" "team"))
          (my/claude-account-default "max")
          (offered nil))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt _choices &rest args)
                   (setq offered (nth 4 args)))))
        (claude-project-tests--capturing-start (list (kbd "a") (kbd "c"))
          (my/claude-code-in-project there)
          (should (equal offered "team"))
          (should (equal (mapcar #'car started) (list there))))))))

(ert-deftest project/unbound-key-asks-again ()
  "A stray key must not end the command: it re-prompts and the next key runs."
  (claude-project-tests--setup)
  (claude-project-tests--with-projects
    (claude-project-tests--capturing-start (list (kbd "Q") (kbd "C-x b") (kbd "c"))
      (my/claude-code-in-project there)
      (should (equal (mapcar #'car started) (list there)))
      (should-not keys))))

(ert-deftest project/quit-starts-nothing ()
  (claude-project-tests--setup)
  (claude-project-tests--with-projects
    (claude-project-tests--capturing-start (list (kbd "C-g"))
      ;; `should-error' cannot see a quit -- it is not an `error' -- so ERT
      ;; would report QUIT rather than a pass.  Catch it explicitly.
      (should (eq (condition-case nil
                      (progn (my/claude-code-in-project there) 'returned)
                    (quit 'quit))
                  'quit))
      (should-not started))))

(ert-deftest project/notices-cannot-hide-the-key-prompt ()
  "Regression: Claude's \"Ready\" notices replaced the prompt in the echo
area, so Emacs looked idle while it waited for a key."
  (claude-project-tests--setup)
  (claude-project-tests--with-projects
    (let ((inhibited-while-reading nil)
          (inhibited-while-running 'unset))
      (cl-letf (((symbol-function 'read-key-sequence-vector)
                 (lambda (&rest _)
                   (setq inhibited-while-reading inhibit-message)
                   (vconcat (kbd "c"))))
                ((symbol-function 'claude-code--start)
                 (lambda (&rest _)
                   (setq inhibited-while-running inhibit-message))))
        (my/claude-code-in-project there))
      (should inhibited-while-reading)
      ;; Only the wait is silenced, not the command it runs.
      (should-not inhibited-while-running))))

(ert-deftest project/choosing-a-project-twice-is-refused ()
  (claude-project-tests--setup)
  (claude-project-tests--with-projects
    (claude-project-tests--capturing-start (list (kbd "P"))
      (should-error (my/claude-code-in-project there) :type 'user-error))))

(provide 'claude-project-tests)
;;; claude-project-tests.el ends here
