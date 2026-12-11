;;; slack-test-guard.el --- Keep tests off the browser, network and Keychain -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded first by every test entry point.  A test must never open a
;; page in the user's browser, reach the network or read the user's
;; Keychain: a test that needs one of these stubs it with `cl-letf',
;; which replaces the guarded function for as long as the stub lasts.
;; A test that reaches one without a stub fails with an error that names
;; the function, instead of acting on the user's machine.

;;; Code:

(require 'browse-url)
(require 'url)

(defconst slack-test-guard-functions
  '(browse-url
    browse-url-default-browser
    browse-url-default-macosx-browser
    browse-url-generic
    browse-url-xdg-open
    url-retrieve
    url-retrieve-synchronously)
  "Functions no test may reach without stubbing them.")

(defconst slack-test-guard-programs
  '("security" "open" "osascript" "xdg-open" "secret-tool")
  "Programs no test may run: they reach the browser or a credential store.")

(defun slack-test-guard--refuse (name)
  "Return a function that signals an error saying NAME was reached."
  (lambda (&rest args)
    (error "Test reached `%s' without stubbing it: %S" name (car args))))

(defun slack-test-guard--check-program (program)
  "Signal an error when PROGRAM is one no test may run."
  (when (and (stringp program)
             (member (file-name-nondirectory program)
                     slack-test-guard-programs))
    (error "Test ran the program `%s' without stubbing the call" program)))

(defun slack-test-guard--call-process (program &rest _args)
  "Refuse PROGRAM when it is one no test may run."
  (slack-test-guard--check-program program))

(defun slack-test-guard--call-process-region (_start _end program &rest _args)
  "Refuse PROGRAM when it is one no test may run."
  (slack-test-guard--check-program program))

(defun slack-test-guard--start-process (_name _buffer program &rest _args)
  "Refuse PROGRAM when it is one no test may run."
  (slack-test-guard--check-program program))

(defun slack-test-guard--make-process (&rest args)
  "Refuse the command in ARGS when its program is one no test may run."
  (slack-test-guard--check-program (car (plist-get args :command))))

(defun slack-test-guard-install ()
  "Make the guarded functions and programs signal an error."
  (dolist (name slack-test-guard-functions)
    (advice-add name :override (slack-test-guard--refuse name)
                '((name . slack-test-guard))))
  (advice-add 'call-process :before #'slack-test-guard--call-process)
  (advice-add 'process-file :before #'slack-test-guard--call-process)
  (advice-add 'call-process-region :before
              #'slack-test-guard--call-process-region)
  (advice-add 'start-process :before #'slack-test-guard--start-process)
  (advice-add 'make-process :before #'slack-test-guard--make-process))

(slack-test-guard-install)

(provide 'slack-test-guard)
;;; slack-test-guard.el ends here
