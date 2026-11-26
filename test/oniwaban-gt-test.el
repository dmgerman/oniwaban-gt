;;; oniwaban-gt-test.el --- Tests for oniwaban-gt  -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Run with `make test' (or `make check-ci' for both Emacs versions).
;; No test needs a microphone or the speech server: voice commands are
;; given to earwig as text.

;;; Code:

(require 'ert)
(require 'oniwaban-gt)

(message "oniwaban-gt tests: %s, earwig %s"
         (car (split-string (emacs-version) "\n"))
         (or (ignore-errors
               (with-temp-buffer
                 (insert-file-contents (locate-library "earwig.el"))
                 (and (re-search-forward "^;; Version: \\(.+\\)$" nil t)
                      (match-string 1))))
             "unknown"))

;;;; The mode

(ert-deftest oniwaban-gt-test-mode-turns-on-and-off ()
  (unwind-protect
      (progn
        (oniwaban-gt-mode 1)
        (should oniwaban-gt-mode)
        (oniwaban-gt-mode -1)
        (should-not oniwaban-gt-mode))
    (oniwaban-gt-mode -1)))

;;;; The whitelist

(defconst oniwaban-gt-test-commands
  '((org-agenda          :say ("my agenda") :confirm nil)
    (mu4e                :say ("mail" "email") :confirm nil)
    (switch-to-buffer    :say ("buffer"))
    (kill-current-buffer :say ("kill buffer"))
    (org-todo            :modes (org-mode)))
  "A whitelist for the tests.")

(ert-deftest oniwaban-gt-test-words ()
  (should (equal (oniwaban-gt--words "Org agenda.") '("org" "agenda")))
  (should (equal (oniwaban-gt--words "kill-current-buffer") '("kill" "current" "buffer")))
  (should (equal (oniwaban-gt--words "  My, agenda!  ") '("my" "agenda")))
  (should (equal (oniwaban-gt--words "") nil)))

(ert-deftest oniwaban-gt-test-phrases-are-name-then-aliases ()
  (should (equal (oniwaban-gt--phrases '(org-agenda :say ("my agenda")))
                 '(("org" "agenda") ("my" "agenda"))))
  (should (equal (oniwaban-gt--phrases '(mu4e))
                 '(("mu4e")))))

(ert-deftest oniwaban-gt-test-confirm-is-the-default ()
  (should (oniwaban-gt--confirm-p '(kill-current-buffer)))
  (should (oniwaban-gt--confirm-p '(kill-current-buffer :say ("kill buffer"))))
  (should (oniwaban-gt--confirm-p '(kill-current-buffer :confirm t)))
  (should-not (oniwaban-gt--confirm-p '(org-agenda :confirm nil))))

(ert-deftest oniwaban-gt-test-modes-from-the-entry ()
  (with-temp-buffer
    (fundamental-mode)
    (should-not (oniwaban-gt--allowed-p '(org-todo :modes (org-mode)))))
  (with-temp-buffer
    (org-mode)
    (should (oniwaban-gt--allowed-p '(org-todo :modes (org-mode)))))
  (with-temp-buffer
    (should (oniwaban-gt--allowed-p '(org-agenda)))))

(ert-deftest oniwaban-gt-test-modes-from-a-derived-mode ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (should (oniwaban-gt--allowed-p '(eval-defun :modes (prog-mode))))))

(ert-deftest oniwaban-gt-test-modes-a-minor-mode-that-is-on ()
  (with-temp-buffer
    (should-not (oniwaban-gt--allowed-p '(ignore :modes (auto-fill-function-mode))))
    (setq-local oniwaban-gt-test--minor-mode t)
    (should (oniwaban-gt--allowed-p '(ignore :modes (oniwaban-gt-test--minor-mode))))))

(defvar oniwaban-gt-test--minor-mode nil
  "A variable standing for a minor mode in the tests.")

(defun oniwaban-gt-test--org-only ()
  "A command that declares its own mode."
  (interactive nil org-mode)
  nil)

(ert-deftest oniwaban-gt-test-modes-declared-by-the-command ()
  (with-temp-buffer
    (fundamental-mode)
    (should-not (oniwaban-gt--allowed-p '(oniwaban-gt-test--org-only))))
  (with-temp-buffer
    (org-mode)
    (should (oniwaban-gt--allowed-p '(oniwaban-gt-test--org-only)))))

;;;; Matching

(defun oniwaban-gt-test--match (text)
  "Match TEXT against the test whitelist, as (COMMAND REST PREFIX)."
  (let ((match (oniwaban-gt--match text oniwaban-gt-test-commands)))
    (and match (list (plist-get match :command)
                     (plist-get match :rest)
                     (plist-get match :prefix)))))

(ert-deftest oniwaban-gt-test-match-by-name ()
  (should (equal (oniwaban-gt-test--match "org agenda") '(org-agenda nil nil)))
  (should (equal (oniwaban-gt-test--match "Org Agenda.") '(org-agenda nil nil)))
  (should (equal (oniwaban-gt-test--match "kill current buffer")
                 '(kill-current-buffer nil nil))))

(ert-deftest oniwaban-gt-test-match-by-alias ()
  (should (equal (oniwaban-gt-test--match "my agenda") '(org-agenda nil nil)))
  (should (equal (oniwaban-gt-test--match "Mail.") '(mu4e nil nil)))
  (should (equal (oniwaban-gt-test--match "kill buffer") '(kill-current-buffer nil nil))))

(ert-deftest oniwaban-gt-test-match-rest-is-the-argument ()
  (should (equal (oniwaban-gt-test--match "switch to buffer notes")
                 '(switch-to-buffer "notes" nil)))
  (should (equal (oniwaban-gt-test--match "buffer init dot el")
                 '(switch-to-buffer "init dot el" nil))))

(ert-deftest oniwaban-gt-test-match-longest-wins ()
  ;; "buffer" is an alias of switch-to-buffer, but "kill buffer" is longer
  (let ((commands '((switch-to-buffer :say ("kill"))
                    (kill-current-buffer :say ("kill buffer")))))
    (should (eq (plist-get (oniwaban-gt--match "kill buffer" commands) :command)
                'kill-current-buffer))
    (should (equal (plist-get (oniwaban-gt--match "kill notes" commands) :rest)
                   "notes"))))

(ert-deftest oniwaban-gt-test-match-same-length-first-wins ()
  (let ((commands '((org-agenda :say ("agenda")) (org-todo :say ("agenda")))))
    (should (eq (plist-get (oniwaban-gt--match "agenda" commands) :command)
                'org-agenda))))

(ert-deftest oniwaban-gt-test-match-whole-words-only ()
  (should-not (oniwaban-gt-test--match "mailbox"))
  (should-not (oniwaban-gt-test--match "org"))
  (should-not (oniwaban-gt-test--match "")))

(ert-deftest oniwaban-gt-test-match-no-command ()
  (should-not (oniwaban-gt-test--match "launch the rockets")))

(ert-deftest oniwaban-gt-test-match-with-prefix ()
  (should (equal (oniwaban-gt-test--match "org agenda with prefix")
                 '(org-agenda nil (4))))
  (should (equal (oniwaban-gt-test--match "buffer notes with prefix")
                 '(switch-to-buffer "notes" (4)))))

(ert-deftest oniwaban-gt-test-match-with-argument ()
  (should (equal (oniwaban-gt-test--match "org agenda with argument four")
                 '(org-agenda nil 4)))
  (should (equal (oniwaban-gt-test--match "org agenda with argument 12")
                 '(org-agenda nil 12)))
  (should (equal (oniwaban-gt-test--match "buffer notes with argument twenty one")
                 '(switch-to-buffer "notes" 21))))

(ert-deftest oniwaban-gt-test-match-with-argument-not-a-number ()
  ;; Not a number: the words stay part of the argument
  (should (equal (oniwaban-gt-test--match "buffer notes with argument lots")
                 '(switch-to-buffer "notes with argument lots" nil))))

;;;; Checking the whitelist

(ert-deftest oniwaban-gt-test-whitelist-without-problems ()
  (should-not (oniwaban-gt--whitelist-problems
               '((org-agenda :say ("my agenda")) (mu4e :say ("mail"))))))

(ert-deftest oniwaban-gt-test-whitelist-phrase-said-for-two-commands ()
  (should (equal (oniwaban-gt--whitelist-problems
                  '((org-agenda :say ("agenda")) (org-todo :say ("agenda"))))
                 '("\"agenda\" is said for both org-agenda and org-todo"))))

(ert-deftest oniwaban-gt-test-whitelist-phrase-the-start-of-another ()
  ;; "kill" is also the start of the name "kill current buffer"
  (should (equal (oniwaban-gt--whitelist-problems
                  '((switch-to-buffer :say ("kill")) (kill-current-buffer :say ("kill buffer"))))
                 '("\"kill\" (switch-to-buffer) is the start of \"kill current buffer\" (kill-current-buffer)"
                   "\"kill\" (switch-to-buffer) is the start of \"kill buffer\" (kill-current-buffer)"))))

(ert-deftest oniwaban-gt-test-whitelist-aliases-of-one-command-are-fine ()
  (should-not (oniwaban-gt--whitelist-problems
               '((org-agenda :say ("agenda" "agenda view"))))))

(ert-deftest oniwaban-gt-test-check-whitelist-warns ()
  (let ((oniwaban-gt-commands '((org-agenda :say ("agenda")) (org-todo :say ("agenda"))))
        (warnings nil))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (_type message &rest _) (push message warnings))))
      (should (= (length (oniwaban-gt-check-whitelist)) 1))
      (should (equal warnings
                     '("Whitelist: \"agenda\" is said for both org-agenda and org-todo"))))))

;;;; The log

(defmacro oniwaban-gt-test-with-log (&rest body)
  "Run BODY with an empty *VA log*, killed afterwards."
  (declare (indent 0))
  `(progn
     (when (get-buffer oniwaban-gt-log-buffer)
       (kill-buffer oniwaban-gt-log-buffer))
     (unwind-protect (progn ,@body)
       (when (get-buffer oniwaban-gt-log-buffer)
         (kill-buffer oniwaban-gt-log-buffer)))))

(defun oniwaban-gt-test--log-lines ()
  "Return the lines of *VA log* without their times."
  (if (get-buffer oniwaban-gt-log-buffer)
      (mapcar (lambda (line) (substring line 20))
              (split-string (with-current-buffer oniwaban-gt-log-buffer
                              (buffer-string))
                            "\n" t))
    nil))

(ert-deftest oniwaban-gt-test-log-writes-with-the-time ()
  (oniwaban-gt-test-with-log
    (let ((oniwaban-gt-debug t))
      (oniwaban-gt-log "one %s" 1)
      (should (string-match-p
               "\\`[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9] [0-9:]\\{8\\} one 1\n\\'"
               (with-current-buffer oniwaban-gt-log-buffer (buffer-string)))))))

(ert-deftest oniwaban-gt-test-log-keeps-every-event ()
  (oniwaban-gt-test-with-log
    (let ((oniwaban-gt-debug t))
      (oniwaban-gt-log "one")
      (oniwaban-gt-log "two")
      (should (equal (oniwaban-gt-test--log-lines) '("one" "two")))
      (should (with-current-buffer oniwaban-gt-log-buffer buffer-read-only)))))

(ert-deftest oniwaban-gt-test-log-off-without-debug ()
  (oniwaban-gt-test-with-log
    (let ((oniwaban-gt-debug nil))
      (oniwaban-gt-log "one")
      (should-not (get-buffer oniwaban-gt-log-buffer)))))

(ert-deftest oniwaban-gt-test-message-is-logged ()
  (oniwaban-gt-test-with-log
    (let ((oniwaban-gt-debug t))
      (should (equal (oniwaban-gt--message "no command \"%s\"" "foo")
                     "VA: no command \"foo\""))
      (should (equal (oniwaban-gt-test--log-lines) '("no command \"foo\""))))))

;;;; The history

(ert-deftest oniwaban-gt-test-record-adds-most-recent-first ()
  (oniwaban-gt-test-with-log
    (let ((oniwaban-gt-history nil)
          (oniwaban-gt-history-size 100))
      (oniwaban-gt--record 'org-agenda nil nil 'ran)
      (oniwaban-gt--record 'replace-string '("a" "b") nil 'declined)
      (should (equal (mapcar (lambda (entry) (plist-get entry :command))
                             oniwaban-gt-history)
                     '(replace-string org-agenda)))
      (should (equal (plist-get (car oniwaban-gt-history) :args) '("a" "b")))
      (should (eq (plist-get (car oniwaban-gt-history) :outcome) 'declined))
      (should (plist-get (car oniwaban-gt-history) :time)))))

(ert-deftest oniwaban-gt-test-record-is-logged ()
  (oniwaban-gt-test-with-log
    (let ((oniwaban-gt-history nil)
          (oniwaban-gt-debug t))
      (oniwaban-gt--record 'replace-string '("a" "b") '(4) 'timeout)
      (should (equal (oniwaban-gt-test--log-lines)
                     '("timeout replace-string (\"a\" \"b\") (prefix (4))"))))))

(ert-deftest oniwaban-gt-test-history-size-limits ()
  (oniwaban-gt-test-with-log
    (let ((oniwaban-gt-history nil)
          (oniwaban-gt-history-size 2))
      (dotimes (i 5)
        (oniwaban-gt--record 'ignore (list i) nil 'ran))
      (should (equal (mapcar (lambda (entry) (plist-get entry :args))
                             oniwaban-gt-history)
                     '((4) (3)))))))

(ert-deftest oniwaban-gt-test-history-size-zero-or-nil-is-unlimited ()
  (oniwaban-gt-test-with-log
    (dolist (size '(0 nil))
      (let ((oniwaban-gt-history nil)
            (oniwaban-gt-history-size size))
        (dotimes (i 150)
          (oniwaban-gt--record 'ignore (list i) nil 'ran))
        (should (= (length oniwaban-gt-history) 150))))))

(provide 'oniwaban-gt-test)
;;; oniwaban-gt-test.el ends here
