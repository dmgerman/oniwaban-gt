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

;; oniwaban runs a voice command from a timer, once earwig is done; the
;; tests run it at once.
(setq oniwaban-gt--defer-function #'funcall)

;;;; The mode

(ert-deftest oniwaban-gt-test-mode-turns-on-and-off ()
  (let ((earwig-extra-commands '(("keep me" ignore "keep me")))
        (oniwaban-gt-commands nil))
    (unwind-protect
        (progn
          (oniwaban-gt-mode 1)
          (should oniwaban-gt-mode)
          (should (equal (car earwig-extra-commands) oniwaban-gt--earwig-entry))
          (should (advice-member-p #'oniwaban-gt--around-run-command 'earwig-run-command))
          (should (advice-member-p #'oniwaban-gt--around-run-step 'earwig--run-step))
          (oniwaban-gt-mode -1)
          (should-not oniwaban-gt-mode)
          (should (equal earwig-extra-commands '(("keep me" ignore "keep me"))))
          (should-not (advice-member-p #'oniwaban-gt--around-run-command 'earwig-run-command))
          (should-not (advice-member-p #'oniwaban-gt--around-run-step 'earwig--run-step)))
      (oniwaban-gt-mode -1))))

(ert-deftest oniwaban-gt-test-mode-checks-the-whitelist ()
  (let ((earwig-extra-commands nil)
        (oniwaban-gt-commands '((org-agenda :say ("agenda")) (org-todo :say ("agenda"))))
        (warnings nil))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (_type message &rest _) (push message warnings))))
      (unwind-protect (oniwaban-gt-mode 1)
        (oniwaban-gt-mode -1)))
    (should (= (length warnings) 1))))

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
  "Run BODY with an empty *oniwaban log*, killed afterwards."
  (declare (indent 0))
  `(progn
     (when (get-buffer oniwaban-gt-log-buffer)
       (kill-buffer oniwaban-gt-log-buffer))
     (unwind-protect (progn ,@body)
       (when (get-buffer oniwaban-gt-log-buffer)
         (kill-buffer oniwaban-gt-log-buffer)))))

(defun oniwaban-gt-test--log-lines ()
  "Return the lines of *oniwaban log* without their times."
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
                     "oniwaban: no command \"foo\""))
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

;;;; Running commands by voice

(defvar oniwaban-gt-test--calls nil
  "Calls of the test commands, most recent first.")

(defun oniwaban-gt-test--hello ()
  "Record a call."
  (interactive)
  (push (list 'hello (called-interactively-p 'any)) oniwaban-gt-test--calls))

(defun oniwaban-gt-test--greet (name)
  "Record a call with NAME.
It reads NAME with `read-string' called from Lisp, which the tests can
replace; the \"s\" interactive code reads from C, which they can't."
  (interactive (list (read-string "Name: ")))
  (push (list 'greet name) oniwaban-gt-test--calls))

(defun oniwaban-gt-test--show-prefix (arg)
  "Record a call with the prefix argument ARG."
  (interactive "P")
  (push (list 'prefix arg) oniwaban-gt-test--calls))

(defun oniwaban-gt-test--org-hello ()
  "Record a call; only in Org mode."
  (interactive nil org-mode)
  (push (list 'org-hello) oniwaban-gt-test--calls))

(defun oniwaban-gt-test--careful ()
  "Record a call; asks for confirmation."
  (interactive)
  (push (list 'careful) oniwaban-gt-test--calls))

(defconst oniwaban-gt-test-run-commands
  '((oniwaban-gt-test--hello       :say ("say hello") :confirm nil)
    (oniwaban-gt-test--greet       :say ("greet") :confirm nil)
    (oniwaban-gt-test--show-prefix :say ("show prefix") :confirm nil)
    (oniwaban-gt-test--org-hello   :say ("org hello") :confirm nil)
    (oniwaban-gt-test--careful     :say ("careful")))
  "The whitelist of the tests that run commands.")

(defun oniwaban-gt-test--read-from-minibuffer (&rest _)
  "Stand-in for `read-from-minibuffer' in batch tests.
Runs `minibuffer-setup-hook' in a temporary buffer, as a minibuffer
would, and returns the text it leaves there, after running
`minibuffer-exit-hook'."
  (with-temp-buffer
    (run-hooks 'minibuffer-setup-hook)
    (prog1 (buffer-substring-no-properties (point-min) (point-max))
      (run-hooks 'minibuffer-exit-hook))))

(defmacro oniwaban-gt-test-with-voice (&rest body)
  "Run BODY with oniwaban on, the test whitelist and an empty history.
Prompts answer with the text typed into them; *oniwaban log* is killed
afterwards."
  (declare (indent 0))
  `(let ((earwig-extra-commands nil)
         (oniwaban-gt--prompt-listen-function #'ignore)
         (unread-command-events nil)
         (oniwaban-gt-commands oniwaban-gt-test-run-commands)
         (oniwaban-gt-history nil)
         (oniwaban-gt-test--calls nil))
     (oniwaban-gt-test-with-log
       (cl-letf (((symbol-function 'read-from-minibuffer)
                  #'oniwaban-gt-test--read-from-minibuffer)
                 ((symbol-function 'read-string)
                  #'oniwaban-gt-test--read-from-minibuffer))
         (unwind-protect
             (progn (oniwaban-gt-mode 1) ,@body)
           (oniwaban-gt-mode -1))))))

(ert-deftest oniwaban-gt-test-earwig-finds-run ()
  (oniwaban-gt-test-with-voice
    (should (equal (earwig-find-command "Run say hello.")
                   '(oniwaban-gt-run "say hello")))))

(ert-deftest oniwaban-gt-test-run-by-name-and-alias ()
  (oniwaban-gt-test-with-voice
    (earwig-run-command "run say hello")
    (earwig-run-command "run oniwaban gt test hello")
    (should (equal oniwaban-gt-test--calls '((hello t) (hello t))))))

(ert-deftest oniwaban-gt-test-run-records-the-history ()
  (oniwaban-gt-test-with-voice
    (earwig-run-command "run greet notes")
    (should (equal (mapcar (lambda (entry)
                             (list (plist-get entry :command) (plist-get entry :args)
                                   (plist-get entry :outcome)))
                           oniwaban-gt-history)
                   '((oniwaban-gt-test--greet ("notes") ran))))))

(ert-deftest oniwaban-gt-test-run-rest-fills-the-first-prompt ()
  (oniwaban-gt-test-with-voice
    (earwig-run-command "run greet Budget Report.")
    (should (equal oniwaban-gt-test--calls '((greet "Budget Report"))))))

(ert-deftest oniwaban-gt-test-run-with-prefix ()
  (oniwaban-gt-test-with-voice
    (earwig-run-command "run show prefix with prefix")
    (earwig-run-command "run show prefix with argument three")
    (earwig-run-command "run show prefix")
    (should (equal oniwaban-gt-test--calls '((prefix nil) (prefix 3) (prefix (4)))))))

(ert-deftest oniwaban-gt-test-run-advice-is-removed ()
  (oniwaban-gt-test-with-voice
    (earwig-run-command "run say hello")
    (should-not (advice-member-p 'oniwaban-gt--receive-arguments 'oniwaban-gt-test--hello))
    (call-interactively #'oniwaban-gt-test--hello)
    (should (= (length oniwaban-gt-test--calls) 2))
    ;; Called directly, it is not recorded
    (should (= (length oniwaban-gt-history) 1))))

(ert-deftest oniwaban-gt-test-run-refused-in-another-mode ()
  (oniwaban-gt-test-with-voice
    (with-temp-buffer
      (fundamental-mode)
      (earwig-run-command "run org hello"))
    (should-not oniwaban-gt-test--calls)
    (should (member "oniwaban-gt-test--org-hello is not available in fundamental-mode"
                    (oniwaban-gt-test--log-lines)))
    (with-temp-buffer
      (org-mode)
      (earwig-run-command "run org hello"))
    (should (equal oniwaban-gt-test--calls '((org-hello))))))

(ert-deftest oniwaban-gt-test-run-no-command-falls-back ()
  (oniwaban-gt-test-with-voice
    (let ((oniwaban-gt-fallback-to-execute-command t)
          (offered nil))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _)
                   (setq offered (list (oniwaban-gt-test--read-from-minibuffer)
                                       (mapcar #'car collection)))
                   "say hello")))
        (earwig-run-command "run say goodbye"))
      (should (equal (car offered) "say goodbye"))
      (should (member "say hello" (cadr offered)))
      (should (equal oniwaban-gt-test--calls '((hello t))))
      (should (member "no command \"say goodbye\"" (oniwaban-gt-test--log-lines))))))

(ert-deftest oniwaban-gt-test-run-no-command-without-fallback ()
  (oniwaban-gt-test-with-voice
    (let ((oniwaban-gt-fallback-to-execute-command nil))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (error "Should not prompt"))))
        (earwig-run-command "run say goodbye"))
      (should-not oniwaban-gt-test--calls)
      (should (member "no command \"say goodbye\"" (oniwaban-gt-test--log-lines))))))

(ert-deftest oniwaban-gt-test-run-ends-the-chain ()
  (oniwaban-gt-test-with-voice
    (with-temp-buffer
      (insert "one\ntwo\n")
      (set-window-buffer (selected-window) (current-buffer))
      (goto-char (point-max))
      (earwig-run-command "run say hello and then go to top")
      (should (= (point) (point-max))))
    (should (equal oniwaban-gt-test--calls '((hello t))))
    (should (member "\"go to top\" not run: an oniwaban command ends the chain"
                    (oniwaban-gt-test--log-lines)))))

(ert-deftest oniwaban-gt-test-run-after-other-steps ()
  (oniwaban-gt-test-with-voice
    (with-temp-buffer
      (insert "one\ntwo\n")
      (set-window-buffer (selected-window) (current-buffer))
      (goto-char (point-max))
      (earwig-run-command "go to top and then run say hello")
      (should (= (point) (point-min))))
    (should (equal oniwaban-gt-test--calls '((hello t))))))

(ert-deftest oniwaban-gt-test-each-voice-command-starts-a-new-chain ()
  (oniwaban-gt-test-with-voice
    (earwig-run-command "run say hello")
    (earwig-run-command "run say hello")
    (should (= (length oniwaban-gt-test--calls) 2))))

(ert-deftest oniwaban-gt-test-help ()
  (oniwaban-gt-test-with-voice
    (unwind-protect
        (progn
          (earwig-run-command "run help")
          (let ((text (with-current-buffer "*oniwaban help*" (buffer-string))))
            (should (string-match-p "oniwaban gt test hello | say hello" text))
            (should (string-match-p "oniwaban-gt-test--careful, asks first" text))
            (should (string-match-p "oniwaban-gt-test--hello, runs without approval" text))
            (should (string-match-p "only in org-mode" text))))
      (when (get-buffer "*oniwaban help*")
        (kill-buffer "*oniwaban help*")))))

(ert-deftest oniwaban-gt-test-execute-command-runs-the-choice ()
  (oniwaban-gt-test-with-voice
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "greet")))
      (oniwaban-gt-execute-command))
    (should (equal oniwaban-gt-test--calls '((greet ""))))))

;;;; Asking a question

(defvar oniwaban-gt-test--answers nil
  "Answers the test questions received, most recent first.")

(defvar oniwaban-gt-test--listened 0
  "How many times oniwaban started listening in a test.")

(defmacro oniwaban-gt-test-with-question (&rest body)
  "Run BODY with oniwaban on and listening replaced by a counter.
Restores earwig's settings and drops a question left pending."
  (declare (indent 0))
  `(let ((earwig-extra-commands '(("keep me" ignore "keep me")))
         (earwig-cancel-words '("cancel" "never mind"))
         (earwig-command-auto-stop nil)
         (oniwaban-gt-commands nil)
         (oniwaban-gt-test--answers nil)
         (oniwaban-gt-test--listened 0)
         (oniwaban-gt--listen-function (lambda () (cl-incf oniwaban-gt-test--listened))))
     (oniwaban-gt-test-with-log
       (unwind-protect
           (progn (oniwaban-gt-mode 1) ,@body)
         (oniwaban-gt--end-question)
         (oniwaban-gt-mode -1)))))

(defun oniwaban-gt-test--ask ()
  "Ask a test question; its answer goes to `oniwaban-gt-test--answers'."
  (oniwaban-gt-ask "Run it?" (lambda (answer) (push answer oniwaban-gt-test--answers))))

(ert-deftest oniwaban-gt-test-ask-listens-and-changes-earwig ()
  (oniwaban-gt-test-with-question
    (oniwaban-gt-test--ask)
    (should oniwaban-gt--pending)
    (should (= oniwaban-gt-test--listened 1))
    (should (null earwig-cancel-words))
    (should (equal earwig-command-auto-stop (oniwaban-gt--auto-stop)))
    (should (equal (oniwaban-gt-test--log-lines) '("Run it?  Say yes, no or cancel")))))

(ert-deftest oniwaban-gt-test-ask-answers-by-voice ()
  (dolist (case '(("Yes." yes) ("yeah" yes) ("Do it!" yes) ("no" no) ("Nope." no)
                  ("Cancel." cancel) ("never mind" cancel) ("stop" cancel)))
    (oniwaban-gt-test-with-question
      (oniwaban-gt-test--ask)
      (earwig-run-command (car case))
      (should (equal oniwaban-gt-test--answers (cdr case)))
      (should-not oniwaban-gt--pending))))

(ert-deftest oniwaban-gt-test-ask-answers-with-keys ()
  (should (eq (keymap-lookup oniwaban-gt-answer-map "y") #'oniwaban-gt-answer-yes))
  (should (eq (keymap-lookup oniwaban-gt-answer-map "n") #'oniwaban-gt-answer-no))
  (should (eq (keymap-lookup oniwaban-gt-answer-map "C-g") #'oniwaban-gt-answer-cancel))
  (oniwaban-gt-test-with-question
    (oniwaban-gt-test--ask)
    (call-interactively #'oniwaban-gt-answer-no)
    (should (equal oniwaban-gt-test--answers '(no)))))

(ert-deftest oniwaban-gt-test-ask-restores-earwig ()
  (oniwaban-gt-test-with-question
    (oniwaban-gt-test--ask)
    (oniwaban-gt-answer-yes)
    (should (equal earwig-cancel-words '("cancel" "never mind")))
    (should (null earwig-command-auto-stop))
    (should (equal earwig-extra-commands
                   (list oniwaban-gt--earwig-entry '("keep me" ignore "keep me"))))))

(ert-deftest oniwaban-gt-test-ask-whole-utterance-only ()
  (oniwaban-gt-test-with-question
    (oniwaban-gt-test--ask)
    (earwig-run-command "I said no, yes is wrong")
    (should-not oniwaban-gt-test--answers)
    (should oniwaban-gt--pending)))

(ert-deftest oniwaban-gt-test-ask-one-retry-then-cancel ()
  (oniwaban-gt-test-with-question
    (oniwaban-gt-test--ask)
    (let ((timer (plist-get oniwaban-gt--pending :timer)))
      (earwig-run-command "breaking news")
      (should oniwaban-gt--pending)
      (should (= oniwaban-gt-test--listened 2))
      ;; The timeout is not restarted
      (should (eq (plist-get oniwaban-gt--pending :timer) timer)))
    (earwig-run-command "the weather")
    (should-not oniwaban-gt--pending)
    (should (equal oniwaban-gt-test--answers '(timeout)))
    (should (member "heard \"breaking news\".  Run it?  Say yes, no or cancel"
                    (oniwaban-gt-test--log-lines)))
    (should (member "heard \"the weather\": no answer understood, cancelled"
                    (oniwaban-gt-test--log-lines)))))

(ert-deftest oniwaban-gt-test-ask-a-retry-can-still-be-answered ()
  (oniwaban-gt-test-with-question
    (oniwaban-gt-test--ask)
    (earwig-run-command "breaking news")
    (earwig-run-command "yes")
    (should (equal oniwaban-gt-test--answers '(yes)))))

(ert-deftest oniwaban-gt-test-ask-refuses-other-commands ()
  (oniwaban-gt-test-with-question
    (let ((oniwaban-gt-commands '((oniwaban-gt-test--hello :confirm nil)))
          (oniwaban-gt-test--calls nil))
      (oniwaban-gt-test--ask)
      (earwig-run-command "run oniwaban gt test hello")
      (should-not oniwaban-gt-test--calls)
      (should oniwaban-gt--pending))))

(ert-deftest oniwaban-gt-test-ask-timeout-cancels ()
  (oniwaban-gt-test-with-question
    (cl-letf (((symbol-function 'ding) #'ignore))
      (oniwaban-gt-test--ask)
      (oniwaban-gt--timeout))
    (should (equal oniwaban-gt-test--answers '(timeout)))
    (should-not oniwaban-gt--pending)
    (should (equal earwig-cancel-words '("cancel" "never mind")))
    (should (member "no answer: cancelled" (oniwaban-gt-test--log-lines)))))

(ert-deftest oniwaban-gt-test-ask-timer-uses-the-timeout ()
  (oniwaban-gt-test-with-question
    (let ((oniwaban-gt-timeout 0.05))
      (cl-letf (((symbol-function 'ding) #'ignore))
        (oniwaban-gt-test--ask)
        (with-timeout (2 (ert-fail "the timeout did not fire"))
          (while oniwaban-gt--pending
            (accept-process-output nil 0.01)))))
    (should (equal oniwaban-gt-test--answers '(timeout)))))

(ert-deftest oniwaban-gt-test-ask-only-one-question ()
  (oniwaban-gt-test-with-question
    (oniwaban-gt-test--ask)
    (should-error (oniwaban-gt-test--ask) :type 'user-error)))

(ert-deftest oniwaban-gt-test-ask-answer-runs-in-the-asking-window ()
  (oniwaban-gt-test-with-question
    (let ((window (selected-window))
          (seen nil))
      (oniwaban-gt-ask "Run it?" (lambda (_) (setq seen (selected-window))))
      (oniwaban-gt-answer-yes)
      (should (eq seen window)))))

;;;; Confirming after the arguments are gathered

(defun oniwaban-gt-test--replace (from to)
  "Record a call with FROM and TO."
  (interactive (list (read-string "Replace: ") (read-string "With: ")))
  (push (list 'replace from to (current-buffer)) oniwaban-gt-test--calls))

(defun oniwaban-gt-test--in-region (beg end)
  "Record a call with the region BEG to END."
  (interactive "r")
  (push (list 'region beg end) oniwaban-gt-test--calls))

(defmacro oniwaban-gt-test-with-confirmation (&rest body)
  "Run BODY as `oniwaban-gt-test-with-voice', with listening replaced."
  (declare (indent 0))
  `(let ((earwig-cancel-words '("cancel"))
         (earwig-command-auto-stop nil)
         (oniwaban-gt--listen-function #'ignore))
     (oniwaban-gt-test-with-voice
       (let ((oniwaban-gt-commands
              (append '((oniwaban-gt-test--replace :say ("replace"))
                        (oniwaban-gt-test--in-region :say ("in region") :confirm nil))
                      oniwaban-gt-commands)))
         (unwind-protect (progn ,@body)
           (oniwaban-gt--end-question))))))

(defun oniwaban-gt-test--outcomes ()
  "Return the outcomes in the history, most recent first."
  (mapcar (lambda (entry) (plist-get entry :outcome)) oniwaban-gt-history))

(ert-deftest oniwaban-gt-test-confirm-yes-runs ()
  (oniwaban-gt-test-with-confirmation
    (earwig-run-command "run careful")
    (should-not oniwaban-gt-test--calls)
    (should oniwaban-gt--pending)
    (earwig-run-command "yes")
    (should (equal oniwaban-gt-test--calls '((careful))))
    (should (equal (oniwaban-gt-test--outcomes) '(ran)))))

(ert-deftest oniwaban-gt-test-confirm-no-cancel-and-timeout-do-not-run ()
  (dolist (case '(("no" declined) ("cancel" cancelled)))
    (oniwaban-gt-test-with-confirmation
      (earwig-run-command "run careful")
      (earwig-run-command (car case))
      (should-not oniwaban-gt-test--calls)
      (should (equal (oniwaban-gt-test--outcomes) (cdr case)))))
  (oniwaban-gt-test-with-confirmation
    (cl-letf (((symbol-function 'ding) #'ignore))
      (earwig-run-command "run careful")
      (oniwaban-gt--timeout))
    (should-not oniwaban-gt-test--calls)
    (should (equal (oniwaban-gt-test--outcomes) '(timeout)))))

(ert-deftest oniwaban-gt-test-confirm-shows-the-arguments ()
  (oniwaban-gt-test-with-confirmation
    (earwig-run-command "run replace Monday")
    (should (equal (plist-get oniwaban-gt--pending :prompt)
                   "Run oniwaban-gt-test--replace: Monday, ?"))))

(ert-deftest oniwaban-gt-test-confirm-runs-with-the-arguments ()
  (oniwaban-gt-test-with-confirmation
    (with-temp-buffer
      (let ((buffer (current-buffer)))
        (earwig-run-command "run replace Monday")
        (with-temp-buffer
          (earwig-run-command "yes"))
        (should (equal oniwaban-gt-test--calls `((replace "Monday" "" ,buffer))))))
    (should (equal (plist-get (car oniwaban-gt-history) :args) '("Monday" "")))))

(ert-deftest oniwaban-gt-test-describe ()
  (should (equal (oniwaban-gt--describe 'kill-current-buffer nil)
                 "Run kill-current-buffer?"))
  (should (equal (oniwaban-gt--describe 'oniwaban-gt-test--replace '("a" "b"))
                 "Run oniwaban-gt-test--replace: a, b?"))
  (should (equal (oniwaban-gt--describe 'oniwaban-gt-test--replace '(1 nil))
                 "Run oniwaban-gt-test--replace: 1, nil?")))

(defun oniwaban-gt-test--string-spec (from to)
  "Take FROM and TO with a string spec."
  (interactive "sReplace: \nsWith: ")
  (list from to))

(ert-deftest oniwaban-gt-test-describe-with-prompts ()
  (should (equal (oniwaban-gt--spec-labels 'oniwaban-gt-test--string-spec)
                 '("Replace" "With")))
  (should (equal (oniwaban-gt--describe 'oniwaban-gt-test--string-spec '("Monday" "Tuesday"))
                 "Run oniwaban-gt-test--string-spec: Replace: Monday / With: Tuesday?"))
  ;; Codes without a prompt: values only
  (should-not (oniwaban-gt--spec-labels 'oniwaban-gt-test--in-region))
  (should-not (oniwaban-gt--spec-labels 'oniwaban-gt-test--replace)))

(ert-deftest oniwaban-gt-test-region-needed ()
  (should (oniwaban-gt--needs-region-p 'oniwaban-gt-test--in-region))
  (should-not (oniwaban-gt--needs-region-p 'oniwaban-gt-test--string-spec))
  (oniwaban-gt-test-with-confirmation
    (with-temp-buffer
      (insert "some text")
      (transient-mark-mode 1)
      (deactivate-mark)
      (earwig-run-command "run in region")
      (should-not oniwaban-gt-test--calls)
      (should (member "oniwaban-gt-test--in-region needs a region; select one first"
                      (oniwaban-gt-test--log-lines)))
      (set-mark 1)
      (goto-char 5)
      (activate-mark)
      (earwig-run-command "run in region")
      (should (equal oniwaban-gt-test--calls '((region 1 5)))))))

;;;; Re-running from the history

(ert-deftest oniwaban-gt-test-repeat-asks-and-reruns ()
  (oniwaban-gt-test-with-confirmation
    (earwig-run-command "run replace Monday")
    (earwig-run-command "no")
    (should (equal (oniwaban-gt-test--outcomes) '(declined)))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _)
                 (car (all-completions "" collection)))))
      (call-interactively #'oniwaban-gt-repeat))
    (should (equal (plist-get oniwaban-gt--pending :prompt)
                   "Run oniwaban-gt-test--replace: Monday, ?"))
    (oniwaban-gt-answer-yes)
    (should (equal (mapcar #'butlast oniwaban-gt-test--calls) '((replace "Monday" ""))))
    (should (equal (oniwaban-gt-test--outcomes) '(ran declined)))))

(ert-deftest oniwaban-gt-test-repeat-with-prefix-takes-the-last-cancelled ()
  (oniwaban-gt-test-with-confirmation
    (oniwaban-gt--record 'oniwaban-gt-test--hello nil nil 'ran)
    (oniwaban-gt--record 'oniwaban-gt-test--greet '("old") nil 'timeout)
    (oniwaban-gt--record 'oniwaban-gt-test--greet '("new") nil 'cancelled)
    (oniwaban-gt--record 'oniwaban-gt-test--hello nil nil 'declined)
    (let ((current-prefix-arg '(4)))
      (call-interactively #'oniwaban-gt-repeat))
    (should (equal (plist-get oniwaban-gt--pending :prompt)
                   "Run oniwaban-gt-test--greet: new?"))
    (oniwaban-gt-answer-yes)
    (should (equal oniwaban-gt-test--calls '((greet "new"))))))

(ert-deftest oniwaban-gt-test-repeat-nothing-to-repeat ()
  (oniwaban-gt-test-with-confirmation
    (should-error (call-interactively #'oniwaban-gt-repeat) :type 'user-error)
    (oniwaban-gt--record 'oniwaban-gt-test--hello nil nil 'ran)
    (let ((current-prefix-arg '(4)))
      (should-error (call-interactively #'oniwaban-gt-repeat) :type 'user-error))))

(ert-deftest oniwaban-gt-test-repeat-choices-most-recent-first ()
  (oniwaban-gt-test-with-confirmation
    (oniwaban-gt--record 'oniwaban-gt-test--hello nil nil 'ran)
    (oniwaban-gt--record 'oniwaban-gt-test--greet '("x") nil 'timeout)
    (let ((offered nil))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _)
                   (setq offered (all-completions "" collection))
                   (car offered))))
        (call-interactively #'oniwaban-gt-repeat))
      (should (string-prefix-p "1. oniwaban-gt-test--greet \"x\"  (timeout, " (car offered)))
      (should (string-prefix-p "2. oniwaban-gt-test--hello  (ran, " (cadr offered))))))

(ert-deftest oniwaban-gt-test-repeat-by-voice-records-the-command-only ()
  (oniwaban-gt-test-with-confirmation
    (let ((oniwaban-gt-commands (cons '(oniwaban-gt-repeat :say ("repeat") :confirm nil)
                                      oniwaban-gt-commands)))
      (oniwaban-gt--record 'oniwaban-gt-test--greet '("x") nil 'cancelled)
      (earwig-run-command "run repeat with prefix")
      (earwig-run-command "yes")
      (should (equal oniwaban-gt-test--calls '((greet "x"))))
      (should (equal (mapcar (lambda (entry) (plist-get entry :command)) oniwaban-gt-history)
                     '(oniwaban-gt-test--greet oniwaban-gt-test--greet))))))

;;;; The indicator

(defvar earwig-indicator-texts)

(ert-deftest oniwaban-gt-test-indicator-while-a-question-waits ()
  (let ((earwig-indicator-texts '((dictate . " mic pen ") (command . " mic cmd "))))
    (oniwaban-gt-test-with-question
      (oniwaban-gt-test--ask)
      (should (equal (alist-get 'command earwig-indicator-texts)
                     (alist-get 'question oniwaban-gt-indicator-texts)))
      (should (equal (alist-get 'dictate earwig-indicator-texts) " mic pen "))
      (oniwaban-gt-answer-yes)
      (should (equal earwig-indicator-texts
                     '((dictate . " mic pen ") (command . " mic cmd ")))))))

(ert-deftest oniwaban-gt-test-indicator-restored-after-a-timeout ()
  (let ((earwig-indicator-texts '((command . " mic cmd "))))
    (oniwaban-gt-test-with-question
      (cl-letf (((symbol-function 'ding) #'ignore))
        (oniwaban-gt-test--ask)
        (oniwaban-gt--timeout))
      (should (equal earwig-indicator-texts '((command . " mic cmd ")))))))

(ert-deftest oniwaban-gt-test-indicator-without-earwig-indicator ()
  (should-not (boundp 'earwig-indicator-texts))
  (oniwaban-gt-test-with-question
    (oniwaban-gt-test--ask)
    (oniwaban-gt-answer-yes)
    (should-not (boundp 'earwig-indicator-texts))))

;;;; Voice in prompts

(defmacro oniwaban-gt-test-with-prompt (&rest body)
  "Run BODY in a buffer standing in for an oniwaban prompt.
oniwaban is on, listening is counted, and the prompt is closed after."
  (declare (indent 0))
  `(let ((earwig-extra-commands '(("keep me" ignore "keep me")))
         (earwig-cancel-words '("cancel"))
         (unread-command-events nil)
         (oniwaban-gt-test--listened 0)
         (oniwaban-gt--prompt-listen-function (lambda () (cl-incf oniwaban-gt-test--listened)))
         (oniwaban-gt-commands nil))
     (oniwaban-gt-test-with-log
       (unwind-protect
           (progn
             (oniwaban-gt-mode 1)
             (with-temp-buffer
               (let ((oniwaban-gt--in-command t))
                 (run-hooks 'minibuffer-setup-hook))
               (unwind-protect (progn ,@body)
                 (run-hooks 'minibuffer-exit-hook))))
         (oniwaban-gt-mode -1)))))

(ert-deftest oniwaban-gt-test-prompt-starts-and-ends ()
  (let ((earwig-indicator-texts '((command . " mic cmd "))))
    (oniwaban-gt-test-with-prompt
      (should oniwaban-gt--prompt)
      (should oniwaban-gt--prompt-buffer-p)
      (should oniwaban-gt-prompt-mode)
      (should (= oniwaban-gt-test--listened 1))
      (should (null earwig-cancel-words))
      (should (equal (alist-get 'command earwig-indicator-texts)
                     (alist-get 'prompt oniwaban-gt-indicator-texts)))
      (should (> (length earwig-extra-commands) 3))
      (run-hooks 'minibuffer-exit-hook)
      (should-not oniwaban-gt--prompt)
      (should-not oniwaban-gt--prompt-buffer-p)
      (should-not oniwaban-gt-prompt-mode)
      (should (equal earwig-cancel-words '("cancel")))
      (should (equal earwig-indicator-texts '((command . " mic cmd "))))
      (should (equal earwig-extra-commands
                     (list oniwaban-gt--earwig-entry '("keep me" ignore "keep me")))))))

(ert-deftest oniwaban-gt-test-prompt-only-while-reading-arguments ()
  (let ((earwig-extra-commands nil)
        (oniwaban-gt-commands nil)
        (oniwaban-gt--prompt-listen-function #'ignore))
    (unwind-protect
        (progn
          (oniwaban-gt-mode 1)
          (with-temp-buffer
            (run-hooks 'minibuffer-setup-hook)
            (should-not oniwaban-gt--prompt)))
      (oniwaban-gt-mode -1))))

(ert-deftest oniwaban-gt-test-prompt-commands-queue-events ()
  (oniwaban-gt-test-with-prompt
    (dolist (case '(("next" oniwaban-next nil) ("cancel" oniwaban-cancel nil)
                    ("down" oniwaban-down nil) ("page down" oniwaban-page-down nil)
                    ("pick three" oniwaban-pick 3) ("plus two" oniwaban-plus 2)
                    ("minus 4" oniwaban-minus 4) ("as typed" oniwaban-as-typed nil)
                    ("delete word" oniwaban-delete-word nil) ("help" oniwaban-help nil)))
      (setq unread-command-events nil)
      (earwig-run-command (car case))
      (should (equal unread-command-events (list (nth 1 case))))
      (should (equal oniwaban-gt--prompt-arg (nth 2 case))))))

(ert-deftest oniwaban-gt-test-prompt-events-are-bound ()
  (dolist (action oniwaban-gt--prompt-actions)
    (should (eq (lookup-key oniwaban-gt-prompt-mode-map
                            (vector (oniwaban-gt--prompt-event (car action))))
                #'oniwaban-gt--prompt-dispatch))))

(defun oniwaban-gt-test--dispatch (name)
  "Run the prompt command NAME as its event would."
  (let ((last-input-event (oniwaban-gt--prompt-event name)))
    (oniwaban-gt--prompt-dispatch)))

(ert-deftest oniwaban-gt-test-prompt-dispatch-without-vertico ()
  (oniwaban-gt-test-with-prompt
    (insert "budget report")
    (oniwaban-gt-test--dispatch 'delete-word)
    (should (equal (buffer-string) "budget "))
    (oniwaban-gt-test--dispatch 'clear)
    (should (equal (buffer-string) ""))
    (oniwaban-gt-test--dispatch 'first)
    (should (member "\"first\" does nothing in this prompt" (oniwaban-gt-test--log-lines)))))

(ert-deftest oniwaban-gt-test-prompt-dispatch-with-vertico ()
  (oniwaban-gt-test-with-prompt
    (let ((calls nil))
      (cl-letf (((symbol-function 'vertico-next) (lambda (&optional n) (push (list 'next n) calls)))
                ((symbol-function 'vertico-exit) (lambda (&rest _) (interactive) (push '(exit) calls))))
        (setq-local vertico--input t)
        (setq oniwaban-gt--prompt-arg 3)
        (oniwaban-gt-test--dispatch 'plus)
        (oniwaban-gt-test--dispatch 'next)
        (should (equal calls '((exit) (next 3))))))))

(ert-deftest oniwaban-gt-test-prompt-pick-queues-vertico-insert ()
  (oniwaban-gt-test-with-prompt
    (let ((prefix-arg nil))
      (cl-letf (((symbol-function 'vertico-insert) #'ignore))
        (setq-local vertico--input t)
        (setq oniwaban-gt--prompt-arg 3)
        (oniwaban-gt-test--dispatch 'pick)
        (should (equal prefix-arg 3))
        (should (equal unread-command-events '(oniwaban-pick-insert)))
        (should (eq (lookup-key oniwaban-gt-prompt-mode-map [oniwaban-pick-insert])
                    'vertico-insert))))))

(ert-deftest oniwaban-gt-test-prompt-number-needed ()
  (oniwaban-gt-test-with-prompt
    (setq oniwaban-gt--prompt-arg nil)
    (oniwaban-gt-test--dispatch 'plus)
    (should (member "\"plus\" needs a number" (oniwaban-gt-test--log-lines)))))

(ert-deftest oniwaban-gt-test-prompt-dictation-is-cleaned ()
  (oniwaban-gt-test-with-prompt
    (should (equal (earwig-fit-to-context "Budget Report." (current-buffer) (point))
                   "budget report"))
    (insert "budget")
    (should (equal (earwig-fit-to-context "Report." (current-buffer) (point))
                   " report")))
  ;; Not in a prompt: earwig's own fitting
  (with-temp-buffer
    (should (equal (earwig-fit-to-context "Budget report." (current-buffer) (point))
                   "Budget report."))))

(ert-deftest oniwaban-gt-test-prompt-timeout-cancels ()
  (oniwaban-gt-test-with-prompt
    (cl-letf (((symbol-function 'ding) #'ignore))
      (oniwaban-gt--prompt-timeout))
    (should oniwaban-gt--prompt-timed-out)
    (should (equal unread-command-events '(oniwaban-cancel)))
    (setq oniwaban-gt--prompt-timed-out nil)))

(ert-deftest oniwaban-gt-test-prompt-activity-restarts-the-timeout ()
  (oniwaban-gt-test-with-prompt
    (setq oniwaban-gt--prompt (plist-put oniwaban-gt--prompt :last-activity 0))
    (insert "a")
    (should (> (plist-get oniwaban-gt--prompt :last-activity) 0))))

(defmacro oniwaban-gt-test-with-stream (recording quiet transcribing &rest body)
  "Run BODY as if earwig's dictation were RECORDING, QUIET frames after
the last speech, and TRANSCRIBING."
  (declare (indent 3))
  `(let ((earwig--stream-quiet ,quiet))
     (cl-letf (((symbol-function 'earwig-stream-recording-p) (lambda () ,recording))
               ((symbol-function 'earwig-stream-transcribing-p) (lambda () ,transcribing)))
       ,@body)))

(ert-deftest oniwaban-gt-test-prompt-timeout-counts-from-silence ()
  (oniwaban-gt-test-with-prompt
    (cl-letf (((symbol-function 'ding) #'ignore))
      ;; Speaking for longer than the timeout: no timeout
      (setq oniwaban-gt--prompt (plist-put oniwaban-gt--prompt :last-activity 0))
      (oniwaban-gt-test-with-stream t 3 nil
        (oniwaban-gt--prompt-tick))
      (should-not oniwaban-gt--prompt-timed-out)
      ;; Transcribing: no timeout
      (setq oniwaban-gt--prompt (plist-put oniwaban-gt--prompt :last-activity 0))
      (oniwaban-gt-test-with-stream t 1000 t
        (oniwaban-gt--prompt-tick))
      (should-not oniwaban-gt--prompt-timed-out)
      ;; Silence after the last activity, for the whole timeout
      (setq oniwaban-gt--prompt (plist-put oniwaban-gt--prompt :last-activity 0))
      (oniwaban-gt-test-with-stream t 1000 nil
        (oniwaban-gt--prompt-tick)
        (should oniwaban-gt--prompt-timed-out)
        (should (equal unread-command-events '(oniwaban-cancel)))
        ;; Once: the cancel is not queued again
        (oniwaban-gt--prompt-tick)
        (should (equal unread-command-events '(oniwaban-cancel))))
      (setq oniwaban-gt--prompt-timed-out nil))))

(ert-deftest oniwaban-gt-test-prompt-silence-shorter-than-the-timeout ()
  (oniwaban-gt-test-with-prompt
    (oniwaban-gt-test-with-stream t 1000 nil
      (oniwaban-gt--prompt-tick))
    (should-not oniwaban-gt--prompt-timed-out)))

(ert-deftest oniwaban-gt-test-prompt-change-updates-the-candidates ()
  (oniwaban-gt-test-with-prompt
    (insert "emacs")
    (insert " org")
    (should (equal unread-command-events '(oniwaban-refresh)))
    (should (eq (lookup-key oniwaban-gt-prompt-mode-map [oniwaban-refresh])
                #'oniwaban-gt--prompt-refresh))
    (run-hooks 'minibuffer-exit-hook)
    ;; Queued events are dropped when the prompt closes
    (should-not unread-command-events)))

(defun oniwaban-gt-test--quit-in-prompt (_x)
  "A command whose prompt times out."
  (interactive (progn (setq oniwaban-gt--prompt-timed-out t) (signal 'quit nil)))
  nil)

(ert-deftest oniwaban-gt-test-prompt-timeout-is-recorded ()
  (oniwaban-gt-test-with-voice
    (let ((oniwaban-gt-commands '((oniwaban-gt-test--quit-in-prompt :say ("quit") :confirm nil))))
      (earwig-run-command "run quit")
      (should (eq (plist-get (car oniwaban-gt-history) :outcome) 'timeout))
      (should-not oniwaban-gt--prompt-timed-out))))

(ert-deftest oniwaban-gt-test-prompt-single-candidate-is-accepted ()
  (oniwaban-gt-test-with-prompt
    (let ((completion-styles '(basic))
          (minibuffer-completion-table '("alpha" "beta"))
          (minibuffer-completion-predicate nil))
      (should (oniwaban-gt--single-candidate-p "al"))
      (should-not (oniwaban-gt--single-candidate-p ""))
      (insert "al")
      (setq unread-command-events nil)
      (oniwaban-gt--prompt-accept-single (current-buffer))
      (should (equal unread-command-events '(oniwaban-next)))
      (erase-buffer)
      (setq unread-command-events nil)
      (oniwaban-gt--prompt-accept-single (current-buffer))
      (should-not unread-command-events))))

(defun oniwaban-gt-test--recursive (value)
  "Record VALUE, the value of `enable-recursive-minibuffers' while reading."
  (interactive (list enable-recursive-minibuffers))
  (push (list 'recursive value) oniwaban-gt-test--calls))

(ert-deftest oniwaban-gt-test-no-nested-minibuffers ()
  (oniwaban-gt-test-with-voice
    (let ((enable-recursive-minibuffers t)
          (oniwaban-gt-commands '((oniwaban-gt-test--recursive :say ("recursive") :confirm nil))))
      (earwig-run-command "run recursive")
      (should (equal oniwaban-gt-test--calls '((recursive nil)))))))

;;;; Pausing and resuming earwig's dictation

(defmacro oniwaban-gt-test-while-dictating (&rest body)
  "Run BODY as if earwig were dictating when oniwaban starts.
Binds `stopped' to the number of times the dictation was stopped and
`resumed' to the number of times it was started again."
  (declare (indent 0))
  `(let* ((dictating t)
          (stopped 0)
          (resumed 0)
          (oniwaban-gt--resume nil)
          (oniwaban-gt--resume-function (lambda () (cl-incf resumed))))
     (cl-letf (((symbol-function 'earwig-stream-recording-p) (lambda () dictating))
               ((symbol-function 'earwig-stream-stop)
                (lambda () (setq dictating nil) (cl-incf stopped))))
       ,@body)))

(ert-deftest oniwaban-gt-test-dictation-left-alone-without-listening ()
  (oniwaban-gt-test-with-voice
    (oniwaban-gt-test-while-dictating
      (earwig-run-command "run say hello")
      (should (equal oniwaban-gt-test--calls '((hello t))))
      (should (= stopped 0))
      (should (= resumed 0)))))

(ert-deftest oniwaban-gt-test-dictation-paused-for-a-question ()
  (oniwaban-gt-test-with-confirmation
    (oniwaban-gt-test-while-dictating
      (earwig-run-command "run careful")
      (should (= stopped 1))
      (should (= resumed 0))
      (oniwaban-gt-answer-yes)
      (should (equal oniwaban-gt-test--calls '((careful))))
      (should (= resumed 1)))))

(ert-deftest oniwaban-gt-test-dictation-resumed-after-no-and-timeout ()
  (oniwaban-gt-test-with-confirmation
    (oniwaban-gt-test-while-dictating
      (earwig-run-command "run careful")
      (oniwaban-gt-answer-no)
      (should (= resumed 1))))
  (oniwaban-gt-test-with-confirmation
    (oniwaban-gt-test-while-dictating
      (cl-letf (((symbol-function 'ding) #'ignore))
        (earwig-run-command "run careful")
        (oniwaban-gt--timeout))
      (should (= resumed 1)))))

(ert-deftest oniwaban-gt-test-dictation-paused-for-a-prompt ()
  (oniwaban-gt-test-with-voice
    (oniwaban-gt-test-while-dictating
      (earwig-run-command "run greet notes")
      (should (equal oniwaban-gt-test--calls '((greet "notes"))))
      (should (= stopped 1))
      (should (= resumed 1)))))

(ert-deftest oniwaban-gt-test-dictation-resumed-after-a-prompt-and-question ()
  (oniwaban-gt-test-with-confirmation
    (oniwaban-gt-test-while-dictating
      (earwig-run-command "run replace monday")
      ;; Paused once for the prompt; the question finds it paused
      (should (= stopped 1))
      (should (= resumed 0))
      (oniwaban-gt-answer-yes)
      (should (= resumed 1)))))

(ert-deftest oniwaban-gt-test-dictation-not-resumed-when-not-dictating ()
  (oniwaban-gt-test-with-confirmation
    (oniwaban-gt-test-while-dictating
      (setq dictating nil)
      (earwig-run-command "run careful")
      (oniwaban-gt-answer-yes)
      (should (= stopped 0))
      (should (= resumed 0)))))

(ert-deftest oniwaban-gt-test-dictation-resumed-after-a-cancelled-prompt ()
  (oniwaban-gt-test-with-voice
    (oniwaban-gt-test-while-dictating
      (let ((oniwaban-gt-commands '((oniwaban-gt-test--quit-in-prompt :say ("quit") :confirm nil))))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _)
                     (with-temp-buffer
                       (run-hooks 'minibuffer-setup-hook)
                       (run-hooks 'minibuffer-exit-hook))
                     (signal 'quit nil))))
          (defalias 'oniwaban-gt-test--quit-after-prompt
            (lambda (x) (interactive (list (read-string "X: "))) x))
          (let ((oniwaban-gt-commands '((oniwaban-gt-test--quit-after-prompt :say ("quit") :confirm nil))))
            (earwig-run-command "run quit")))
        (should (= stopped 1))
        (should (= resumed 1))))))

(ert-deftest oniwaban-gt-test-prompt-speaking-restarts-the-timeout ()
  (oniwaban-gt-test-with-prompt
    (setq oniwaban-gt--prompt (plist-put oniwaban-gt--prompt :last-activity 0))
    ;; As earwig does for the provisional text shown while speaking
    (earwig-fit-to-context "Emacs dot" (current-buffer) (point))
    (should (equal (buffer-string) ""))
    (should (> (plist-get oniwaban-gt--prompt :last-activity) 0))))

(ert-deftest oniwaban-gt-test-help-describes-every-prompt-command ()
  (should (equal (mapcar #'car oniwaban-gt--prompt-descriptions)
                 (mapcar #'car oniwaban-gt--prompt-actions))))

(ert-deftest oniwaban-gt-test-help-explains-prompts-and-questions ()
  (let ((oniwaban-gt-commands '((org-agenda :confirm nil))))
    (unwind-protect
        (progn
          (oniwaban-gt-help)
          (let ((text (with-current-buffer "*oniwaban help*" (buffer-string))))
            (should (string-match-p "org agenda\n    org-agenda, runs without approval" text))
            (should (string-match-p "In a prompt" text))
            (should (string-match-p "okay next +submit the prompt" text))
            (should (string-match-p "Every prompt:\n  okay next" text))
            (should (string-match-p "Prompts with a list of candidates.*:\n  okay down" text))
            (should (string-match-p "File prompts:\n  okay parent" text))
            (should (string-match-p "okay pick N +put candidate N" text))
            (should (string-match-p "Answering a question" text))
            (should (string-match-p "M-x oniwaban-gt-repeat" text))
            (should (string-match-p "okay yes" text))))
      (kill-buffer "*oniwaban help*"))))

(ert-deftest oniwaban-gt-test-stray-prompt-events-do-nothing ()
  (let ((earwig-extra-commands nil)
        (oniwaban-gt-commands nil))
    (unwind-protect
        (progn
          (oniwaban-gt-mode 1)
          (should (eq (lookup-key global-map [oniwaban-refresh]) #'ignore))
          (should (eq (lookup-key global-map [oniwaban-next]) #'ignore))
          ;; Inside a prompt, the prompt's keymap wins
          (with-temp-buffer
            (oniwaban-gt-prompt-mode 1)
            (should (eq (key-binding [oniwaban-refresh]) #'oniwaban-gt--prompt-refresh))
            (should (eq (key-binding [oniwaban-next]) #'oniwaban-gt--prompt-dispatch)))
          (oniwaban-gt-mode -1)
          (should-not (lookup-key global-map [oniwaban-refresh])))
      (oniwaban-gt-mode -1))))

(defmacro oniwaban-gt-test-with-bare-command (text &rest body)
  "Dictate TEXT into a test prompt as earwig would, then run BODY.
The question's listening is replaced; the asking timer is run at once."
  (declare (indent 1))
  `(oniwaban-gt-test-with-prompt
     (let ((oniwaban-gt--listen-function #'ignore)
           (earwig-command-auto-stop nil)
           (asked nil))
       (cl-letf (((symbol-function 'run-at-time)
                  (lambda (_time _repeat function &rest args)
                    (setq asked (cons function args))
                    nil)))
         (insert (earwig-fit-to-context ,text (current-buffer) (point))))
       (when asked (apply (car asked) (cdr asked)))
       (unwind-protect (progn ,@body)
         (oniwaban-gt--end-question)))))

(ert-deftest oniwaban-gt-test-bare-command-asks-and-runs ()
  (let ((oniwaban-gt-confirm-bare-commands t))
    (oniwaban-gt-test-with-bare-command "Next."
      (should (equal (buffer-string) "next"))
      (should (equal (plist-get oniwaban-gt--pending :prompt)
                     "\"next\" sounds like a command; run it?"))
      (setq unread-command-events nil)
      (oniwaban-gt-answer-yes)
      (should (equal (buffer-string) ""))
      (should (memq 'oniwaban-next unread-command-events)))))

(ert-deftest oniwaban-gt-test-bare-command-no-keeps-the-text ()
  (let ((oniwaban-gt-confirm-bare-commands t))
    (oniwaban-gt-test-with-bare-command "next"
      (setq unread-command-events nil)
      (oniwaban-gt-answer-no)
      (should (equal (buffer-string) "next"))
      (should-not (memq 'oniwaban-next unread-command-events)))))

(ert-deftest oniwaban-gt-test-bare-command-with-a-number ()
  (let ((oniwaban-gt-confirm-bare-commands t))
    (oniwaban-gt-test-with-bare-command "Pick three."
      (setq unread-command-events nil)
      (oniwaban-gt-answer-yes)
      (should (memq 'oniwaban-pick unread-command-events))
      (should (equal oniwaban-gt--prompt-arg 3)))))

(ert-deftest oniwaban-gt-test-bare-command-off ()
  (let ((oniwaban-gt-confirm-bare-commands nil))
    (oniwaban-gt-test-with-bare-command "next"
      (should-not oniwaban-gt--pending)
      (should (equal (buffer-string) "next")))))

(ert-deftest oniwaban-gt-test-bare-command-not-other-text ()
  (let ((oniwaban-gt-confirm-bare-commands t))
    (oniwaban-gt-test-with-bare-command "Job search."
      (should-not oniwaban-gt--pending))))

(ert-deftest oniwaban-gt-test-bare-command-not-typed-keys ()
  (let ((oniwaban-gt-confirm-bare-commands t))
    (oniwaban-gt-test-with-prompt
      (setq oniwaban-gt--last-dictation nil)
      (insert "next")
      (should-not oniwaban-gt--pending))))

(ert-deftest oniwaban-gt-test-question-in-a-prompt-listens-in-it-again ()
  (oniwaban-gt-test-with-prompt
    (let ((oniwaban-gt--resume t))
      (oniwaban-gt--maybe-resume)
      (should-not oniwaban-gt--resume)
      ;; Once when the prompt opened, once now
      (should (= oniwaban-gt-test--listened 2)))))

(ert-deftest oniwaban-gt-test-prompt-no-timeout-while-a-question-waits ()
  (oniwaban-gt-test-with-prompt
    (let ((oniwaban-gt--pending '(:prompt "x")))
      (setq oniwaban-gt--prompt (plist-put oniwaban-gt--prompt :last-activity 0))
      (oniwaban-gt-test-with-stream nil 1000 nil
        (oniwaban-gt--prompt-tick))
      (should-not oniwaban-gt--prompt-timed-out))))

(ert-deftest oniwaban-gt-test-bare-command-cancel-and-timeout-drop-the-text ()
  (let ((oniwaban-gt-confirm-bare-commands t))
    (oniwaban-gt-test-with-bare-command "next"
      (setq unread-command-events nil)
      (oniwaban-gt-answer-cancel)
      (should (equal (buffer-string) ""))
      (should-not (memq 'oniwaban-next unread-command-events)))
    (oniwaban-gt-test-with-bare-command "next"
      (cl-letf (((symbol-function 'ding) #'ignore))
        (oniwaban-gt--timeout))
      (should (equal (buffer-string) "")))))

(ert-deftest oniwaban-gt-test-bare-command-do-it-is-yes ()
  (let ((oniwaban-gt-confirm-bare-commands t))
    (oniwaban-gt-test-with-bare-command "next"
      (setq unread-command-events nil)
      (earwig-run-command "Do it.")
      (should (memq 'oniwaban-next unread-command-events)))))

(ert-deftest oniwaban-gt-test-help-g-refreshes ()
  (let ((oniwaban-gt-commands '((org-agenda :confirm nil))))
    (unwind-protect
        (progn
          (oniwaban-gt-help)
          (setq oniwaban-gt-commands '((winner-undo :confirm nil)))
          (with-current-buffer "*oniwaban help*"
            (should-not (string-match-p "winner undo" (buffer-string)))
            (revert-buffer)
            (should (string-match-p "winner undo" (buffer-string)))
            (should-not (string-match-p "org agenda" (buffer-string)))))
      (kill-buffer "*oniwaban help*"))))

;;;; Numbers in prompts

(ert-deftest oniwaban-gt-test-spoken-number ()
  (should (equal (oniwaban-gt--spoken-number "Forty two.") "42"))
  (should (equal (oniwaban-gt--spoken-number "forty-two") "42"))
  (should (equal (oniwaban-gt--spoken-number "12") "12"))
  (should (equal (oniwaban-gt--spoken-number "minus three") "-3"))
  (should (equal (oniwaban-gt--spoken-number "Negative 7.") "-7"))
  (should-not (oniwaban-gt--spoken-number "lots"))
  (should-not (oniwaban-gt--spoken-number "")))

(ert-deftest oniwaban-gt-test-number-prompt-converts-dictation ()
  (oniwaban-gt-test-with-prompt
    (setq oniwaban-gt--prompt-number-p t)
    (should (equal (earwig-fit-to-context "Forty two." (current-buffer) (point)) "42"))
    (should (equal (earwig-fit-to-context "Lots." (current-buffer) (point)) "lots"))))

(defun oniwaban-gt-test--number (n)
  "Record the number N."
  (interactive (list (read-number "Number: ")))
  (push (list 'number n) oniwaban-gt-test--calls))

(ert-deftest oniwaban-gt-test-number-said-after-the-name ()
  (oniwaban-gt-test-with-voice
    (let ((oniwaban-gt-commands '((oniwaban-gt-test--number :say ("number") :confirm nil))))
      (earwig-run-command "run number forty two")
      (should (equal oniwaban-gt-test--calls '((number 42)))))))

(ert-deftest oniwaban-gt-test-read-number-advice-follows-the-mode ()
  (let ((earwig-extra-commands nil)
        (oniwaban-gt-commands nil))
    (unwind-protect
        (progn
          (oniwaban-gt-mode 1)
          (should (advice-member-p #'oniwaban-gt--around-read-number 'read-number))
          (oniwaban-gt-mode -1)
          (should-not (advice-member-p #'oniwaban-gt--around-read-number 'read-number)))
      (oniwaban-gt-mode -1))))

(ert-deftest oniwaban-gt-test-prompt-help-keeps-the-window ()
  (let ((help-window-select t)
        (window (selected-window)))
    (unwind-protect
        (progn
          (oniwaban-gt-prompt-help)
          (should (eq (selected-window) window))
          (should (get-buffer-window "*oniwaban help*")))
      (delete-other-windows)
      (kill-buffer "*oniwaban help*"))))

(ert-deftest oniwaban-gt-test-run-is-deferred-in-the-same-window ()
  (oniwaban-gt-test-with-voice
    (let* ((deferred nil)
           (oniwaban-gt--defer-function (lambda (function) (setq deferred function))))
      (with-temp-buffer
        (let ((buffer (current-buffer)))
          (earwig-run-command "run say hello and then go to top")
          ;; Nothing ran yet; the rest of the chain is refused already
          (should-not oniwaban-gt-test--calls)
          (should (member "\"go to top\" not run: an oniwaban command ends the chain"
                          (oniwaban-gt-test--log-lines)))
          (with-temp-buffer
            (funcall deferred)))
        (should (equal oniwaban-gt-test--calls '((hello t))))))))

(ert-deftest oniwaban-gt-test-run-deferred-error-is-reported ()
  (oniwaban-gt-test-with-voice
    (let ((oniwaban-gt-commands '((oniwaban-gt-test--fails :say ("fail") :confirm nil))))
      (defalias 'oniwaban-gt-test--fails (lambda () (interactive) (error "Boom")))
      (earwig-run-command "run fail")
      (should (member "\"run fail\" failed: Boom" (oniwaban-gt-test--log-lines))))))

;;;; Listening for one command

(defmacro oniwaban-gt-test-with-voice-command (&rest body)
  "Run BODY as `oniwaban-gt-test-with-voice', listening replaced by a counter."
  (declare (indent 0))
  `(let ((earwig-command-auto-stop nil)
         (oniwaban-gt-test--listened 0)
         (oniwaban-gt--voice-listen-function (lambda () (cl-incf oniwaban-gt-test--listened))))
     (oniwaban-gt-test-with-voice
       (unwind-protect (progn ,@body)
         (oniwaban-gt--voice-command-end)))))

(ert-deftest oniwaban-gt-test-voice-command-runs-what-is-said ()
  (oniwaban-gt-test-with-voice-command
    (oniwaban-gt-execute-with-voice)
    (should (= oniwaban-gt-test--listened 1))
    (should (equal earwig-command-auto-stop (oniwaban-gt--auto-stop)))
    (earwig-run-command "Greet Budget Report.")
    (should (equal oniwaban-gt-test--calls '((greet "Budget Report"))))
    (should-not oniwaban-gt--voice-command)
    (should (null earwig-command-auto-stop))
    (should (equal earwig-extra-commands (list oniwaban-gt--earwig-entry)))))

(ert-deftest oniwaban-gt-test-voice-command-drops-run ()
  (oniwaban-gt-test-with-voice-command
    (oniwaban-gt-execute-with-voice)
    (earwig-run-command "Run say hello.")
    (should (equal oniwaban-gt-test--calls '((hello t))))))

(ert-deftest oniwaban-gt-test-voice-command-timeout ()
  (oniwaban-gt-test-with-voice-command
    (oniwaban-gt-execute-with-voice)
    (oniwaban-gt--voice-command-timeout)
    (should-not oniwaban-gt--voice-command)
    (should (equal earwig-extra-commands (list oniwaban-gt--earwig-entry)))
    (should (member "no command heard" (oniwaban-gt-test--log-lines)))))

(ert-deftest oniwaban-gt-test-voice-command-only-once ()
  (oniwaban-gt-test-with-voice-command
    (oniwaban-gt-execute-with-voice)
    (should-error (oniwaban-gt-execute-with-voice) :type 'user-error)))

(ert-deftest oniwaban-gt-test-voice-command-timeout-counts-from-silence ()
  (oniwaban-gt-test-with-voice-command
    (oniwaban-gt-execute-with-voice)
    (setq oniwaban-gt--voice-command (plist-put oniwaban-gt--voice-command :last-activity 0))
    ;; Still transcribing: no timeout
    (cl-letf (((symbol-function 'earwig--record-transcribing-p) (lambda () t)))
      (oniwaban-gt--voice-command-tick))
    (should oniwaban-gt--voice-command)
    (should (> (plist-get oniwaban-gt--voice-command :last-activity) 0))
    ;; Silence for the whole timeout
    (setq oniwaban-gt--voice-command (plist-put oniwaban-gt--voice-command :last-activity 0))
    (cl-letf (((symbol-function 'earwig--record-transcribing-p) #'ignore)
              ((symbol-function 'oniwaban-gt--recording-p) #'ignore))
      (oniwaban-gt--voice-command-tick))
    (should-not oniwaban-gt--voice-command)))

(ert-deftest oniwaban-gt-test-auto-stop-follows-dictation ()
  (let ((earwig-stream-pause 1.2))
    (let ((oniwaban-gt-auto-stop nil))
      (should (equal (oniwaban-gt--auto-stop) 1.2)))
    (let ((oniwaban-gt-auto-stop 0.8))
      (should (equal (oniwaban-gt--auto-stop) 0.8)))))

(ert-deftest oniwaban-gt-test-help-faces ()
  (let ((oniwaban-gt-commands '((org-agenda :say ("my agenda") :confirm nil)
                                (kill-current-buffer))))
    (unwind-protect
        (progn
          (oniwaban-gt-help)
          (with-current-buffer "*oniwaban help*"
            (cl-flet ((face-at (text)
                        (goto-char (point-min))
                        (search-forward text)
                        (get-text-property (match-beginning 0) 'face)))
              (should (eq (face-at "my agenda") 'oniwaban-gt-help-said))
              (should (eq (face-at "runs without approval") 'oniwaban-gt-help-no-approval))
              (should (eq (face-at "asks first") 'oniwaban-gt-help-asks))
              (should (eq (face-at "In a prompt") 'oniwaban-gt-help-heading))
              (should (eq (face-at "okay next") 'oniwaban-gt-help-said))
              (should (eq (face-at "Every prompt:") 'oniwaban-gt-help-heading)))))
      (kill-buffer "*oniwaban help*"))))

;;;; Prompts opened by earwig's own voice commands

(defun oniwaban-gt-test--earwig-search (&optional text)
  "Stand-in for earwig's search: a prompt with TEXT typed in."
  (minibuffer-with-setup-hook (lambda () (when text (insert text)))
    (read-from-minibuffer "Search: ")))

(ert-deftest oniwaban-gt-test-earwig-prompt-gets-refreshed ()
  (oniwaban-gt-test-with-voice
    (let ((earwig-extra-commands (cons '("find \\(.+\\)" oniwaban-gt-test--earwig-search "find")
                                       earwig-extra-commands))
          (timers nil)
          (queued nil))
      (cl-letf (((symbol-function 'read-from-minibuffer)
                 (lambda (&rest _)
                   (with-temp-buffer
                     (run-hooks 'minibuffer-setup-hook)
                     (insert " more")
                     (setq queued unread-command-events)
                     (run-hooks 'minibuffer-exit-hook)
                     (should-not (memq #'oniwaban-gt--earwig-prompt-changed
                                       after-change-functions))
                     (buffer-string))))
                ((symbol-function 'run-at-time)
                 (lambda (_time _repeat function &rest _) (push function timers))))
        (earwig-run-command "find budget"))
      ;; A change queued the refresh; a timer will queue one after the setup
      (should (equal queued '(oniwaban-refresh)))
      (should (= (length timers) 1))
      ;; Not an oniwaban prompt
      (should-not oniwaban-gt--prompt))))

(ert-deftest oniwaban-gt-test-keyboard-prompt-not-refreshed ()
  (oniwaban-gt-test-with-voice
    (let ((unread-command-events nil))
      (with-temp-buffer
        (run-hooks 'minibuffer-setup-hook)
        (insert "x")
        (should-not unread-command-events)
        (run-hooks 'minibuffer-exit-hook)))))

(ert-deftest oniwaban-gt-test-match-rest-keeps-case-and-punctuation ()
  (should (equal (oniwaban-gt-test--match "buffer Call Maria, please.")
                 '(switch-to-buffer "Call Maria, please." nil)))
  (should (equal (oniwaban-gt-test--match "Buffer: \"Notes\" today")
                 '(switch-to-buffer "\"Notes\" today" nil)))
  (should (equal (oniwaban-gt-test--match "buffer Notes, with prefix")
                 '(switch-to-buffer "Notes" (4))))
  (should (equal (oniwaban-gt-test--match "buffer Budget-2026 with argument four")
                 '(switch-to-buffer "Budget-2026" 4)))
  (should (equal (oniwaban-gt-test--match "my agenda.") '(org-agenda nil nil))))

(ert-deftest oniwaban-gt-test-said-between ()
  (should (equal (oniwaban-gt--said-between "Run Say Hello, World." 1 99) "Say Hello, World."))
  (should (equal (oniwaban-gt--said-between "one two" 2 2) nil))
  (should (equal (oniwaban-gt--said-between "" 0 0) nil)))

(ert-deftest oniwaban-gt-test-voice-command-keeps-case ()
  (oniwaban-gt-test-with-voice-command
    (oniwaban-gt-execute-with-voice)
    (earwig-run-command "Run greet Call Maria")
    (should (equal oniwaban-gt-test--calls '((greet "Call Maria"))))))

(ert-deftest oniwaban-gt-test-prompt-free-text-filled-is-submitted ()
  (oniwaban-gt-test-with-prompt
    (let ((minibuffer-completion-table nil))
      (insert "Call Maria")
      (setq unread-command-events nil)
      (oniwaban-gt--prompt-accept-single (current-buffer))
      (should (equal unread-command-events '(oniwaban-next)))
      (erase-buffer)
      (setq unread-command-events nil)
      (oniwaban-gt--prompt-accept-single (current-buffer))
      (should-not unread-command-events))))

(ert-deftest oniwaban-gt-test-prompt-number-submitted-only-when-converted ()
  (oniwaban-gt-test-with-prompt
    (let ((minibuffer-completion-table nil))
      (setq oniwaban-gt--prompt-number-p t)
      (dolist (case '(("42" t) ("-3" t) ("2.5" t) ("lots" nil) ("42 apples" nil)))
        (erase-buffer)
        (insert (car case))
        (setq unread-command-events nil)
        (oniwaban-gt--prompt-accept-single (current-buffer))
        (should (eq (and (memq 'oniwaban-next unread-command-events) t) (cadr case)))))))

(provide 'oniwaban-gt-test)
;;; oniwaban-gt-test.el ends here
