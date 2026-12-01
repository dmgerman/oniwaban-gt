;;; oniwaban-gt.el --- Run interactive commands by voice through earwig  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; Author: Daniel M. German <dmg@turingmachine.org>
;; Maintainer: Daniel M. German <dmg@turingmachine.org>
;; Assisted-by: Claude:claude-opus-5-5
;; Keywords: convenience, multimedia
;; URL: https://github.com/dmgerman/oniwaban-gt
;; Version: 0.1
;; Package-Requires: ((emacs "30.1"))

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; oniwaban-gt runs interactive Emacs commands by voice, through earwig
;; (https://github.com/thndrbrrr/earwig).  Saying "okay run NAME" runs
;; a command from a whitelist, by its name or one of its aliases.
;; Commands ask for confirmation before they run, by voice or with a
;; key, unless the whitelist lets them run without approval.
;;
;; earwig is required but is not listed in Package-Requires, because it
;; is not in a package archive yet.
;;
;; The design is in ai/design.org.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'earwig)

(defgroup oniwaban-gt nil
  "Run interactive commands by voice through earwig."
  :group 'convenience
  :prefix "oniwaban-gt-")

;;;; The whitelist

(defcustom oniwaban-gt-commands nil
  "Commands that can be run by voice, with what can be said for them.
Each entry is (COMMAND . PROPERTIES).  COMMAND is always matched by
its own name, with spaces for its hyphens: `org-agenda' by \"org
agenda\".  PROPERTIES is a plist:

  :say ALIASES   other ways to say COMMAND, a list of strings, such as
                 (\"mail\") for `mu4e'.
  :confirm FLAG  with nil, COMMAND runs without asking.  Without this
                 property, COMMAND asks for confirmation first.
  :modes MODES   major or minor modes COMMAND is limited to.  Without
                 it, the modes COMMAND declares itself, if any."
  :type '(repeat (cons (symbol :tag "Command")
                       (plist :tag "Properties"))))

(defun oniwaban-gt--words (text)
  "Return TEXT as a list of lowercase words, without punctuation.
Hyphens separate words, so a command name gives the words said for it."
  (split-string (downcase (replace-regexp-in-string "[[:punct:]]+" " " text))
                "[[:space:]]+" t))

(defun oniwaban-gt--phrases (entry)
  "Return what can be said for the whitelist ENTRY, each a list of words.
Its command's name first, then its aliases."
  (seq-remove #'null
              (mapcar #'oniwaban-gt--words
                      (cons (symbol-name (car entry))
                            (plist-get (cdr entry) :say)))))

(defun oniwaban-gt--confirm-p (entry)
  "Return non-nil if the command of the whitelist ENTRY must be confirmed.
That is unless ENTRY says :confirm nil."
  (let ((properties (cdr entry)))
    (or (not (plist-member properties :confirm))
        (plist-get properties :confirm))))

(defun oniwaban-gt--modes (entry)
  "Return the modes the command of the whitelist ENTRY is limited to.
Those of its :modes property, or else those the command declares."
  (or (plist-get (cdr entry) :modes)
      (and (fboundp (car entry)) (command-modes (car entry)))))

(defun oniwaban-gt--allowed-p (entry)
  "Return non-nil if the command of the whitelist ENTRY is allowed here.
That is when it is limited to no modes, or the major mode derives from
one of them, or one of them is a minor mode that is on."
  (let ((modes (oniwaban-gt--modes entry)))
    (or (null modes)
        (provided-mode-derived-p major-mode modes)
        (seq-some (lambda (mode) (and (boundp mode) (symbol-value mode)))
                  modes))))

;;;; Matching what was said

(defun oniwaban-gt--prefix-argument (words)
  "Return (WORDS . PREFIX) with a prefix-argument phrase taken off WORDS.
\"with prefix\" at the end gives PREFIX (4), as \\[universal-argument];
\"with argument N\" gives the number N.  Without either, PREFIX is nil
and WORDS is unchanged."
  (let ((n (length words)))
    (cond
     ((and (>= n 2) (equal (last words 2) '("with" "prefix")))
      (cons (butlast words 2) '(4)))
     (t
      (or (cl-loop for i from (- n 3) downto 0
                   for number = (and (equal (nth i words) "with")
                                     (equal (nth (1+ i) words) "argument")
                                     (earwig-parse-number
                                      (string-join (nthcdr (+ i 2) words) " ")
                                      t t))
                   when number return (cons (seq-take words i) number))
          (cons words nil))))))

(defun oniwaban-gt--starts-with-p (phrase words)
  "Return non-nil if the list of words WORDS begins with the list PHRASE."
  (and phrase (equal phrase (seq-take words (length phrase)))))

(defun oniwaban-gt--word-bounds (text)
  "Return (START . END) of each word of TEXT, as `oniwaban-gt--words' counts them."
  (cl-loop for start = 0 then end
           while (string-match "[^[:punct:][:space:]]+" text start)
           for end = (match-end 0)
           collect (cons (match-beginning 0) end)))

(defun oniwaban-gt--said-between (text from to)
  "Return the part of TEXT from its word FROM to before its word TO, as said.
Words are counted as `oniwaban-gt--words' counts them, from 0; TO may
be the number of words.  The text keeps its case and punctuation; only
the spaces and the commas or semicolons around it are dropped.  nil
when there is no word between them."
  (let ((bounds (oniwaban-gt--word-bounds text)))
    (when (< from (min to (length bounds)))
      (string-trim (substring text
                              (if (> from 0) (cdr (nth (1- from) bounds)) 0)
                              (if (< to (length bounds)) (car (nth to bounds)) (length text)))
                   "[[:space:],;:]+" "[[:space:],;:]+"))))

(defun oniwaban-gt--match (text commands)
  "Return the command of the whitelist COMMANDS that TEXT names, or nil.
TEXT is what was said after \"run\".  The longest name or alias at its
start wins; for two of the same length, the first in COMMANDS.  The
value is a plist: :entry the whitelist entry, :command its command,
:rest what was said after the name, with its case and punctuation, or
nil, :prefix the prefix argument said at the end (see
`oniwaban-gt--prefix-argument')."
  (pcase-let* ((`(,words . ,prefix)
                (oniwaban-gt--prefix-argument (oniwaban-gt--words text)))
               (best (car (sort (seq-filter
                                 (lambda (candidate)
                                   (oniwaban-gt--starts-with-p (car candidate) words))
                                 (seq-mapcat (lambda (entry)
                                               (mapcar (lambda (phrase) (cons phrase entry))
                                                       (oniwaban-gt--phrases entry)))
                                             commands))
                                (lambda (a b) (> (length (car a)) (length (car b))))))))
    (when best
      (list :entry (cdr best)
            :command (cadr best)
            :rest (oniwaban-gt--said-between text (length (car best)) (length words))
            :prefix prefix))))

;;;; Checking the whitelist

(defun oniwaban-gt--whitelist-problems (commands)
  "Return a description of each problem in the whitelist COMMANDS.
A phrase said for two commands, and a phrase that is the start of a
longer one of another command: the longer one wins, so the shorter
one can't be followed by the rest of the longer one as its argument."
  (let ((said (seq-mapcat (lambda (entry)
                            (mapcar (lambda (phrase) (cons phrase (car entry)))
                                    (oniwaban-gt--phrases entry)))
                          commands)))
    (seq-uniq
     (seq-mapcat
      (lambda (a)
        (seq-keep
         (lambda (b)
           (unless (eq (cdr a) (cdr b))
             (cond
              ((and (equal (car a) (car b))
                    (string< (symbol-name (cdr a)) (symbol-name (cdr b))))
               (format "\"%s\" is said for both %s and %s"
                       (string-join (car a) " ") (cdr a) (cdr b)))
              ((and (< (length (car a)) (length (car b)))
                    (oniwaban-gt--starts-with-p (car a) (car b)))
               (format "\"%s\" (%s) is the start of \"%s\" (%s)"
                       (string-join (car a) " ") (cdr a)
                       (string-join (car b) " ") (cdr b))))))
         said))
      said))))

(defun oniwaban-gt-check-whitelist ()
  "Report the problems in `oniwaban-gt-commands', as warnings.
Return the list of problems."
  (interactive)
  (let ((problems (oniwaban-gt--whitelist-problems oniwaban-gt-commands)))
    (dolist (problem problems)
      (display-warning 'oniwaban-gt (concat "Whitelist: " problem)))
    (when (called-interactively-p 'interactive)
      (message "oniwaban: the whitelist has %d problem%s"
               (length problems) (if (= (length problems) 1) "" "s")))
    problems))

;;;; The log

(defcustom oniwaban-gt-debug t
  "Non-nil to write every oniwaban event to the buffer *oniwaban log*.
Each command run and its arguments, and oniwaban's messages: refused, not
understood, timed out, cancelled."
  :type 'boolean)

(defconst oniwaban-gt-log-buffer "*oniwaban log*"
  "Name of the buffer oniwaban writes its events to.")

(defun oniwaban-gt-log (format-string &rest args)
  "Write an event to *oniwaban log*, if `oniwaban-gt-debug' is on.
The event is written after the time.
FORMAT-STRING and ARGS are as for `format-message'.  The buffer
keeps the events of every invocation; it is never cleared."
  (when oniwaban-gt-debug
    (with-current-buffer (get-buffer-create oniwaban-gt-log-buffer)
      (unless (derived-mode-p 'special-mode)
        (special-mode))
      (let ((inhibit-read-only t))
        (save-excursion
          (goto-char (point-max))
          (insert (format-time-string "%F %T ")
                  (apply #'format-message format-string args)
                  "\n"))))))

(defun oniwaban-gt--message (format-string &rest args)
  "Show an oniwaban message, and write it to *oniwaban log*.
FORMAT-STRING and ARGS are as for `format-message'."
  (let ((text (apply #'format-message format-string args)))
    (oniwaban-gt-log "%s" text)
    (message "oniwaban: %s" text)))

;;;; The history

(defcustom oniwaban-gt-history-size 100
  "Number of oniwaban invocations kept in the history; 0 or nil keeps them all."
  :type '(choice (const :tag "No limit" nil) natnum))

(defvar oniwaban-gt-history nil
  "Invocations of oniwaban commands, the most recent first.
Each is a plist: :command the command, :args its arguments, :prefix
the prefix argument, :time when it ended, and :outcome how: `ran',
`declined', `timeout' or `cancelled'.")

(defun oniwaban-gt--history-limit (history)
  "Return HISTORY without the entries beyond `oniwaban-gt-history-size'."
  (if (and oniwaban-gt-history-size (> oniwaban-gt-history-size 0))
      (seq-take history oniwaban-gt-history-size)
    history))

(defun oniwaban-gt--record (command args prefix outcome)
  "Add an invocation of COMMAND to the history, and log it.
ARGS are its arguments, PREFIX its prefix argument, OUTCOME how it
ended, as in `oniwaban-gt-history'.  `oniwaban-gt-repeat' is not
recorded: the command it re-runs is."
  (unless (eq command 'oniwaban-gt-repeat)
    (setq oniwaban-gt-history
          (oniwaban-gt--history-limit
           (cons (list :command command :args args :prefix prefix
                       :time (current-time) :outcome outcome)
                 oniwaban-gt-history)))
    (oniwaban-gt-log "%s %s%s%s" outcome command
                     (if args (format " %S" args) "")
                     (if prefix (format " (prefix %S)" prefix) ""))))

;;;; Pausing earwig's dictation

(defvar oniwaban-gt--pending)
(defvar oniwaban-gt--prompt)

(defvar oniwaban-gt--resume nil
  "Non-nil when oniwaban paused earwig's dictation, to start it again.")

(defvar oniwaban-gt--resume-function #'oniwaban-gt--resume-dictation
  "Function that starts earwig's dictation again after oniwaban paused it.
The tests replace it, to run without a microphone.")

(defun oniwaban-gt--pause-dictation ()
  "Stop earwig's dictation, if it is on, so that oniwaban can listen.
It is started again once the command is done, by
`oniwaban-gt--maybe-resume'."
  (when (earwig-stream-recording-p)
    (setq oniwaban-gt--resume t)
    (oniwaban-gt-log "dictation paused")
    (earwig-stream-stop)))

(defvar oniwaban-gt--prompt-listen-function)

(defun oniwaban-gt--maybe-resume ()
  "Start earwig's dictation again if oniwaban paused it and is done.
Done means that no question waits.  When a prompt is still open, as
after a question asked in it, listening starts again in the prompt."
  (when (and oniwaban-gt--resume (not oniwaban-gt--pending))
    (setq oniwaban-gt--resume nil)
    (if oniwaban-gt--prompt
        (funcall oniwaban-gt--prompt-listen-function)
      (funcall oniwaban-gt--resume-function))))

(defun oniwaban-gt--resume-dictation (&optional attempt)
  "Start earwig's dictation in the selected window.
Waits while earwig still records or transcribes; ATTEMPT counts the
tries.  When oniwaban needs to listen again by then, the dictation is
left for later."
  (run-at-time 0.3 nil
               (lambda ()
                 (cond
                  ((or oniwaban-gt--pending oniwaban-gt--prompt)
                   (setq oniwaban-gt--resume t))
                  ((oniwaban-gt--recording-p) nil)
                  ((or (earwig--record-transcribing-p) (earwig-stream-transcribing-p))
                   (when (< (or attempt 0) 20)
                     (oniwaban-gt--resume-dictation (1+ (or attempt 0)))))
                  ((not (earwig-server-ready-p))
                   (oniwaban-gt-log "dictation not resumed: the speech server is not ready"))
                  (t
                   (oniwaban-gt-log "dictation resumed")
                   (condition-case err
                       (earwig--toggle-recording 'dictate)
                     (error (oniwaban-gt-log "dictation not resumed: %s"
                                             (error-message-string err)))))))))

;;;; Asking a question: yes, no or cancel

(defcustom oniwaban-gt-timeout 15
  "Seconds of silence oniwaban waits before it gives up.
For the answer to a question, in a prompt, and for the command said to
`oniwaban-gt-execute-with-voice'."
  :type 'number)

(defcustom oniwaban-gt-auto-stop nil
  "Seconds of silence that end what is said to oniwaban, or nil.
`earwig-command-auto-stop' while oniwaban listens for an answer or a
command.  nil uses `earwig-stream-pause', the pause that ends a piece
of dictation, so that speaking to oniwaban feels the same as
dictating."
  :type '(choice (const :tag "As dictation (earwig-stream-pause)" nil) number))

(defun oniwaban-gt--auto-stop ()
  "Return the seconds of silence that end what is said to oniwaban."
  (or oniwaban-gt-auto-stop earwig-stream-pause))

(defcustom oniwaban-gt-answers
  '((yes    . ("yes" "yeah" "yep" "yup" "sure" "do it" "confirm" "go ahead"))
    (no     . ("no" "nope" "don't"))
    (cancel . ("cancel" "never mind" "nevermind" "stop" "abort")))
  "What can be said for each answer to a question.
The whole utterance must be one of these, ignoring case and
punctuation, so \"I said no, yes is wrong\" is no answer at all."
  :type '(alist :key-type (choice (const yes) (const no) (const cancel))
                :value-type (repeat string)))

(defcustom oniwaban-gt-indicator-texts
  '((question . " 🥷 ? ")
    (prompt   . " 🥷 ✍ "))
  "What earwig's indicator shows while oniwaban listens.
`question' while it listens for the answer to a question, `prompt'
while it listens in a prompt.  They replace the microphone that
`earwig-indicator-mode' shows for a command recording, and need an
earwig that has `earwig-indicator-texts'; with one that doesn't, the
indicator is left alone."
  :type '(alist :key-type (choice (const question) (const prompt))
                :value-type string))

(defvar earwig-indicator-texts)

(defun oniwaban-gt--indicator (state)
  "Make earwig's indicator show STATE of `oniwaban-gt-indicator-texts'.
Return the previous value of `earwig-indicator-texts', to restore with
`oniwaban-gt--indicator-restore'; nil when earwig has no indicator."
  (when (boundp 'earwig-indicator-texts)
    (prog1 earwig-indicator-texts
      (setq earwig-indicator-texts
            (cons (cons 'command (alist-get state oniwaban-gt-indicator-texts))
                  (seq-remove (lambda (entry) (eq (car entry) 'command))
                              earwig-indicator-texts)))
      (force-mode-line-update t))))

(defun oniwaban-gt--indicator-restore (texts)
  "Give `earwig-indicator-texts' back its value TEXTS, if earwig has it."
  (when (and texts (boundp 'earwig-indicator-texts))
    (setq earwig-indicator-texts texts)
    (force-mode-line-update t)))

(defvar oniwaban-gt--pending nil
  "The question waiting for an answer, a plist, or nil.
:prompt the question, :callback the function the answer goes to,
:window where it was asked, :timer the timeout, :retries utterances
heard that were no answer, :saved earwig's settings to restore: its
cancel words, its command auto-stop and its indicator texts.")

(defvar oniwaban-gt--listen-function #'oniwaban-gt--listen
  "Function that starts listening for the answer to the pending question.
The tests replace it, to run without a microphone.")

(defvar-keymap oniwaban-gt-answer-map
  :doc "Keys that answer the pending question."
  "y" #'oniwaban-gt-answer-yes
  "n" #'oniwaban-gt-answer-no
  "C-g" #'oniwaban-gt-answer-cancel)

(defun oniwaban-gt--answer-entries ()
  "Return the `earwig-extra-commands' entries of the pending question.
One per answer, and one that takes anything else, so that nothing else
said runs while the question waits."
  (append
   (mapcar (lambda (answer)
             (list (regexp-opt (cdr answer))
                   (intern (format "oniwaban-gt-answer-%s" (car answer)))
                   (format "%s  (oniwaban: answer)" (string-join (cdr answer) " | "))))
           oniwaban-gt-answers)
   (list (list ".+" #'oniwaban-gt--not-an-answer "(oniwaban: anything else)"))))

(defun oniwaban-gt--question-entry-p (entry)
  "Return non-nil if ENTRY of `earwig-extra-commands' is a question's."
  (memq (nth 1 entry) '(oniwaban-gt-answer-yes oniwaban-gt-answer-no
                        oniwaban-gt-answer-cancel oniwaban-gt--not-an-answer)))

(defun oniwaban-gt-ask (prompt callback)
  "Ask PROMPT, to be answered with yes, no or cancel, by voice or a key.
The question does not wait: it returns at once, and CALLBACK is called
later with the answer, `yes', `no' or `cancel', or `timeout' when
nothing is answered within `oniwaban-gt-timeout' seconds or two
utterances are no answer.  CALLBACK runs in the window the question was
asked from.  While the question waits, oniwaban listens for the
answer, other voice commands are refused, and keys answer it:
\\<oniwaban-gt-answer-map>\\[oniwaban-gt-answer-yes] yes, \\[oniwaban-gt-answer-no] no, \\[oniwaban-gt-answer-cancel] cancel."
  (when oniwaban-gt--pending
    (user-error "Answer the pending oniwaban question first"))
  (setq oniwaban-gt--pending
        (list :prompt prompt
              :callback callback
              :window (selected-window)
              :retries 0
              :saved (list earwig-cancel-words earwig-command-auto-stop
                           (oniwaban-gt--indicator 'question))
              :timer (run-at-time oniwaban-gt-timeout nil #'oniwaban-gt--timeout)))
  ;; "cancel" must reach the question, not make earwig drop what was said
  (setq earwig-cancel-words nil
        earwig-command-auto-stop (oniwaban-gt--auto-stop)
        earwig-extra-commands (append (oniwaban-gt--answer-entries)
                                      earwig-extra-commands))
  (set-transient-map oniwaban-gt-answer-map (lambda () oniwaban-gt--pending))
  (oniwaban-gt--message "%s  Say yes, no or cancel" prompt)
  (oniwaban-gt--pause-dictation)
  (funcall oniwaban-gt--listen-function))

(defun oniwaban-gt--recording-p ()
  "Return non-nil while earwig records."
  (or (earwig-stream-recording-p) (process-live-p earwig--record-process)))

(defun oniwaban-gt--listen (&optional attempt)
  "Start listening for the answer to the pending question.
Waits while earwig is still recording or transcribing, as when the
question comes from a voice command; ATTEMPT counts the tries."
  (run-at-time 0.3 nil
               (lambda ()
                 (when oniwaban-gt--pending
                   (cond
                    ((oniwaban-gt--recording-p) nil)
                    ((or (earwig--record-transcribing-p) (earwig-stream-transcribing-p))
                     (when (< (or attempt 0) 20)
                       (oniwaban-gt--listen (1+ (or attempt 0)))))
                    ((not (earwig-server-ready-p))
                     (oniwaban-gt-log "not listening: the speech server is not ready"))
                    (t
                     (let ((window (plist-get oniwaban-gt--pending :window)))
                       (with-selected-window (if (window-live-p window) window (selected-window))
                         (earwig--toggle-recording 'command)))
                     (oniwaban-gt-log "listening for the answer")))))))

(defun oniwaban-gt--end-question ()
  "End the pending question and return it.
Stops listening and gives earwig back its settings and commands."
  (let ((question oniwaban-gt--pending))
    (setq oniwaban-gt--pending nil)
    (when question
      (cancel-timer (plist-get question :timer))
      (when (process-live-p earwig--record-process)
        (earwig-cancel-recording))
      (pcase-let ((`(,cancel-words ,auto-stop ,indicator) (plist-get question :saved)))
        (setq earwig-cancel-words cancel-words
              earwig-command-auto-stop auto-stop)
        (oniwaban-gt--indicator-restore indicator))
      (setq earwig-extra-commands
            (seq-remove #'oniwaban-gt--question-entry-p earwig-extra-commands)))
    question))

(defun oniwaban-gt--answer (answer)
  "Answer the pending question with ANSWER, and pass it on."
  (let ((question (oniwaban-gt--end-question)))
    (when question
      (unwind-protect
          (let ((window (plist-get question :window)))
            (if (window-live-p window)
                (with-selected-window window
                  (funcall (plist-get question :callback) answer))
              (funcall (plist-get question :callback) answer)))
        (oniwaban-gt--maybe-resume)))))

(defun oniwaban-gt-answer-yes ()
  "Answer the pending question with yes."
  (interactive)
  (oniwaban-gt--answer 'yes))

(defun oniwaban-gt-answer-no ()
  "Answer the pending question with no."
  (interactive)
  (oniwaban-gt--answer 'no))

(defun oniwaban-gt-answer-cancel ()
  "Cancel the pending question."
  (interactive)
  (oniwaban-gt--answer 'cancel))

(defun oniwaban-gt--timeout ()
  "Cancel the pending question: nothing was answered in time."
  (when oniwaban-gt--pending
    (ding)
    (oniwaban-gt--message "no answer: cancelled")
    (oniwaban-gt--answer 'timeout)))

(defun oniwaban-gt--not-an-answer ()
  "Handle an utterance that is no answer to the pending question.
The first time, report it and listen again; the second time, cancel.
The timeout is not restarted."
  (when oniwaban-gt--pending
    (let ((heard (string-trim (or earwig-raw-command ""))))
      (if (< (plist-get oniwaban-gt--pending :retries) 1)
          (progn
            (setq oniwaban-gt--pending (plist-put oniwaban-gt--pending :retries 1))
            (oniwaban-gt--message "heard \"%s\".  %s  Say yes, no or cancel"
                                  heard (plist-get oniwaban-gt--pending :prompt))
            (funcall oniwaban-gt--listen-function))
        (ding)
        (oniwaban-gt--message "heard \"%s\": no answer understood, cancelled" heard)
        (oniwaban-gt--answer 'timeout)))))

;;;; Running a command

(defvar oniwaban-gt--in-earwig-command nil
  "Non-nil while earwig runs a voice command.
See `oniwaban-gt--around-run-command'.")

(defvar oniwaban-gt--in-command nil
  "Non-nil while oniwaban reads the arguments of a command.
`with-input' when words said after the command's name were typed into
its first prompt.  Prompts opened meanwhile are oniwaban's: oniwaban
listens in them.")

(defvar oniwaban-gt--prompt-timed-out nil
  "Non-nil when the last oniwaban prompt was closed by its timeout.")

(defcustom oniwaban-gt-fallback-to-execute-command t
  "Non-nil to offer the whitelist when what was said names no command.
oniwaban then opens a prompt over the whitelist, with the words typed
in; with nil it only says that no command matches."
  :type 'boolean)

(defvar oniwaban-gt--chain-ended nil
  "Non-nil once an oniwaban command has run in the current voice command.
Bound for each voice command by `oniwaban-gt--around-run-command'; the
steps of an \"and then\" chain after an oniwaban command are refused.")

(defun oniwaban-gt--call (command input prefix receive)
  "Read the arguments of COMMAND as it does when called interactively.
INPUT, if non-nil, is typed into its first prompt; PREFIX is the
prefix argument.  COMMAND does not run: RECEIVE is called with the
list of its arguments instead, and decides what to do with them.
This works through an around advice on COMMAND that removes itself
the first time it is called, so no other call of COMMAND is affected."
  (let ((name 'oniwaban-gt--receive-arguments))
    (advice-add command :around
                (lambda (_function &rest args)
                  (advice-remove command name)
                  (funcall receive args))
                `((name . ,name)))
    (unwind-protect
        (let ((current-prefix-arg prefix)
              (this-command command)
              (oniwaban-gt--in-command (if input 'with-input t))
              (enable-recursive-minibuffers nil))
          (minibuffer-with-setup-hook (lambda () (when input (insert input)))
            (call-interactively command)))
      (advice-remove command name))))

(defun oniwaban-gt--run-now (command args prefix)
  "Run COMMAND with ARGS and the prefix argument PREFIX, and record it.
COMMAND is called as if interactively, so `called-interactively-p'
behaves as usual."
  (condition-case err
      (prog1 (let ((current-prefix-arg prefix)
                   (this-command command))
               (apply #'funcall-interactively command args))
        (oniwaban-gt--record command args prefix 'ran))
    (error
     (oniwaban-gt--record command args prefix 'failed)
     (signal (car err) (cdr err)))))

(defconst oniwaban-gt--prompting-codes "abBcCDfFGkKMnNsSvxXzZ"
  "Interactive codes that read their argument with a prompt.")

(defun oniwaban-gt--spec-labels (command)
  "Return one prompt per argument of the interactive spec of COMMAND.
Only when the spec is a string whose every code reads one argument
with a prompt, as \"sReplace: \\nsWith: \"; nil otherwise.  Each
prompt is returned without its colon and trailing space."
  (let ((spec (cadr (interactive-form command))))
    (when (stringp spec)
      (let ((lines (split-string (replace-regexp-in-string "\\`[*^@]+" "" spec)
                                 "\n" t)))
        (when (seq-every-p (lambda (line)
                             (seq-contains-p oniwaban-gt--prompting-codes (aref line 0)))
                           lines)
          (mapcar (lambda (line)
                    (string-trim-right (substring line 1) "[:[:space:]]+"))
                  lines))))))

(defun oniwaban-gt--describe (command args)
  "Return the question to ask before running COMMAND with ARGS.
With the prompts of COMMAND's interactive spec when there is one per
argument: \"Run replace-string: Replace: a / With: b?\"; otherwise
the values: \"Run replace-string: a, b?\"."
  (let ((values (mapcar (lambda (arg)
                          (truncate-string-to-width
                           (if (stringp arg) arg (format "%S" arg)) 60 nil nil "..."))
                        args))
        (labels (oniwaban-gt--spec-labels command)))
    (cond
     ((null args) (format "Run %s?" command))
     ((= (length labels) (length args))
      (format "Run %s: %s?" command
              (string-join (cl-mapcar (lambda (label value) (format "%s: %s" label value))
                                      labels values)
                           " / ")))
     (t (format "Run %s: %s?" command (string-join values ", "))))))

(defun oniwaban-gt--confirm (command args prefix)
  "Ask whether to run COMMAND with ARGS and the prefix argument PREFIX.
The question shows the arguments.  yes runs COMMAND in the buffer it
was asked from; no, cancel and the timeout don't.  The outcome goes to
the history."
  (let ((buffer (current-buffer)))
    (oniwaban-gt-ask
     (oniwaban-gt--describe command args)
     (lambda (answer)
       (pcase answer
         ('yes (with-current-buffer (if (buffer-live-p buffer) buffer (current-buffer))
                 (oniwaban-gt--run-now command args prefix)))
         ('no (oniwaban-gt--record command args prefix 'declined)
              (oniwaban-gt--message "%s not run" command))
         ('cancel (oniwaban-gt--record command args prefix 'cancelled)
                  (oniwaban-gt--message "%s cancelled" command))
         (_ (oniwaban-gt--record command args prefix 'timeout)))))))

(defun oniwaban-gt--needs-region-p (command)
  "Return non-nil if the region is an argument of COMMAND."
  (let ((spec (cadr (interactive-form command))))
    (and (stringp spec)
         (seq-some (lambda (line) (string-prefix-p "r" line))
                   (split-string (replace-regexp-in-string "\\`[*^@]+" "" spec)
                                 "\n" t)))))

(defun oniwaban-gt--invoke (entry input prefix)
  "Run the command of the whitelist ENTRY, reading its arguments first.
INPUT, if non-nil, is typed into its first prompt; PREFIX is the prefix
argument.  The command runs without approval when ENTRY says :confirm nil;
otherwise it is run only once confirmed."
  (let ((command (car entry)))
    (cond
     ((not (oniwaban-gt--allowed-p entry))
      (oniwaban-gt--message "%s is not available in %s" command major-mode))
     ((and (oniwaban-gt--needs-region-p command) (not (use-region-p)))
      (oniwaban-gt--message "%s needs a region; select one first" command))
     (t
      (setq oniwaban-gt--chain-ended t)
      (unwind-protect
          (condition-case nil
              (oniwaban-gt--call command input prefix
                                 (lambda (args)
                                   (if (oniwaban-gt--confirm-p entry)
                                       (oniwaban-gt--confirm command args prefix)
                                     (oniwaban-gt--run-now command args prefix))))
            (quit
             (let ((outcome (if oniwaban-gt--prompt-timed-out 'timeout 'cancelled)))
               (setq oniwaban-gt--prompt-timed-out nil)
               (oniwaban-gt--record command nil prefix outcome)
               (oniwaban-gt--message "%s %s" command
                                     (if (eq outcome 'timeout) "timed out" "cancelled")))))
        ;; Unless a question now waits for its answer
        (oniwaban-gt--maybe-resume))))))

(defvar oniwaban-gt--defer-function
  (lambda (function) (run-at-time 0 nil function))
  "Function that runs a function of no arguments once earwig is done.
The tests replace it with `funcall', to run at once.")

(defun oniwaban-gt-run (text)
  "Run the whitelisted command that TEXT names.
TEXT is what was said after \"run\": a name or an alias, followed by
the first argument, if any, and \"with prefix\" or \"with argument N\".
\"help\" shows what can be said.  When TEXT names no command, say so,
and with `oniwaban-gt-fallback-to-execute-command' offer the whitelist.

earwig calls this from its transcription callback.  The command runs
after the callback has returned, in the window and buffer it was said
in: a prompt it opened inside the callback would keep earwig busy, as
transcribing, until the prompt closed, so oniwaban could not listen in
it.  The rest of an \"and then\" chain is refused at once."
  (setq oniwaban-gt--chain-ended t)
  (let ((window (selected-window))
        (buffer (current-buffer)))
    (funcall oniwaban-gt--defer-function
             (lambda ()
               (condition-case err
                   (with-selected-window (if (window-live-p window) window (selected-window))
                     (with-current-buffer (if (buffer-live-p buffer) buffer (current-buffer))
                       (oniwaban-gt--run-text text)))
                 (error
                  (oniwaban-gt--message "\"run %s\" failed: %s"
                                        text (error-message-string err))))))))

(defun oniwaban-gt--run-text (text)
  "Run the whitelisted command that TEXT names, now; see `oniwaban-gt-run'."
  (let ((words (oniwaban-gt--words text)))
    (if (equal words '("help"))
        (progn (setq oniwaban-gt--chain-ended t)
               (oniwaban-gt-help))
      (let ((match (oniwaban-gt--match text oniwaban-gt-commands)))
        (cond
         (match
          (oniwaban-gt--invoke (plist-get match :entry)
                               (plist-get match :rest)
                               (plist-get match :prefix)))
         (t
          (oniwaban-gt--message "no command \"%s\"" (string-join words " "))
          (when oniwaban-gt-fallback-to-execute-command
            (setq oniwaban-gt--chain-ended t)
            (oniwaban-gt-execute-command (string-join words " ")))))))))

(defun oniwaban-gt--choices ()
  "Return what can be said for each whitelisted command, as (PHRASE . ENTRY)."
  (seq-mapcat (lambda (entry)
                (mapcar (lambda (phrase) (cons (string-join phrase " ") entry))
                        (oniwaban-gt--phrases entry)))
              oniwaban-gt-commands))

(defun oniwaban-gt-execute-command (&optional input)
  "Choose a whitelisted command by what is said for it, and run it.
INPUT, if non-nil, is typed into the prompt first.  Each choice is
annotated with its command."
  (interactive)
  (let* ((choices (oniwaban-gt--choices))
         (completion-extra-properties
          (list :annotation-function
                (lambda (choice)
                  (format "  %s" (cadr (assoc choice choices))))))
         (choice (unwind-protect
                     (let ((oniwaban-gt--in-command (if input 'with-input t))
                           (enable-recursive-minibuffers nil))
                       (minibuffer-with-setup-hook (lambda () (when input (insert input)))
                         (completing-read "oniwaban run: " choices nil t)))
                   ;; Cancelled in the prompt: nothing else follows
                   (oniwaban-gt--maybe-resume))))
    (oniwaban-gt--invoke (cdr (assoc choice choices)) nil nil)))

;;;; Numbers in prompts

(defvar oniwaban-gt--reading-number nil
  "Non-nil while `read-number' reads; its prompt is a number prompt.")

(defvar-local oniwaban-gt--prompt-number-p nil
  "Non-nil in an oniwaban prompt that reads a number.")

(defun oniwaban-gt--around-read-number (function &rest args)
  "Call FUNCTION with ARGS, marking the prompt it opens as a number prompt.
Around advice for `read-number', which the interactive code \"n\"
uses too."
  (let ((oniwaban-gt--reading-number t))
    (apply function args)))

(defun oniwaban-gt--spoken-number (text)
  "Return the number in the spoken TEXT as digits, or nil if there is none.
\"forty two\" gives \"42\"; \"minus three\" or \"negative three\" gives \"-3\"."
  (let* ((words (oniwaban-gt--words text))
         (negative (member (car words) '("minus" "negative")))
         (number (and words
                      (earwig-parse-number
                       (string-join (if negative (cdr words) words) " ") nil t))))
    (when (numberp number)
      (number-to-string (if negative (- number) number)))))

;;;; Voice in prompts

(defvar oniwaban-gt--prompt nil
  "The oniwaban prompt that is open, a plist, or nil.
:buffer the minibuffer, :timer the timer that checks for the timeout,
:last-activity when something last happened, :entries the entries added
to `earwig-extra-commands', :saved earwig's cancel words and indicator
texts, and whether `vertico-indexed-mode' was on.")

(defvar-local oniwaban-gt--prompt-buffer-p nil
  "Non-nil in a minibuffer oniwaban listens in.")

(defvar oniwaban-gt--prompt-arg nil
  "The number said with the last prompt command, as in \"pick three\".")

(defvar oniwaban-gt--prompt-listen-function #'oniwaban-gt--prompt-listen
  "Function that starts listening in the open oniwaban prompt.
The tests replace it, to run without a microphone.")

(defconst oniwaban-gt--prompt-actions
  '((next        "next"                       vertico-exit          exit-minibuffer)
    (cancel      "cancel"                     abort-recursive-edit  abort-recursive-edit)
    (down        "down"                       vertico-next          next-line-or-history-element)
    (up          "up"                         vertico-previous      previous-line-or-history-element)
    (plus        "\\(?:plus\\|\\+\\) ?\\(.+\\)"  vertico-next          next-line-or-history-element number)
    (minus       "\\(?:minus\\|-\\) ?\\(.+\\)"   vertico-previous      previous-line-or-history-element number)
    (pick        "pick \\(.+\\)"              oniwaban-gt--vertico-pick nil number)
    (first       "first"                      vertico-first         nil)
    (last        "last"                       vertico-last          nil)
    (page-down   "page down"                  vertico-scroll-up     nil)
    (page-up     "page up"                    vertico-scroll-down   nil)
    (as-typed    "as typed"                   vertico-exit-input    exit-minibuffer)
    (complete    "complete"                   vertico-insert        minibuffer-complete)
    (previous    "previous"                   previous-history-element previous-history-element number-1)
    (clear       "clear"                      delete-minibuffer-contents delete-minibuffer-contents)
    (delete-word "delete word"                backward-kill-word    backward-kill-word number-1)
    (parent      "parent"                     vertico-directory-up  nil)
    (help        "help"                       oniwaban-gt-prompt-help oniwaban-gt-prompt-help))
  "The prompt commands, said after \"okay\" in an oniwaban prompt.
Each is (NAME PATTERN VERTICO OTHER ARG): PATTERN is what is said,
VERTICO the function run in a vertico prompt, OTHER the one run in
another prompt, or nil for none.  ARG is `number' when PATTERN says a
number to pass on, `number-1' to pass 1.")

(defun oniwaban-gt--prompt-event (name)
  "Return the input event of the prompt command NAME."
  (intern (format "oniwaban-%s" name)))

(defun oniwaban-gt--prompt-event-p (event)
  "Return non-nil if EVENT is one oniwaban queues in a prompt."
  (and (symbolp event) (string-prefix-p "oniwaban-" (symbol-name event))))

(declare-function vertico-insert "ext:vertico" ())

(defvar oniwaban-gt-prompt-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [oniwaban-pick-insert] #'vertico-insert)
    (define-key map [oniwaban-refresh] #'oniwaban-gt--prompt-refresh)
    (dolist (action oniwaban-gt--prompt-actions map)
      (define-key map (vector (oniwaban-gt--prompt-event (car action)))
                  #'oniwaban-gt--prompt-dispatch)))
  "Keymap of an oniwaban prompt: the events of the prompt commands.")

(define-minor-mode oniwaban-gt-prompt-mode
  "Minor mode of a minibuffer oniwaban listens in.
Its keymap runs the prompt commands said after \"okay\"."
  :lighter nil)

(defun oniwaban-gt--prompt-entries ()
  "Return the `earwig-extra-commands' entries of the prompt commands.
Each queues the input event of its command, so that the command runs
in the minibuffer as a key would, and the completion UI updates."
  (mapcar (lambda (action)
            (let ((name (car action)))
              (list (nth 1 action)
                    (lambda (&optional said)
                      (oniwaban-gt--prompt-queue name said))
                    (format "%s  (oniwaban prompt)"
                            (replace-regexp-in-string "\\\\[()?:|]\\|\\\\(\\?:" "" (nth 1 action))))))
          oniwaban-gt--prompt-actions))

(defun oniwaban-gt--prompt-queue (name &optional said)
  "Queue the input event of the prompt command NAME.
SAID is the number said with it, as words or digits, if any."
  (setq oniwaban-gt--prompt-arg (and said (earwig-parse-number said t t)))
  (setq unread-command-events
        (append unread-command-events (list (oniwaban-gt--prompt-event name)))))

(defun oniwaban-gt--prompt-dispatch ()
  "Run the prompt command of the last input event."
  (interactive)
  (let* ((name (intern (string-remove-prefix "oniwaban-" (symbol-name last-input-event))))
         (action (assq name oniwaban-gt--prompt-actions))
         (vertico (and (bound-and-true-p vertico--input) (fboundp (nth 2 action))))
         (function (if vertico (nth 2 action) (nth 3 action)))
         (arg (pcase (nth 4 action)
                ('number oniwaban-gt--prompt-arg)
                ('number-1 1))))
    (cond
     ((null function)
      (oniwaban-gt--message "\"%s\" does nothing in this prompt" name))
     ((and (eq (nth 4 action) 'number) (null arg))
      (oniwaban-gt--message "\"%s\" needs a number" name))
     (t
      (setq this-command function)
      (if arg (funcall function arg) (call-interactively function))))))

(defun oniwaban-gt--vertico-pick (n)
  "Put the candidate numbered N by `vertico-indexed-mode' into the input.
This is \\[universal-argument] N \\[vertico-insert]: the next command, queued
here, is `vertico-insert' with the prefix argument N, which
`vertico-indexed-mode' reads as the number of a candidate."
  (setq prefix-arg n)
  (setq unread-command-events
        (append unread-command-events (list 'oniwaban-pick-insert))))

(defun oniwaban-gt--help-refreshable (function)
  "Make \\<help-mode-map>\\[revert-buffer] in *oniwaban help* call FUNCTION again."
  (with-current-buffer "*oniwaban help*"
    (setq help-xref-stack-item (list function))))

(defface oniwaban-gt-help-heading
  '((t :inherit (bold font-lock-function-name-face)))
  "Face of the section titles in *oniwaban help*.")

(defface oniwaban-gt-help-said
  '((t :inherit font-lock-keyword-face))
  "Face of what is said, phrases and prompt commands, in *oniwaban help*.")

(defface oniwaban-gt-help-asks
  '((t :inherit warning))
  "Face of \"asks first\" in *oniwaban help*.")

(defface oniwaban-gt-help-no-approval
  '((t :inherit success))
  "Face of \"runs without approval\" in *oniwaban help*.")

(defun oniwaban-gt--help-insert (&rest strings)
  "Insert STRINGS into the help buffer being written, keeping their faces.
`princ' would drop the faces."
  (with-current-buffer standard-output
    (apply #'insert strings)))

(defun oniwaban-gt--help-heading (title)
  "Return TITLE as a section title of *oniwaban help*."
  (propertize title 'face 'oniwaban-gt-help-heading))

(defun oniwaban-gt--help-said (text)
  "Return TEXT, something said, with its face in *oniwaban help*."
  (propertize text 'face 'oniwaban-gt-help-said))

(defconst oniwaban-gt--prompt-descriptions
  '((next        any  "next"        "submit the prompt; after the last one, the confirmation")
    (cancel      any  "cancel"      "cancel the command, as C-g")
    (down        list "down"        "next candidate")
    (up          list "up"          "previous candidate")
    (plus        list "plus N"      "move down N candidates")
    (minus       list "minus N"     "move up N candidates")
    (pick        list "pick N"      "put candidate N, as numbered in the list, in the input")
    (first       list "first"       "first candidate")
    (last        list "last"        "last candidate")
    (page-down   list "page down"   "next page of candidates")
    (page-up     list "page up"     "previous page of candidates")
    (as-typed    list "as typed"    "submit what was typed, not the candidate")
    (complete    list "complete"    "put the candidate in the input, to go on editing it")
    (previous    any  "previous"    "previous answer from the history")
    (clear       any  "clear"       "empty the input")
    (delete-word any  "delete word" "delete the last word of the input")
    (parent      file "parent"      "go up one directory")
    (help        any  "help"        "show this help"))
  "How each prompt command is said, and what it does, for the help.
Each is (NAME KIND SAID DOES): KIND is the kind of prompt it applies
to, see `oniwaban-gt--prompt-kinds'.")

(defconst oniwaban-gt--prompt-kinds
  '((any  "Every prompt")
    (list "Prompts with a list of candidates (buffers, commands, nodes, ...)")
    (file "File prompts"))
  "The kinds of prompt the help groups the prompt commands by, in order.")

(defun oniwaban-gt--prompt-help-text ()
  "Return the help on using an oniwaban prompt by voice."
  (concat
   "When a command run by voice opens a prompt, oniwaban listens in it
(the indicator shows a ninja and a pen).  The keys work as usual too.
What plain speech does depends on the prompt:

  Number           spoken numbers become digits: \"forty two\" is 42,
                   \"minus three\" is -3.
  Any other        typed in, in lower case and without punctuation;
                   in a list of candidates, it narrows them.

To give a prompt command, say \"okay\", pause, and then:\n"
   (mapconcat
    (lambda (kind)
      (concat "\n" (oniwaban-gt--help-heading (concat (cadr kind) ":")) "\n"
              (mapconcat (lambda (description)
                           (concat "  "
                                   (oniwaban-gt--help-said
                                    (format "%-17s" (concat "okay " (nth 2 description))))
                                   " " (nth 3 description) "\n"))
                         (seq-filter (lambda (description) (eq (nth 1 description) (car kind)))
                                     oniwaban-gt--prompt-descriptions)
                         "")))
    oniwaban-gt--prompt-kinds "")
   (format "\nWithout anything said for %s seconds, the command is cancelled.
Arguments are asked in order; there is no going back to an earlier
one: cancel and run the command again.\n" oniwaban-gt-timeout)))

(defun oniwaban-gt-prompt-help ()
  "Show the prompt commands of an oniwaban prompt.
The window that was selected, normally the prompt's, stays selected,
whatever `help-window-select' says.
\\<help-mode-map>\\[revert-buffer] in the help buffer shows it again."
  (interactive)
  ;; Shown from a prompt: the prompt must stay selected, to go on in it
  (let ((help-window-select nil))
    (with-help-window "*oniwaban help*"
      (oniwaban-gt--help-insert (oniwaban-gt--prompt-help-text))))
  (oniwaban-gt--help-refreshable #'oniwaban-gt-prompt-help))

(defun oniwaban-gt--prompt-setup ()
  "Start an oniwaban prompt in this minibuffer, if it is one.
For `minibuffer-setup-hook': only while oniwaban reads a command's
arguments, and not when a prompt is already open.  A prompt that one
of earwig's own voice commands opens is not an oniwaban prompt, but
gets its candidates updated, see `oniwaban-gt--earwig-prompt-setup'."
  (cond
   ((and oniwaban-gt--in-command (not oniwaban-gt--prompt))
    (oniwaban-gt--prompt-start (eq oniwaban-gt--in-command 'with-input))
    ;; Only the first prompt gets the words said after the name
    (setq oniwaban-gt--in-command t))
   (oniwaban-gt--in-earwig-command
    (oniwaban-gt--earwig-prompt-setup))))

(defun oniwaban-gt--queue-refresh ()
  "Queue an input event whose command does nothing, once.
After it, the completion UI updates: needed when the input changed
outside the command loop, as when earwig inserts it."
  (unless (memq 'oniwaban-refresh unread-command-events)
    (setq unread-command-events
          (append unread-command-events (list 'oniwaban-refresh)))))

(defun oniwaban-gt--earwig-prompt-setup ()
  "Update the candidates of a prompt one of earwig's voice commands opened.
earwig opens it from its transcription callback, outside the command
loop, with the words said typed in (\"search for X\" with
`consult-line'), so the completion UI would show them only after a
key.  A refresh event is queued once the prompt is set up, from a
timer, and after each change; `oniwaban-refresh' is bound to `ignore'
while `oniwaban-gt-mode' is on."
  (let ((buffer (current-buffer)))
    (add-hook 'after-change-functions #'oniwaban-gt--earwig-prompt-changed nil t)
    (add-hook 'minibuffer-exit-hook #'oniwaban-gt--earwig-prompt-end nil t)
    (run-at-time 0 nil (lambda ()
                         (when (eq (window-buffer (active-minibuffer-window)) buffer)
                           (oniwaban-gt--queue-refresh))))))

(defun oniwaban-gt--earwig-prompt-changed (&rest _)
  "Queue a refresh after a change in a prompt earwig opened."
  (oniwaban-gt--queue-refresh))

(defun oniwaban-gt--earwig-prompt-end ()
  "Stop refreshing the prompt earwig opened, which is closing."
  (remove-hook 'after-change-functions #'oniwaban-gt--earwig-prompt-changed t)
  (remove-hook 'minibuffer-exit-hook #'oniwaban-gt--earwig-prompt-end t))

(defun oniwaban-gt--prompt-start (with-input)
  "Make this minibuffer an oniwaban prompt, and listen in it.
WITH-INPUT is non-nil when words said after the command's name were
typed in; when completion leaves only one candidate for them, it is
accepted."
  (let ((entries (oniwaban-gt--prompt-entries)))
    (setq oniwaban-gt--prompt
          (list :buffer (current-buffer)
                :entries entries
                :saved (list earwig-cancel-words
                             (oniwaban-gt--indicator 'prompt)
                             (bound-and-true-p vertico-indexed-mode))
                :last-activity (float-time)
                :timer (run-at-time 0.5 0.5 #'oniwaban-gt--prompt-tick))
          oniwaban-gt--prompt-timed-out nil
          oniwaban-gt--prompt-buffer-p t
          oniwaban-gt--prompt-number-p oniwaban-gt--reading-number
          ;; "okay cancel" must reach the prompt, not make earwig drop it
          earwig-cancel-words nil
          earwig-extra-commands (append entries earwig-extra-commands))
    (when (fboundp 'vertico-indexed-mode)
      (vertico-indexed-mode 1))
    (oniwaban-gt-prompt-mode 1)
    (add-hook 'minibuffer-exit-hook #'oniwaban-gt--prompt-end nil t)
    (add-hook 'post-command-hook #'oniwaban-gt--prompt-touch nil t)
    (add-hook 'after-change-functions #'oniwaban-gt--prompt-changed nil t)
    (add-hook 'after-change-functions #'oniwaban-gt--prompt-inserted nil t)
    (when (and with-input oniwaban-gt--prompt-number-p)
      (let ((number (oniwaban-gt--spoken-number (minibuffer-contents-no-properties))))
        (when number
          (delete-minibuffer-contents)
          (insert number))))
    (when with-input
      (run-at-time 0 nil #'oniwaban-gt--prompt-accept-single (current-buffer)))
    (oniwaban-gt--pause-dictation)
    (funcall oniwaban-gt--prompt-listen-function)))

(defun oniwaban-gt--single-candidate-p (input)
  "Return non-nil if this prompt has exactly one candidate for INPUT."
  (and minibuffer-completion-table
       (= 1 (safe-length (completion-all-completions
                          input minibuffer-completion-table
                          minibuffer-completion-predicate (length input))))))

(defun oniwaban-gt--prompt-accept-single (buffer)
  "Submit the oniwaban prompt BUFFER filled with the words said, if it can be.
A free-text prompt is submitted as it is; a number prompt only when the
words were converted to a number; a prompt with candidates only when
the words leave one of them.  Otherwise it stays open, to go on by
voice."
  (when (and oniwaban-gt--prompt (eq (plist-get oniwaban-gt--prompt :buffer) buffer)
             (buffer-live-p buffer))
    (with-current-buffer buffer
      (let ((input (string-trim (minibuffer-contents-no-properties))))
        (when (cond
               (minibuffer-completion-table (oniwaban-gt--single-candidate-p input))
               (oniwaban-gt--prompt-number-p
                (string-match-p "\\`-?[0-9]+\\(?:\\.[0-9]+\\)?\\'" input))
               (t (not (string-empty-p input))))
          (oniwaban-gt--prompt-queue 'next))))))

(defun oniwaban-gt--prompt-touch (&rest _)
  "Restart the timeout of the open oniwaban prompt: something happened."
  (when oniwaban-gt--prompt
    (setq oniwaban-gt--prompt
          (plist-put oniwaban-gt--prompt :last-activity (float-time)))))

(defun oniwaban-gt--prompt-changed (&rest _)
  "Note a change in the open oniwaban prompt, and update its candidates.
For `after-change-functions'.  earwig inserts dictation from a timer,
outside the command loop, so the completion UI, which updates after
each command, would not see it: an input event is queued that runs a
command doing nothing, after which it updates."
  (oniwaban-gt--prompt-touch)
  (oniwaban-gt--queue-refresh))

(defcustom oniwaban-gt-confirm-bare-commands t
  "Non-nil to ask about a prompt command said without \"okay\".
When dictation into an oniwaban prompt is exactly a prompt command,
such as \"next\" or \"pick three\", oniwaban asks whether to run it:
yes removes the text and runs the command, no keeps it as text, and
cancel or no answer remove it.  With nil, it is always text."
  :type 'boolean)

(defvar oniwaban-gt--last-dictation nil
  "The last dictation earwig fitted for an oniwaban prompt, cleaned.")

(defun oniwaban-gt--bare-command (text)
  "Return (NAME . SAID) when TEXT is exactly a prompt command, else nil.
NAME is the command's name in `oniwaban-gt--prompt-actions', SAID the
number said with it, if any."
  (let ((case-fold-search t))
    (seq-some (lambda (action)
                (when (string-match (concat "\\`\\(?:" (nth 1 action) "\\)\\'") text)
                  (cons (car action) (match-string 1 text))))
              oniwaban-gt--prompt-actions)))

(defun oniwaban-gt--prompt-inserted (beg end length)
  "Ask about dictation from BEG to END that sounds like a prompt command.
For `after-change-functions' in an oniwaban prompt; LENGTH is the
length of the text replaced, 0 for an insertion.  Only text earwig
dictated is considered, not typed keys."
  (let ((text (string-trim (buffer-substring-no-properties beg end))))
    (when (and oniwaban-gt-confirm-bare-commands
               (= length 0)
               (not oniwaban-gt--pending)
               oniwaban-gt--last-dictation
               (equal text oniwaban-gt--last-dictation))
      (setq oniwaban-gt--last-dictation nil)
      (when-let* ((command (oniwaban-gt--bare-command text)))
        ;; The buffer can't be changed from `after-change-functions'
        (run-at-time 0 nil #'oniwaban-gt--confirm-bare-command
                     (current-buffer) (copy-marker beg) (copy-marker end t)
                     text command)))))

(defun oniwaban-gt--confirm-bare-command (buffer beg end text command)
  "Ask whether TEXT, dictated from BEG to END in BUFFER, meant COMMAND.
COMMAND is (NAME . SAID), see `oniwaban-gt--bare-command'.  yes deletes
TEXT and runs the command; no keeps TEXT; cancel and no answer delete
it."
  (when (and oniwaban-gt--prompt (not oniwaban-gt--pending)
             (eq (plist-get oniwaban-gt--prompt :buffer) buffer))
    (oniwaban-gt-ask
     (format "\"%s\" sounds like a command; run it?" text)
     (lambda (answer)
       (when (and (not (eq answer 'no)) (buffer-live-p buffer))
         (with-current-buffer buffer
           (delete-region beg end)))
       (when (eq answer 'yes)
         (oniwaban-gt--prompt-queue (car command) (cdr command)))
       (set-marker beg nil)
       (set-marker end nil)))))

(defun oniwaban-gt--prompt-refresh ()
  "Do nothing.
Running a command lets the completion UI update the candidates."
  (interactive))


(defun oniwaban-gt--speaking-p ()
  "Return non-nil while earwig hears speech or transcribes it.
That is when its dictation heard speech within the last half second,
or what was said is still being transcribed."
  (or (earwig-stream-transcribing-p)
      (and (earwig-stream-recording-p)
           (< (* earwig--stream-quiet 0.03) 0.5))))

(defun oniwaban-gt--prompt-tick ()
  "Check the open oniwaban prompt for its timeout.
Speech and transcription count as activity, so the timeout counts
from silence: `oniwaban-gt-timeout' seconds without speech, without
transcription and without a change in the prompt cancel the command."
  (when (and oniwaban-gt--prompt (not oniwaban-gt--prompt-timed-out))
    (when (or (oniwaban-gt--speaking-p) oniwaban-gt--pending)
      (oniwaban-gt--prompt-touch))
    (when (>= (- (float-time) (plist-get oniwaban-gt--prompt :last-activity))
              oniwaban-gt-timeout)
      (oniwaban-gt--prompt-timeout))))

(defun oniwaban-gt--prompt-timeout ()
  "Cancel the command: nothing happened in its prompt in time."
  (when oniwaban-gt--prompt
    (setq oniwaban-gt--prompt-timed-out t)
    (ding)
    (oniwaban-gt--message "nothing said: cancelled")
    (oniwaban-gt--prompt-queue 'cancel)))

(defun oniwaban-gt--prompt-end ()
  "Stop listening in the oniwaban prompt that is closing.
Gives earwig back its settings and commands.  For `minibuffer-exit-hook'."
  (let ((prompt oniwaban-gt--prompt))
    (setq oniwaban-gt--prompt nil)
    (when prompt
      (cancel-timer (plist-get prompt :timer))
      ;; Events still queued would be undefined outside the prompt
      (setq unread-command-events
            (seq-remove #'oniwaban-gt--prompt-event-p unread-command-events))
      (when (earwig-stream-recording-p)
        (earwig-stream-stop))
      (pcase-let ((`(,cancel-words ,indicator ,indexed) (plist-get prompt :saved)))
        (setq earwig-cancel-words cancel-words)
        (oniwaban-gt--indicator-restore indicator)
        (when (and (fboundp 'vertico-indexed-mode) (not indexed))
          (vertico-indexed-mode -1)))
      (setq earwig-extra-commands
            (seq-remove (lambda (entry) (memq entry (plist-get prompt :entries)))
                        earwig-extra-commands))
      (let ((buffer (plist-get prompt :buffer)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (oniwaban-gt-prompt-mode -1)
            (setq oniwaban-gt--prompt-buffer-p nil
                  oniwaban-gt--prompt-number-p nil)
            (remove-hook 'minibuffer-exit-hook #'oniwaban-gt--prompt-end t)
            (remove-hook 'post-command-hook #'oniwaban-gt--prompt-touch t)
            (remove-hook 'after-change-functions #'oniwaban-gt--prompt-changed t)
            (remove-hook 'after-change-functions #'oniwaban-gt--prompt-inserted t)))))))

(defun oniwaban-gt--prompt-listen (&optional attempt)
  "Start a dictation in the open oniwaban prompt.
Waits while earwig is still recording or transcribing; ATTEMPT counts
the tries.  Needs streaming dictation, which keeps listening across
pauses; without it, oniwaban does not listen and keys answer."
  (run-at-time 0.3 nil
               (lambda ()
                 (when oniwaban-gt--prompt
                   (cond
                    ((oniwaban-gt--recording-p) nil)
                    ((or (earwig--record-transcribing-p) (earwig-stream-transcribing-p))
                     (when (< (or attempt 0) 20)
                       (oniwaban-gt--prompt-listen (1+ (or attempt 0)))))
                    ((not (earwig--stream-p 'dictate))
                     (oniwaban-gt-log "not listening in the prompt: needs streaming dictation"))
                    ((not (earwig-server-ready-p))
                     (oniwaban-gt-log "not listening in the prompt: the speech server is not ready"))
                    ((minibuffer-window-active-p (minibuffer-window))
                     (with-selected-window (minibuffer-window)
                       (earwig--toggle-recording 'dictate))
                     (oniwaban-gt-log "listening in the prompt")
                     ;; The time to start listening doesn't count
                     (oniwaban-gt--prompt-touch)))))))

(defun oniwaban-gt--around-fit-to-context (function text buffer pos)
  "Fit TEXT for BUFFER at POS with FUNCTION, unless BUFFER is an oniwaban prompt.
Around advice for `earwig-fit-to-context'.  In an oniwaban prompt,
dictation is typed in without punctuation and in lower case, as
completion matches it best, with a space before it after a word.
earwig fits the provisional text shown while the user speaks too, so
this also restarts the prompt's timeout: speaking is activity."
  (if (buffer-local-value 'oniwaban-gt--prompt-buffer-p buffer)
      (let ((words (or (and (buffer-local-value 'oniwaban-gt--prompt-number-p buffer)
                            (oniwaban-gt--spoken-number text))
                       (string-join (oniwaban-gt--words text) " "))))
        (oniwaban-gt--prompt-touch)
        (setq oniwaban-gt--last-dictation words)
        (with-current-buffer buffer
          (if (and (> (length words) 0)
                   (> pos (minibuffer-prompt-end))
                   (not (memq (char-before pos) '(?\s ?\t ?/))))
              (concat " " words)
            words)))
    (funcall function text buffer pos)))

;;;; Listening for one command

(defvar oniwaban-gt--voice-command nil
  "Non-nil while `oniwaban-gt-execute-with-voice' listens, a plist.
:timer the timer that checks for the timeout, :last-activity when
earwig last recorded or transcribed, :entry the entry added to
`earwig-extra-commands', :saved earwig's command auto-stop and
indicator texts.")

(defvar oniwaban-gt--voice-listen-function #'oniwaban-gt--voice-listen
  "Function that starts listening for `oniwaban-gt-execute-with-voice'.
The tests replace it, to run without a microphone.")

(defun oniwaban-gt-execute-with-voice ()
  "Listen for one command, and run it as \"run\" does from dictation.
Say a whitelisted command's name or alias, followed by its first
argument if any, as after \"run\": \"find node budget\".  A \"run\"
said by habit is dropped.  The recording ends at a pause; without
anything said for `oniwaban-gt-timeout' seconds, oniwaban stops
listening."
  (interactive)
  (when (or oniwaban-gt--voice-command oniwaban-gt--pending oniwaban-gt--prompt)
    (user-error "Oniwaban is already listening"))
  (let ((entry (list "\\(.+\\)" #'oniwaban-gt--heard-command
                     "(oniwaban: the command to run)")))
    (setq oniwaban-gt--voice-command
          (list :entry entry
                :saved (list earwig-command-auto-stop (oniwaban-gt--indicator 'question))
                :last-activity (float-time)
                :timer (run-at-time 0.5 0.5 #'oniwaban-gt--voice-command-tick))
          earwig-command-auto-stop (oniwaban-gt--auto-stop)
          earwig-extra-commands (cons entry earwig-extra-commands))
    (oniwaban-gt--message "Say a command")
    (oniwaban-gt--pause-dictation)
    (funcall oniwaban-gt--voice-listen-function)))

(defun oniwaban-gt--voice-listen (&optional attempt)
  "Start a command recording for `oniwaban-gt-execute-with-voice'.
Waits while earwig still records or transcribes; ATTEMPT counts the
tries."
  (run-at-time 0.3 nil
               (lambda ()
                 (when oniwaban-gt--voice-command
                   (cond
                    ((oniwaban-gt--recording-p) nil)
                    ((or (earwig--record-transcribing-p) (earwig-stream-transcribing-p))
                     (when (< (or attempt 0) 20)
                       (oniwaban-gt--voice-listen (1+ (or attempt 0)))))
                    ((not (earwig-server-ready-p))
                     (oniwaban-gt--voice-command-end)
                     (oniwaban-gt--message "not listening: the speech server is not ready"))
                    (t
                     (earwig--toggle-recording 'command)
                     (oniwaban-gt-log "listening for a command")))))))

(defun oniwaban-gt--voice-command-end ()
  "Stop listening for a command, and give earwig back its settings."
  (let ((state oniwaban-gt--voice-command))
    (setq oniwaban-gt--voice-command nil)
    (when state
      (cancel-timer (plist-get state :timer))
      (setq earwig-extra-commands (delq (plist-get state :entry) earwig-extra-commands))
      (pcase-let ((`(,auto-stop ,indicator) (plist-get state :saved)))
        (setq earwig-command-auto-stop auto-stop)
        (oniwaban-gt--indicator-restore indicator)))))

(defun oniwaban-gt--voice-command-tick ()
  "Check `oniwaban-gt-execute-with-voice' for its timeout.
While earwig records or transcribes, what is said may still come: the
timeout counts from when it stopped, `oniwaban-gt-timeout' seconds."
  (when oniwaban-gt--voice-command
    (if (or (oniwaban-gt--recording-p)
            (earwig--record-transcribing-p)
            (earwig-stream-transcribing-p))
        (setq oniwaban-gt--voice-command
              (plist-put oniwaban-gt--voice-command :last-activity (float-time)))
      (when (>= (- (float-time) (plist-get oniwaban-gt--voice-command :last-activity))
                oniwaban-gt-timeout)
        (oniwaban-gt--voice-command-timeout)))))

(defun oniwaban-gt--voice-command-timeout ()
  "Stop listening for a command: nothing was said in time."
  (when oniwaban-gt--voice-command
    (when (process-live-p earwig--record-process)
      (earwig-cancel-recording))
    (oniwaban-gt--voice-command-end)
    (oniwaban-gt--message "no command heard")
    (oniwaban-gt--maybe-resume)))

(defun oniwaban-gt--heard-command (text)
  "Run the command TEXT names, heard by `oniwaban-gt-execute-with-voice'.
A leading \"run\" is dropped."
  (oniwaban-gt--voice-command-end)
  (oniwaban-gt-run (if (equal (car (oniwaban-gt--words text)) "run")
                       (or (oniwaban-gt--said-between text 1 most-positive-fixnum) "")
                     text)))

;;;; Re-running from the history

(defun oniwaban-gt--history-label (index entry)
  "Return how the history ENTRY at INDEX is shown when choosing one."
  (format "%d. %s%s  (%s, %s)"
          (1+ index)
          (plist-get entry :command)
          (mapconcat (lambda (arg) (format " %S" arg)) (plist-get entry :args) "")
          (plist-get entry :outcome)
          (format-time-string "%H:%M" (plist-get entry :time))))

(defun oniwaban-gt--read-history-entry ()
  "Choose an entry of the history, the most recent first."
  (unless oniwaban-gt-history
    (user-error "The oniwaban history is empty"))
  (let* ((choices (seq-map-indexed (lambda (entry index)
                                     (cons (oniwaban-gt--history-label index entry) entry))
                                   oniwaban-gt-history))
         (choice (completing-read "oniwaban repeat: "
                                  (lambda (string predicate action)
                                    (if (eq action 'metadata)
                                        '(metadata (display-sort-function . identity))
                                      (complete-with-action action choices string predicate)))
                                  nil t)))
    (cdr (assoc choice choices))))

(defun oniwaban-gt--last-cancelled ()
  "Return the most recent entry of the history that was cancelled or timed out."
  (or (seq-find (lambda (entry) (memq (plist-get entry :outcome) '(cancelled timeout)))
                oniwaban-gt-history)
      (user-error "No cancelled oniwaban command in the history")))

(defun oniwaban-gt-repeat (entry)
  "Run the command of the history ENTRY again, with the same arguments.
Interactively, choose ENTRY from `oniwaban-gt-history'; with a prefix
argument, it is the last command that was cancelled or timed out.  The
arguments are not asked for again, but the confirmation always is,
since they may be old.  The command runs in the current buffer.

Whitelisted as (oniwaban-gt-repeat :say (\"repeat\") :confirm nil), it
can be run by voice too; it asks for confirmation itself, and the
history records the command it re-runs, not `oniwaban-gt-repeat'."
  (interactive (list (if current-prefix-arg
                         (oniwaban-gt--last-cancelled)
                       (oniwaban-gt--read-history-entry))))
  (oniwaban-gt--confirm (plist-get entry :command)
                        (plist-get entry :args)
                        (plist-get entry :prefix)))

;;;; Help


(defun oniwaban-gt-help ()
  "Show what can be said to oniwaban, and what each command does.
\\<help-mode-map>\\[revert-buffer] in the help buffer shows it again, with the
whitelist as it is then."
  (interactive)
  (with-help-window "*oniwaban help*"
    (oniwaban-gt--help-insert "Say \"okay run\" and one of these while dictating, or \"run\" and one
of these after earwig's command key.  Words after the name go into the
command's first prompt; \"with prefix\" or \"with argument N\" at the end
give it a prefix argument.\n\n")
    (dolist (entry oniwaban-gt-commands)
      (oniwaban-gt--help-insert (format "%s\n    %s, %s%s\n"
                     (mapconcat (lambda (phrase) (oniwaban-gt--help-said (string-join phrase " ")))
                                (oniwaban-gt--phrases entry) " | ")
                     (car entry)
                     (if (oniwaban-gt--confirm-p entry)
                         (propertize "asks first" 'face 'oniwaban-gt-help-asks)
                       (propertize "runs without approval" 'face 'oniwaban-gt-help-no-approval))
                     (let ((modes (oniwaban-gt--modes entry)))
                       (if modes (format ", only in %s" (mapconcat #'symbol-name modes " "))
                         "")))))
    (oniwaban-gt--help-insert "\n\"run help\" shows this help.\n")
    (oniwaban-gt--help-insert (concat "\n\n" (oniwaban-gt--help-heading "In a prompt") "\n-----------\n\n"))
    (oniwaban-gt--help-insert (oniwaban-gt--prompt-help-text))
    (oniwaban-gt--help-insert (concat "\n\n" (oniwaban-gt--help-heading "Answering a question")))
    (oniwaban-gt--help-insert (format "\n--------------------\n
A command that asks first shows its arguments and waits for an answer:
yes (or yeah, do it, confirm), no, or cancel; or the keys y, n and C-g.
The whole answer must be one of these.  Something else is reported once;
a second time, or nothing said for %s seconds, cancels the command.
While dictating, plain \"yes\" is typed in: say \"okay yes\" or press y.
M-x oniwaban-gt-repeat runs a command again with the same arguments;
with C-u, the last one cancelled.\n" oniwaban-gt-timeout)))
  (oniwaban-gt--help-refreshable #'oniwaban-gt-help))

;;;; earwig

(defconst oniwaban-gt--earwig-entry
  '("run \\(.+\\)" oniwaban-gt-run "run NAME           (oniwaban: a whitelisted command)")
  "The entry of `earwig-extra-commands' that gives what was said to oniwaban.")

(defun oniwaban-gt--around-run-command (function text)
  "Call FUNCTION with TEXT, a voice command, starting a new chain.
Around advice for `earwig-run-command'.  Prompts the command opens get
their candidates updated, see `oniwaban-gt--earwig-prompt-setup'."
  (let ((oniwaban-gt--chain-ended nil)
        (oniwaban-gt--in-earwig-command t))
    (funcall function text)))

(defun oniwaban-gt--around-run-step (function command)
  "Call FUNCTION with COMMAND, a step of a chain, unless the chain has ended.
Around advice for `earwig--run-step': an oniwaban command ends the
chain, and the steps after it are refused."
  (if oniwaban-gt--chain-ended
      (oniwaban-gt--message "\"%s\" not run: an oniwaban command ends the chain"
                            (string-trim (or earwig-raw-command "")))
    (funcall function command)))

(defun oniwaban-gt--all-prompt-events ()
  "Return every input event oniwaban queues in a prompt."
  (append '(oniwaban-refresh oniwaban-pick-insert)
          (mapcar (lambda (action) (oniwaban-gt--prompt-event (car action)))
                  oniwaban-gt--prompt-actions)))

(defun oniwaban-gt--bind-stray-events (definition)
  "Bind oniwaban's prompt events in the global map to DEFINITION.
An event can arrive just after its prompt closed, when the prompt's
own keymap is gone; bound to `ignore', it does nothing instead of
being reported as undefined.  Inside a prompt, the prompt's keymap
still takes precedence."
  (dolist (event (oniwaban-gt--all-prompt-events))
    (define-key global-map (vector event) definition)))

;;;###autoload
(define-minor-mode oniwaban-gt-mode
  "Run whitelisted interactive commands by voice through earwig.
Saying \"run\" and a command's name or alias runs it, as
`oniwaban-gt-commands' allows.  Turning the mode on checks the
whitelist and reports its problems."
  :global t
  :group 'oniwaban-gt
  (if oniwaban-gt-mode
      (progn
        (add-to-list 'earwig-extra-commands oniwaban-gt--earwig-entry)
        (advice-add 'earwig-run-command :around #'oniwaban-gt--around-run-command)
        (advice-add 'earwig--run-step :around #'oniwaban-gt--around-run-step)
        (advice-add 'earwig-fit-to-context :around #'oniwaban-gt--around-fit-to-context)
        (add-hook 'minibuffer-setup-hook #'oniwaban-gt--prompt-setup)
        (oniwaban-gt--bind-stray-events #'ignore)
        (advice-add 'read-number :around #'oniwaban-gt--around-read-number)
        (oniwaban-gt-check-whitelist))
    (setq earwig-extra-commands (delete oniwaban-gt--earwig-entry earwig-extra-commands))
    (advice-remove 'earwig-run-command #'oniwaban-gt--around-run-command)
    (advice-remove 'earwig--run-step #'oniwaban-gt--around-run-step)
    (advice-remove 'earwig-fit-to-context #'oniwaban-gt--around-fit-to-context)
    (remove-hook 'minibuffer-setup-hook #'oniwaban-gt--prompt-setup)
    (oniwaban-gt--bind-stray-events nil)
    (advice-remove 'read-number #'oniwaban-gt--around-read-number)))

(provide 'oniwaban-gt)
;;; oniwaban-gt.el ends here
