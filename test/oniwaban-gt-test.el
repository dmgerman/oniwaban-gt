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

(provide 'oniwaban-gt-test)
;;; oniwaban-gt-test.el ends here
