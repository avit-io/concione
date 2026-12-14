;;; ob-concione.el --- Org blocks that send their messages to concione  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1"))

;;; Commentary:
;; The body of a `concione' block is its messages, as they are written: it goes to the
;; standard input of concione, and what concione gives, the values on its standard output, is
;; the result.  Its story, the standard error, goes where Org puts the errors of a command, as
;; does a code that is not 0: 3, a dry run that could not see further, keeps its result.
;; Nothing is evaluated here.  The header argument :cmdline gives the options of the call:
;; --dry-run.
;;
;; Which objects and compositions there are is the concione's that is found: the one a flake
;; made with `lib.concione', on the path.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'ob)
(require 'ob-eval)
(require 'org-src)

(defvar ob-concione-command "concione"
  "The command that receives the messages.")

(defvar org-babel-default-header-args:concione '((:results . "verbatim"))
  "The answer of concione is text, kept as it is.")

(add-to-list 'org-src-lang-modes '("concione" . lisp-data))

(defun org-babel-execute:concione (body params)
  "Send BODY, the messages of the block, to concione, and give what it answers.
PARAMS may carry :cmdline, the options of the call."
  (org-babel-eval (string-join (seq-filter #'identity
                                           (list ob-concione-command (cdr (assq :cmdline params))))
                               " ")
                  body))

(provide 'ob-concione)
;;; ob-concione.el ends here
