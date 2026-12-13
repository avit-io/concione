;;; ob-concione-test.el --- The Org blocks of concione, as tests  -*- lexical-binding: t; -*-

;;; Commentary:
;; The command that receives the messages is `cat' or `echo' here: what a block gives is
;; what the command answers, and what it is sent is the body, as it is written.

;;; Code:

(require 'ert)
(require 'org)
(require 'ob-concione)

(defun ob-concione-test--execute (block)
  "What the Org source BLOCK gives, executed with no question asked."
  (with-temp-buffer
    (org-mode)
    (insert block)
    (goto-char (point-min))
    (let ((org-confirm-babel-evaluate nil))
      (org-babel-execute-src-block nil nil '((:results . "verbatim silent"))))))

(ert-deftest ob-concione-the-body-goes-to-the-input-as-it-is-written ()
  (let ((ob-concione-command "cat"))
    (should (equal (ob-concione-test--execute
                    "#+begin_src concione\n(shop/version (env . \"staging\"))\n; and a comment\n#+end_src\n")
                   "(shop/version (env . \"staging\"))\n; and a comment\n"))))

(ert-deftest ob-concione-cmdline-gives-the-options-of-the-call ()
  (let ((ob-concione-command "echo"))
    (should (equal (ob-concione-test--execute
                    "#+begin_src concione :cmdline --dry-run --yes\n(catalog)\n#+end_src\n")
                   "--dry-run --yes\n")))
  (let ((ob-concione-command "echo"))
    (should (equal (ob-concione-test--execute "#+begin_src concione\n(catalog)\n#+end_src\n") "\n"))))

;;; ob-concione-test.el ends here
