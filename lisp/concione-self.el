;;; concione-self.el --- What Nix says to Lisp: one value  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; Nix knows nothing of concione.  It says where things are at a commit, with what programs
;; they run, and how closed off; what the things mean is said here, in Lisp.
;;
;; So Nix says one value to who it starts, and no more: JSON, in one variable of the
;; environment, set by the app of the flake and not by who calls it.
;;
;;   CONCIONE_SELF   to a repository that answers: where its source is, and at which commit
;;                   {"root": "/nix/store/...-source", "rev": "0123...", "count": 12}
;;   CONCIONE_HAS    to a gateway: the files it was made with
;;                   {"catalog": "/nix/store/...", "compositions": "/nix/store/..."}
;;
;; This file is the only one that reads them.

;;; Code:

(require 'sinopia-sum)
(require 'sinopia-effect)

(defun concione-self--said (name input)
  "The value that Nix said in the variable NAME of INPUT: an alist, or nil.
Nil if it is not set, or is not an object of JSON."
  (pcase (sinopia-try
          (lambda ()
            (json-parse-string (or (cdr (assoc name (sinopia-script-input-env input))) "")
                               :object-type 'alist :null-object nil :false-object nil)))
    (`(ok ,(and value (pred listp))) value)))

(defun concione-self (input)
  "What the repository that answers INPUT is: (:root ROOT :rev REV :count COUNT).
ROOT is where its source is, REV its commit, and COUNT how many commits came
before.  A tree with uncommitted changes has no commit: REV and COUNT are nil.
INPUT is the second argument of the function of a verb."
  (let ((said (concione-self--said "CONCIONE_SELF" input)))
    (list :root (alist-get 'root said) :rev (alist-get 'rev said) :count (alist-get 'count said))))

(defun concione-self-has (input)
  "What the gateway that receives INPUT was made with: a plist.
:catalog and :compositions are the paths of their files; each may be missing."
  (let ((said (concione-self--said "CONCIONE_HAS" input)))
    (append (and (alist-get 'catalog said) (list :catalog (alist-get 'catalog said)))
            (and (alist-get 'compositions said) (list :compositions (alist-get 'compositions said))))))

(provide 'concione-self)
;;; concione-self.el ends here
