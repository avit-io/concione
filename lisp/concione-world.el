;;; concione-world.el --- A world of values, to send messages without nix  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; The gateway speaks to the objects with nix: it asks the commit of a branch, how a verb
;; describes itself, and the verb.  Here those commands are answered by values: an object is
;; what its verbs give, and a message is tried as the gateway would send it, with nothing run.
;; It is for the book, and for whoever writes compositions and wants to try them.
;;
;;   (concione-world "(shop/version :env \"staging\")"
;;                   :objects (list (concione-world-object
;;                                   "shop" `((:name "version" :autonomy read :gives string)
;;                                            (("env=staging") . "1.0")))))
;;   => ("(step (shop/version :env \"staging\") (answered \"1.0\"))\n" "" 0)
;;
;; Every branch of an object is at the same commit, `concione-world-rev'.

;;; Code:

(require 'seq)
(require 'cl-lib)
(require 'json)
(require 'sinopia-effect)
(require 'concione)

(defconst concione-world-rev (make-string 40 ?0)
  "The commit at which every branch of every object is.")

(defun concione-world--url (name)
  "Where the flake of the object NAME is."
  (concat "git+file:///" name))

(defun concione-world--built (name)
  "Where the object NAME is built, at its commit."
  (concat "/nix/store/" name "-object"))

(defun concione-world--answer (answer)
  "What a command answers for a verb that gives ANSWER.
ANSWER is a value, or (fails CODE STORY): the verb fails, and tells STORY."
  (pcase answer
    (`(fails ,code ,story) (sinopia-err (list 'exit code "" story)))
    (_ (sinopia-ok (concione-line answer)))))

(defun concione-world-object (name &rest verbs)
  "The object NAME, with VERBS: (NAME URL . COMMANDS), for `concione-world'.
Each of VERBS is (INTERFACE . CALLS): INTERFACE is what the verb says of itself,
its interface 1.0 unless it says another; each of CALLS is (WORDS . ANSWER),
WORDS what it is called with, each WORD=VALUE, and ANSWER what it gives, as
`concione-world--answer' says.  A call fed with a secret has WORDS as
\(input TEXT WORDS).  Dry, a verb that reads gives the same, and one that
writes predicts it."
  (let ((url (concione-world--url name))
        (built (concione-world--built name)))
    (cl-list*
     name url
     `(("nix" "flake" "metadata" "--refresh" "--json" ,url)
       . (ok ,(format "{\"locked\":{\"rev\":%S}}" concione-world-rev)))
     ;; Nix builds it once at its commit, and says where.
     `(,(concione--built-argv url concione-world-rev) . (ok ,(concat built "\n")))
     ;; What it says of itself there, every verb a line each: a file, which
     ;; `concione-world' puts among the files.
     `((file ,(concione--said-path built))
       . ,(mapconcat (lambda (verb) (concione-line (append (car verb) '(:interface "1.0"))))
                     verbs ""))
     (seq-mapcat
      (pcase-lambda (`(,interface . ,calls))
        (let* ((verb (plist-get interface :name))
               (more (if (eq (plist-get interface :autonomy) 'read) "--dry-run" "--predict"))
               (argv (lambda (words extra) (concione--argv built verb (append words extra)))))
          (seq-mapcat
           (pcase-lambda (`(,words . ,answer))
             (seq-map (lambda (extra)
                        (cons (pcase words
                                (`(input ,text ,words) `(input ,text ,(funcall argv words extra)))
                                (_ (funcall argv words extra)))
                              (concione-world--answer answer)))
                      (list nil (list more))))
           calls)))
      verbs))))

(cl-defun concione-world (text &key objects compositions options person)
  "What concione gives for the messages TEXT in a world of values: (OUT ERR CODE).
OBJECTS are made by `concione-world-object', COMPOSITIONS is the text of a file
of compositions, OPTIONS the options of the call, as (\"--dry-run\"), and
PERSON the lines that the person at the terminal answers, in order.
Every branch of every object is at `concione-world-rev'; a branch is asked as
\(pin OBJECT \"main\") would, at the same commit."
  (seq-take
   (sinopia-effect-denote
    (concione-receive '(:catalog "/catalog.eld" :compositions "/compositions.el")
                      (sinopia-script-input :argv (append options (list text))))
    (list :commands
          (seq-mapcat (pcase-lambda (`(,_ ,url . ,commands))
                        (cons `(("nix" "flake" "metadata" "--refresh" "--json" ,(concat url "?ref=main"))
                                . (ok ,(format "{\"locked\":{\"rev\":%S}}" concione-world-rev)))
                              commands))
                      objects)
          :person person
          :files `(("/catalog.eld"
                    . ,(prin1-to-string (seq-map (pcase-lambda (`(,name ,url . ,_)) (cons (intern name) url))
                                                 objects)))
                   ("/compositions.el" . ,(or compositions ""))
                   ;; What each object says of itself, where it is built.
                   ,@(seq-mapcat (pcase-lambda (`(,_ ,_ . ,commands))
                                   (seq-keep (lambda (command)
                                               (pcase command (`((file ,path) . ,text) (cons path text))))
                                             commands))
                                 objects))))
   3))

(provide 'concione-world)
;;; concione-world.el ends here
