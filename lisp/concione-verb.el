;;; concione-verb.el --- A verb that a repository offers  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; A verb is one app of the flake of a repository, and it is run there.  Its interface is a
;; value, and it is born 1.0: what it asks, what it gives, the rule it keeps.
;;
;;   (:name "build" :interface "1.0" :autonomy write
;;    :asks ((version "...") (profile "...")) :gives "..." :keeps "...")
;;
;; :autonomy is `read' or `write'.  The verb is called with the words it asks, each as
;; WORD=VALUE, and it prints the value it gives on one line.  `describe' prints the interface
;; instead, --dry-run is as for every plan, and --predict reads the plan as its prediction
;; (`sinopia-effect-predict'): what it would do, and then what it would give.  A word it does
;; not ask, or one that is missing, is a wrong call: 2.
;;
;; A word may be secret, (access "..." secret): its value is never among the arguments, it
;; comes on the standard input, and the function gets it as a secret (`sinopia-secret').  One
;; a verb.  A verb whose answer is a secret says :secret t: what it prints is taken by who
;; calls it as a secret.  :needs names the variables it wants in its environment.
;;
;; Exit codes: 0 done, 1 the verb failed, 2 the call is wrong.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'sinopia-sum)
(require 'sinopia-codec)
(require 'sinopia-effect)

(defun concione-get (key alist)
  "The value of the string KEY in ALIST, or nil if it is missing or empty."
  (let ((value (cdr (assoc key alist))))
    (and value (not (string-empty-p value)) value)))

(defun concione-why (reason)
  "Why a command did not answer, from REASON, on one line."
  (pcase reason
    (`(exit ,_ ,stdout ,stderr) (string-join (split-string (concat stdout "\n" stderr) "\n" t) " "))
    (_ (format "the command does not start: %S" reason))))

(defun concione-fail (text &optional code)
  "The plan that says TEXT on stderr and exits with CODE, or with 1."
  (list (sinopia-effect-say (concat text "\n")) (sinopia-effect-exit (or code 1))))

(defun concione-ask (argv k)
  "The plan that asks ARGV and goes on with K of what it answers, trimmed.
If it does not answer it says which command and why, and exits with 1.  A
command fed with a secret is said by its words only."
  (list (sinopia-effect-ask
         argv (lambda (answer)
                (pcase answer
                  (`(ok ,text) (funcall k (string-trim text)))
                  (`(err ,reason)
                   (concione-fail (format "[ERROR] %s: %s"
                                          (sinopia-codec-show sinopia-argv
                                                              (seq-take (pcase argv
                                                                          (`(input ,_ ,words) words)
                                                                          (_ argv))
                                                                        4))
                                          (concione-why reason)))))))))

(defun concione-verb--pairs (verb arguments)
  "The pairs that ARGUMENTS, each WORD=VALUE, give to VERB: a result.
The reason of an err is `not-a-pair', `unknown-word' or `missing-word', with
the argument or the word."
  (let* ((asked (seq-map #'car (seq-remove (lambda (word) (eq (nth 2 word) 'secret))
                                            (plist-get verb :asks))))
         (pairs (seq-map (lambda (argument)
                           (let ((equals (string-search "=" argument)))
                             (and equals (cons (intern (substring argument 0 equals))
                                               (substring argument (1+ equals))))))
                         arguments))
         (unread (seq-find (lambda (argument) (not (string-search "=" argument))) arguments))
         (unknown (seq-find (lambda (pair) (not (memq (car pair) asked))) (remq nil pairs)))
         (missing (seq-find (lambda (word) (not (assq word pairs))) asked)))
    (cond (unread (sinopia-err (list 'not-a-pair unread)))
          (unknown (sinopia-err (list 'unknown-word (car unknown))))
          (missing (sinopia-err (list 'missing-word missing)))
          (t (sinopia-ok pairs)))))

(defun concione-verb--with-secret (verb pairs k)
  "The plan that goes on with K of PAIRS and, if VERB has a secret word, of it.
Its value is the standard input, as a secret; without it the call is wrong."
  (pcase (seq-find (lambda (word) (eq (nth 2 word) 'secret)) (plist-get verb :asks))
    ('nil (funcall k pairs))
    (`(,word . ,_)
     (list (sinopia-effect-read
            sinopia-effect-stdin
            (lambda (read)
              (pcase read
                ((and `(ok ,text) (guard (not (string-empty-p text))))
                 (funcall k (cons (cons word (sinopia-secret (symbol-name word) text)) pairs)))
                (_ (concione-fail (format "%s: missing-word %s (on the standard input)"
                                          (plist-get verb :name) word)
                                  2)))))))))

(defun concione-verb-plan (verb function input)
  "The plan of VERB for INPUT.
FUNCTION takes the pairs and INPUT and gives the plan.
A verb of `read' is held to reading."
  (let* ((argv (sinopia-script-input-argv input))
         (dry (member "--dry-run" argv))
         (predict (member "--predict" argv))
         (arguments (remove "--predict" (remove "--dry-run" argv))))
    (if (equal arguments '("describe"))
        (list (sinopia-effect-out (format "%S\n" verb)))
      (pcase-exhaustive (concione-verb--pairs verb arguments)
        (`(err (,why ,what))
         (concione-fail (format "%s: %s %s (asks: %s)" (plist-get verb :name) why what
                                (mapconcat (lambda (word) (symbol-name (car word)))
                                           (plist-get verb :asks) " "))
                        2))
        (`(ok ,pairs)
         (concione-verb--with-secret
          verb pairs
          (lambda (pairs)
            (let* ((plan (funcall function pairs input))
                   (plan (if (eq (plist-get verb :autonomy) 'read)
                             (sinopia-effect-reading plan)
                           plan)))
              (cond (dry (sinopia-effect-dry plan))
                    (predict (sinopia-effect-predict plan))
                    (t plan))))))))))

(defun concione-verb-main (verbs)
  "The last line of a script of VERBS: it does the one that CONCIONE_VERB names.
VERBS is an alist from the interface of each verb to its function: see
`concione-verb-plan'.  CONCIONE_VERB is set by the app of the flake, not by who
calls it."
  (sinopia-script-main
   (lambda (input)
     (pcase (seq-find (lambda (verb)
                        (equal (plist-get (car verb) :name)
                               (concione-get "CONCIONE_VERB" (sinopia-script-input-env input))))
                      verbs)
       (`(,verb . ,function) (concione-verb-plan verb function input))
       (_ (concione-fail "CONCIONE_VERB names no verb that is here" 2))))))

(provide 'concione-verb)
;;; concione-verb.el ends here
