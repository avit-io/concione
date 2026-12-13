;;; concione-verb.el --- A verb that a repository offers  -*- lexical-binding: t; -*-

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
;; A word is (WORD DOC . PROPERTIES), and PROPERTIES are a plist that says more of its value:
;;
;;   (env "the environment" :shape (or "staging" "prod"))
;;   (rev "the commit" :shape (= 40 (any "0-9a-f")))
;;   (access "the access" :secret t)
;;
;; :shape is the form of the value, in `rx', whole: a value of another form is a wrong call, 2.
;; Who calls the verb reads the shape in its description, and may write only values of that
;; form; the verb is the one that keeps it.
;;
;; A secret word, :secret t (or `secret' alone, as it was first written), has its value never
;; among the arguments: it comes on the standard input, and the function gets it as a secret
;; (`sinopia-secret').  One a verb.  A verb whose answer is a secret says :secret t: what it
;; prints is taken by who calls it as a secret.  :needs names the variables it wants in its
;; environment.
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

(defun concione-verb-word (word)
  "WORD of the :asks of a verb as (WORD DOC . PROPERTIES), PROPERTIES a plist.
`secret' alone, as it was first written, is :secret t."
  (pcase word
    (`(,name ,doc secret . ,more) `(,name ,doc :secret t ,@more))
    (_ word)))

(defun concione-verb-word-secret-p (word)
  "Whether WORD of the :asks of a verb is secret."
  (plist-get (cddr (concione-verb-word word)) :secret))

(defun concione-verb-word-shape (word)
  "The shape of WORD of the :asks of a verb, in `rx', or nil if it has none."
  (plist-get (cddr (concione-verb-word word)) :shape))

(defun concione-verb-fits-p (shape text)
  "Whether TEXT, whole, has SHAPE, a form of `rx'; without SHAPE it has."
  (or (null shape)
      (string-match-p (rx-to-string `(seq bos ,shape eos) t) text)))

(defun concione-verb--unshapely (verb)
  "The first word of VERB whose shape is not a form of `rx', or nil.
It is the verb that is wrong, not who calls it."
  (seq-some (lambda (word)
              (let ((shape (concione-verb-word-shape word)))
                (and shape
                     (eq (car (sinopia-try (lambda () (rx-to-string shape t)))) 'err)
                     (car word))))
            (plist-get verb :asks)))

(defun concione-verb--misshapen (asks pairs)
  "The first of PAIRS whose value has not the shape its word has in ASKS.
It is (WORD VALUE SHAPE), or nil."
  (seq-some (pcase-lambda (`(,word . ,value))
              (let ((shape (concione-verb-word-shape (assq word asks))))
                (and (stringp value) (not (concione-verb-fits-p shape value))
                     (list word value shape))))
            pairs))

(defun concione-verb--pairs (verb arguments)
  "The pairs that ARGUMENTS, each WORD=VALUE, give to VERB: a result.
The reason of an err is `not-a-pair', `unknown-word' or `missing-word', with
the argument or the word, or `misshapen' with the word, its value and its
shape."
  (let* ((asked (seq-map #'car (seq-remove #'concione-verb-word-secret-p (plist-get verb :asks))))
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
          ((concione-verb--misshapen (plist-get verb :asks) pairs)
           (sinopia-err (cons 'misshapen (concione-verb--misshapen (plist-get verb :asks) pairs))))
          (t (sinopia-ok pairs)))))

(defun concione-verb--with-secret (verb pairs k)
  "The plan that goes on with K of PAIRS and, if VERB has a secret word, of it.
Its value is the standard input, as a secret; without it the call is wrong."
  (pcase (seq-find #'concione-verb-word-secret-p (plist-get verb :asks))
    ('nil (funcall k pairs))
    ((and `(,word . ,_) asked)
     (list (sinopia-effect-read
            sinopia-effect-stdin
            (lambda (read)
              (pcase read
                ((and `(ok ,text) (guard (not (concione-verb-fits-p (concione-verb-word-shape asked) text))))
                 ;; Its value is not said: it is a secret.
                 (concione-fail (format "%s: misshapen %s (on the standard input)" (plist-get verb :name) word)
                                2))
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
      (pcase-exhaustive (if (concione-verb--unshapely verb)
                            (list 'unshapely (concione-verb--unshapely verb))
                          (concione-verb--pairs verb arguments))
        (`(unshapely ,word)
         (concione-fail (format "[ERROR] %s: the shape of %s is not one of rx" (plist-get verb :name) word)))
        (`(err (misshapen ,word ,value ,shape))
         (concione-fail (format "%s: misshapen %s=%s, not %S" (plist-get verb :name) word value shape) 2))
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
