;;; concione-verb.el --- A verb that a repository offers  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; A repository that answers is one package of its flake, `object'; in it is `bin/verb', and a
;; verb is what it is asked first: `verb deploy env=staging'.  It is run there.  The interface of a
;; verb is a value, and it is born 1.0: what it asks and what it gives, each word with its type.
;;
;;   (:name "deploy" :interface "1.0" :autonomy write :doc "Bring the image to the cluster."
;;    :asks ((env environment :doc "where") (rev commit :doc "which commit")
;;           (access token :doc "the access to the cluster" :secret t))
;;    :gives image)
;;
;; :autonomy is `read' or `write'.  A word is (NAME TYPE :doc TEXT), the text
;; for who reads it, with :secret t if it is secret; the types are those of
;; `concione-type', the base ones or declared by the repository, and :gives is a type too.  The
;; verb is called with the words it asks, each as WORD=VALUE.  Its function gets each value of
;; its type: a string, a number, or (TAG ...) of a sum.  A word it does not ask, one that is
;; missing, or a value not of its type, is a wrong call: 2.  A word whose type is not known is
;; the verb that is wrong: 1.
;;
;; What comes out of a verb is in three places.  The standard output is the value it gives,
;; and nothing else: one line of Lisp, read back by who called it (`concione-give').  The
;; standard error is the story, for who watches: what its commands tell as they go (Sinopia
;; puts it there), and why it failed.  The code says how it ended: 0 it gave, 1 it failed, 2
;; the call is wrong; a verb that failed gives nothing.
;;
;; `describe' prints the interface instead, with :types, the declarations of the types it
;; uses; --dry-run is as for every plan, and --predict reads the plan as its prediction
;; (`sinopia-effect-predict'): it tells what it would do, and gives what it would give.
;;
;; A word may be secret, :secret t: its value is never among the arguments, it comes on the
;; standard input, and the function gets it as a secret (`sinopia-secret').  One a verb, and
;; of a type of strings.  A verb whose answer is a secret says :secret t: the string it gives
;; is taken by who calls it as a secret.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'sinopia-sum)
(require 'sinopia-codec)
(require 'sinopia-effect)
(require 'concione-type)
(require 'concione-self)
(require 'concione-turns)

(defun concione-get (key alist)
  "The value of the string KEY in ALIST, or nil if it is missing or empty."
  (let ((value (cdr (assoc key alist))))
    (and value (not (string-empty-p value)) value)))

(defun concione-why (reason)
  "Why a command did not answer, from REASON, on one line.
What it said on its standard error is not repeated: it is the story, and
who watches has seen it."
  (pcase reason
    (`(exit ,code . ,_) (format "it exits with %s" code))
    (_ (format "the command does not start: %S" reason))))

(defun concione-line (value)
  "VALUE as one line of Lisp, to be read back: a newline in a string is \\n."
  (let ((print-escape-newlines t)) (concat (prin1-to-string value) "\n")))

(defun concione-give (value)
  "The plan that gives VALUE: what a verb prints on its standard output.
A secret is given as its text, which who calls takes again as a secret."
  (concione-verb--end
   (list (sinopia-effect-out
          (concione-line (if (sinopia-secret-p value) (sinopia-secret-text value) value))))))

(defun concione-fail (text &optional code)
  "The plan that says TEXT on stderr and exits with CODE, or with 1."
  (concione-verb--end
   (list (sinopia-effect-say (concat text "\n")) (sinopia-effect-exit (or code 1)))))

(defun concione-verb--end (plan)
  "PLAN, that ends a verb: in `concione-steps' the verb ends here."
  (if (concione-turns-p) (concione-turns-end (list 'plan plan)) plan))

;;;; The vocabulary of a verb
;;
;; What a script of verbs writes, and all it writes: these functions, `concione-verb-main',
;; and Emacs Lisp.  A plan is a list of steps: two plans are one with `append', a step and a
;; plan with `cons'.  Sinopia is below, and it is not named: a script that names it is held
;; to it (`concione-verb-check').
;;
;; In `concione-steps' a command gives its answer where it is called, and the verb composes as
;; Lisp does:
;;
;;   (concione-steps
;;    (lambda (pairs _input)
;;      (let ((rev (concione-ask `("git" "rev-parse" ,(alist-get 'ref pairs)))))
;;        (concione-ask `("git" "show" "--no-patch" "--format=%s" ,rev)))))
;;
;; One that fails ends the verb, which says which and why, and exits with 1; who wants to go on
;; catches the error (concione-command CODE OUT ERR WHAT), CODE nil if it did not start and
;; then ERR why.
;;
;; Outside it, as a plan, a command answers K, and if it fails ON-FAILURE has (CODE OUT ERR).
;; Either way the answer is its standard output, trimmed; its standard error is the story,
;; seen as it comes.

(defun concione-verb--argv-shown (argv)
  "ARGV, as it is said when it fails: its first words, not its secret."
  (sinopia-codec-show sinopia-argv
                      (seq-take (named-let words ((command argv))
                                  (pcase command
                                    (`(input ,_ ,inner) (words inner))
                                    (`(told ,_ ,inner) (words inner))
                                    (_ command)))
                                4)))

(defun concione-verb--answer (argv k on-failure)
  "What the answer to ARGV becomes: K of the text, ON-FAILURE, or a failure."
  (lambda (answer)
    (pcase answer
      (`(ok ,text) (funcall k (string-trim text)))
      ((and `(err ,reason) (guard on-failure))
       (pcase reason
         (`(exit ,code ,out ,err . ,_) (funcall on-failure code out err))
         (_ (funcall on-failure nil "" (concione-why reason)))))
      (`(err ,reason)
       (concione-fail (format "%s: %s" (concione-verb--argv-shown argv) (concione-why reason)))))))

(define-error 'concione-command "A command failed")

(defun concione-verb--value (what plan)
  "The value of PLAN, a function of K and ON-FAILURE, in `concione-steps'.
WHAT is the command, or the file, that is said if it fails."
  (unless (concione-turns-p)
    (error "%s: without what follows it is called in `concione-steps'" (concione-verb--shown what)))
  (pcase (concione-turns-do
          (lambda (k)
            (funcall plan
                     (lambda (value) (funcall k (list 'ok value)))
                     (lambda (code out why) (funcall k (list 'err code out why))))))
    (`(ok ,value) value)
    (`(err . ,why) (signal 'concione-command (append why (list what))))))

(defun concione-verb--shown (what)
  "WHAT, a command or a file, as it is said when it fails."
  (if (stringp what) what (concione-verb--argv-shown what)))

(defun concione-verb--plan (plan)
  "PLAN, that gives no value: in `concione-steps' it is done here."
  (if (concione-turns-p) (concione-turns-do (lambda (k) (append plan (funcall k nil)))) plan))

(defun concione-verb--step (what effect answer k on-failure)
  "EFFECT of WHAT, whose ANSWER is a function of K and ON-FAILURE.
Without K it is its value, in `concione-steps'.  There what follows is what is
written after: a K would be a plan that nobody does."
  (cond ((not k) (concione-verb--value what (lambda (k on-failure) (list (funcall effect what (funcall answer k on-failure))))))
        ((concione-turns-p) (error "%s: in `concione-steps' what follows is not told" (concione-verb--shown what)))
        (t (list (funcall effect what (funcall answer k on-failure))))))

(defun concione-steps (function)
  "The function of a verb that gives what FUNCTION gives, its steps done.
FUNCTION takes the pairs and the input, as that of any verb: see the vocabulary
above."
  (lambda (pairs input)
    (concione-turns (lambda () (funcall function pairs input))
                    (lambda (end)
                      (pcase-exhaustive end
                        (`(done ,value) (concione-give value))
                        (`(plan ,plan) plan)
                        (`(error (concione-command ,code ,_ ,why ,what))
                         (concione-fail (format "%s: %s" (concione-verb--shown what)
                                                (if code (concione-why (list 'exit code)) why))))
                        (`(error ,why) (signal (car why) (cdr why))))))))

(defun concione-say (text)
  "The plan that tells TEXT, a line of the story, on the standard error."
  (concione-verb--plan (list (sinopia-effect-say (if (string-suffix-p "\n" text) text (concat text "\n"))))))

(defun concione-ask (argv &optional k on-failure)
  "Ask ARGV, a command that only reads: its answer, or the plan that gives it to K.
See the vocabulary above for K and ON-FAILURE."
  (concione-verb--step argv #'sinopia-effect-ask (apply-partially #'concione-verb--answer argv) k on-failure))

(defun concione-live (argv &optional k on-failure)
  "Run ARGV, a command that changes the world, as `concione-ask' does with K.
What ARGV prints is the story, as it comes.  Dry it is said and not run;
predicted, the answer is empty.  ON-FAILURE is as for `concione-ask'."
  (concione-verb--step argv #'sinopia-effect-live (apply-partially #'concione-verb--answer argv) k on-failure))

(defun concione-read (path &optional k on-failure)
  "Read the file PATH: its text, whole, or the plan that gives it to K.
If it cannot, ON-FAILURE has (nil \"\" WHY); without it the verb fails."
  (concione-verb--step
   path #'sinopia-effect-read
   (lambda (k on-failure)
     (lambda (answer)
       (pcase answer
         (`(ok ,text) (funcall k text))
         (`(err ,reason)
          (if on-failure
              (funcall on-failure nil "" (format "%S" reason))
            (concione-fail (format "%s: cannot be read: %S" path reason)))))))
   k on-failure))

(defun concione-write (path text)
  "The plan that writes TEXT in the file PATH.  Dry it is said and not written."
  (concione-verb--plan (list (sinopia-effect-write path text))))

(defun concione-input (secret argv)
  "The command ARGV with SECRET on its standard input, for `concione-ask'."
  (sinopia-effect-input secret argv))

(defun concione-told (streams command)
  "COMMAND, of which STREAMS, some of out and err, are the story as they come.
A command that does not say tells its error; `concione-live' its output too.
nil is a command that tells nothing while it goes well; (out err) a reading
that who watches sees as it goes, as long tests.  A command that fails tells
its error however it said.  For `concione-ask' and the others."
  (sinopia-effect-told streams command))

(defun concione-name (value)
  "The name of VALUE, a value of a sum with no fields, as text: (dev) is \"dev\".
What a word of that type was on the command line."
  (pcase value
    (`(,(and constructor (pred symbolp))) (symbol-name constructor))
    (_ (signal 'wrong-type-argument (list 'concione-name value)))))

(defun concione-env (name input)
  "The value of the environment variable NAME in INPUT, nil if missing or empty.
INPUT is the second argument of the function of a verb."
  (concione-get name (sinopia-script-input-env input)))

(defconst concione-verb-vocabulary
  '((concione-verb-main 1 . 2) (concione-give 1 . 1) (concione-fail 1 . 2) (concione-say 1 . 1)
    (concione-steps 1 . 1) (concione-ask 1 . 3) (concione-live 1 . 3) (concione-read 1 . 3)
    (concione-write 2 . 2) (concione-input 2 . 2) (concione-told 2 . 2) (concione-name 1 . 1)
    (concione-env 2 . 2) (concione-get 2 . 2) (concione-self 1 . 1)
    (concione-why 1 . 1) (concione-verb-try 3 . 6) (concione-verb-files 3 . 6)
    (concione-verb-load 1 . 1))
  "The functions a script of verbs may call, with their arity: interface 1.0.
They do not change within 1.x: a test holds them.")

(defun concione-verb-check (file)
  "The symbols of Sinopia that the script of verbs FILE names, or nil.
A script keeps to `concione-verb-vocabulary' and Emacs Lisp, so that what is
below it may change."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((found nil))
      (condition-case nil
          (while t
            (named-let walk ((form (read (current-buffer))))
              (cond ((and (symbolp form) (string-prefix-p "sinopia-" (symbol-name form)))
                     (cl-pushnew form found))
                    ((consp form) (walk (car form)) (walk (cdr form)))
                    ((vectorp form) (seq-do (lambda (element) (walk element)) form)))))
        (end-of-file nil))
      (nreverse found))))

(defun concione-verb-check-batch ()
  "Check the scripts of verbs on the command line: exit 1 if one names Sinopia.
emacs --batch -l concione-verb -f concione-verb-check-batch FILE..."
  (let ((wrong (seq-keep (lambda (file)
                           (let ((names (concione-verb-check file)))
                             (and names (format "%s: names %s" file (mapconcat #'symbol-name names " ")))))
                         command-line-args-left)))
    (setq command-line-args-left nil)
    (princ (if wrong (mapconcat #'identity wrong "\n") "the verbs keep to the vocabulary"))
    (terpri)
    (kill-emacs (if wrong 1 0))))

(defun concione-verb-word-type (word)
  "The type of WORD of the :asks of a verb."
  (nth 1 word))

(defun concione-verb-word-secret-p (word)
  "Whether WORD of the :asks of a verb is secret."
  (plist-get (cddr word) :secret))

(defun concione-verb--word-wrong (word)
  "Why WORD is not one of the :asks of a verb, or nil if it is.
A word is (NAME TYPE . PROPERTIES): :doc, a text that says it, and :secret."
  (pcase word
    ((and `(,(pred symbolp) ,(pred symbolp) . ,properties)
          (guard (and (plistp properties)
                      (seq-every-p (lambda (key) (memq key '(:doc :secret)))
                                   (seq-map #'car (seq-split properties 2)))
                      (or (null (plist-member properties :doc))
                          (stringp (plist-get properties :doc))))))
     nil)
    (_ (format "%S is not a word: (NAME TYPE :doc TEXT), and :secret t if it is" word))))

(defun concione-verb--wrong (verb types)
  "Why VERB, with the declarations TYPES, is not a verb, or nil if it is.
Its words have the form of a word, and types that are known; what it gives, if
it says, is a type that is known; a secret word is of a type of strings."
  (let ((words (plist-get verb :asks))
        (gives (plist-get verb :gives)))
    (or (seq-some #'concione-verb--word-wrong words)
        (and gives (not (symbolp gives)) (format ":gives %S is not a type" gives))
        (concione-type-wrong (append (seq-map #'cadr words) (and gives (list gives))) types)
        (seq-some (lambda (word)
                    (and (plist-get (cddr word) :secret)
                         (not (eq (cadr word) 'string))
                         (not (eq (nth 1 (assq (cadr word) types)) :string))
                         (format "the secret %s is not of a type of strings" (car word))))
                  words))))

(defun concione-verb--typed (verb types pairs)
  "PAIRS, of WORD and text, as the words of VERB say with TYPES: a result.
Each value is of the type of its word; the reason of an err is (not-of-type
WORD TEXT TYPE)."
  (named-let next ((pairs pairs) (typed nil))
    (pcase pairs
      ('nil (sinopia-ok (reverse typed)))
      (`((,word . ,text) . ,rest)
       (let ((type (concione-verb-word-type (assq word (plist-get verb :asks)))))
         (pcase (concione-type-read type types text)
           (`(ok ,value) (next rest (cons (cons word value) typed)))
           (_ (sinopia-err (list 'not-of-type word text type)))))))))

(defun concione-verb-call-wrong (verb pairs)
  "Why PAIRS, of word and text or secret, are not a call of VERB: a reason, or nil.
VERB is what it says of itself, with its :types.  It is asked before the verb is
started, of what the verb checks again when it is.  A value that is not known
yet is `later', and fits.  The reason is (missing-word
WORD), (unknown-word WORD) or (not-of-type WORD TEXT TYPE).  A VERB that says no
:asks, or says them in a way not known here, is left to answer for itself."
  (let ((types (plist-get verb :types))
        (asks (plist-get verb :asks)))
    (unless (or (not (plist-member verb :asks)) (concione-verb--wrong verb types))
      (let* ((later (lambda (pair) (eq (cdr pair) 'later)))
             (fits (lambda (word pair)
                     (and (eq (car word) (car pair))
                          (or (funcall later pair)
                              (eq (and (concione-verb-word-secret-p word) t)
                              (and (sinopia-secret-p (cdr pair)) t))))))
             (unknown (seq-find (lambda (pair) (not (assq (car pair) asks))) pairs))
             (missing (seq-find (lambda (word) (not (seq-some (lambda (pair) (funcall fits word pair)) pairs)))
                                asks)))
        (cond (unknown (list 'unknown-word (car unknown)))
              (missing (list 'missing-word (car missing)))
              (t (pcase (concione-verb--typed
                         verb types (seq-remove (lambda (pair) (or (funcall later pair) (sinopia-secret-p (cdr pair)))) pairs))
                   (`(err ,reason) reason))))))))

(defun concione-verb--pairs (verb arguments)
  "The pairs that ARGUMENTS, each WORD=VALUE, give to VERB: a result.
The reason of an err is `not-a-pair', `unknown-word' or `missing-word', with
the argument or the word."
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
          (t (sinopia-ok pairs)))))

(defun concione-verb--with-secret (verb types pairs k)
  "The plan that goes on with K of PAIRS and, if VERB has a secret word, of it.
Its value is the standard input, as a secret, of its type in TYPES; without it,
or not of its type, the call is wrong."
  (pcase (seq-find #'concione-verb-word-secret-p (plist-get verb :asks))
    ('nil (funcall k pairs))
    ((and `(,word . ,_) asked)
     (list (sinopia-effect-read
            sinopia-effect-stdin
            (lambda (read)
              (pcase read
                ((and `(ok ,text)
                      (guard (eq (car (concione-type-read (concione-verb-word-type asked) types text)) 'err)))
                 ;; Its value is not said: it is a secret.
                 (concione-fail (format "%s: %s is not %s (on the standard input)%s" (plist-get verb :name)
                                        word (concione-verb-word-type asked)
                                        (concione-type-shape (concione-verb-word-type asked) types))
                                2))
                ((and `(ok ,text) (guard (not (string-empty-p text))))
                 (funcall k (cons (cons word (sinopia-secret (symbol-name word) text)) pairs)))
                (_ (concione-fail (format "%s: missing-word %s (on the standard input)"
                                          (plist-get verb :name) word)
                                  2)))))))))

(defun concione-verb-describe (verb types)
  "What VERB says of itself: its interface, and the types of TYPES it uses."
  (let ((used (concione-type-used (append (seq-map #'concione-verb-word-type (plist-get verb :asks))
                                          (and (symbolp (plist-get verb :gives)) (list (plist-get verb :gives))))
                                  types)))
    (if used (append verb (list :types used)) verb)))

(defun concione-verb-plan (verb function input &optional types)
  "The plan of VERB for INPUT, with the declarations of TYPES.
FUNCTION takes the pairs, each value of the type of its word, and INPUT, and
gives the plan.  A verb of `read' is held to reading."
  (let* ((argv (sinopia-script-input-argv input))
         (dry (member "--dry-run" argv))
         (predict (member "--predict" argv))
         (arguments (remove "--predict" (remove "--dry-run" argv))))
    (cond
     ((equal arguments '("describe"))
      (list (sinopia-effect-out (concione-line (concione-verb-describe verb types)))))
     ((concione-verb--wrong verb types)
      (concione-fail (format "%s: %s" (plist-get verb :name) (concione-verb--wrong verb types))))
     (t
      (pcase-exhaustive (pcase (concione-verb--pairs verb arguments)
                          (`(ok ,pairs) (concione-verb--typed verb types pairs))
                          (wrong wrong))
        (`(err (not-of-type ,word ,text ,type))
         (concione-fail (format "%s: %s=%s is not %s%s" (plist-get verb :name) word text type
                                (concione-type-shape type types))
                        2))
        (`(err (,why ,what))
         (concione-fail (format "%s: %s %s (asks: %s)" (plist-get verb :name) why what
                                (mapconcat (lambda (word) (symbol-name (car word)))
                                           (plist-get verb :asks) " "))
                        2))
        (`(ok ,pairs)
         (concione-verb--with-secret
          verb types pairs
          (lambda (pairs)
            (let* ((plan (funcall function pairs input))
                   (plan (if (eq (plist-get verb :autonomy) 'read)
                             (sinopia-effect-reading plan)
                           plan)))
              (cond (dry (sinopia-effect-dry plan))
                    (predict (sinopia-effect-predict plan))
                    (t plan)))))))))))

(defun concione-verb-answer (verbs types input)
  "The plan of a repository whose verbs are VERBS, for INPUT.
The first argument of INPUT names the verb, and the rest is its call: see
`concione-verb-plan'.  With `describe' alone, the repository says every verb
it has, a line each, as each says of itself: what it is at this commit.  A
name that is of no verb here is a wrong call."
  (pcase (sinopia-script-input-argv input)
    ('("describe")
     (seq-map (lambda (verb)
                (sinopia-effect-out (concione-line (concione-verb-describe (car verb) types))))
              verbs))
    (`(,name . ,call)
     (pcase (seq-find (lambda (verb) (equal (plist-get (car verb) :name) name)) verbs)
       (`(,verb . ,function)
        (concione-verb-plan verb function
                            (sinopia-script-input :argv call
                                                  :cwd (sinopia-script-input-cwd input)
                                                  :env (sinopia-script-input-env input))
                            types))
       (_ (concione-fail (format "%s: no verb of that name here; there are: %s" name
                                 (mapconcat (lambda (verb) (plist-get (car verb) :name)) verbs " "))
                         2))))
    (_ (concione-fail "no verb is named: the first argument is a verb, or describe" 2))))

(defun concione-verb-main (verbs &optional types)
  "The last line of a script of VERBS: it does the one its first argument names.
VERBS is an alist from the interface of each verb to its function, and TYPES
the declarations of the types of their words: see `concione-verb-answer'."
  (sinopia-script-main (lambda (input) (concione-verb-answer verbs types input))))


(defun concione-verb-try (verb function argv &optional world env types)
  "What VERB, done by FUNCTION, gives when called with ARGV: (OUT ERR CODE).
Nothing is run: WORLD answers, (:commands ((ARGV . ANSWER) ...) :files ((PATH
. TEXT) ...) :stdin TEXT), each ANSWER (ok TEXT) or (err (exit CODE OUT ERR)),
and :stdin what the standard input holds, a secret word.  ENV is the
environment, an alist of strings; TYPES as for `concione-verb-plan'.  For the
tests of a script of verbs."
  (seq-take (concione-verb--denote verb function argv world env types) 3))

(defun concione-verb-files (verb function argv &optional world env types)
  "The files of WORLD after VERB, done by FUNCTION, with ARGV: ((PATH . TEXT) ...).
As `concione-verb-try', for a verb that writes."
  (seq-remove (lambda (file) (equal (car file) sinopia-effect-stdin))
              (nth 3 (concione-verb--denote verb function argv world env types))))

(defun concione-verb--denote (verb function argv world env types)
  "What Sinopia makes of the plan of VERB in WORLD: see `concione-verb-try'."
  (let ((stdin (plist-get world :stdin)))
    (sinopia-effect-denote
     (concione-verb-plan verb function (sinopia-script-input :argv argv :env env) types)
     (list :commands (plist-get world :commands)
           :files (if stdin
                      (cons (cons sinopia-effect-stdin stdin) (plist-get world :files))
                    (plist-get world :files))))))

(defun concione-verb-load (file)
  "Load the script of verbs FILE for its tests, without running it."
  (sinopia-script-load file))
(provide 'concione-verb)
;;; concione-verb.el ends here
