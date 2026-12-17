;;; concione.el --- Messages to repositories that answer for themselves  -*- lexical-binding: t; -*-

;; Version: 1.0.0
;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))
;; Keywords: tools, processes
;; URL: https://github.com/avit-io/concione

;;; Commentary:
;; The gateway.  It knows no repository and no procedure: it is given a catalog, which says
;; the objects and where their flake is, and a file of functions, which says how their
;; verbs are bound.  Who gives them makes it theirs (see the flake: `lib.concione').
;;
;; A message is read, never evaluated by Emacs:
;;   (OBJECT/VERB :at REF :WORD VALUE...)   handed over to the flake of OBJECT at REF
;;   (FUNCTION :WORD VALUE...)              a function of that file
;;   (let* ((NAME VALUE)...) MESSAGE)       a message with names
;;   (catalog)                              what there is
;;   (verbs OBJECT :at REF)                 the verbs of OBJECT at REF, and what each says of itself
;;   (check OBJECT :at REF)                 whether the functions call the verbs OBJECT has at REF
;; A VALUE is a text, a name of let*, (pin OBJECT BRANCH), or a message: its answer.  The
;; functions are written in the same language, and in Emacs Lisp: see `concione-lang'.
;; REF is a branch, a tag or a commit, and it is always said: no branch is taken for granted.
;;
;; What comes out is as for a verb.  The standard output is values only, a line of Lisp each,
;; to be read back: a step for each message, and last the value of the function.
;;   (step (shop/version :env "staging") (at "0123…") (answered "1.0.7-staging.abcdef"))
;;   (done "registry/shop:1.0")
;; The standard error is the story, for who watches: what the verbs tell as they go, and why a
;; call failed.  The code says how it ended: 0 done, 1 failed, 2 the message of the caller is
;; wrong and nothing was done, 3 dry and it could not see further.
;;
;; A verb answers with one value on its standard output, of the type it says it gives
;; (:gives), and a function has that value.  Dry, a verb that reads is asked dry, and one
;; that writes is read as its prediction, with --predict: what it would give, (predicted ...).
;; An object that a prediction has changed is not asked again, since what it would answer is
;; not known: the step is (unpredictable), and the dry run ends there, with 3.
;;
;; The word :at is not of the object but of the call: the commit, the branch or the tag at
;; which the object is asked.  It is always said.  A branch or a tag is
;; first made a commit, and the verb is described and called at that one: what it says of
;; itself is what runs, whatever is pushed meanwhile.  What a commit said of itself is not
;; asked again in the call.  The gateway speaks to verbs of interface 1.x, whose autonomy is
;; `read' or `write'.  A secret goes on the standard input of the verb, never among its words:
;; one a message.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'cl-lib)
(require 'sinopia-sum)
(require 'sinopia-codec)
(require 'sinopia-effect)
(require 'sinopia-steps)

(require 'concione-verb)
(require 'concione-tree)
(require 'concione-lang)

(defconst concione-options
  '((dry-run flag "do every reading for real, an access too; say what would change instead")
    (yes flag "let every step change the world, without asking")
    (confirm flag "ask at the terminal before each step that would change the world")
    (story flag "show here what commands tell, as it comes, and keep no file of it")
    (help flag "say how concione is called, with examples"))
  "The options of a call: they hold for every message.")

(defun concione--usage ()
  "How concione is called: what --help says, and what a wrong call is told.
The examples are of a shop that is in no catalog: what there is, (catalog) says."
  (concat
   "usage: concione [--dry-run | --yes | --confirm] [--story] 'MESSAGE'\n"
   "       concione [--dry-run | --yes | --confirm] [--story] < a file of messages\n"
   "\n"
   "A message calls a verb of an object, with its words by name.  To find them, in order:\n"
   "  concione '(catalog)'                      the objects, and the functions with their words\n"
   "  concione '(verbs shop :at \"main\")'        the verbs of the object shop, and the words each asks\n"
   "  concione '(check shop :at \"main\")'        whether the functions call them rightly\n"
   "  concione '(shop/version :at \"main\" :env \"prod\")'\n"
   "                                            the verb version of shop, with its word env\n"
   "\n"
   ":at is a branch, a tag or a commit of the object: a verb always asks it, a function does not.\n"
   "A value is a text, \"prod\", or another message, whose answer goes in its place:\n"
   "  concione --dry-run '(shop/build :at \"main\" :version (shop/version :at \"main\" :env \"prod\"))'\n"
   "let* gives a name to what is used twice; pin is the commit at which a branch is now:\n"
   "  concione --dry-run '(let* ((at (pin shop \"main\")))\n"
   "                        (shop/build :at at :version (shop/version :at at :env \"prod\")))'\n"
   "A function is called in the same way, as (catalog) says it:\n"
   "  concione --dry-run '(ship :service \"shop\" :env \"prod\")'\n"
   "\n"
   "Without --yes or --confirm nothing changes the world: a call that would is stopped first.\n"
   "The answers are on the standard output, a line of Lisp each; the standard error is the tree of\n"
   "the call, and what its commands told is in the file that story: says.\n"
   "It ends with 0, done; 1, failed; 2, the message is wrong; 3, dry and it could not see further.\n"
   (mapconcat (pcase-lambda (`(,name ,_ ,doc)) (format "  --%-10s%s" name doc))
              (seq-remove (lambda (option) (eq (car option) 'help)) concione-options)
              "\n")))

(defun concione-story (input)
  "The file to which what the commands of the call of INPUT tell goes, or nil.
Nil with --story, or a call that does not parse: then it is on the standard
error.  Else a new file of the call, under $XDG_CACHE_HOME/concione/calls, or
~/.cache/concione/calls, named by when the call began; see
`sinopia-script-main'.  What is seen of the call is its tree."
  (let* ((env (sinopia-script-input-env input))
         (home (alist-get "HOME" env nil nil #'equal))
         (cache (or (alist-get "XDG_CACHE_HOME" env nil nil #'equal)
                    (and home (expand-file-name ".cache" home)))))
    (pcase (sinopia-try (lambda () (sinopia-flags-parse concione-options
                                                        (sinopia-script-input-argv input))))
      ((and `(ok (,options ,_)) (guard (and cache (not (alist-get 'story options)))))
       (expand-file-name
        (format "concione/calls/%s-%d.log" (format-time-string "%Y-%m-%dT%H-%M-%S") (emacs-pid))
        cache)))))

(defun concione--called (function)
  "The message that calls FUNCTION, (NAME ARGS DOC), with TEXT for each value."
  (format "(%s)" (string-join (cons (symbol-name (car function))
                                    (seq-map (lambda (word) (format ":%s \"TEXT\"" word))
                                             (car (concione-lang-args (nth 1 function)))))
                              " ")))

(defun concione--written (name pairs)
  "The message that calls NAME, a symbol, with PAIRS: (NAME :WORD VALUE...)."
  (cons name (seq-mapcat (pcase-lambda (`(,word . ,value)) (list (intern (format ":%s" word)) value)) pairs)))

(defun concione--pairs-wrong (pairs)
  "Why PAIRS, an alist from each word to its value, cannot be sent, or nil.
A value is a text, or one secret at most."
  (cond
   ((seq-find (lambda (pair) (null (cdr pair))) pairs)
    (format ":%s has no value" (car (seq-find (lambda (pair) (null (cdr pair))) pairs))))
   ((> (seq-count #'sinopia-secret-p (seq-map #'cdr pairs)) 1) "two secrets: one at most")))

(defun concione-messages (text)
  "The messages that TEXT holds, in their order, as a result.
They are read and never evaluated.  After the last one only blanks and
comments may follow: what does not read gives (err REST), with the text from
where the reading stopped."
  (named-let next ((start 0) (messages nil))
    (if (string-match-p "\\`\\(?:[ \t\n]\\|;[^\n]*\\(?:\n\\|\\'\\)\\)*\\'" (substring text start))
        (sinopia-ok (reverse messages))
      (pcase (sinopia-try (lambda () (read-from-string text start)))
        (`(ok (,message . ,end)) (next end (cons message messages)))
        (_ (sinopia-err (substring text start)))))))

;;;; Objects

(defun concione--answer (who k &optional direct)
  "A continuation for the result of a command of WHO: K of what it printed.
One that fails has told why in its story, which may be in a file.  The call
says it, as WHO: exit CODE: the last line of its error, with the two before
above it: the last line of a verb is its own, and why is in what its command
said.  It ends with 2 if the command says the message is wrong and the
message is the caller's own (DIRECT), else with 1."
  (lambda (result)
    (pcase-exhaustive result
      (`(ok ,text) (funcall k text))
      (`(err (exit ,code ,_ ,error))
       (list (sinopia-effect-say
              (pcase-let ((`(,last . ,before) (take 3 (reverse (split-string error "\n" t "[ \t]+")))))
                (format "%s%s: exit %s%s\n" (mapconcat (lambda (line) (format "  %s\n" line)) (reverse before) "")
                        who code (if last (concat ": " last) ""))))
             (sinopia-effect-exit (if (and direct (eql code 2)) 2 1))))
      (`(err ,reason) (concione-fail (format "nix: %s" (concione-why reason)))))))

(defun concione--go-on (after k value)
  "The plan of K of VALUE, the steps that follow AFTER.
K is the rest of a function, which runs when the answer comes, after the
first message: an error in it ends the call with 1, and says after what."
  (pcase (sinopia-try (lambda () (funcall k value)))
    (`(ok ,plan) plan)
    (`(err ,condition)
     (concione-fail (format "after %s: %s" after (error-message-string condition))))))

(defun concione--then (context message how value k &optional rev)
  "The plan that says the step of MESSAGE, and then K of VALUE.
HOW is answered or predicted; REV, if there is one, the commit of the object
that answered.  The step is a value, on the standard output, and a leaf of the
tree of CONTEXT, on the standard error."
  (append (list (sinopia-effect-out (concione-line `(step ,message ,@(and rev `((at ,rev))) (,how ,value))))
                (sinopia-effect-say (concione-tree-leaf (plist-get context :tree) message rev how value)))
          (concione--go-on (car message) k value)))

(defun concione--value (text)
  "The one value that TEXT, what a verb printed, holds, as a result."
  (pcase (sinopia-try (lambda () (read-from-string text)))
    ((and `(ok (,value . ,end)) (guard (string-blank-p (substring text end))))
     (sinopia-ok value))
    (_ (sinopia-err 'not-one-value))))

(defun concione--answered (context message rev how interface text k)
  "The plan that says the step of MESSAGE to the object at REV, then K.
HOW is answered or predicted.
TEXT is what the verb printed: one value, of the type INTERFACE gives, or of
any if it gives none; with :secret t a string, which K has as a secret.  A
verb that has not given that has not answered, and the call ends with 1."
  (let ((gives (plist-get interface :gives))
        (name (car message)))
    (pcase (pcase (concione--value text)
             (`(ok ,value)
              (cond ((plist-get interface :secret)
                     (if (stringp value) (sinopia-ok (sinopia-secret (symbol-name name) value))
                       (sinopia-err 'not-a-string)))
                    ((and gives (symbolp gives))
                     (concione-type-value gives (plist-get interface :types) value))
                    (t (sinopia-ok value))))
             (wrong wrong))
      (`(ok ,value) (concione--then context message how value k rev))
      ;; What it printed is not said: it may be a secret.
      (_ (concione-fail (format "%s: did not give one value%s"
                                name (if (and gives (symbolp gives)) (format " of %s" gives) "")))))))

(defun concione--interface (text)
  "The interface that TEXT holds, as a verb gives it to `describe'.
A plist, or nil."
  (pcase (sinopia-try (lambda () (car (read-from-string text))))
    (`(ok ,(and interface (pred plistp))) interface)))

(defun concione--interface-wrong (interface)
  "Why INTERFACE is not one this gateway speaks to, or nil if it is.
It speaks to interfaces 1.x, whose autonomy is `read' or `write'."
  (let ((version (plist-get interface :interface))
        (autonomy (plist-get interface :autonomy)))
    (cond ((not interface) "is not a verb that the repository has at that commit")
          ((not (and (stringp version) (string-match-p "\\`1\\(?:\\.\\|\\'\\)" version)))
           (format "speaks interface %S, and this gateway 1" version))
          ((not (memq autonomy '(read write)))
           (format "says autonomy %S: read or write" autonomy)))))

(defconst concione--rev "\\`[0-9a-f]\\{40\\}\\'"
  "A whole commit.")

(defun concione--at-url (url at)
  "The address of the flake at URL at AT: a commit, a branch or a tag, or nil.
URL may have its own query, as ?dir=: AT is added to it."
  (if (null at)
      url
    (concat url (if (string-search "?" url) "&" "?")
            (if (string-match-p concione--rev at) "rev=" "ref=")
            at)))

(defun concione--built-argv (url rev)
  "The command that builds the flake at URL at the commit REV, and says where.
A repository that answers is one package of its flake, `object': Nix is asked
of it once for a commit, and then it is spoken to where it is built.  REV is
whole, so nothing is refreshed: what is at a commit does not change, and built
once it is not built again."
  `("nix" "build" "--no-link" "--print-out-paths" ,(concat (concione--at-url url rev) "#object")))

(defun concione--argv (built verb words)
  "The command that asks VERB, with WORDS, of the repository built at BUILT.
It is its `bin/verb', and the verb is what it is asked first.  Nix is not
asked again: BUILT is where it put the repository at its commit."
  `(,(concat built "/bin/verb") ,verb ,@words))

(defun concione--said-path (built)
  "The file where the repository built at BUILT says what it is.
Every verb, a line each: it was written as the repository was built, closed
off from the world."
  (concat built "/share/concione/verbs"))

(defun concione--interfaces (text)
  "The interfaces that TEXT holds, a line each, as a repository says them.
An alist from the name of each verb to what it says of itself, sorted by name;
or nil if a line of TEXT is not an interface with a name."
  (pcase (sinopia-try
          (lambda ()
            (seq-map (lambda (line)
                       (let ((interface (concione--interface line)))
                         (if (stringp (plist-get interface :name))
                             (cons (plist-get interface :name) interface)
                           (error "Not an interface: %s" line))))
                     (split-string text "\n" t))))
    (`(ok ,interfaces) (seq-sort-by #'car #'string< interfaces))))

(defun concione--quiet (argv)
  "ARGV, a command of the gateway, that tells nothing while it goes well.
What the gateway does to reach a verb, fetching and evaluating, is not a step
of the function: the story has the steps.  If it fails, it tells why."
  (sinopia-effect-told nil argv))

(defun concione--last-line (error)
  "The last line that ERROR, what a command said on its error, has, or nil."
  (car (last (split-string error "\n" t "[ \t]+"))))

(defun concione--no-object-p (result)
  "Whether RESULT, of the building of a flake, says that it has no `object'."
  (pcase result
    (`(err (exit ,_ ,_ ,error))
     (string-match-p "does not provide attribute .*\\bobject\\b" error))))

(defun concione--commit (object url at code k)
  "The plan that goes on with K of the commit at which AT of OBJECT is now.
URL is the address of its flake, AT a commit, a branch or a tag.  A whole
commit is itself, and nothing is asked.  If AT is not asked, the flake is
asked as it is, with no AT, of the same tool with the same access: if it
answers, AT is not there, and the call ends with CODE; if not, OBJECT cannot
be reached, and the call ends with 1."
  (if (and at (string-match-p concione--rev at))
      (funcall k at)
    ;; --refresh: a branch is asked as it is now, not as nix last saw it.
    (let ((metadata (lambda (at) (concione--quiet `("nix" "flake" "metadata" "--refresh" "--json"
                                                     ,(concione--at-url url at))))))
      (list (sinopia-effect-ask
             (funcall metadata at)
             (lambda (result)
               (pcase result
                 (`(err (exit ,_ ,_ ,error))
                  (list (sinopia-effect-ask
                         (funcall metadata nil)
                         (lambda (again)
                           (if (eq (car again) 'ok)
                               (concione-fail (format "%s: no branch or tag %s" object at) code)
                             (concione-fail (format "%s: cannot be reached%s" object
                                                    (pcase (concione--last-line error)
                                                      ('nil "")
                                                      (line (concat ": " line))))))))))
                 (_ (funcall
                     (concione--answer
                      (format "%s at %s" object at)
                      (lambda (json)
                        (pcase (sinopia-try (lambda () (alist-get 'rev (alist-get 'locked (json-parse-string
                                                                                           json :object-type 'alist)))))
                          (`(ok ,(and rev (pred stringp))) (funcall k rev))
                          (_ (concione-fail (format "%s: does not say the commit of %s" object at))))))
                     result)))))))))

(defun concione--answer-built (who rev k)
  "A continuation for the result of the building of the flake of WHO at REV.
On ok, K of what it printed.  A flake with no `object' is of a repository
that was not brought to this gateway, or not yet at that commit: it is said."
  (let ((answer (concione--answer who k)))
    (lambda (result)
      (if (concione--no-object-p result)
          (concione-fail (format "%s: does not answer this gateway at %s: its flake has no package `object', as lib.object makes"
                                 who (substring rev 0 7)))
        (funcall answer result)))))

(defun concione--said (context who url rev k)
  "The plan that goes on with K of the flake at URL at REV, built.
K takes where it is built, and what it says of itself: an alist from the name
of each of its verbs to its interface.  Nix builds it once for a commit; what
it said once in the call of CONTEXT is not asked again.  WHO is said if it
cannot be asked."
  (let* ((described (plist-get context :described))
         (key (list url rev))
         (known (assoc key (car described))))
    (if known
        (funcall k (cadr known) (cddr known))
      (list (sinopia-effect-ask
             (concione--quiet (concione--built-argv url rev))
             (concione--answer-built
              who rev
              (lambda (out)
                (let ((built (car (split-string out "\n" t "[ \t]+"))))
                  (if (not (and built (file-name-absolute-p built)))
                      (concione-fail (format "%s: nix does not say where it is built" who))
                    (list (sinopia-effect-read
                           (concione--said-path built)
                           (lambda (read)
                             (pcase (pcase read (`(ok ,text) (list 'ok text (concione--interfaces text))))
                               ((or `(ok ,_ ,(and said (pred identity)))
                                    (and `(ok ,(pred string-blank-p) nil) (let said nil)))
                                ;; ponytail: filled as the plan is done, as :predicted.
                                (when described
                                  (setcar described (cons (cons key (cons built said)) (car described))))
                                (funcall k built said))
                               (_ (concione-fail (format "%s: does not say its verbs" who))))))))))))))))

(defun concione--describe (context url rev verb k)
  "The plan that goes on with K of VERB of the flake at URL at REV.
K takes what VERB says of itself, nil if the repository has no verb of that
name, and where the repository is built."
  (concione--said context verb url rev
                  (lambda (built said) (funcall k (cdr (assoc verb said)) built))))

(defun concione--reason (name reason types)
  "REASON, as `concione-verb-call-wrong' gives it of the verb NAME, said.
TYPES are those of the verb."
  (pcase-exhaustive reason
    (`(missing-word ,word) (format "%s: %s is missing" name word))
    (`(unknown-word ,word) (format "%s: it does not ask %s" name word))
    (`(not-of-type ,word ,text ,type)
     (format "%s: %s=%s is not %s%s" name word text type (concione-type-shape type types)))))

(defun concione--call-wrong (name at interface pairs)
  "Why PAIRS do not call the verb NAME, which says INTERFACE of itself, or nil.
It is said with every word the verb asks, and how the message at AT is written.
A value that is not known yet is `later'."
  (when-let* ((reason (and (not (concione--interface-wrong interface))
                           (concione-verb-call-wrong interface pairs))))
    (let* ((asks (plist-get interface :asks))
           (secret (seq-find #'concione-verb-word-secret-p asks))
           (texts (remq secret asks)))
      (string-join
       (append
        (list (concat (concione--reason name reason (plist-get interface :types)) ": it was not started"))
        (seq-map (lambda (word)
                   (format "  %s, %s%s" (car word) (if (eq word secret) "a secret" (concione-verb-word-type word))
                           (pcase (plist-get (cddr word) :doc) ('nil "") (doc (concat ": " doc)))))
                 asks)
        (list (format "  as %S" (concione--written
                                (intern name)
                                `((at . ,at)
                                  ,@(seq-map (lambda (word)
                                               (let ((given (alist-get (car word) pairs)))
                                                 (cons (car word) (if (stringp given) given "TEXT"))))
                                             texts)))))
        (and secret (list (format "  and :%s, the answer of the verb that gives it, as a login" (car secret)))))
       "\n"))))

(defun concione--deliver (context object message rev call interface k)
  "The plan that hands MESSAGE to the verb of OBJECT at the commit REV; then K.
INTERFACE is what the verb says of itself.
CALL makes the command, of the words to add to those of MESSAGE.  CONTEXT says
whether it is dry, whether the message is the caller's own, and the objects a
prediction has changed.  Every verb is asked, never run live: what it gives is
on its standard output, and its story is told: see `concione-story'."
  (let ((name (car message))
        (direct (plist-get context :direct))
        (predicted (plist-get context :predicted)))
    (cond ((concione--interface-wrong interface)
           (concione-fail (format "%s: %s" name (concione--interface-wrong interface))))
          ;; Dry, after a prediction has changed the object, what it would answer is not known:
          ;; the dry run ends here, and says so with its code.
          ((and (eq (plist-get interface :autonomy) 'read) (member object (car predicted)))
           (list (sinopia-effect-out (concione-line `(step ,message (at ,rev) (unpredictable))))
                 (sinopia-effect-say (concione-tree-leaf (plist-get context :tree) message rev 'unpredictable nil))
                 (sinopia-effect-exit 3)))
          ;; Dry, a verb that reads is asked dry too: it does its readings as ever, and if it
          ;; is not what it says, it says what it would change instead of changing it.
          ((eq (plist-get interface :autonomy) 'read)
           (list (sinopia-effect-ask
                  (apply call (and (plist-get context :dry) '("--dry-run")))
                  (concione--answer name
                   (lambda (out) (concione--answered context message rev 'answered interface out k))
                   direct))))
          ((plist-get context :dry)
           (list (sinopia-effect-ask
                  (funcall call "--predict")
                  (concione--answer name
                   (lambda (out)
                     (setcar predicted (cons object (car predicted)))
                     (concione--answered context message rev 'predicted interface out k))
                   direct))))
          ((plist-get context :yes) (concione--run context message rev call interface direct k))
          ;; With --confirm the person at the terminal says yes to each change, as it comes.
          ((plist-get context :confirm)
           (list (sinopia-effect-prompt
                  (format "%S at %s: change the world? [y/N] " message rev)
                  (lambda (answer)
                    (pcase answer
                      (`(ok ,(or "y" "Y" "yes")) (concione--run context message rev call interface direct k))
                      (`(ok ,_) (concione-fail (format "%s: not confirmed" name) 2))
                      (_ (concione-fail (format "%s changes the world, and no one is there to confirm it: \
again with --yes, or try with --dry-run" name)
                                        2)))))))
          ;; Without --yes or --confirm nothing changes the world: a call of only readings
          ;; answers, and the first change stops it before it is made.
          (t (concione-fail (format "%s changes the world: again with --yes or --confirm, \
or try with --dry-run" name)
                            2)))))

(defun concione--run (context message rev call interface direct k)
  "The plan that runs the verb that MESSAGE calls at REV, as CALL makes it; then K."
  (list (sinopia-effect-run
         (funcall call)
         (concione--answer (car message)
          (lambda (out) (concione--answered context message rev 'answered interface out k))
          direct))))

(defun concione--reach (context object verb at pairs k)
  "The plan that reaches VERB of OBJECT of CONTEXT at AT.
It checks that PAIRS call it.  A value of PAIRS that is not known yet is
`later'.  K takes where OBJECT is built, the commit, and what VERB says of
itself there.  Nothing is started: what is wrong with the call is said here."
  (pcase (cdr (assoc object (plist-get context :objects)))
    ('nil (concione-fail (format "%s: not in the catalog" object) 2))
    ;; `at' goes into the address of the flake: a text, never a secret.
    ;; No branch is taken for granted: which commit a verb is asked at is always said.
    ((guard (not (stringp at)))
     (concione-fail (format "%s/%s: :at is not a text: %S" object verb at) 2))
    (url
     ;; What the caller wrote is the caller's to mend: 2; what a function did, 1.
     (let ((code (if (plist-get context :direct) 2 1)))
       (pcase (concione--pairs-wrong pairs)
         ('nil
          ;; The verb is described and called at one commit: what it said of itself is what
          ;; it is, whatever is pushed meanwhile.
          (concione--commit
           object url at code
           (lambda (rev)
             (concione--describe
              context url rev verb
              (lambda (interface built)
                (pcase (concione--call-wrong (concat object "/" verb) at interface pairs)
                  ('nil (funcall k built rev interface))
                  (why (concione-fail why code))))))))
         (why (concione-fail (format "%s/%s: %s" object verb why) code)))))))

(defun concione-send (context object verb words)
  "The steps that send VERB, with WORDS, to OBJECT of CONTEXT.
They give its answer.  OBJECT and VERB are names, WORDS are (:WORD VALUE...),
with :at.  The verb is first asked to describe itself."
  (let* ((object (format "%s" object))
         (verb (format "%s" verb))
         (at (plist-get words :at))
         (pairs (assq-delete-all 'at (concione--pairs words))))
    (lambda (k)
      (concione--reach
       context object verb at pairs
       (lambda (built rev interface)
         (let ((secret (seq-find #'sinopia-secret-p (seq-map #'cdr pairs)))
               (texts (seq-keep (pcase-lambda (`(,word . ,value))
                                  (and (not (sinopia-secret-p value)) (format "%s=%s" word value)))
                                pairs)))
           ;; The commit is said by the step, not by the words: `at' is of the call.
           (concione--deliver context object (concione--written (intern (concat object "/" verb)) pairs) rev
                              (lambda (&rest more)
                                (let ((argv (concione--argv built verb (append texts more))))
                                  (if secret (sinopia-effect-input secret argv) argv)))
                              interface k)))))))

(defun concione-pin (context object branch)
  "The steps that give the commit at which BRANCH of OBJECT of CONTEXT is now.
A message sent at that commit finds what it found before, whatever is pushed
on BRANCH meanwhile."
  (let ((object (format "%s" object))
        (branch (format "%s" branch)))
    (lambda (k)
      (pcase (cdr (assoc object (plist-get context :objects)))
        ('nil (concione-fail (format "%s: not in the catalog" object) 2))
        (url (concione--commit object url branch 1
                               (lambda (rev) (concione--then context (list 'pin (intern object) branch) 'answered rev k))))))))

(defun concione--said-now (context object at k)
  "The plan that goes on with K of what the verbs of OBJECT say at AT.
AT is a branch, a tag or a commit of OBJECT of CONTEXT.  K takes an alist from
the name of each verb to its interface.  Nothing of the object is run for it:
what it says of itself was written as it was built, closed off from the world."
  (pcase (cdr (assoc object (plist-get context :objects)))
    ('nil (concione-fail (format "%s: not in the catalog" object) 2))
    (url (concione--commit
          object url at 2
          (lambda (rev)
            (concione--said context object url rev (lambda (_built said) (funcall k said))))))))

(defun concione-verbs (context object at)
  "The plan that says the verbs of OBJECT of CONTEXT at AT, one a line.
They are to be read back.  Each is (verb OBJECT/VERB INTERFACE), with what the
verb says of itself at the commit at which AT is now; one whose description this
gateway does not speak to is (verb OBJECT/VERB (wrong WHY))."
  (let ((object (format "%s" object)))
    (concione--said-now
     context object at
     (lambda (said)
       (seq-map (pcase-lambda (`(,name . ,interface))
                  (sinopia-effect-out
                   (concione-line (list 'verb (intern (concat object "/" name))
                                        (pcase (concione--interface-wrong interface)
                                          ('nil interface)
                                          (why (list 'wrong why)))))))
                said)))))

(defun concione-check (context object at)
  "The plan that says whether the functions of CONTEXT call OBJECT rightly at AT.
Each call written (OBJECT/VERB ...) is held against what the verbs say of
themselves there: the verb is one, it asks those words and no others, and a text
written in the function is of its type.  Any other value is not known.  A call
with `send' is not looked at: its object is known only as it runs.  If all are
right, how many they are is the value; else each that is wrong is said, and it
ends with 1.  Nothing is run."
  (let ((object (format "%s" object)))
    (concione--said-now
     context object at
     (lambda (said)
       (let* ((calls (seq-mapcat
                      (pcase-lambda (`(,function ,_ ,_ (,_ . ,calls)))
                        (seq-keep (lambda (call)
                                    (pcase call (`(verb ,(pred (equal object)) ,verb ,words) (list function verb words))))
                                  calls))
                      (plist-get context :functions)))
              (wrong (seq-keep
                      (pcase-lambda (`(,function ,verb ,words))
                        (let ((name (concat object "/" verb))
                              (interface (cdr (assoc verb said))))
                          (when-let* ((why (if-let* ((why (or (concione--interface-wrong interface)
                                                        ;; Else what cannot be held against would pass for right.
                                                        (concione-verb--wrong interface (plist-get interface :types)))))
                                                 (format "%s: %s" name why)
                                             (when-let* ((reason (concione-verb-call-wrong interface (concione--known words))))
                                               (concione--reason name reason (plist-get interface :types))))))
                            (format "%s: %s" function why))))
                      calls)))
         (if wrong (concione-fail (string-join wrong "\n"))
           (list (sinopia-effect-out (concione-line `(done (:calls ,(length calls))))))))))))

(defun concione--known (words)
  "The pairs of WORDS, :WORD FORM..., as known before they run, without :at.
A text is itself; any other form is `later'."
  (seq-keep (pcase-lambda (`(,word ,form))
              (unless (eq word :at)
                (cons (intern (substring (symbol-name word) 1)) (if (stringp form) form 'later))))
            (seq-split words 2)))

(defun concione-wait (context seconds)
  "The steps that wait SECONDS; dry, they say they would, and do not wait."
  (lambda (k)
    (if (plist-get context :dry)
        (concione--then context (list 'wait seconds) 'predicted nil k)
      (list (sinopia-effect-ask (list "sleep" (format "%s" seconds))
                                (lambda (_) (concione--go-on 'wait k nil)))))))

(defun concione--objects (text)
  "The catalog that TEXT holds, as a result: an alist from names to addresses."
  (pcase (sinopia-try (lambda () (car (read-from-string text))))
    (`(ok ,(and objects (guard (and (proper-list-p objects)
                                    (seq-every-p (lambda (object)
                                                   (and (consp object) (symbolp (car object))
                                                        (stringp (cdr object))))
                                                 objects)))))
     (sinopia-ok (seq-map (lambda (object) (cons (symbol-name (car object)) (cdr object)))
                          objects)))
    (_ (sinopia-err 'not-a-catalog))))

;;;; Functions

;; What a message calls is a `cl-defun' with &key, in the language of `concione-lang':
;;
;;   (cl-defun ship (&key service (env "staging"))
;;     "Bring to ENV the last commit of the branch of ENV."
;;     (let* ((at      (pin service env))
;;            (version (send service 'version :at at :env env))
;;            (image   (send service 'build   :at at :version version)))
;;       (send service 'publish :at at :image image)))
;;
;; It is called by its words, by a message and by another one alike, (ship :service "shop"),
;; and called by a message its value is said last: (done VALUE).  A word written alone must be
;; said, where Emacs would take nil; one written (WORD DEFAULT) may be left out.  A long loop is
;; a `while': one that calls itself is as deep as its rounds.  Whether a step that changes the world is made is not the
;; function's to say: the call says it, with --yes or --confirm.
;;
;; A `defun' is a function of Emacs, as (branch env): it helps the others, speaks to no object,
;; and no message calls it.  So how a function is called is in how it is written, not in what
;; its body does.  The file is code, and trusted as a script is: its other forms define what
;; it uses, and may `require' what is on the load path.

(defun concione--pairs (words)
  "The pairs of WORDS, :KEY VALUE...: an alist from KEY to VALUE as a string."
  (seq-map (pcase-lambda (`(,key ,value))
             (cons (intern (string-remove-prefix ":" (symbol-name key)))
                   ;; A string goes as it is; any other value as Lisp, which the verb reads back
                   ;; with its type: (commit "0123...") stays a commit.  No type has nil: it is a
                   ;; value that was not there, and it stays nil, which is not sent.
                   (if (or (null value) (stringp value) (sinopia-secret-p value)) value (format "%S" value))))
           (seq-split words 2)))

(defun concione--scope (context &optional message)
  "The scope of `concione-lang' that CONTEXT is.
It is of a message if MESSAGE, or of a function of the file."
  (let ((context (if message (append '(:direct t) context) context)))
    (list :objects (seq-map #'car (plist-get context :objects))
          :functions (plist-get context :functions)
          :send (apply-partially #'concione-send context)
          :pin (apply-partially #'concione-pin context)
          :wait (apply-partially #'concione-wait context)
          :call (apply-partially #'concione--compose context))))

(defun concione--args-wrong (args)
  "Why ARGS are not (&key WORD...), each WORD or (WORD DEFAULT), or nil."
  (unless (and (eq (car-safe args) '&key) (proper-list-p args)
               (seq-every-p (lambda (arg)
                              (pcase arg
                                ((or (and word (pred symbolp)) `(,(and word (pred symbolp)) ,_))
                                 (not (string-prefix-p "&" (symbol-name word))))))
                            (cdr args)))
    (format "its arguments are (&key WORD... (WORD DEFAULT)...), and not %S" args)))

(defun concione--functions (context forms)
  "What the functions that FORMS have are, in CONTEXT: a result, a plist.
:functions are the `cl-defun's, which a message calls by their words: each
\(NAME ARGS DOC BODY), BODY as `concione-lang-read' gives it.  The other forms are
evaluated, in order: a `defun' is a function of Emacs, and speaks to no object.
Each is checked before anything is done."
  (sinopia-try
   (lambda ()
     (let* ((mine (lambda (form) (pcase form (`(cl-defun ,(pred symbolp) ,(pred listp) . ,_) t))))
            (called (seq-map (pcase-lambda (`(,_ ,name ,args . ,body))
                               (let ((doc (if (and (stringp (car body)) (cdr body)) (car body) "")))
                                 (list name args doc (macroexp-progn body))))
                             (seq-filter mine forms)))
            (scope (concione--scope (append (list :functions called) context))))
       (pcase-dolist (`(,name ,args . ,_) called)
         (when-let* ((why (concione--args-wrong args))) (error "%s: %s" name why))
         ;; It is no function of Emacs: called as one, where it cannot be seen, it says so.
         (fset name (lambda (&rest _) (error "%s is called by its words, in a `cl-defun' or a message" name))))
       (dolist (form (seq-remove mine forms))
         (pcase form
           (`(defun ,name ,_ . ,body)
            (when (cdr (concione-lang-read scope (macroexp-progn body)))
              (error "%s speaks to the objects: write it (cl-defun %s (&key ...) ...)" name name))))
         (eval form t))
       (list :functions
             (seq-map (pcase-lambda (`(,name ,args ,doc ,body))
                        (list name args doc (condition-case why (concione-lang-read scope body)
                                              (error (error "%s: %s" name (error-message-string why))))))
                      called))))))

(defun concione--compose (context name words)
  "The steps of the function NAME of CONTEXT, called with WORDS.
WORDS are (:WORD VALUE...); one that is not said has its default.  They open a
node of the tree of the call, and close it with their value, unless it speaks
to no object."
  (pcase-let* ((`(,_ (,_ . ,args) ,_ ,body) (assq name (plist-get context :functions)))
               (said (lambda (arg) (intern (format ":%s" (or (car-safe arg) arg)))))
               (env (seq-reduce (lambda (env arg)
                                  (append env (list (cons (or (car-safe arg) arg)
                                                          (if (plist-member words (funcall said arg))
                                                              (plist-get words (funcall said arg))
                                                            (eval (cadr arg) (append env '(t))))))))
                                args nil))
               (scope (concione--scope context))
               (tree (plist-get context :tree))
               (steps (concione-lang-run scope (car body) env)))
    (if (not (cdr body)) steps
      (lambda (k)
        (cons (sinopia-effect-say (concione-tree-open tree (concione--written name (seq-filter #'cdr env))))
              (funcall steps (lambda (value)
                               (cons (sinopia-effect-say (concione-tree-close tree value))
                                     (funcall k value)))))))))

;;;; Receiving

(defun concione--catalog (context)
  "What there is in CONTEXT, one a line, to be read back."
  (concat (mapconcat (pcase-lambda (`(,name . ,url)) (concione-line (list 'object (intern name) url)))
                     (plist-get context :objects))
          (mapconcat (lambda (one) (concione-line (cons 'cl-defun (take 3 one))))
                     (plist-get context :functions))))

(defun concione--message-wrong (context message)
  "Why MESSAGE cannot be sent in CONTEXT, or nil.
It is what is seen without asking anything.  A line of the catalog sent back is
told how its thing is called."
  (pcase message
    ('(catalog) nil)
    (`(,(and what (or 'verbs 'check)) ,object . ,words)
     (cond ((not (assoc (format "%s" object) (plist-get context :objects))) (format "%s: not in the catalog" object))
           ((not (pcase words (`(:at ,(pred stringp)) t)))
            (format "%s %s: says no :at, as (%s %s :at \"BRANCH\")" what object what object))))
    ((and `(cl-defun ,name . ,_) (let (and function (pred identity)) (assq name (plist-get context :functions))))
     (format "cl-defun: a line of the catalog; a function is called by its name: %s" (concione--called function)))
    ((and `(object ,name . ,_) (guard (assoc (format "%s" name) (plist-get context :objects))))
     (format "object: a line of the catalog; an object is asked by its verbs: (%s/VERB :at \"BRANCH\" ...)" name))
    ((pred consp) (concione-lang-message-wrong (concione--scope context t) message))
    (_ (format "%S: not a message" message))))

(defun concione--message-plan (context message)
  "The plan of MESSAGE, which is not wrong, in CONTEXT.
The answer of a verb is its step; any other value is said at the end."
  (pcase message
    ('(catalog) (list (sinopia-effect-out (concione--catalog context))))
    (`(verbs ,object :at ,at) (concione-verbs context object at))
    (`(check ,object :at ,at) (concione-check context object at))
    (_
     ;; An error before the first step is a wrong message; after it, the step says it.
     (pcase (sinopia-try
             (lambda ()
               (funcall (concione-lang-steps (concione--scope context t) message nil)
                        (if (or (eq (car message) 'let*) (assq (car message) (plist-get context :functions)))
                            (lambda (value) (list (sinopia-effect-out (concione-line (list 'done value)))))
                          #'ignore))))
       (`(ok ,plan) plan)
       (`(err ,condition) (concione-fail (format "%s: %s" (car message) (error-message-string condition)) 2))))))

(defun concione--checked (context asked k)
  "The plan of K, a function of nothing, if each call of ASKED can be made.
They are as `concione-lang-asked' gives them.  Each verb is reached and
describes itself, in CONTEXT, and none is started: the first call that is wrong
is said, and nothing is done."
  (named-let next ((asked asked))
    (pcase asked
      ('nil (funcall k))
      (`((,object ,verb ,at ,pairs) . ,rest)
       (concione--reach (append '(:direct t) context) object verb at pairs (lambda (&rest _) (next rest)))))))

(defun concione--sequence (context text)
  "The plan of the messages of TEXT, one after the other.
See `concione-receive'."
  (pcase-exhaustive (concione-messages text)
    ('(ok nil) (concione-fail (concione--usage) 2))
    (`(ok ,messages)
     (pcase (seq-some (lambda (message) (concione--message-wrong context message)) messages)
       ('nil (let* ((all (lambda () (seq-mapcat (lambda (message) (concione--message-plan context message))
                                                messages)))
                    (asked (seq-mapcat (lambda (message)
                                         (unless (memq (car message) '(catalog verbs check))
                                           (concione-lang-asked message (concione--scope context t))))
                                       messages))
                    ;; Many calls are checked before the first is made; one is checked as it is
                    ;; sent.  Each is then reached again: the one before may have moved its branch.
                    (plan (if (cdr asked) (concione--checked context asked all) (funcall all))))
               ;; What --yes does not open, Sinopia keeps closed: whatever would change the
               ;; world, from wherever it comes, is refused before it is made.
               (if (seq-some (lambda (key) (plist-get context key)) '(:yes :confirm :dry))
                   plan
                 (sinopia-effect-reading plan))))
       (why (concione-fail why 2))))
    (`(err ,rest)
     (concione-fail (format "the message does not read: %s" (string-trim rest)) 2))))

(defun concione--with-file (path parse k)
  "The plan that goes on with K of what PARSE makes of the file at PATH.
PARSE gives a result.  Without PATH K takes nil; a file that does not read, or
that PARSE refuses, leaves with 2."
  (if (not path)
      (funcall k nil)
    (list (sinopia-effect-read
           path
           (lambda (read)
             (pcase (pcase read (`(ok ,text) (funcall parse text)))
               (`(ok ,value) (funcall k value))
               (_ (concione-fail (format "does not read: %s" path) 2))))))))

(defun concione-receive (world input)
  "The plan of the messages that INPUT carries, answered in WORLD.
WORLD is a plist: :catalog and :functions are the paths of their files,
each may be missing.  The messages are the one argument of INPUT, or without it
its standard input: one or many, done in order, and a verb that fails leaves the
rest undone.  --dry-run, --yes and --confirm hold for every message, and one of
them at most is given.  What does not read, or has not the form of a message,
leaves with 2 and nothing is done."
  (pcase (sinopia-try (lambda () (sinopia-flags-parse concione-options
                                                      (sinopia-script-input-argv input))))
    ((and `(ok (,options ,arguments))
          (guard (< (seq-count (lambda (option) (alist-get option options)) '(dry-run yes confirm))
                    2)))
     (concione--with-file
      (plist-get world :catalog) #'concione--objects
      (lambda (objects)
        (concione--with-file
         (plist-get world :functions) #'concione-messages
         (lambda (forms)
           (let ((context (list :objects objects
                                :dry (alist-get 'dry-run options) :yes (alist-get 'yes options)
                                :confirm (alist-get 'confirm options)
                                ;; ponytail: the objects a prediction changed, in a cell that the
                                ;; plan fills as it is done: a plan of a call is done once.
                                :predicted (list nil)
                                ;; What is seen of the call: see `concione-tree'.
                                :tree (concione-tree)
                                ;; What each verb said of itself, at its commit.
                                :described (list nil))))
             (pcase (concione--functions context forms)
               (`(err ,condition)
                (concione-fail (format "the functions do not read: %s"
                                       (error-message-string condition))
                               2))
               (`(ok ,functions)
                (let ((context (append functions context)))
                  (pcase arguments
                    ((guard (alist-get 'help options))
                     (list (sinopia-effect-out (concat (concione--usage) "\n"))))
                    ('nil (list (sinopia-effect-read
                                 sinopia-effect-stdin
                                 (lambda (read)
                                   (pcase read
                                     (`(ok ,text) (concione--sequence context text))
                                     (_ (concione-fail (concione--usage) 2)))))))
                    (`(,text) (concione--sequence context text))
                    (_ (concione-fail (concione--usage) 2))))))))))))
    (_ (concione-fail (concione--usage) 2))))

(provide 'concione)
;;; concione.el ends here
