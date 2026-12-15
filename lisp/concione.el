;;; concione.el --- Messages to repositories that answer for themselves  -*- lexical-binding: t; -*-

;; Version: 1.0.0
;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))
;; Keywords: tools, processes
;; URL: https://github.com/avit-io/concione

;;; Commentary:
;; The gateway.  It knows no repository and no procedure: it is given a catalog, which says
;; the objects and where their flake is, and a file of compositions, which says how their
;; verbs are bound.  Who gives them makes it theirs (see the flake: `lib.concione').
;;
;; A message is read, never evaluated:
;;   (OBJECT/VERB (at . REF) (WORD . VALUE)...)   handed over to the flake of OBJECT at REF
;;   (COMPOSITION (WORD . VALUE)...)   a function of the compositions
;;   (catalog)                         what there is
;;   (verbs OBJECT (at . REF))         the verbs of OBJECT at REF, and what each says of itself
;; REF is a branch, a tag or a commit, and it is always said: no branch is taken for granted.
;;
;; What comes out is as for a verb.  The standard output is values only, a line of Lisp each,
;; to be read back: a step for each message, and last the value of the composition.
;;   (step (shop/version (env . "staging")) (at "0123…") (answered "1.0.7-staging.abcdef"))
;;   (done "registry/shop:1.0")
;; The standard error is the story, for who watches: what the verbs tell as they go, and why a
;; call failed.  The code says how it ended: 0 done, 1 failed, 2 the message of the caller is
;; wrong and nothing was done, 3 dry and it could not see further.
;;
;; A verb answers with one value on its standard output, of the type it says it gives
;; (:gives), and a composition has that value.  Dry, a verb that reads is asked dry, and one
;; that writes is read as its prediction, with --predict: what it would give, (predicted ...).
;; An object that a prediction has changed is not asked again, since what it would answer is
;; not known: the step is (unpredictable), and the dry run ends there, with 3.
;;
;; The pair `at' is not of the object but of the call: the commit, the branch or the tag at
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

(defalias 'concione-plan 'sinopia-steps
  "The steps of a library of compositions: what `plan' is in a composition.")

(require 'concione-verb)
(require 'concione-tree)

(defconst concione-options
  '((dry-run flag "do every reading for real, an access too; say what would change instead")
    (yes flag "let every step change the world, without asking")
    (confirm flag "ask at the terminal before each step that would change the world")
    (story flag "show here what commands tell, as it comes, and keep no file of it")
    (help flag "say how concione is called, with examples from its catalog"))
  "The options of a call: they hold for every message.")

(defun concione--usage (context)
  "How concione is called, with examples made of the catalog of CONTEXT.
The first object and the first composition that asks words are the examples;
without them, their place is held by names in capitals.  It is what --help says,
and what a wrong call is told."
  (let* ((object (or (caar (plist-get context :objects)) "OBJECT"))
         (composition (seq-find (lambda (composition) (car (concione--args (nth 1 composition))))
                                (plist-get context :compositions)))
         (example (lambda (message what)
                    (let ((call (format "  concione '%s'" message)))
                      (if (< (length call) 62) (format "%-62s %s\n" call what)
                        (format "%s\n%-62s %s\n" call "" what))))))
    (concat
     "usage: concione [--dry-run | --yes | --confirm] [--story] 'MESSAGE'\n"
     "       concione [--dry-run | --yes | --confirm] [--story] < a file of messages\n"
     "A message is Lisp, read and never run.  A word is (WORD . \"TEXT\").\n"
     (funcall example "(catalog)" "what there is")
     (funcall example (format "(verbs %s (at . \"BRANCH\"))" object)
              (format "the verbs of %s at a branch" object))
     (funcall example (format "(%s/VERB (at . \"BRANCH\") (WORD . \"TEXT\")...)" object)
              (format "a verb of %s at a branch" object))
     (funcall example
              (if composition
                  (format "(%s %s)" (car composition)
                          (mapconcat (lambda (word) (format "(%s . \"TEXT\")" word))
                                     (car (concione--args (nth 1 composition))) " "))
                "(COMPOSITION (WORD . \"TEXT\")...)")
              (format "the composition %s" (if composition (car composition) "COMPOSITION")))
     "at is a branch, a tag or a commit, and it is always said.\n"
     "Without --yes or --confirm nothing changes the world: a call that would is stopped first.\n"
     "What is seen is the tree of the call; what its commands told is in the file story: says.\n"
     (mapconcat (pcase-lambda (`(,name ,_ ,doc)) (format "  --%-10s%s" name doc))
                (seq-remove (lambda (option) (eq (car option) 'help)) concione-options)
                "\n"))))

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

(defun concione--pair-p (pair)
  "Whether PAIR is (KEY . VALUE).
KEY is a symbol, VALUE a string or a secret."
  (and (consp pair) (symbolp (car pair))
       (or (stringp (cdr pair)) (sinopia-secret-p (cdr pair)))))

(defun concione--pairs-p (pairs)
  "Whether PAIRS is a list of pairs, with one secret at most."
  (and (proper-list-p pairs) (seq-every-p #'concione--pair-p pairs)
       (< (seq-count #'sinopia-secret-p (seq-map #'cdr pairs)) 2)))

(defun concione--pairs-wrong (pairs)
  "What is wrong with PAIRS, said with the right form where it can be: or nil.
The first wrong pair is said, and how it is written."
  (cond
   ((not (proper-list-p pairs)) "the words are not a list of (WORD . \"TEXT\")")
   ((seq-find (lambda (pair) (pcase pair (`(,(pred symbolp)) t))) pairs)
    (format "%s has no value" (car (seq-find (lambda (pair) (pcase pair (`(,(pred symbolp)) t))) pairs))))
   ((seq-find (lambda (pair) (not (concione--pair-p pair))) pairs)
    (pcase (seq-find (lambda (pair) (not (concione--pair-p pair))) pairs)
      ((and `(,(and word (pred symbolp)) ,value) pair)
       (format "%S is not a pair: write %S" pair (cons word (format "%s" value))))
      ((and `(,(and word (pred symbolp)) . ,(and value (pred atom))) pair)
       (format "%S is not a pair: the value is a text, %S" pair (cons word (format "%s" value))))
      (pair (format "%S is not a pair: write (WORD . \"TEXT\")" pair))))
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
  "A continuation for the result of a command of WHO: on ok, K of what it printed.
A command that fails has told why in its story, which may be in a file: the
call says it, as WHO: exit CODE: the last line the command said on its error,
and ends, with 2 if the command says the message is wrong and the message is
the caller's own (DIRECT), else with 1."
  (lambda (result)
    (pcase-exhaustive result
      (`(ok ,text) (funcall k text))
      (`(err (exit ,code ,_ ,error))
       (list (sinopia-effect-say
              (format "%s: exit %s%s\n" who code
                      (pcase (concione--last-line error)
                        ('nil "")
                        (line (concat ": " line)))))
             (sinopia-effect-exit (if (and direct (eql code 2)) 2 1))))
      (`(err ,reason) (concione-fail (format "nix: %s" (concione-why reason)))))))

(defun concione--go-on (after k value)
  "The plan of K of VALUE, the steps that follow AFTER.
K is the rest of a composition, which runs when the answer comes, after the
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
    (cond ((not interface) "does not describe itself")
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

(defun concione--argv (url rev verb words)
  "The command that asks VERB, with WORDS, of the flake at URL at the commit REV.
REV is whole, so nothing is refreshed: what is at a commit does not change."
  `("nix" "run" ,(concat (concione--at-url url rev) "#" verb) "--" ,@words))

(defun concione--quiet (argv)
  "ARGV, a command of the gateway, that tells nothing while it goes well.
What the gateway does to reach a verb, fetching and evaluating, is not a step
of the composition: the story has the steps.  If it fails, it tells why."
  (sinopia-effect-told nil argv))

(defun concione--last-line (error)
  "The last line that ERROR, what a command said on its error, has, or nil."
  (car (last (split-string error "\n" t "[ \t]+"))))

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

(defun concione--describe (context url rev verb k)
  "The plan that goes on with K of what VERB of URL at REV says of itself.
A commit does not change, so what it said once in the call of CONTEXT is not
asked again."
  (let* ((described (plist-get context :described))
         (key (list url rev verb))
         (known (assoc key (car described))))
    (if known
        (funcall k (cdr known))
      (list (sinopia-effect-ask
             (concione--argv url rev verb '("describe"))
             (concione--answer verb
              (lambda (text)
                    (let ((interface (concione--interface text)))
                      ;; ponytail: filled as the plan is done, as :predicted.
                      (when described (setcar described (cons (cons key interface) (car described))))
                      (funcall k interface)))))))))

(defun concione--call-wrong (name at interface pairs)
  "Why PAIRS do not call the verb NAME, which says INTERFACE of itself, or nil.
It is said with every word the verb asks, and how the message at AT is written."
  (when-let* ((reason (and (not (concione--interface-wrong interface))
                           (concione-verb-call-wrong interface pairs))))
    (let* ((asks (plist-get interface :asks))
           (secret (seq-find #'concione-verb-word-secret-p asks))
           (texts (remq secret asks)))
      (string-join
       (append
        (list (pcase-exhaustive reason
                (`(missing-word ,word) (format "%s: %s is missing: it was not started" name word))
                (`(unknown-word ,word) (format "%s: it does not ask %s: it was not started" name word))
                (`(not-of-type ,word ,text ,type)
                 (format "%s: %s=%s is not %s%s: it was not started" name word text type
                         (concione-type-shape type (plist-get interface :types))))))
        (seq-map (lambda (word)
                   (format "  %s, %s%s" (car word) (if (eq word secret) "a secret" (concione-verb-word-type word))
                           (pcase (plist-get (cddr word) :doc) ('nil "") (doc (concat ": " doc)))))
                 asks)
        (list (if secret
                  "  a secret is given by a composition, not by a message"
                (format "  as %S"
                        `(,(intern name) (at . ,at)
                          ,@(seq-map (lambda (word)
                                       (let ((given (alist-get (car word) pairs)))
                                         (cons (car word) (if (stringp given) given "TEXT"))))
                                     texts))))))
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

(defun concione--reach (context object verb pairs k)
  "The plan that reaches VERB of OBJECT of CONTEXT, and checks that PAIRS call it.
K takes the address of OBJECT, the commit, and what VERB says of itself there.
Nothing is started: what is wrong with the call is said here."
  (pcase (cdr (assoc object (plist-get context :objects)))
    ('nil (concione-fail (format "%s: not in the catalog" object) 2))
    ((guard (not (concione--pairs-p pairs)))
     (concione-fail (format "%s/%s: %s" object verb (concione--pairs-wrong pairs)) 2))
    ;; `at' goes into the address of the flake: a text, never a secret.
    ;; No branch is taken for granted: which commit a verb is asked at is always said.
    ((guard (not (assq 'at pairs)))
     (concione-fail (format "%s/%s: says no at: a branch, a tag or a commit, as (at . \"BRANCH\")"
                            object verb)
                    2))
    ((guard (not (stringp (alist-get 'at pairs))))
     (concione-fail (format "%s/%s: at is not a text: %S" object verb (cdr (assq 'at pairs))) 2))
    (url
     (let ((at (alist-get 'at pairs))
           ;; What the caller wrote is the caller's to mend: 2; what a composition did, 1.
           (code (if (plist-get context :direct) 2 1)))
       ;; The verb is described and called at one commit: what it said of itself is what
       ;; it is, whatever is pushed meanwhile.
       (concione--commit
        object url at code
        (lambda (rev)
          (concione--describe
           context url rev verb
           (lambda (interface)
             (pcase (concione--call-wrong (concat object "/" verb) at interface
                                          (assq-delete-all 'at (copy-alist pairs)))
               ('nil (funcall k url rev interface))
               (why (concione-fail why code)))))))))))

(defun concione-send (context object verb pairs)
  "The steps that send VERB, with PAIRS, to OBJECT of CONTEXT.
They give its answer.  OBJECT and VERB are names, PAIRS an alist from
symbols to strings or secrets.  The verb is first asked to describe itself."
  (let ((object (format "%s" object))
        (verb (format "%s" verb)))
    (lambda (k)
      (concione--reach
       context object verb pairs
       (lambda (url rev interface)
         ;; The commit is said by the step, not by the words: `at' is of the call.
         (let* ((asked (assq-delete-all 'at (copy-alist pairs)))
                (secret (seq-find #'sinopia-secret-p (seq-map #'cdr asked)))
                (words (seq-keep (pcase-lambda (`(,word . ,value))
                                   (and (not (sinopia-secret-p value)) (format "%s=%s" word value)))
                                 asked)))
           (concione--deliver context object (cons (intern (concat object "/" verb)) asked) rev
                              (lambda (&rest more)
                                (let ((argv (concione--argv url rev verb (append words more))))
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
                               (lambda (rev) (concione--then context (list 'pin object branch) 'answered rev k))))))))

(defconst concione--verbs-of-system
  (concat "apps: let own = apps.${builtins.currentSystem} or {}; in "
          "builtins.filter (name: (own.${name}.meta.concione or false) == true) (builtins.attrNames own)")
  "What nix applies to the apps of a flake: the names of those that are verbs.
Only those of the system it runs on: one broken elsewhere breaks nothing here.
A verb is an app that `lib.verbs' made, with meta.concione; any other app is
not asked anything, since asking runs it.")

(defun concione--verb-names (json)
  "The names of the verbs in JSON, as `concione--verbs-of-system' gives them."
  (let ((names (json-parse-string json :array-type 'list)))
    (if (and (proper-list-p names) (seq-every-p #'stringp names))
        (seq-sort #'string< names)
      (error "Not a list of names: %s" json))))

(defun concione-verbs (context object at)
  "The plan that says the verbs of OBJECT of CONTEXT at AT, one a line.
They are to be read back.  AT is a branch, a tag or a commit.  Each is
(verb OBJECT/VERB INTERFACE), with what the verb says of itself at the commit
at which AT is now; one whose description this gateway does not speak to is
(verb OBJECT/VERB (wrong WHY))."
  (let ((object (format "%s" object)))
    (pcase (cdr (assoc object (plist-get context :objects)))
      ('nil (concione-fail (format "%s: not in the catalog" object) 2))
      (url
       (concione--commit
        object url at 2
        (lambda (rev)
          (list (sinopia-effect-ask
                 (concione--quiet `("nix" "eval" "--json" "--impure" ,(concat (concione--at-url url rev) "#apps")
                                    "--apply" ,concione--verbs-of-system))
                 (concione--answer object
                  (lambda (json)
                        (pcase (sinopia-try (lambda () (concione--verb-names json)))
                          (`(ok ,names)
                           (named-let each ((names names))
                             (if (null names)
                                 nil
                               (concione--describe
                                context url rev (car names)
                                (lambda (interface)
                                  (cons (sinopia-effect-out
                                         (concione-line (list 'verb (intern (concat object "/" (car names)))
                                                              (pcase (concione--interface-wrong interface)
                                                                ('nil interface)
                                                                (why (list 'wrong why))))))
                                        (each (cdr names))))))))
                          (_ (concione-fail (format "%s: does not say its verbs" object))))))))))))))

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

;;;; Compositions

;; A composition is a function whose value is steps (`sinopia-steps'), a step a line:
;;
;;   (defun ship (service env)
;;     "Bring to ENV the last commit of the branch of ENV."
;;     (plan
;;       (use at      (pin service env))
;;       (use version (send service 'version :at at :env env))
;;       (use image   (send service 'build   :at at :version version))
;;       (send service 'publish :at at :image image)))
;;
;; Besides `plan', `use', `done' and `fail', it speaks to the objects with three:
;;   (send OBJECT VERB :WORD VALUE...)  the answer of VERB of OBJECT
;;   (pin OBJECT BRANCH)                the commit at which BRANCH of OBJECT is now
;;   (wait SECONDS)
;; The rest is Lisp: what decides on a value is an `if' or a `cond' of steps, a loop is a
;; function that calls itself.  The context of the call is not the composition's: the gateway
;; gives it to those three.  Whether a step that changes the world is made is not the
;; composition's to say either: the call says it, with --yes or --confirm.
;;
;; The compositions are the `defun's of their file, which is code, and trusted as a script
;; is; its other forms define what they use, and may `require' what is on the load path.  The
;; three are of the file of the compositions alone: a library that speaks to the objects is
;; given them, as any function is, (shop-release #\='send service), and makes its steps with
;; `concione-plan', which is `plan'.  One
;; is called with a message, (ship (service . "shop") (env . "prod")), and its value is said
;; last: (done VALUE).  The words after &optional may be left out, and are then nil; &rest has
;; no names, so a composition cannot have it.

(defun concione--words (words)
  "The pairs of WORDS, :KEY VALUE...: an alist from KEY to VALUE as a string."
  (seq-map (pcase-lambda (`(,key ,value))
             (cons (intern (string-remove-prefix ":" (symbol-name key)))
                   ;; A string goes as it is; any other value as Lisp, which the verb reads back
                   ;; with its type: (commit "0123...") stays a commit.  No type has nil: it is a
                   ;; value that was not there, and it stays nil, which is not sent.
                   (if (or (null value) (stringp value) (sinopia-secret-p value)) value (format "%S" value))))
           (seq-split words 2)))

(defun concione--send-without-at (form)
  "The first (send OBJECT VERB :WORD VALUE...) in FORM that has no :at, or nil.
A library that is given `send' as a function is not seen here: the gateway
refuses it all the same, when it is sent."
  (pcase form
    ((and `(send ,_ ,_ . ,words)
          (guard (and (proper-list-p words)
                      (not (seq-some (lambda (pair) (eq (car pair) :at)) (seq-split words 2))))))
     form)
    ((pred consp)
     (named-let each ((rest form))
       (cond ((not (consp rest)) nil)
             ((concione--send-without-at (car rest)))
             (t (each (cdr rest))))))))

(defun concione--compositions (context forms)
  "The compositions that FORMS define, in CONTEXT: a result.
Each is (NAME ARGS DOC).
FORMS are evaluated, in order, where `plan', `send', `pin' and `wait' mean
what the commentary says, and the last three have CONTEXT."
  (sinopia-try
   (lambda ()
     (let ((compositions
            (seq-keep (lambda (form)
                        (pcase form
                          (`(defun ,(and name (pred symbolp)) ,(and args (pred listp)) . ,body)
                           (list name args (if (stringp (car body)) (car body) "")))))
                      forms)))
       ;; A message gives each word by its name: what has no name cannot be given.
       (pcase-dolist (`(,name ,args ,_) compositions)
         (when-let* ((nameless (seq-find (lambda (arg) (memq arg '(&rest &body &key))) args)))
           (error "%s: a message gives each word by its name, and %s has none" name nameless)))
       ;; No branch is taken for granted: a send that says no :at is refused here, before
       ;; anything is done, and not halfway, after a change.
       (dolist (form forms)
         (pcase form
           (`(defun ,name ,_ . ,body)
            (when-let* ((send (concione--send-without-at body)))
              (error "%s: %S says no :at, a branch, a tag or a commit" name send)))))
       (eval `(cl-macrolet ((plan (&rest body) (cons 'sinopia-steps body)))
                (cl-flet ((send (object verb &rest words)
                            (concione-send ',context object verb (concione--words words)))
                          (pin (object branch) (concione-pin ',context object branch))
                          (wait (seconds) (concione-wait ',context seconds)))
                  ,@forms))
             t)
       ;; Each is a node of the tree of the call, however it is called: by a message or by
       ;; another composition.  Its code is not touched: it is wrapped.
       (pcase-dolist (`(,name ,args ,_) compositions)
         (fset name (concione--node context name (apply #'append (concione--args args))
                                    (symbol-function name))))
       compositions))))

(defun concione--node (context name words function)
  "FUNCTION, the composition NAME of args WORDS, as a node of the tree of CONTEXT.
Its steps open the node, and close it with their value.  What gives a value
and not steps, as a translation does, is a leaf of whoever calls it."
  (lambda (&rest values)
    (let ((steps (apply function values))
          (tree (plist-get context :tree)))
      (if (and (functionp steps) (not (symbolp steps)))
          (lambda (k)
            (cons (sinopia-effect-say
                   (concione-tree-open tree name (seq-filter #'cdr (cl-mapcar #'cons words values))))
                  (funcall steps (lambda (value)
                                   (cons (sinopia-effect-say (concione-tree-close tree value))
                                         (funcall k value))))))
        steps))))

(defun concione--args (args)
  "The words that ARGS ask: (REQUIRED OPTIONAL), each a list of symbols."
  (let ((optional (memq '&optional args)))
    (list (seq-take-while (lambda (arg) (not (eq arg '&optional))) args)
          (cdr optional))))

(defun concione--composition-wrong (composition pairs)
  "Why PAIRS do not call COMPOSITION, or nil.
They give each of its args once, those after &optional if they will."
  (pcase-let* ((`(,name ,args ,_) composition)
               (`(,required ,optional) (concione--args args))
               (words (seq-map #'car-safe pairs))
               (asks (string-join (append (seq-map #'symbol-name required)
                                          (seq-map (lambda (arg) (format "[%s]" arg)) optional))
                                  " ")))
    (when-let* ((wrong
                 (or (concione--pairs-wrong pairs)
                     (when-let* ((word (seq-find (lambda (word) (not (memq word (append required optional))))
                                                 words)))
                       (format "asks no %s; asks %s" word asks))
                     (when-let* ((word (seq-find (lambda (word) (< 1 (seq-count (apply-partially #'eq word) words)))
                                                 words)))
                       (format "says %s twice; asks %s" word asks))
                     (when-let* ((word (seq-find (lambda (word) (not (memq word words))) required)))
                       (format "says no %s; asks %s" word asks)))))
      (format "%s: %s" name wrong))))

(defun concione--compose (composition pairs)
  "The plan of COMPOSITION called with PAIRS; an arg that is not given is nil."
  (pcase-let ((`(,name ,args ,_) composition))
    (if-let* ((wrong (concione--composition-wrong composition pairs)))
        (concione-fail wrong 2)
      ;; An error before the first message, in a translation of the words of the call, is a
      ;; wrong call; after it, the verbs answer for themselves.
      (pcase (sinopia-try
              (lambda ()
                (let ((plan (apply name (seq-map (lambda (arg) (alist-get arg pairs))
                                                 (apply #'append (concione--args args)))))
                      (give (lambda (value) (list (sinopia-effect-out (concione-line (list 'done value)))))))
                  ;; A composition that sends nothing gives its value as it is: (branch env).
                  (if (and (functionp plan) (not (symbolp plan)))
                      (funcall plan give)
                    (funcall give plan)))))
        (`(ok ,plan) plan)
        (`(err ,condition) (concione-fail (format "%s: %s" name (error-message-string condition)) 2))))))

;;;; Receiving

(defun concione--addressee (context message)
  "Who MESSAGE is for, in CONTEXT.
One of (catalog), (verbs OBJECT PAIRS), (composition COMPOSITION PAIRS),
\(object OBJECT VERB PAIRS), or (err REASON): `not-a-message', or `unknown'
with the head of the message."
  (pcase message
    ('(catalog) '(catalog))
    ((and `(verbs ,(and object (pred symbolp)) . ,pairs)
          (guard (assoc (symbol-name object) (plist-get context :objects))))
     (list 'verbs object pairs))
    (`(,(and head (pred symbolp)) . ,pairs)
     (pcase (cons (assq head (plist-get context :compositions))
                  (split-string (symbol-name head) "/"))
       (`(,(and composition (pred identity)) . ,_) (list 'composition composition pairs))
       ((and `(nil ,object ,verb) (guard (assoc object (plist-get context :objects))))
        (list 'object object verb pairs))
       (_ (sinopia-err (list 'unknown head)))))
    (_ (sinopia-err (list 'not-a-message message)))))

(defun concione--catalog (context)
  "What there is in CONTEXT, one a line, to be read back."
  (concat (mapconcat (pcase-lambda (`(,name . ,url)) (concione-line (list 'object (intern name) url)))
                     (plist-get context :objects))
          (mapconcat (lambda (composition) (concione-line (cons 'composition composition)))
                     (plist-get context :compositions))))

(defun concione--unknown (context message)
  "Why MESSAGE, whose head CONTEXT does not know, is not one.
A line of the catalog sent back is told how its thing is called."
  (pcase message
    ((and `(composition ,name . ,_) (guard (assq name (plist-get context :compositions))))
     (format "%s: a line of the catalog; a composition is called by its name: (%s%s)" (car message) name
             (mapconcat (lambda (word) (format " (%s . \"TEXT\")" word))
                        (car (concione--args (nth 1 (assq name (plist-get context :compositions))))) "")))
    ((and `(object ,name . ,_) (guard (assoc (format "%s" name) (plist-get context :objects))))
     (format "%s: a line of the catalog; an object is asked by its verbs: (%s/VERB (at . \"BRANCH\") ...)"
             (car message) name))
    (`(,head . ,_) (format "%s: not in the catalog" head))))

(defun concione--message-plan (context message)
  "The plan of MESSAGE in CONTEXT."
  (pcase-exhaustive (concione--addressee context message)
    ('(catalog) (list (sinopia-effect-out (concione--catalog context))))
    (`(verbs ,object ,pairs)
     (pcase pairs
       (`((at . ,(and at (pred stringp)))) (concione-verbs context object at))
       (_ (concione-fail (format "verbs %s: says no at, as (verbs %s (at . \"BRANCH\"))" object object) 2))))
    (`(composition ,composition ,pairs) (concione--compose composition pairs))
    (`(object ,object ,verb ,pairs)
     (funcall (concione-send (append '(:direct t) context) object verb pairs) #'ignore))
    (`(err (unknown ,_)) (concione-fail (concione--unknown context message) 2))
    (`(err (not-a-message ,message)) (concione-fail (format "%S: not a message" message) 2))))

(defun concione--checked (context messages k)
  "The plan of K, a function of nothing, if each of MESSAGES is a call that can be made.
Each verb is reached and describes itself, in CONTEXT, and none is started: the
first call that is wrong is said, and nothing is done."
  (named-let next ((messages messages))
    (if (null messages)
        (funcall k)
      (let ((go-on (lambda (&rest _) (next (cdr messages)))))
        (pcase (concione--addressee context (car messages))
          (`(composition ,composition ,pairs)
           (if-let* ((wrong (concione--composition-wrong composition pairs)))
               (concione-fail wrong 2)
             (funcall go-on)))
          (`(object ,object ,verb ,pairs)
           (concione--reach (append '(:direct t) context) object verb pairs go-on))
          (_ (funcall go-on)))))))

(defun concione--sequence (context text)
  "The plan of the messages of TEXT, one after the other.
See `concione-receive'."
  (pcase-exhaustive (concione-messages text)
    ('(ok nil) (concione-fail (concione--usage context) 2))
    (`(ok ,messages)
     (pcase (seq-find (lambda (message) (eq (car (concione--addressee context message)) 'err))
                      messages)
       ('nil (let* ((all (lambda () (seq-mapcat (lambda (message) (concione--message-plan context message))
                                                messages)))
                    ;; Many are checked before the first is done; one is checked as it is sent.
                    ;; Each is then reached again: the one before may have moved its branch.
                    (plan (if (cdr messages) (concione--checked context messages all) (funcall all))))
               ;; What --yes does not open, Sinopia keeps closed: whatever would change the
               ;; world, from wherever it comes, is refused before it is made.
               (if (seq-some (lambda (key) (plist-get context key)) '(:yes :confirm :dry))
                   plan
                 (sinopia-effect-reading plan))))
       (wrong (concione--message-plan context wrong))))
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
WORLD is a plist: :catalog and :compositions are the paths of their files,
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
         (plist-get world :compositions) #'concione-messages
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
             (pcase (concione--compositions context forms)
               (`(err ,condition)
                (concione-fail (format "the compositions do not read: %s"
                                       (error-message-string condition))
                               2))
               (`(ok ,compositions)
                (let ((context (append (list :compositions compositions) context)))
                  (pcase arguments
                    ((guard (alist-get 'help options))
                     (list (sinopia-effect-out (concat (concione--usage context) "\n"))))
                    ('nil (list (sinopia-effect-read
                                 sinopia-effect-stdin
                                 (lambda (read)
                                   (pcase read
                                     (`(ok ,text) (concione--sequence context text))
                                     (_ (concione-fail (concione--usage context) 2)))))))
                    (`(,text) (concione--sequence context text))
                    (_ (concione-fail (concione--usage context) 2))))))))))))
    (_ (concione-fail (concione--usage nil) 2))))

(provide 'concione)
;;; concione.el ends here
