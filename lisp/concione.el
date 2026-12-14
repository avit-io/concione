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
;;   (OBJECT/VERB (WORD . VALUE)...)   handed over to the flake of OBJECT
;;   (COMPOSITION (WORD . VALUE)...)   a function of the compositions
;;   (catalog)                         what there is
;;   (verbs OBJECT)                    the verbs of OBJECT, and what each says of itself
;;
;; Each step is said as a value, a line of Lisp:
;;   (step (shop/version (env . "staging")) (answered "1.0.7-staging.abcdef"))
;; The answer of a verb that reads is what it printed; of one that writes, whose run is shown
;; as it comes, its last line.  Dry, a verb that reads is asked, and one that writes is read as
;; its prediction, with --predict: it says what it would do, and its last line is the answer,
;; (predicted ...).  An object that a predicted command has changed is not asked again, since
;; what it would answer is not known: the step is (unpredictable), and the dry run ends there.
;; An answer is read as the type that the verb says it gives (:gives), and a composition has
;; that value; a prediction stays a text.
;;
;; The pair `at' is not of the object but of the call: the commit, the branch or the tag at
;; which the object is asked.  A branch or a tag, or the branch of the flake without `at', is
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

(defconst concione-options
  '((dry-run flag "do the readings, and say what would change instead of changing it")
    (yes flag "confirm what asks for it"))
  "The options of a call: they hold for every message.")

(defconst concione-usage
  (concat "usage: concione [--dry-run] [--yes] < MESSAGES\n"
          "       concione [--dry-run] [--yes] '(OBJECT/VERB (WORD . \"VALUE\")...)'\n"
          "the message (catalog) lists what there is, and (verbs OBJECT) the verbs of OBJECT")
  "What is said to a call that is wrong.")

(defun concione--pair-p (pair)
  "Whether PAIR is (KEY . VALUE).
KEY is a symbol, VALUE a string, t for a flag, or a secret."
  (and (consp pair) (symbolp (car pair))
       (or (stringp (cdr pair)) (eq (cdr pair) t) (sinopia-secret-p (cdr pair)))))

(defun concione--pairs-p (pairs)
  "Whether PAIRS is a list of pairs, with one secret at most."
  (and (proper-list-p pairs) (seq-every-p #'concione--pair-p pairs)
       (< (seq-count #'sinopia-secret-p (seq-map #'cdr pairs)) 2)))

(defun concione-messages (text)
  "The messages that TEXT holds, in their order, as a result.
They are read and never evaluated.  After the last one only blanks and
comments may follow: what does not read gives (err REST), with the text from
where the reading stopped."
  (named-let next ((start 0) (messages nil))
    (if (string-match-p "\\`\\(?:[ \t\n]\\|;[^\n]*\\)*\\'" (substring text start))
        (sinopia-ok (reverse messages))
      (pcase (sinopia-try (lambda () (read-from-string text start)))
        (`(ok (,message . ,end)) (next end (cons message messages)))
        (_ (sinopia-err (substring text start)))))))

;;;; Objects

(defun concione--answer (shown k)
  "A continuation for the result of the call of a verb.
On ok it goes on with K of what the verb printed.
Otherwise the plan ends with its code, and shows what it printed unless SHOWN."
  (lambda (result)
    (pcase-exhaustive result
      (`(ok ,text) (funcall k text))
      (`(err (exit ,code ,out ,error))
       (append (unless shown (list (sinopia-effect-out out) (sinopia-effect-say error)))
               (list (sinopia-effect-exit code))))
      (`(err ,reason) (concione-fail (format "[ERROR] nix: %s" (concione-why reason)))))))

(defun concione--go-on (after k value)
  "The plan of K of VALUE, the steps that follow AFTER.
K is the rest of a composition, which runs when the answer comes, after the
first message: an error in it ends the call with 1, and says after what."
  (pcase (sinopia-try (lambda () (funcall k value)))
    (`(ok ,plan) plan)
    (`(err ,condition)
     (concione-fail (format "[ERROR] after %s: %s" after (error-message-string condition))))))

(defun concione--then (message how value k)
  "The plan that says the step of MESSAGE, and then K of VALUE.
HOW is answered or predicted."
  (cons (sinopia-effect-out (format "%S\n" (list 'step message (list how value))))
        (concione--go-on (car message) k value)))

(defun concione--answered (message interface value k)
  "The plan that says the step of MESSAGE answered with VALUE, then K of it.
VALUE is a text.  If INTERFACE gives a type that is not `string', VALUE is read
as that type, and K has the value; one that is not of it ends the call with 1:
the verb has not given what it says.  A secret is not read."
  (let ((gives (plist-get interface :gives)))
    (if (or (not (symbolp gives)) (memq gives '(nil string)) (sinopia-secret-p value))
        (concione--then message 'answered value k)
      (pcase (concione-type-read gives (plist-get interface :types) value)
        (`(ok ,typed) (concione--then message 'answered typed k))
        (_ (concione-fail (format "[ERROR] %s answered %S, which is not %s"
                                  (car message) value gives)))))))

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

(defun concione--commit (object url at k)
  "The plan that goes on with K of the commit at which AT of OBJECT is now.
URL is the address of its flake, AT a branch, a tag or nil for the branch of
the flake.  A whole commit is itself, and nothing is asked."
  (if (and at (string-match-p concione--rev at))
      (funcall k at)
    ;; --refresh: a branch is asked as it is now, not as nix last saw it.
    (list (sinopia-effect-ask
           `("nix" "flake" "metadata" "--refresh" "--json" ,(concione--at-url url at))
           (concione--answer
            nil (lambda (json)
                  (pcase (sinopia-try (lambda () (alist-get 'rev (alist-get 'locked (json-parse-string
                                                                                     json :object-type 'alist)))))
                    (`(ok ,(and rev (pred stringp))) (funcall k rev))
                    (_ (concione-fail (format "[ERROR] %s does not say the commit of %s"
                                              object (or at "its branch")))))))))))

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
             (concione--answer
              nil (lambda (text)
                    (let ((interface (concione--interface text)))
                      ;; ponytail: filled as the plan is done, as :predicted.
                      (when described (setcar described (cons (cons key interface) (car described))))
                      (funcall k interface)))))))))

(defun concione--deliver (context object message call interface k)
  "The plan that hands MESSAGE to the verb of OBJECT; then K.
INTERFACE is what the verb says of itself.
CALL makes the command, of the words to add to those of MESSAGE.  CONTEXT says
whether it is dry, the environment, and the objects a prediction has changed."
  (let ((name (car message))
        (predicted (plist-get context :predicted))
        (missing (seq-remove (lambda (variable) (concione-get variable (plist-get context :env)))
                             (plist-get interface :needs))))
    (cond ((concione--interface-wrong interface)
           (concione-fail (format "[ERROR] %s %s" name (concione--interface-wrong interface))))
          (missing (concione-fail (format "%s wants in the environment: %s" name (string-join missing " "))
                                  2))
          ((and (eq (plist-get interface :autonomy) 'read) (member object (car predicted)))
           (list (sinopia-effect-out (format "%S\n" (list 'step message '(unpredictable))))
                 (sinopia-effect-exit 0)))
          ;; Dry, a verb that reads is asked dry too: it does its readings as ever, and if it
          ;; is not what it says, it says what it would change instead of changing it.
          ((eq (plist-get interface :autonomy) 'read)
           (list (sinopia-effect-ask
                  (apply call (and (plist-get context :dry) '("--dry-run")))
                  (concione--answer
                   nil (lambda (out)
                         (concione--answered message interface
                                             (if (plist-get interface :secret)
                                                 (sinopia-secret (symbol-name name) (string-trim out))
                                               (string-trim out))
                                             k))))))
          ((plist-get context :dry)
           (list (sinopia-effect-ask
                  (funcall call "--predict")
                  (concione--answer
                   nil (lambda (out)
                         (let ((lines (split-string out "\n" t)))
                           (setcar predicted (cons object (car predicted)))
                           (cons (sinopia-effect-out (mapconcat (lambda (line) (concat line "\n"))
                                                                (butlast lines) ""))
                                 (concione--last-line message 'predicted lines k))))))))
          (t (list (sinopia-effect-live
                    (funcall call)
                    (concione--answer
                     t (lambda (out)
                         (concione--last-line message 'answered (split-string out "\n" t) k
                                              interface)))))))))

(defun concione--last-line (message how lines k &optional interface)
  "The plan that says the step of MESSAGE with the last of LINES, then K of it.
HOW is answered or predicted.  A verb that writes answers with its last line:
without one it has not answered, and the call ends with 1.  An answer is read
as the type INTERFACE gives; a prediction stays a text: it says, it
does not give."
  (if lines
      (if (eq how 'answered)
          (concione--answered message interface (car (last lines)) k)
        (concione--then message how (car (last lines)) k))
    (concione-fail (format "[ERROR] %s printed no line, and its last line is its answer" (car message)))))

(defun concione-send (context object verb pairs)
  "The steps that send VERB, with PAIRS, to OBJECT of CONTEXT.
They give its answer.  OBJECT and VERB are names, PAIRS an alist from
symbols to strings or secrets.  The verb is first asked to describe itself."
  (let ((object (format "%s" object))
        (verb (format "%s" verb)))
    (lambda (k)
      (pcase (cdr (assoc object (plist-get context :objects)))
        ('nil (concione-fail (format "no object %s in the catalog" object) 2))
        ((guard (not (concione--pairs-p pairs)))
         (concione-fail (format "not a message: %S" (list 'not-pairs pairs)) 2))
        ;; `at' goes into the address of the flake: a text, never a flag or a secret.
        ((guard (let ((at (assq 'at pairs))) (and at (not (stringp (cdr at))))))
         (concione-fail (format "not a message: %S" (list 'at-not-a-text (assq 'at pairs))) 2))
        (url
         (let* ((at (alist-get 'at pairs))
                (secret (seq-find #'sinopia-secret-p (seq-map #'cdr pairs)))
                (words (seq-keep (pcase-lambda (`(,word . ,value))
                                   (and (not (eq word 'at)) (not (sinopia-secret-p value))
                                        (format "%s=%s" word value)))
                                 pairs)))
           ;; The verb is described and called at one commit: what it said of itself is what
           ;; it is, whatever is pushed meanwhile.
           (concione--commit
            object url at
            (lambda (rev)
              (concione--describe
               context url rev verb
               (lambda (interface)
                 (concione--deliver context object
                                    (cons (intern (concat object "/" verb)) pairs)
                                    (lambda (&rest more)
                                      (let ((argv (concione--argv url rev verb (append words more))))
                                        (if secret (sinopia-effect-input secret argv) argv)))
                                    interface k)))))))))))

(defun concione-pin (context object branch)
  "The steps that give the commit at which BRANCH of OBJECT of CONTEXT is now.
A message sent at that commit finds what it found before, whatever is pushed
on BRANCH meanwhile."
  (let ((object (format "%s" object))
        (branch (format "%s" branch)))
    (lambda (k)
      (pcase (cdr (assoc object (plist-get context :objects)))
        ('nil (concione-fail (format "no object %s in the catalog" object) 2))
        (url (concione--commit object url branch
                               (lambda (rev) (concione--then (list 'pin object branch) 'answered rev k))))))))

(defun concione--verb-names (json)
  "The names of the verbs in JSON, what `nix flake show --json' says of a flake.
A verb is an app that `lib.verbs' made, whose description is \"The verb NAME\":
any other app is not asked anything, since asking runs it."
  (let ((apps (alist-get 'apps (json-parse-string json :object-type 'alist))))
    (seq-sort #'string<
              (seq-uniq
               (seq-mapcat (pcase-lambda (`(,_system . ,named))
                             (seq-keep (pcase-lambda (`(,name . ,app))
                                         (let ((name (symbol-name name)))
                                           (and (listp app)
                                                (equal (alist-get 'description app)
                                                       (concat "The verb " name))
                                                name)))
                                       (and (listp named) named)))
                           (and (listp apps) apps))))))

(defun concione-verbs (context object)
  "The plan that says the verbs of OBJECT of CONTEXT, one a line, to be read back.
Each is (verb OBJECT/VERB INTERFACE), with what the verb says of itself at the
commit at which the branch of the flake is now; one whose description this
gateway does not speak to is (verb OBJECT/VERB (wrong WHY))."
  (let ((object (format "%s" object)))
    (pcase (cdr (assoc object (plist-get context :objects)))
      ('nil (concione-fail (format "no object %s in the catalog" object) 2))
      (url
       (concione--commit
        object url nil
        (lambda (rev)
          (list (sinopia-effect-ask
                 `("nix" "flake" "show" "--json" ,(concione--at-url url rev))
                 (concione--answer
                  nil (lambda (json)
                        (pcase (sinopia-try (lambda () (concione--verb-names json)))
                          (`(ok ,names)
                           (named-let each ((names names))
                             (if (null names)
                                 nil
                               (concione--describe
                                context url rev (car names)
                                (lambda (interface)
                                  (cons (sinopia-effect-out
                                         (format "%S\n" (list 'verb (intern (concat object "/" (car names)))
                                                              (pcase (concione--interface-wrong interface)
                                                                ('nil interface)
                                                                (why (list 'wrong why))))))
                                        (each (cdr names))))))))
                          (_ (concione-fail (format "[ERROR] %s does not say its apps" object))))))))))))))

(defun concione-confirm (context text)
  "The steps that go on only if the call of CONTEXT confirms TEXT, with --yes.
Dry, the confirmation is predicted."
  (lambda (k)
    (cond ((plist-get context :dry) (concione--then (list 'confirm text) 'predicted t k))
          ((plist-get context :yes) (concione--then (list 'confirm text) 'answered t k))
          (t (concione-fail (format "%s: again with --yes, or try with --dry-run" text) 2)))))

(defun concione-wait (context seconds)
  "The steps that wait SECONDS; dry, they say they would, and do not wait."
  (lambda (k)
    (if (plist-get context :dry)
        (concione--then (list 'wait seconds) 'predicted nil k)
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
;; Besides `plan', `use', `done' and `fail', it speaks to the objects with four:
;;   (send OBJECT VERB :WORD VALUE...)  the answer of VERB of OBJECT
;;   (pin OBJECT BRANCH)                the commit at which BRANCH of OBJECT is now
;;   (confirm TEXT)                     it goes on only if the call says --yes
;;   (wait SECONDS)
;; The rest is Lisp: what decides on a value is an `if' or a `cond' of steps, a loop is a
;; function that calls itself.  The context of the call is not the composition's: the gateway
;; gives it to those four.
;;
;; The compositions are the `defun's of their file, which is code, and trusted as a script
;; is; its other forms define what they use, and may `require' what is on the load path.  The
;; four are of the file of the compositions alone: a library that speaks to the objects is
;; given them, as any function is, (shop-release #\='send service), and makes its steps with
;; `sinopia-steps', which is `plan'.  One
;; is called with a message, (ship (service . "shop") (env . "prod")), and its value is said
;; last: (done VALUE).  The words after &optional may be left out, and are then nil; &rest has
;; no names, so a composition cannot have it.

(defun concione--words (words)
  "The pairs of WORDS, :KEY VALUE...: an alist from KEY to VALUE as a string."
  (seq-map (pcase-lambda (`(,key ,value))
             (cons (intern (string-remove-prefix ":" (symbol-name key)))
                   ;; A string goes as it is; any other value as Lisp, which the verb reads back
                   ;; with its type: (commit "0123...") stays a commit.
                   (if (or (stringp value) (sinopia-secret-p value)) value (format "%S" value))))
           (seq-split words 2)))

(defun concione--compositions (context forms)
  "The compositions that FORMS define, in CONTEXT: a result.
Each is (NAME ARGS DOC).
FORMS are evaluated, in order, where `plan', `send', `pin', `confirm' and `wait'
mean what the commentary says, and the last four have CONTEXT."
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
       (eval `(cl-macrolet ((plan (&rest body) (cons 'sinopia-steps body)))
                (cl-flet ((send (object verb &rest words)
                            (concione-send ',context object verb (concione--words words)))
                          (pin (object branch) (concione-pin ',context object branch))
                          (confirm (text) (concione-confirm ',context text))
                          (wait (seconds) (concione-wait ',context seconds)))
                  ,@forms))
             t)
       compositions))))

(defun concione--args (args)
  "The words that ARGS ask: (REQUIRED OPTIONAL), each a list of symbols."
  (let ((optional (memq '&optional args)))
    (list (seq-take-while (lambda (arg) (not (eq arg '&optional))) args)
          (cdr optional))))

(defun concione--compose (composition pairs)
  "The plan of COMPOSITION called with PAIRS.
They give each of its args once, those after &optional if they will: one that
is not given is nil."
  (pcase-let* ((`(,name ,args ,_) composition)
               (`(,required ,optional) (concione--args args))
               (words (seq-map #'car-safe pairs)))
    (if (not (and (concione--pairs-p pairs)
                  (seq-every-p (lambda (word) (memq word (append required optional))) words)
                  (seq-every-p (lambda (word) (memq word words)) required)
                  (= (length words) (length (seq-uniq words)))))
        (concione-fail (format "%s: asks %s" name
                               (string-join (append (seq-map #'symbol-name required)
                                                    (seq-map (lambda (arg) (format "[%s]" arg)) optional))
                                            " "))
                       2)
      ;; An error before the first message, in a translation of the words of the call, is a
      ;; wrong call; after it, the verbs answer for themselves.
      (pcase (sinopia-try
              (lambda ()
                (funcall (apply name (seq-map (lambda (arg) (alist-get arg pairs))
                                              (append required optional)))
                         (lambda (value) (list (sinopia-effect-out (format "%S\n" (list 'done value))))))))
        (`(ok ,plan) plan)
        (`(err ,condition) (concione-fail (format "%s: %s" name (error-message-string condition)) 2))))))

;;;; Receiving

(defun concione--addressee (context message)
  "Who MESSAGE is for, in CONTEXT.
One of (catalog), (verbs OBJECT), (composition COMPOSITION PAIRS),
\(object OBJECT VERB PAIRS), or (err REASON): `not-a-message', or `unknown'
with the head of the message."
  (pcase message
    ('(catalog) '(catalog))
    ((and `(verbs ,(and object (pred symbolp)))
          (guard (assoc (symbol-name object) (plist-get context :objects))))
     (list 'verbs object))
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
  (concat (mapconcat (pcase-lambda (`(,name . ,url)) (format "%S\n" (list 'object (intern name) url)))
                     (plist-get context :objects))
          (mapconcat (lambda (composition) (format "%S\n" (cons 'composition composition)))
                     (plist-get context :compositions))))

(defun concione--message-plan (context message)
  "The plan of MESSAGE in CONTEXT."
  (pcase-exhaustive (concione--addressee context message)
    ('(catalog) (list (sinopia-effect-out (concione--catalog context))))
    (`(verbs ,object) (concione-verbs context object))
    (`(composition ,composition ,pairs) (concione--compose composition pairs))
    (`(object ,object ,verb ,pairs) (funcall (concione-send context object verb pairs) #'ignore))
    (`(err ,reason) (concione-fail (format "not a message: %S" reason) 2))))

(defun concione--sequence (context text)
  "The plan of the messages of TEXT, one after the other.
See `concione-receive'."
  (pcase-exhaustive (concione-messages text)
    ('(ok nil) (concione-fail concione-usage 2))
    (`(ok ,messages)
     ;; ponytail: only to whom each message goes is checked before anything is done; a verb
     ;; or a word that is not there is said when its turn comes.
     (pcase (seq-find (lambda (message) (eq (car (concione--addressee context message)) 'err))
                      messages)
       ('nil (seq-mapcat (lambda (message) (concione--message-plan context message)) messages))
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
rest undone.  --dry-run and --yes hold for every message.  What does not read,
or has not the form of a message, leaves with 2 and nothing is done."
  (pcase (sinopia-try (lambda () (sinopia-flags-parse concione-options
                                                      (sinopia-script-input-argv input))))
    (`(ok (,options ,arguments))
     (concione--with-file
      (plist-get world :catalog) #'concione--objects
      (lambda (objects)
        (concione--with-file
         (plist-get world :compositions) #'concione-messages
         (lambda (forms)
           (let ((context (list :objects objects :env (sinopia-script-input-env input)
                                :dry (alist-get 'dry-run options) :yes (alist-get 'yes options)
                                ;; ponytail: the objects a prediction changed, in a cell that the
                                ;; plan fills as it is done: a plan of a call is done once.
                                :predicted (list nil)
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
                    ('nil (list (sinopia-effect-read
                                 sinopia-effect-stdin
                                 (lambda (read)
                                   (pcase read
                                     (`(ok ,text) (concione--sequence context text))
                                     (_ (concione-fail concione-usage 2)))))))
                    (`(,text) (concione--sequence context text))
                    (_ (concione-fail concione-usage 2))))))))))))
    (_ (concione-fail concione-usage 2))))

(provide 'concione)
;;; concione.el ends here
