;;; concione-lang.el --- One language, for a message and for the functions it calls  -*- lexical-binding: t; -*-

;;; Commentary:
;; A verb is called as a function is, with its words by name; the value of a call goes where
;; a value goes, and `let*' gives it a name:
;;
;;   (let* ((at (pin shop "main")))
;;     (shop/build :at at :version (shop/version :at at :env "prod")))
;;
;; What speaks to the objects, the calls:
;;   (OBJECT/VERB :at REF :WORD VALUE...)   the answer of VERB of OBJECT at REF
;;   (send OBJECT VERB :at REF ...)         the same, when OBJECT or VERB is a value
;;   (pin OBJECT BRANCH)                    the commit at which BRANCH of OBJECT is now
;;   (wait SECONDS)
;;   (fail TEXT [CODE])                     the end, and why
;;   (FUNCTION :WORD VALUE...)              the value of a function that is called by its words
;;
;; An object is called by its name, shop, unless a variable of that name is nearer.
;;
;; Such a function, a `cl-defun' with &key, is Emacs Lisp, and Emacs runs it, in a thread of
;; its own: at a call it stops, and goes on when the value comes.  So a call may stand
;; wherever a form is evaluated, in a `mapcar' and a `while' too.  Each is looked at when the
;; file is read: one that is not written right is said then, and not halfway.
;;
;; A message is less: texts, calls, `let*' and its names.  It is read, and never given to
;; Emacs.
;;
;; To run is to make steps (`sinopia-steps'): nothing is done here.  Who the objects are, and
;; what a call does, is in a SCOPE, a plist:
;;   :objects       their names, strings
;;   :functions     what is called by words, each (NAME ARGS . _)
;;   :send          a function of object, verb and words, (:WORD VALUE...), that gives steps
;;   :pin           a function of object and branch, and
;;   :wait          one of seconds, that give steps too
;;   :call          one of the name of a function and its words, that gives steps

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'sinopia-steps)

;;;; What is a call

(defconst concione-lang--own '(send pin wait fail)
  "The heads of the calls that are not of an object or of a function.")

(defun concione-lang--verb (head)
  "The (OBJECT VERB), strings, that the symbol HEAD names as OBJECT/VERB, or nil.
A function of Emacs with a slash in its name is that function."
  (when (and (symbolp head) (not (fboundp head)))
    (pcase (split-string (symbol-name head) "/")
      ((and names `(,object ,verb) (guard (not (or (string-empty-p object) (string-empty-p verb)))))
       names))))

(defun concione-lang--call (scope form)
  "The call that FORM is in SCOPE, or nil.
One of (send OBJECT VERB WORDS), (pin OBJECT BRANCH), (wait SECONDS),
\(fail TEXT CODE), (verb OBJECT VERB WORDS), (called NAME WORDS), or
\(wrong FORM), which begins as one and is not."
  (pcase form
    (`(send ,object ,verb . ,(and words (pred proper-list-p))) (list 'send object verb words))
    (`(pin ,_ ,_) form)
    (`(wait ,_) form)
    ((or `(fail ,text) `(fail ,text ,code)) (list 'fail text code))
    (`(,(pred (lambda (head) (memq head concione-lang--own))) . ,_) (list 'wrong form))
    (`(,(and head (pred symbolp) (pred identity)) . ,(and words (pred proper-list-p)))
     (if (assq head (plist-get scope :functions)) (list 'called head words)
       (pcase (concione-lang--verb head)
         (`(,object ,verb) (list 'verb object verb words)))))))

(defun concione-lang--values (words)
  "The values of WORDS, (:WORD VALUE...)."
  (seq-map #'cadr (seq-split words 2)))

(defun concione-lang--verbs (form)
  "The symbols of FORM that name a verb, as OBJECT/VERB."
  (seq-filter (lambda (atom) (and atom (concione-lang--verb atom))) (flatten-tree form)))

(defun concione-lang-read (scope form)
  "FORM, of a function of SCOPE, as Emacs runs it: (FORM . CALLS).
Each call is a macro, that becomes `concione-lang--ask'; CALLS are those there
are, as `concione-lang--call' gives them, in the order they are written.  A call
that is not written right, or to an object that is not there, is an error."
  (let* ((calls nil)
         (asks (lambda (head)
                 (lambda (&rest rest)
                   (let ((call (concione-lang--call scope (cons head rest))))
                     (when-let* ((why (concione-lang--call-wrong scope call))) (error "%s" why))
                     (push call calls)
                     (pcase call
                       (`(called ,name ,words) `(concione-lang--ask :call ',name (list ,@words)))
                       (`(,(or 'verb 'send) ,object ,verb ,words)
                        `(concione-lang--ask :send ,object ,verb (list ,@words)))
                       (`(fail . ,rest) `(throw 'concione-lang--end (list 'fail ,@rest)))
                       (`(,what . ,rest) `(concione-lang--ask ,(intern (format ":%s" what)) ,@rest)))))))
         (heads (append concione-lang--own (seq-map #'car (plist-get scope :functions))
                        (concione-lang--verbs form)))
         (form (macroexpand-all form (seq-map (lambda (head) (cons head (funcall asks head))) heads))))
    (cons form (nreverse calls))))

;;;; What is wrong, before anything is run

(defun concione-lang-args (args)
  "The words that ARGS, (&key WORD...), ask: (REQUIRED OPTIONAL).
One written alone must be said; one written (WORD DEFAULT) may be left out."
  (let ((words (cdr args)))
    (list (seq-filter #'symbolp words) (seq-filter #'consp words))))

(defun concione-lang--words-wrong (words)
  "Why WORDS are not (:WORD VALUE...), or nil."
  (named-let next ((rest words) (seen nil))
    (pcase rest
      ('nil nil)
      ;; How a word was written: a pair, as (at . "main").
      (`((,(and word (pred symbolp)) . ,(and value (pred stringp))) . ,_)
       (format "%S is not a word: write :%s %S" (car rest) word value))
      (`(,(and word (pred keywordp)) . ,after)
       (cond ((null after) (format "%s has no value after it" word))
             ((memq word seen) (format "says %s twice" word))
             (t (next (cdr after) (cons word seen)))))
      (`(,found . ,_) (format "%S is not a word: a word is :WORD, and its value is after it" found)))))

(defun concione-lang--words (args)
  "What a function of ARGS asks, as it is said."
  (pcase-let ((`(,required ,optional) (concione-lang-args args)))
    (string-join (append (seq-map (lambda (arg) (format ":%s" arg)) required)
                         (seq-map (pcase-lambda (`(,arg . ,_)) (format "[:%s]" arg)) optional))
                 " ")))

(defun concione-lang--call-wrong (scope call)
  "Why CALL is not right in SCOPE, or nil.
Its object is in the catalog.  The verbs of an object and their words are the
object's to say: here only that they are words, and that :at is among them."
  (pcase call
    (`(wrong (,head . ,_))
     (format "%S is not a call: %s" (cadr call)
             (pcase-exhaustive head
               ('send "(send OBJECT VERB :at REF :WORD VALUE...)") ('pin "(pin OBJECT BRANCH)")
               ('wait "(wait SECONDS)") ('fail "(fail TEXT)"))))
    (`(called ,name ,words)
     (let* ((args (nth 1 (assq name (plist-get scope :functions))))
            (asked (seq-map (lambda (arg) (intern (format ":%s" (or (car-safe arg) arg)))) (cdr args))))
       (when-let* ((why (or (concione-lang--words-wrong words)
                            (when-let* ((word (seq-find (lambda (word) (not (memq word asked)))
                                                        (seq-map #'car (seq-split words 2)))))
                              (format "asks no %s" word))
                            (when-let* ((arg (seq-find (lambda (arg) (not (plist-member words (intern (format ":%s" arg)))))
                                                       (car (concione-lang-args args)))))
                              (format "says no :%s" arg)))))
         (format "%s: %s; asks %s" name why (concione-lang--words args)))))
    (`(,(or 'verb 'send) ,object ,verb ,words)
     (when-let* ((why (or (concione-lang--words-wrong words)
                          (unless (plist-member words :at)
                            "says no :at, a branch, a tag or a commit, as :at \"BRANCH\"")
                          ;; The object of a `send' is a value: it is known as it runs.
                          (unless (or (eq (car call) 'send) (member object (plist-get scope :objects)))
                            "not in the catalog"))))
       (if (eq (car call) 'verb) (format "%s/%s: %s" object verb why)
         (format "(send %S %S ...): %s" object verb why))))))

(defun concione-lang-message-wrong (scope form &optional names)
  "Why FORM is not of the language of the messages in SCOPE, or nil.
NAMES are those that a `let*' around it gives."
  (let ((each (lambda (forms names)
                (seq-some (lambda (form) (concione-lang-message-wrong scope form names)) forms))))
    (pcase form
      ((pred stringp) nil)
      ((and (pred symbolp) (guard (memq form names))) nil)
      ((pred atom) (format "%s: not a value here; a text is written %S" form (format "%s" form)))
      (`(let* ,(and bindings (pred proper-list-p)) . ,(and body (pred consp) (pred proper-list-p)))
       (named-let next ((bindings bindings) (names names))
         (pcase bindings
           ('nil (funcall each body names))
           (`((,(and name (pred symbolp) (pred identity) (guard (not (or (eq name t) (keywordp name))))) ,value) . ,rest)
            (or (concione-lang-message-wrong scope value names) (next rest (cons name names))))
           (`(,found . ,_) (format "%S: a name of let* is (NAME VALUE)" found)))))
      (_
       (pcase (concione-lang--call scope form)
         ((and `(pin ,object ,branch) (guard (symbolp object)))
          (if (member (symbol-name object) (plist-get scope :objects))
              (concione-lang-message-wrong scope branch names)
            (format "%s: not in the catalog" object)))
         ((and (or `(verb ,_ ,_ ,words) `(called ,_ ,words)) call)
          (or (concione-lang--call-wrong scope call) (funcall each (concione-lang--values words) names)))
         (_ (if (symbolp (car form)) (format "%s: not in the catalog" (car form)) (format "%S: not a message" form))))))))

(defun concione-lang-asked (form scope)
  "The calls of verbs in FORM, a message of SCOPE, as known before it runs.
Each is (OBJECT VERB AT WORDS): AT a text, WORDS an alist from each word to its
text, or to `later' if its value is an answer.  One whose :at is an answer is
left out."
  (cl-labels
      ((known (form names)
         (pcase form
           ((pred stringp) form)
           ((pred symbolp) (alist-get form names))
           (`(pin ,_ ,branch) (known branch names))))
       (asked (form names)
         (pcase form
           ((pred atom) nil)
           (`(let* ,bindings . ,body)
            (named-let next ((bindings bindings) (names names) (done nil))
              (pcase bindings
                ('nil (append done (seq-mapcat (lambda (form) (asked form names)) body)))
                (`((,name ,value) . ,rest)
                 (next rest (cons (cons name (known value names)) names) (append done (asked value names)))))))
           (_
            (pcase (concione-lang--call scope form)
              (`(called ,_ ,words)
               (seq-mapcat (lambda (value) (asked value names)) (concione-lang--values words)))
              (`(verb ,object ,verb ,words)
               (append
                (seq-mapcat (lambda (value) (asked value names)) (concione-lang--values words))
                (when-let* ((at (known (plist-get words :at) names)))
                  (list (list object verb at
                              (seq-keep (pcase-lambda (`(,word ,value))
                                          (unless (eq word :at)
                                            (cons (intern (substring (symbol-name word) 1))
                                                  (or (and (atom value) (known value names)) 'later))))
                                        (seq-split words 2)))))))))))) 
    (asked form nil)))

;;;; To run

(defvar concione-lang--asks nil
  "How the function that runs in this thread asks for the steps of a call.")

(defun concione-lang--ask (what &rest arguments)
  "The value of the call WHAT of ARGUMENTS: the function waits here for it."
  (funcall concione-lang--asks what arguments))

(defun concione-lang-run (scope form env)
  "The steps of FORM, as `concione-lang-read' gives it, in SCOPE and ENV.
A thread runs it, and waits at each call.  The two take turns: what it says is
in SAID, what it is answered in ANSWER, a list of the value.
shortcut: if the steps of a call end the plan, its thread waits until Emacs
exits; end it when the gateway lives in an Emacs that stays open."
  (lambda (k)
    (let* ((mutex (make-mutex)) (turn (make-condition-variable mutex))
           (said nil) (answer nil) (next nil)
           ;; An object is a variable with its name, and one that is nearer hides it.
           (env (append env (seq-map (lambda (name) (cons (intern name) (intern name))) (plist-get scope :objects))
                        ;; The variables are lexical, also when there is none.
                        '(t)))
           (ask (lambda (what arguments)
                  (with-mutex mutex
                    (setq answer nil said (list 'ask what arguments))
                    (condition-notify turn t)
                    (while (null answer) (condition-wait turn))
                    (car answer)))))
      (setq next
            (lambda ()
              (with-mutex mutex (while (null said) (condition-wait turn)))
              (pcase-exhaustive (prog1 said (setq said nil))
                (`(done ,value) (funcall k value))
                (`(error ,why) (signal (car why) (cdr why)))
                (`(fail . ,why) (funcall (apply #'sinopia-steps-fail why) k))
                (`(ask ,what ,arguments)
                 (funcall (apply (plist-get scope what) arguments)
                          (lambda (value)
                            (with-mutex mutex (setq answer (list value)) (condition-notify turn t))
                            (funcall next)))))))
      (make-thread (lambda ()
                     (let* ((concione-lang--asks ask)
                            (end (catch 'concione-lang--end
                                   (condition-case why (list 'done (eval form env))
                                     (error (list 'error why))))))
                       (with-mutex mutex (setq said end) (condition-notify turn t)))))
      (funcall next))))

(defun concione-lang-steps (scope form names)
  "The steps that give the value of FORM, a message of SCOPE.
NAMES, an alist, are those of the `let*' around it."
  (let ((words (lambda (words function)
                 (named-let next ((words words) (said nil))
                   (if (null words) (funcall function (reverse said))
                     (sinopia-steps-use (concione-lang-steps scope (cadr words) names)
                                        (lambda (value) (next (cddr words) (cl-list* value (car words) said)))))))))
    (pcase (concione-lang--call scope form)
      ((guard (atom form)) (sinopia-steps-done (if (stringp form) form (alist-get form names))))
      ((guard (eq (car form) 'let*))
       (named-let next ((bindings (nth 1 form)) (names names))
         (if (null bindings)
             (named-let each ((body (cddr form)))
               (let ((steps (concione-lang-steps scope (car body) names)))
                 (if (cdr body) (sinopia-steps-use steps (lambda (_) (each (cdr body)))) steps)))
           (sinopia-steps-use (concione-lang-steps scope (cadar bindings) names)
                              (lambda (value) (next (cdr bindings) (cons (cons (caar bindings) value) names)))))))
      (`(verb ,object ,verb ,given)
       (funcall words given (lambda (said) (funcall (plist-get scope :send) object verb said))))
      (`(called ,name ,given) (funcall words given (lambda (said) (funcall (plist-get scope :call) name said))))
      (`(pin ,object ,branch)
       (sinopia-steps-use (concione-lang-steps scope branch names)
                          (lambda (branch) (funcall (plist-get scope :pin) object branch)))))))

(provide 'concione-lang)
;;; concione-lang.el ends here
