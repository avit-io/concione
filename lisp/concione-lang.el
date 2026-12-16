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
;; Such a function, a `cl-defun' with &key, is Emacs Lisp where a call may stand wherever a value is made in order: in
;; `let', `let*', `if', `cond', `and', `or', `progn' and `prog1', in the macros made of them,
;; and among the arguments of a function.  A call cannot stand in a `lambda' or a `while',
;; which Emacs runs by itself: that is said when the file is read, and not halfway.  What has
;; no call in it is given to Emacs as it is.
;;
;; A message is less: texts, calls, `let*' and its names.  It is read, and never given to
;; Emacs.
;;
;; To run is to make steps (`sinopia-steps'): nothing is done here.  Who the objects are, and
;; what a call does, is in a SCOPE, a plist:
;;   :objects       their names, strings
;;   :functions     what is called by words, each (NAME ARGS . _)
;;   :message       whether the language is that of a message
;;   :send          a function of object, verb and words, (:WORD VALUE...), that gives steps
;;   :pin           a function of object and branch, and
;;   :wait          one of seconds, that give steps too
;;   :call          one of the name of a function and its words, that gives steps

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'macroexp)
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

(defun concione-lang--parts (scope form)
  "The forms that FORM evaluates in SCOPE: (IN-ORDER . HIDDEN).
The macros of FORM are expanded.  HIDDEN are those that Emacs evaluates when it
likes, as the body of a `lambda'."
  (pcase (or (concione-lang--call scope form) form)
    (`(,(or 'send 'verb) ,object ,verb ,words)
     (cons (append (unless (stringp object) (list object verb)) (concione-lang--values words)) nil))
    (`(called ,_ ,words) (cons (concione-lang--values words) nil))
    (`(pin ,object ,branch) (list (list object branch)))
    (`(fail ,text ,code) (list (list text code)))
    (`(wrong ,_) nil)
    ((pred atom) nil)
    (`(quote . ,_) nil)
    (`(function (lambda ,_ . ,body)) (cons nil body))
    (`(function . ,_) nil)
    (`(,(or 'let 'let*) ,bindings . ,body)
     (list (append (seq-map (lambda (binding) (car (cdr-safe binding))) bindings) body)))
    (`(cond . ,clauses) (list (apply #'append clauses)))
    (`(,(or 'if 'and 'or 'progn 'prog1) . ,forms) (list forms))
    ;; Any other form that is not a function has an order of its own.
    ((and `(,head . ,forms) (guard (or (not (symbolp head)) (special-form-p head))))
     (cons nil (seq-filter #'consp forms)))
    (`(,_ . ,arguments) (list (if (proper-list-p arguments) arguments nil)))))

(defun concione-lang-calls-p (scope form)
  "Whether FORM, with its macros expanded, has a call of SCOPE in it."
  (or (concione-lang--call scope form)
      (pcase-let ((`(,in-order . ,hidden) (concione-lang--parts scope form)))
        (seq-some (lambda (part) (concione-lang-calls-p scope part)) (append in-order hidden)))))

(defun concione-lang--in-place (form bodies)
  "FORM with each call of one of BODIES as a `let' of its body.
BODIES are (NAME ARGS . BODY), each."
  (pcase form
    ((or (pred atom) `(quote . ,_)) form)
    ((and `(funcall ,name . ,arguments) (let `(,_ ,args . ,body) (assq name bodies)))
     `(let ,(seq-mapn #'list args (concione-lang--in-place arguments bodies)) ,@body))
    (`(,first . ,rest)
     (cons (concione-lang--in-place first bodies) (concione-lang--in-place rest bodies)))))

(defun concione-lang-expand (form)
  "FORM with its macros expanded, as the other functions of the language want it.
`pcase' makes a `lambda' of a body that it reaches by more than one way, under a
name that is in no source: each goes back where it is called."
  (named-let expand ((form (macroexpand-all form)))
    (pcase form
      ((or (pred atom) `(quote . ,_)) form)
      (`(,(and head (or 'let 'let*)) ,(and bindings (pred proper-list-p)) . ,body)
       (let* ((made (seq-filter (lambda (binding)
                                  (pcase binding
                                    (`(,(and name (pred symbolp)) (function (lambda . ,_)))
                                     (not (eq name (intern-soft (symbol-name name)))))))
                                bindings))
              (bodies (seq-map (pcase-lambda (`(,name (,_ (,_ ,args . ,body)))) `(,name ,args ,@(expand body))) made)))
         `(,head ,(expand (seq-difference bindings made #'eq))
                 ,@(concione-lang--in-place (expand body) bodies))))
      (`(,first . ,rest) (cons (expand first) (expand rest))))))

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

(defun concione-lang--asks (args)
  "What a function of ARGS asks, as it is said."
  (pcase-let ((`(,required ,optional) (concione-lang-args args)))
    (string-join (append (seq-map (lambda (arg) (format ":%s" arg)) required)
                         (seq-map (pcase-lambda (`(,arg . ,_)) (format "[:%s]" arg)) optional))
                 " ")))

(defun concione-lang--call-wrong (scope call)
  "Why the words of CALL are not right in SCOPE, or nil.
The words of a verb are the verb's to say: here only that they are words, and
that :at is among them."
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
         (format "%s: %s; asks %s" name why (concione-lang--asks args)))))
    (`(,(or 'verb 'send) ,object ,verb ,words)
     (when-let* ((why (or (concione-lang--words-wrong words)
                          (unless (plist-member words :at)
                            "says no :at, a branch, a tag or a commit, as :at \"BRANCH\""))))
       (if (eq (car call) 'verb) (format "%s/%s: %s" object verb why)
         (format "(send %S %S ...): %s" object verb why))))))

(defun concione-lang-wrong (scope form)
  "Why FORM, of a function, cannot run in SCOPE; or nil.
The macros of FORM are expanded."
  (when (concione-lang-calls-p scope form)
    (pcase-let ((`(,in-order . ,hidden) (concione-lang--parts scope form)))
      (or (concione-lang--call-wrong scope (concione-lang--call scope form))
          ;; Its value would be seen here and not by Emacs, which has it as dynamic.
          (when-let* ((name (and (memq (car-safe form) '(let let*))
                                 (seq-find #'special-variable-p (seq-map (lambda (one) (car (ensure-list one))) (nth 1 form))))))
            (format "%s is a variable of Emacs, and a let with a call in it cannot bind it" name))
          (when-let* ((part (seq-find (lambda (part) (concione-lang-calls-p scope part)) hidden)))
            (format "%S is in a %s, which Emacs runs by itself: a function goes round by calling itself"
                    (concione-lang--first-call scope part) (if (memq (car form) '(function)) 'lambda (car form))))
          (seq-some (lambda (part) (concione-lang-wrong scope part)) in-order)))))

(defun concione-lang--first-call (scope form)
  "The first call of SCOPE in FORM."
  (if (concione-lang--call scope form) form
    (pcase-let ((`(,in-order . ,hidden) (concione-lang--parts scope form)))
      (seq-some (lambda (part) (concione-lang--first-call scope part)) (append in-order hidden)))))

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
         ((and `(verb ,object ,_ ,words) call)
          (cond ((not (member object (plist-get scope :objects))) (format "%s: not in the catalog" (car form)))
                ((concione-lang--call-wrong scope call))
                (t (funcall each (concione-lang--values words) names))))
         ((and `(called ,_ ,words) call)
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

(defun concione-lang--value (scope form env)
  "The value of FORM, which has no call of SCOPE in it.
ENV says the variables."
  (if (plist-get scope :message)
      (pcase form
        ((pred stringp) form)
        ((guard (assq form env)) (alist-get form env))
        (_ (error "%S: not a value" form)))
    ;; The `t' at the end: the variables are lexical, also when there is none.
    (eval form (append env '(t)))))

(defun concione-lang--object (scope form env)
  "The object that FORM says in SCOPE, where ENV says the variables."
  (if (and (symbolp form) (not (assq form env)) (member (symbol-name form) (plist-get scope :objects)))
      `',form
    form))

(defun concione-lang--in-order (scope forms env function)
  "The steps of FORMS in SCOPE and ENV, in order, then those of FUNCTION.
It takes the list of their values."
  (named-let next ((forms forms) (values nil))
    (if (null forms)
        (funcall function (reverse values))
      (sinopia-steps-use (concione-lang-steps scope (car forms) env)
                         (lambda (value) (next (cdr forms) (cons value values)))))))

(defun concione-lang--said (words values)
  "WORDS, (:WORD FORM...), with VALUES in the place of their forms."
  (apply #'append (seq-mapn (lambda (word value) (list (car word) value)) (seq-split words 2) values)))

(defun concione-lang-steps (scope form env)
  "The steps that give the value of FORM in SCOPE.
ENV, an alist, says the variables.  The macros of FORM are expanded."
  (let ((run (lambda (form) (concione-lang-steps scope form env)))
        (in-order (lambda (forms function) (concione-lang--in-order scope forms env function)))
        (ask (lambda (what) (plist-get scope what))))
    (pcase (or (concione-lang--call scope form) form)
      ;; Nothing is evaluated before its turn: an error is of the step it is in.
      ((guard (not (concione-lang-calls-p scope form)))
       (lambda (k) (funcall k (concione-lang--value scope form env))))
      (`(verb ,object ,verb ,words)
       (funcall in-order (concione-lang--values words)
                (lambda (values) (funcall (funcall ask :send) object verb (concione-lang--said words values)))))
      (`(send ,object ,verb ,words)
       (funcall in-order (cl-list* (concione-lang--object scope object env) verb (concione-lang--values words))
                (pcase-lambda (`(,object ,verb . ,values))
                  (funcall (funcall ask :send) object verb (concione-lang--said words values)))))
      (`(called ,name ,words)
       (funcall in-order (concione-lang--values words)
                (lambda (values) (funcall (funcall ask :call) name (concione-lang--said words values)))))
      (`(pin ,object ,branch)
       (if (plist-get scope :message)
           (sinopia-steps-use (funcall run branch) (lambda (branch) (funcall (funcall ask :pin) object branch)))
         (funcall in-order (list (concione-lang--object scope object env) branch)
                  (lambda (values) (apply (funcall ask :pin) values)))))
      (`(wait ,seconds) (funcall in-order (list seconds) (lambda (values) (funcall (funcall ask :wait) (car values)))))
      (`(fail ,text ,code) (funcall in-order (list text code) (lambda (values) (apply #'sinopia-steps-fail values))))
      (`(let* ,bindings . ,body)
       (named-let next ((bindings bindings) (env env))
         (if (null bindings)
             (concione-lang-steps scope (macroexp-progn body) env)
           (pcase-let ((`(,name ,value) (ensure-list (car bindings))))
             (sinopia-steps-use (concione-lang-steps scope value env)
                                (lambda (value) (next (cdr bindings) (cons (cons name value) env))))))))
      (`(let ,bindings . ,body)
       (let ((bindings (seq-map #'ensure-list bindings)))
         (funcall in-order (seq-map #'cadr bindings)
                  (lambda (values)
                    (concione-lang-steps scope (macroexp-progn body)
                                         (append (seq-mapn (lambda (binding value) (cons (car binding) value)) bindings values)
                                                 env))))))
      ;; The last form is in the tail: each round of a loop would nest one more, else.
      (`(progn ,last) (funcall run last))
      (`(progn ,first . ,rest) (sinopia-steps-use (funcall run first) (lambda (_) (funcall run (macroexp-progn rest)))))
      (`(prog1 . ,forms) (funcall in-order forms (lambda (values) (sinopia-steps-done (car values)))))
      (`(if ,condition ,then . ,else)
       (sinopia-steps-use (funcall run condition)
                          (lambda (value) (funcall run (if value then (macroexp-progn else))))))
      (`(cond (,condition . ,body) . ,rest)
       (sinopia-steps-use (funcall run condition)
                          (lambda (value)
                            (cond ((not value) (funcall run (if rest `(cond ,@rest) nil)))
                                  (body (funcall run (macroexp-progn body)))
                                  (t (sinopia-steps-done value))))))
      (`(and ,first . ,rest)
       (sinopia-steps-use (funcall run first)
                          (lambda (value) (if (and value rest) (funcall run `(and ,@rest)) (sinopia-steps-done value)))))
      (`(or ,first . ,rest)
       (sinopia-steps-use (funcall run first)
                          (lambda (value) (if (or value (null rest)) (sinopia-steps-done value) (funcall run `(or ,@rest))))))
      (`(,function . ,arguments)
       (funcall in-order arguments (lambda (values) (lambda (k) (funcall k (apply function values)))))))))

(provide 'concione-lang)
;;; concione-lang.el ends here
