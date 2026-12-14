;;; concione-type.el --- The types of the words of the verbs  -*- lexical-binding: t; -*-

;;; Commentary:
;; A type is a name.  `string' and `nat' are there; the others are declared, as data:
;;
;;   (environment (staging) (prod))
;;   (target (branch (name ref)) (commit (rev commit)))
;;   (commit :string (= 40 (any "0-9a-f")))
;;
;; The first two are sums, the ones of Sinopia (`sinopia-data'): their constructors, each a tag
;; and its fields, and a value is the list (TAG ARGUMENT ...).  A field is (NAME TYPE), or NAME
;; alone, a string.  The third is a string that keeps a form, written in `rx': the form is its
;; invariant.
;;
;; On the command line a value is text.  A string, with or without a form, is itself; a nat is
;; its digits; a value of a sum is Lisp, read and never evaluated: staging, or
;; (commit "0123...").  A constructor without fields may be its tag alone, here and inside.
;;
;; The types are declared once, by who they belong to: a repository declares the types of its
;; verbs, and takes the general ones from a library that declares them, as values.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'sinopia-sum)

(defconst concione-type-base '(string nat)
  "The types that are there without a declaration.")

(defun concione-type--fields (constructor)
  "The fields of CONSTRUCTOR, (TAG FIELD ...), each as (NAME TYPE)."
  (seq-map (lambda (field) (if (consp field) field (list field 'string))) (cdr constructor)))

(defun concione-type--string-p (declaration)
  "Whether DECLARATION is of a string that keeps a form: (NAME :string FORM)."
  (eq (nth 1 declaration) :string))

(defun concione-type--referred (declaration)
  "The names of the types the fields of DECLARATION are of."
  (unless (concione-type--string-p declaration)
    (seq-mapcat (lambda (constructor) (seq-map #'cadr (concione-type--fields constructor)))
                (cdr declaration))))

(defun concione-type--declaration-wrong (declaration)
  "Why DECLARATION is not one, by itself, or nil if it is."
  (pcase declaration
    ((and `(,(pred symbolp) :string ,form) (guard (eq (car (sinopia-try (lambda () (rx-to-string form t)))) 'err)))
     (format "the form of %s is not one of rx" (car declaration)))
    (`(,(pred symbolp) :string ,_) nil)
    (`(,(and name (pred symbolp)) . ,(and constructors (pred consp) (pred proper-list-p)))
     (seq-some (lambda (constructor)
                 (pcase constructor
                   ((and `(,(pred symbolp) . ,(pred proper-list-p))
                         (guard (seq-every-p (lambda (field)
                                               (pcase field
                                                 ((pred symbolp) t)
                                                 (`(,(pred symbolp) ,(pred symbolp)) t)))
                                             (cdr constructor))))
                    nil)
                   (_ (format "%S is not a constructor of %s" constructor name))))
               constructors))
    (_ (format "%S is not a declaration of a type" declaration))))

(defun concione-type-wrong (names types)
  "Why the types NAMES are not all known in TYPES, or nil.
TYPES are the declarations.
A type is known if it is of the base, or declared well with the types of its
fields known."
  (named-let next ((names names) (seen nil))
    (pcase names
      ('nil nil)
      (`(,name . ,rest)
       (cond ((or (memq name concione-type-base) (memq name seen)) (next rest seen))
             ((not (symbolp name)) (format "%S is not the name of a type" name))
             ((not (assq name types)) (format "%s is not declared" name))
             ((concione-type--declaration-wrong (assq name types)))
             (t (next (append (concione-type--referred (assq name types)) rest) (cons name seen))))))))

(defun concione-type-used (names types)
  "The declarations in TYPES of NAMES, and of the types of their fields.
Each once."
  (named-let next ((names names) (used nil))
    (pcase names
      ('nil (reverse used))
      (`(,name . ,rest)
       (let ((declaration (assq name types)))
         (if (or (null declaration) (memq declaration used))
             (next rest used)
           (next (append rest (concione-type--referred declaration)) (cons declaration used))))))))

(defun concione-type-card (name types)
  "The card of Sinopia of the sum NAME of TYPES."
  (sinopia-data name (seq-map (lambda (constructor)
                                (cons (car constructor) (seq-map #'car (concione-type--fields constructor))))
                              (cdr (assq name types)))))

(defun concione-type-value (name types value)
  "VALUE, if it is of the type NAME of TYPES, as Sinopia has it: a result.
A constructor without fields may be its tag alone: it becomes (TAG)."
  (let ((declaration (assq name types)))
    (cond ((eq name 'string)
           (if (stringp value) (sinopia-ok value) (sinopia-err name)))
          ((eq name 'nat)
           (if (funcall (sinopia-card-pred sinopia-nat) value) (sinopia-ok value) (sinopia-err name)))
          ((concione-type--string-p declaration)
           (if (and (stringp value)
                    (string-match-p (rx-to-string `(seq bos ,(nth 2 declaration) eos) t) value))
               (sinopia-ok value)
             (sinopia-err name)))
          (t
           (let ((value (if (and value (symbolp value)) (list value) value)))
             (if (not (funcall (sinopia-card-pred (concione-type-card name types)) value))
                 (sinopia-err name)
               (named-let fields ((fields (concione-type--fields (assq (car value) (cdr declaration))))
                                  (arguments (cdr value))
                                  (done nil))
                 (if (null fields)
                     (sinopia-ok (cons (car value) (reverse done)))
                   (pcase (concione-type-value (cadr (car fields)) types (car arguments))
                     (`(ok ,argument) (fields (cdr fields) (cdr arguments) (cons argument done)))
                     (_ (sinopia-err name)))))))))))

(defun concione-type-shape (name types)
  "How a value of the type NAME of TYPES is made, to say to who gave another.
A text that begins with \": \", or empty for a string, which any text is."
  (let ((declaration (assq name types)))
    (cond ((eq name 'nat) ": digits")
          ((concione-type--string-p declaration) (format ": %S" (nth 2 declaration)))
          (declaration (concat ": one of " (mapconcat #'prin1-to-string (cdr declaration) " ")))
          (t ""))))

(defun concione-type-read (name types text)
  "The value of the type NAME of TYPES that TEXT says, as a result.
TEXT is from the command line.
A string is TEXT; a nat its digits; a value of a sum is read, never evaluated."
  (cond ((or (eq name 'string) (concione-type--string-p (assq name types)))
         (concione-type-value name types text))
        ((eq name 'nat)
         (if (string-match-p "\\`[0-9]+\\'" text) (sinopia-ok (string-to-number text)) (sinopia-err name)))
        (t
         (pcase (sinopia-try (lambda () (read-from-string text)))
           ((and `(ok (,value . ,end)) (guard (string-blank-p (substring text end))))
            (concione-type-value name types value))
           (_ (sinopia-err name))))))

(provide 'concione-type)
;;; concione-type.el ends here
