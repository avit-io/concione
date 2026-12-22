# Binding verbs in a function

What is done more than once has a name: a `cl-defun` with `&key` in the file of functions of the
gateway. It is in the repository of who composes, not in the ones that offer the verbs: a verb never
calls another object, a function does.

If it is done once, no function is needed: a message with `let*` is enough.

## The function

```elisp
;;; functions.el --- What is done with shop  -*- lexical-binding: t; -*-

(defun branch-of (env)
  "The branch of ENV."
  (if (equal env "prod") "main" env))

(cl-defun ship (&key service (env "prod"))
  "Build what ENV wants of SERVICE."
  (let* ((at      (pin service (branch-of env)))
         (version (send service 'version :at at :env env)))
    (when (string-prefix-p "0." version)
      (fail (format "%s is not ready: %s" service version)))
    (send service 'build :at at :version version)))

(cl-defun versions (&key)
  "The versions of shop, by environment."
  (let ((at (pin shop "main")))
    (mapcar (lambda (env) (list env (shop/version :at at :env env)))
            '("staging" "prod"))))
```

```nix
packages.x86_64-linux.concione = concione.lib.gateway pkgs {
  catalog = ./catalog.eld;      # ((shop . "git+ssh://git.example/shop"))
  functions = ./functions.el;
};
```

## What speaks to the objects

| Form                                    | What it gives                                    |
|-----------------------------------------|--------------------------------------------------|
| `(shop/version :at REF :WORD VALUE…)`   | the answer of a verb, when the object is known   |
| `(send OBJECT 'VERB :at REF …)`         | the same, when the object is a word              |
| `(pin OBJECT BRANCH)`                   | the commit at which the branch is now            |
| `(FUNCTION :WORD VALUE…)`               | the value of another `cl-defun` of the file      |
| `(wait SECONDS)`                        | nothing: it waits, and dry it does not           |
| `(fail TEXT)`                           | nothing: the call ends, and says why             |

The rest is Emacs Lisp, and a call can be in a `mapcar` or a `while` too. An answer is a value of its
type, not a text to be read.

- **Pin once, at the start**, and pass the commit to every verb of that object.
- A word written alone must be said; one written `(env "prod")` may be left out.
- What speaks to the objects is a `cl-defun` with `&key`. A `defun` only helps, and no message calls it.
- **A function does not decide whether the world is changed**: who calls does, with `--yes`. Do not add a
  word for it.
- Check what can be wrong before the first change: nobody undoes what was done. If a verb fails the
  call ends there, and `condition-case` does not catch it.
- After a change to an object, what it would answer is not known in a dry run, which stops there with
  3. Read first, then change, and the dry run sees it all.
- To wait for something use `while` with `wait`, not a function that calls itself.

## The test

Objects made of values: no flake and no network. Each call gives `(OUTPUT ERROR CODE)`.

```elisp
(require 'concione-world)

(defconst shop
  (concione-world-object
   "shop"
   '((:name "version" :autonomy read :gives string
      :asks ((env string :doc "which environment")))
     (("env=staging") . "0.9")
     (("env=prod") . "1.0"))
   '((:name "build" :autonomy write :gives string
      :asks ((version string :doc "what to build")))
     (("version=1.0") . "registry.example/shop:1.0"))))

(defun try-message (text &rest options)
  "The last line that the message TEXT gives with OPTIONS, and the code."
  (pcase-let ((`(,out ,_ ,code)
               (concione-world text :objects (list shop) :options options
                               :functions (with-temp-buffer
                                            (insert-file-contents "functions.el")
                                            (buffer-string)))))
    (list (car (last (split-string out "\n" t))) code)))

(try-message "(ship :service \"shop\")" "--dry-run")
;; => ("(done \"registry.example/shop:1.0\")" 0)

(try-message "(versions)")
;; => ("(done ((\"staging\" \"0.9\") (\"prod\" \"1.0\")))" 0)

(cadr (try-message "(ship :service \"shop\" :env \"staging\")" "--yes"))
;; => 1

(cadr (try-message "(ship :service \"shop\")"))
;; => 2
```

The last one is a call without `--yes`: it stops before it builds.

## In a pipeline

```sh
concione --dry-run '(ship :service "shop")' &&
concione --yes     '(ship :service "shop")' | tail -1
```

The dry run goes on only if it saw it all: 3 is not 0. Use `--story` in a CI, which keeps its standard
error and not the files. The same message is what one sends by hand: the workflow says when, and
decides nothing.
