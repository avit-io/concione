# Offering a verb

A repository that answers has a script, `verbs.el`, and a package of its flake, `object`. The names
of the verbs are in the script, and nowhere else.

## In order

1. **Is it needed?** A repository offers what someone asks, and no more. A verb does one thing and
   gives its value: who calls binds them.
2. **Does it read or write?** If it changes anything outside of itself, a file, a registry, a
   cluster, it is `write`. A verb that says `read` and tries to change something is stopped.
3. **The interface**, then the function, then the test, as below.
4. **Try it by hand**: `nix run .#object -- describe`, then
   `nix run .#object -- version env=prod`. One that writes, first with `--predict`. A new file is
   seen by Nix only after `git add`.

## The script

```elisp
;;; verbs.el --- The verbs of shop  -*- lexical-binding: t; -*-
(require 'concione-verb)

(defconst shop-types
  '((environment (staging) (prod))
    (version :string (seq (+ digit) "." (+ digit))))
  "The types of the words of shop.")

(defconst shop-version
  '(:name "version" :interface "1.0" :autonomy read
    :doc "The version for an environment."
    :asks ((env environment :doc "which environment"))
    :gives version))

(defun shop-version (pairs _input)
  "The version for the environment of PAIRS: its last tag."
  (concione-ask (list "git" "describe" "--abbrev=0"
                      (concione-name (alist-get 'env pairs)))))

(defconst shop-build
  '(:name "build" :interface "1.0" :autonomy write
    :doc "Build the image of a version and push it: where it is."
    :asks ((version version :doc "what to build"))
    :gives string))

(defun shop-build (pairs _input)
  "Push the image of the version of PAIRS."
  (let ((image (concat "registry.example/shop:" (alist-get 'version pairs))))
    (concione-live (list "docker" "push" image))
    image))

(concione-verb-main
 (list (cons shop-version #'shop-version)
       (cons shop-build #'shop-build))
 shop-types)
```

```nix
packages.x86_64-linux.object = concione.lib.object pkgs {
  inherit self;                       # the script is ./verbs.el
  programs = [ pkgs.git pkgs.docker ];  # what the verbs run
};
```

## What it is made of

- **A word** is `(NAME TYPE :doc TEXT)`. The types there are: `string` and `nat`. The others are
  declared: a sum, `(environment (staging) (prod))`, or a string with a form, in `rx`.
- **The function** has the words, each a value of its type, and the input. A value of a sum is a
  list, `(prod)`: `concione-name` gives its name. What the function returns is what the verb gives.
- **What it may call** is Emacs Lisp and this, never a name of Sinopia:

| Function                            | What it does                                              |
|-------------------------------------|-----------------------------------------------------------|
| `concione-ask`                      | a command that only reads: its output, trimmed            |
| `concione-live`                     | a command that changes something                          |
| `concione-read`, `concione-write`   | a file                                                    |
| `concione-say`                      | a line of the story                                       |
| `concione-fail`                     | ends the verb, and says why                               |
| `concione-self`                     | of the input: `:root`, `:rev`, `:count` of the repository |
| `concione-env`                      | a variable of the environment                             |
| `concione-input`                    | a command, with a secret on its standard input            |
| `concione-told`                     | a command, and which of its outputs are the story         |

- **What changes something goes in `concione-live` or `concione-write`, and only there.** A command that
  changes something in a `concione-ask`, a `call-process`, a `write-region`: they are done in a dry run
  too, and nobody is asked.
- **Do not print the value**: return it.
- **Do not take the answer of `concione-live` apart**: under `--predict` there is none. Build the
  value from the words, as above.
- A command that fails ends the verb, and it is said which. To go on, catch the error
  `concione-command`. What is temporary goes away with `unwind-protect`.
- **A secret** is a word with `:secret t`, one a verb, and a verb that gives one says `:secret t` of
  itself.

## The test

A world of values answers in place of the commands: nothing is run. Each call gives
`(OUTPUT ERROR CODE)`; in the repository these are tests of ERT.

```elisp
(concione-verb-load "verbs.el")

(concione-verb-try shop-version #'shop-version '("env=prod")
                   '(:commands ((("git" "describe" "--abbrev=0" "prod") . (ok "1.0\n"))))
                   nil shop-types)
;; => ("\"1.0\"\n" "" 0)

(concione-verb-try shop-build #'shop-build '("version=1.0" "--predict") nil nil shop-types)
;; => ("\"registry.example/shop:1.0\"\n" "would run docker push registry.example/shop:1.0\n" 0)

(concione-verb-try shop-version #'shop-version '("env=moon") nil nil shop-types)
;; => ("" "version: env=moon is not environment: one of (staging) (prod)\n" 2)

(concione-verb-check "verbs.el")
;; => nil
```

For a verb that writes, the test of `--predict` is the one that counts: it says `would …`, and gives
the value that the real one would give. `concione-verb-check` gives the names of Sinopia that the
script uses: none. In the checks of the flake it is
`emacs --batch -l concione-verb -f concione-verb-check-batch verbs.el`, with the Emacs of
`concione.lib.emacs pkgs`.

## When a verb changes

Someone calls it, and you do not see who. Do not rename a verb, nor change its words or what it gives:

1. put the new one beside it;
2. in the old one say when it goes, and for what: `:leaves "2027-03-01" :for "version"`;
3. after that day take it away, and leave a line that remembers it: `(:name "tag" :left "version")`.
