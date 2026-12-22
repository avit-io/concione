---
name: concione
description: How to use ConciOne, messages to repositories that answer for themselves - find what a repository can do, ask it, read the answer, try a change dry before making it, offer a verb, bind verbs in a function. Use it where there is a command concione, a flake with a package object made by concione.lib.object, or a file that calls concione-verb-main, send or pin, and when someone asks to send a message to a repository or to offer, call or bind a verb (mandare un messaggio, chiedere a un repository, offrire un verbo, legare due verbi, provare a secco).
---

# Speaking to repositories with ConciOne

A repository offers a few **verbs**. A **message** calls one, at a commit, and has a value back. The
one who knows the verbs is the repository: ask it, and never guess the name of a verb or of a word.

This page is for who sends messages. If you have to write:

- a verb that a repository offers, `verbs.el`: read [references/verbs.md](references/verbs.md);
- a function that binds verbs, `functions.el`: read [references/functions.md](references/functions.md).

## The command

`concione` is made by a flake, with its own catalog: it knows those objects and no other. If it is not
on the path, look for `concione.lib.gateway` in the flake of the repository, and call it with
`nix run .#concione -- 'MESSAGE'`. `concione --help` says how it is called.

## In order

1. **What there is.** The objects, and the functions with the words they ask.

   ```sh
   concione '(catalog)'
   ```

2. **What an object can do.** For each verb: `:asks`, its words, with a type and a text; `:gives`, the
   type of the answer; `:autonomy`, `read` or `write`. None of its verbs is run.

   ```sh
   concione '(verbs shop :at "main")'
   ```

3. **Ask, if it only reads.** It needs no option.

   ```sh
   concione '(shop/version :at "main" :env "prod")'
   ```

4. **Dry, if it changes something.** Always before the real one.

   ```sh
   concione --dry-run '(shop/build :at "main" :version "1.0")'
   ```

5. **For real, when the user says so.** Show them the message and what the dry run gave, and wait
   for their yes. Then the same message, with `--yes`.

   ```sh
   concione --yes '(shop/build :at "main" :version "1.0")'
   ```

## What changes the world

- Without `--yes` or `--confirm`, a call stops before the first change. The error says
  `again with --yes`: it speaks to the user, and it is not a leave for you.
- One yes is for one message. It is not for the next one, nor for the same one with other words.
- `--confirm` asks a person at the terminal: you are not that person.
- **Dry is not nothing.** What reads is done for real: an access is asked, a long test runs, a
  service is paid. Look at the `:doc` of a verb before.
- Between the dry run and the real one a branch can move. The step of the dry run says the commit,
  `(at "0123…")`: write that one in `:at`, and what is done is what was read.

## Writing a message

| Form                                 | What it is                                              |
|--------------------------------------|---------------------------------------------------------|
| `(OBJECT/VERB :at REF :WORD VALUE…)` | a verb; REF is a branch, a tag or a commit, always said |
| `(FUNCTION :WORD VALUE…)`            | a function of the catalog: its words are the ones it says there |
| `(pin OBJECT "BRANCH")`              | the commit at which the branch is now                   |
| `(let* ((NAME VALUE)…) MESSAGE)`     | a name for what is used twice                           |

- **A value is a text, or a message**, whose answer goes in its place. A number is written `"3"`. A
  value of a sum is written as text too: `"staging"`, or `"(branch \"main\")"`.
- A message is not Emacs Lisp: there is no `if`, no `concat`. What needs them is a function.
- Two verbs of the same object: pin the branch once, so that both answer at the same commit.

  ```sh
  concione --dry-run '(let* ((at (pin shop "main")))
                        (shop/build :at at :version (shop/version :at at :env "prod")))'
  ```

- An object is asked at the address of the catalog: a commit that is not pushed there is not seen.
- A text with a `'` in it, or many messages, go on the standard input.

## Reading the answer

The standard output is values, a line of Lisp each: a `(step …)` for each message, then
`(done VALUE)` if it was a function or a `let*`. The standard error is a tree for the eyes: do not
take values from it.

| Code | What it means                          | What you do                                               |
|------|----------------------------------------|-----------------------------------------------------------|
| 0    | done                                   | the value is in the last line: `(done VALUE)`, or the `(answered VALUE)` of the step |
| 1    | it failed                              | read the line `WHO: WHAT` at the end of the error, then the story |
| 2    | the message is wrong, or it is stopped | the error says the words it asks: mend the message        |
| 3    | dry, it cannot see further             | say up to where it saw; it is not a dry run that went well |

- **The story**, what the commands told, is in the file that the last line says, `story: PATH`. With
  `--story` it is on the standard error.
- **When a real call stops halfway, look at the steps.** What is `answered` was done, and nobody
  undoes it, whatever the code. Sent again, the message starts from the beginning. Tell the user
  what was done before trying again.
- `the repository is to mend it` means that the verb is wrong, not the message: do not go around it.

## Secrets

A verb that asks a word with `:secret t` has it from another verb, as its login: the message of the
login goes in place of the value. Never write a secret as text, neither in a message nor in a file.
In the steps it is `(secret NAME)`, and that is all there is to see.
