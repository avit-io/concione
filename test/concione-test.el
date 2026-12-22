;;; concione-test.el --- The laws of concione, as tests  -*- lexical-binding: t; -*-

;;; Commentary:
;; With no world: the answers of the commands are declared, and nothing is run.
;;   make test, or nix flake check

;;; Code:

(require 'ert)
(require 'concione)
(require 'concione-world)

;;;; A verb

(defconst concione-test--verbs
  `(((:name "version" :interface "1.0" :autonomy read
      :asks ((env string)) :gives string)
     . ,(lambda (pairs _input)
          (format "1.0-%s.%s" (alist-get 'env pairs) (concione-ask '("git" "rev-parse" "HEAD")))))
    ((:name "push" :interface "1.0" :autonomy write
      :asks ((to string) (access string :secret t)) :gives string)
     . ,(lambda (pairs _input)
          (concione-live (concione-input (alist-get 'access pairs) (list "push" (alist-get 'to pairs))))
          (alist-get 'to pairs))))
  "Two verbs: one that reads, one that writes with a secret.")

(defun concione-test--verb (name &rest argv)
  "What the verb NAME gives with ARGV: (OUT ERR CODE).
The standard input holds TOKEN, and git says the commit abc."
  (pcase-let ((`(,verb . ,function) (seq-find (lambda (verb) (equal (plist-get (car verb) :name) name))
                                              concione-test--verbs)))
    (seq-take (sinopia-effect-denote
               (concione-verb-plan verb function (sinopia-script-input :argv argv))
               (list :commands '((("git" "rev-parse" "HEAD") . (ok "abc\n"))
                                 ((input "TOKEN" ("push" "r/x")) . (ok "")))
                     :files `((,sinopia-effect-stdin . "TOKEN"))))
              3)))

(defun concione-test--repository (env &rest argv)
  "What the repository of the two verbs gives with ARGV and ENV: (OUT ERR CODE).
As its bin/verb would: the verb is its first argument."
  (seq-take (sinopia-effect-denote
             (concione-verb-answer concione-test--verbs nil (sinopia-script-input :argv argv :env env))
             (list :commands '((("git" "rev-parse" "HEAD") . (ok "abc\n")))
                   :files `((,sinopia-effect-stdin . "TOKEN"))))
            3))

(ert-deftest concione-a-verb-is-what-a-repository-is-asked-first ()
  (should (equal (concione-test--repository nil "version" "env=staging") '("\"1.0-staging.abc\"\n" "" 0)))
  ;; The options of a call are of the verb, wherever they are.
  (should (equal (nth 2 (concione-test--repository nil "version" "env=staging" "--dry-run")) 0))
  ;; What one verb says of itself, and what the repository says: every verb, a line each.
  (should (equal (concione-test--repository nil "version" "describe")
                 (concione-test--verb "version" "describe")))
  (should (equal (seq-map (lambda (line) (plist-get (car (read-from-string line)) :name))
                          (split-string (car (concione-test--repository nil "describe")) "\n" t))
                 '("version" "push")))
  ;; What it says is read back by the gateway as it is.
  (should (equal (seq-map #'car (concione--interfaces (car (concione-test--repository nil "describe"))))
                 '("push" "version")))
  (should (equal (concione-test--repository nil "moon" "env=staging")
                 '("" "moon: no verb of that name here; there are: version push\n" 2)))
  (should (equal (concione-test--repository nil)
                 '("" "no verb is named: the first argument is a verb, or describe\n" 2))))

(ert-deftest concione-nix-says-one-value-and-lisp-reads-it-in-one-place ()
  (let ((said (lambda (name text) (sinopia-script-input :env (list (cons name text))))))
    (should (equal (concione-self (funcall said "CONCIONE_SELF"
                                           "{\"root\":\"/nix/store/x-source\",\"rev\":\"abc\",\"count\":12}"))
                   '(:root "/nix/store/x-source" :rev "abc" :count 12)))
    ;; A tree with uncommitted changes has no commit.
    (should (equal (concione-self (funcall said "CONCIONE_SELF" "{\"root\":\"/src\",\"rev\":null,\"count\":null}"))
                   '(:root "/src" :rev nil :count nil)))
    ;; Called by hand, with nothing said, or with what is not a value.
    (should (equal (concione-self (sinopia-script-input)) '(:root nil :rev nil :count nil)))
    (should (equal (concione-self (funcall said "CONCIONE_SELF" "not json")) '(:root nil :rev nil :count nil)))
    (should (equal (concione-self-has (funcall said "CONCIONE_HAS"
                                               "{\"catalog\":\"/k.eld\",\"functions\":\"/c.el\"}"))
                   '(:catalog "/k.eld" :functions "/c.el")))
    (should (equal (concione-self-has (funcall said "CONCIONE_HAS" "{\"catalog\":\"/k.eld\",\"functions\":null}"))
                   '(:catalog "/k.eld")))
    (should (equal (concione-self-has (sinopia-script-input)) nil))))

(ert-deftest concione-a-gateway-is-made-of-what-nix-says-it-has ()
  ;; bin/concione.el: the catalog and the functions are those of CONCIONE_HAS, and no others.
  (should (equal (seq-take
                  (sinopia-effect-denote
                   (let ((input (sinopia-script-input
                                 :argv '("(catalog)")
                                 :env '(("CONCIONE_HAS" . "{\"catalog\":\"/k.eld\",\"functions\":null}")))))
                     (concione-receive (concione-self-has input) input))
                   (list :files '(("/k.eld" . "((shop . \"git+ssh://git.example/shop\"))"))))
                  3)
                 '("(object shop \"git+ssh://git.example/shop\")\n" "" 0))))

(ert-deftest concione-a-verb-answers-and-describes-itself ()
  (should (equal (concione-test--verb "version" "env=staging") '("\"1.0-staging.abc\"\n" "" 0)))
  (should (equal (plist-get (car (read-from-string (car (concione-test--verb "version" "describe"))))
                            :interface)
                 "1.0")))

(ert-deftest concione-a-wrong-call-of-a-verb-is-2 ()
  (should (equal (concione-test--verb "version")
                 '("" "version: missing-word env (asks: env)\n" 2)))
  (should (equal (nth 2 (concione-test--verb "version" "env=staging" "moon=full")) 2))
  (should (equal (nth 2 (concione-test--verb "version" "staging")) 2)))

(ert-deftest concione-a-secret-word-comes-on-the-input-and-is-never-said ()
  (should (equal (concione-test--verb "push" "to=r/x") '("\"r/x\"\n" "" 0)))
  (should (equal (nth 2 (concione-test--verb "push" "to=r/x" "access=TOKEN")) 2))
  (should (equal (concione-test--verb "push" "to=r/x" "--predict")
                 '("\"r/x\"\n" "would run push r/x < (secret access)\n" 0))))

(ert-deftest concione-a-command-fed-with-a-secret-fails-by-its-words ()
  (should (equal (concione-verb-try
                  '(:name "v" :interface "1.0" :autonomy read)
                  (lambda (_ _)
                    (concione-ask (concione-input (sinopia-secret "s" "TOKEN") '("kubectl" "get" "x" "y" "z"))))
                  nil)
                 '("" "kubectl get x y: the command does not start: (no-answer (\"kubectl\" \"get\" \"x\" \"y\" \"z\"))\n" 1))))

;;;; Types

(defconst concione-test--types
  '((environment (staging) (prod))
    (commit :string (= 40 (any "0-9a-f")))
    (target (branch (name string)) (commit (rev commit)))
    (token :string (seq "tok-" (+ alnum)))
    (unused (one)))
  "The types of a repository.")

(defconst concione-test--deploy
  '(:name "deploy" :interface "1.0" :autonomy read
    :asks ((env environment) (what target) (replicas nat) (access token :secret t))
    :gives string)
  "A verb whose words have types.")

(defun concione-test--typed (verb &rest argv)
  "What VERB gives with ARGV, the types of the tests, and tok-abc1 on its input: (OUT ERR CODE).
It prints the pairs it is given."
  (seq-take (sinopia-effect-denote
             (concione-verb-plan verb (lambda (pairs _input) pairs)
                                 (sinopia-script-input :argv argv) concione-test--types)
             (list :files `((,sinopia-effect-stdin . ,(or (getenv "CONCIONE_TEST_TOKEN") "tok-abc1")))))
            3))

(defconst concione-test--commit (make-string 40 ?a)
  "A commit.")

(ert-deftest concione-a-verb-gets-each-value-of-its-type ()
  (pcase-let ((`(,out ,err ,code)
               (concione-test--typed concione-test--deploy "env=prod"
                                     (format "what=(commit %S)" concione-test--commit) "replicas=3")))
    (should (equal err ""))
    (should (= code 0))
    (should (equal (car (read-from-string out))
                   `((access secret access) (env prod) (what commit ,concione-test--commit) (replicas . 3)))))
  (should (string-prefix-p "((access secret access) (env staging) (what branch \"main\")"
                           (car (concione-test--typed concione-test--deploy "env=staging" "what=(branch \"main\")"
                                                      "replicas=0")))))

(ert-deftest concione-a-value-not-of-its-type-is-a-wrong-call ()
  (let ((call (lambda (&rest argv) (apply #'concione-test--typed concione-test--deploy argv)))
        (what (format "what=(commit %S)" concione-test--commit)))
    (should (equal (funcall call "env=production" what "replicas=3")
                   '("" "deploy: env=production is not environment: one of (staging) (prod)\n" 2)))
    (should (equal (nth 2 (funcall call "env=prod" "what=(commit \"xyz\")" "replicas=3")) 2))
    (should (equal (nth 2 (funcall call "env=prod" "what=main" "replicas=3")) 2))
    (should (equal (nth 2 (funcall call "env=prod" what "replicas=-1")) 2))
    (should (equal (nth 2 (funcall call "env=prod" what "replicas=three")) 2))
    (should (equal (nth 2 (funcall call "env=prod staging" what "replicas=3")) 2))
    ;; Read, never evaluated.
    (should (equal (nth 2 (funcall call "env=prod" "what=(commit (kill-emacs 3))" "replicas=3")) 2))
    ;; A secret is of its type too, and its value is not said.
    (let ((process-environment (cons "CONCIONE_TEST_TOKEN=hunter2" process-environment)))
      (should (equal (funcall call "env=prod" what "replicas=3")
                     '("" "deploy: access is not token (on the standard input): (seq \"tok-\" (+ alnum))\n" 2))))))

(ert-deftest concione-a-verb-says-the-types-it-uses ()
  (let ((interface (car (read-from-string (car (concione-test--typed concione-test--deploy "describe"))))))
    (should (equal (plist-get interface :asks) (plist-get concione-test--deploy :asks)))
    (should (equal (plist-get interface :types)
                   '((environment (staging) (prod))
                     (target (branch (name string)) (commit (rev commit)))
                     (token :string (seq "tok-" (+ alnum)))
                     (commit :string (= 40 (any "0-9a-f"))))))))

(ert-deftest concione-a-type-that-is-not-known-is-the-verb-that-is-wrong ()
  (let ((moon '(:name "deploy" :interface "1.0" :autonomy read :asks ((env moon)))))
    (should (equal (concione-test--typed moon "env=x") '("" "deploy: moon is not declared\n" 1)))
    (should (equal (nth 2 (concione-test--typed moon "describe")) 0)))
  (should (equal (cdr (concione-test--typed '(:name "deploy" :interface "1.0" :autonomy read
                                             :asks ((access environment :secret t)))
                                           "describe"))
                 '("" 0)))
  (should (equal (nth 1 (concione-test--typed '(:name "deploy" :interface "1.0" :autonomy read
                                              :asks ((access environment :secret t)))))
                 "deploy: the secret access is not of a type of strings\n"))
  (should (concione-type-wrong '(bad) '((bad :string (moon)))))
  (should (concione-type-wrong '(bad) '((bad ("x")))))
  (should-not (concione-type-wrong '(target) concione-test--types)))

(ert-deftest concione-a-sum-is-one-of-sinopia ()
  (let ((card (concione-type-card 'target concione-test--types)))
    (should (equal (sinopia-case card '(branch "main") (lambda (name) (list 'b name)) (lambda (rev) (list 'c rev)))
                   '(b "main")))
    (should-not (seq-some #'sinopia-law-check (sinopia-card-laws (concione-type-card 'environment concione-test--types))))))

(ert-deftest concione-a-word-has-a-type-and-a-text ()
  (should-not (concione-verb--word-wrong '(env environment :doc "where")))
  (should-not (concione-verb--word-wrong '(access string :doc "the access" :secret t)))
  ;; The form of before, a text in place of the type, is not a word any more.
  (should (concione-verb--word-wrong '(version "the version")))
  (should (concione-verb--word-wrong '(env environment :doc 3)))
  (should (concione-verb--word-wrong '(env environment :moon t)))
  ;; A verb with such a word is wrong: 1, whoever calls it.
  (should (equal (nth 2 (concione-test--typed '(:name "v" :interface "1.0" :autonomy read
                                                :asks ((version "the version")))
                                              "version=1"))
                 1)))


;;;; The gateway

(defconst concione-test--rev "0123456789abcdef0123456789abcdef01234567"
  "The commit the branch of shop is at.")

(defconst concione-test--functions
  "(defun shop-test-registry (image) (concat \"registry/\" image))

(cl-defun ship (&key service env)
  \"Ship the last commit of the branch of ENV.\"
  (let* ((at      (pin service env))
         (version (send service 'version :at at :env env))
         (image   (send service 'build   :at at :version version)))
    (send service 'publish :at at :image image :to (shop-test-registry image))))

(cl-defun rebuild (&key service)
  \"Build, and ask the version again.\"
  (send service 'build :at \"main\" :version \"1.0\")
  (send service 'version :at \"main\" :env \"staging\"))

(cl-defun settled (&key service tries)
  \"Ask the version until it is 1.0, TRIES times at most.\"
  (let ((version (send service 'version :at \"main\" :env \"staging\")))
    (wait 30)
    (cond ((equal version \"1.0\") version)
          ((equal tries \"1\") (fail \"it does not come\"))
          (t (settled :service service :tries (number-to-string (1- (string-to-number tries))))))))

(cl-defun publish-there (&key service)
  \"Enter the registry, and publish there.\"
  (send service 'publish :at \"main\" :image \"shop:1\" :to \"registry.example/shop:1\"
        :access (send service 'login :at \"main\" :to \"registry.example/shop\")))

(cl-defun moor (&key env)
  \"Moor.\"
  (pin shop (error \"no branch for %s\" env)))

(cl-defun bump (&key service)
  \"Add one to the version: a slip that comes after the first message.\"
  (+ 1 (send service 'version :at \"main\" :env \"staging\")))

(cl-defun twice (&key service)
  \"Ask the version twice, of a function.\"
  (list (asked-once :service service) (asked-once :service service)))

(cl-defun asked-once (&key service)
  \"The version, with a v.\"
  (concat \"v\" (shop/version :at \"main\" :env \"staging\")))

(cl-defun aim (&key service)
  \"Ask the version at a target that is a value of a sum.\"
  (send service 'version :at \"main\" :target '(commit \"0123\")))

(cl-defun greet (&key name (greeting \"hello\"))
  \"Greet NAME, with GREETING or hello.\"
  (concat greeting \" \" name))

(cl-defun feeder (&key env)
  \"The branch that feeds ENV: a value, not a plan.\"
  (if (equal env \"prod\") \"main\" env))"
  "A file of functions, with a function that one of them uses.")

(defun concione-test--rev-of (at)
  "The commit at which AT of shop is: AT if it is one, else one made of its name."
  (if (and at (string-match-p "\\`[0-9a-f]\\{40\\}\\'" at)) at (secure-hash 'sha1 (or at "main"))))

(defun concione-test--built (rev)
  "Where shop is built at the commit REV."
  (concat "/nix/store/shop-" (substring rev 0 7)))

(defun concione-test--object (at verb interface &rest calls)
  "The commands of the fake world for VERB of shop at AT: its commit, where it is built, and CALLS.
INTERFACE is what it says of itself, besides its name and, unless it says another, interface 1.0; and
each of CALLS is (WORDS . ANSWER).  What a repository says of itself is a file where it is built, every
verb a line each: it is here as ((file PATH) . TEXT), which `concione-test--files' makes the file of."
  (let* ((rev (concione-test--rev-of at))
         (url "git+ssh://git.example/shop")
         (built (concione-test--built rev)))
    (append
     (unless (equal rev at)
       `((("nix" "flake" "metadata" "--refresh" "--json"
           ,(concat "git+ssh://git.example/shop?ref=" (or at "main")))
          . (ok ,(format "{\"locked\":{\"rev\":%S}}" rev)))))
     `((,(concione--built-argv url rev) . (ok ,(concat built "\n")))
       ((file ,(concione--said-path built))
        . ,(format "%S\n" (append (list :name verb) interface '(:interface "1.0")))))
     (seq-map (pcase-lambda (`(,words . ,answer))
                (cons (concione--argv built verb words) answer))
              calls))))

(defun concione-test--files (commands)
  "The files that COMMANDS hold: what each repository says of itself, where it is built.
The verbs of one repository at one commit are one file, every line of theirs."
  (seq-reduce
   (lambda (files command)
     (pcase command
       (`((file ,path) . ,text)
        (cons (cons path (concat (cdr (assoc path files)) text))
              (seq-remove (lambda (file) (equal (car file) path)) files)))
       (_ files)))
   commands nil))

(defun concione-test--step (message answer)
  "The line that says the step of MESSAGE, with ANSWER.
A message to a verb says the commit it was at, not among its words: the one
of `concione-test--object' for its `at'."
  (format "%S\n"
          (if (string-search "/" (symbol-name (car message)))
              (list 'step (concione--written (car message) (assq-delete-all 'at (copy-alist (cdr message))))
                    (list 'at (concione-test--rev-of (alist-get 'at (cdr message)))) answer)
            (list 'step message answer))))

(defun concione-test--seen (message answer)
  "The line of the tree that says the step of MESSAGE, with ANSWER, in a call of it alone.
As `concione-test--step', for the standard error: how the line is drawn is
the tree's, tested there."
  (let ((verb (string-search "/" (symbol-name (car message)))))
    (concione-tree-leaf (concione-tree)
                        (if verb (concione--written (car message) (assq-delete-all 'at (copy-alist (cdr message))))
                          message)
                        (and verb (concione-test--rev-of (alist-get 'at (cdr message))))
                        (car answer) (cadr answer))))

(defun concione-test--out-code (result)
  "Of RESULT, (OUT ERR CODE), what is given: (OUT CODE).
For what a function binds and gives; what is seen of it is the tree's."
  (list (car result) (nth 2 result)))

(defun concione-test--last (result)
  "Of RESULT, (OUT ERR CODE), (OUT LAST CODE): LAST is the last line of ERR, or \"\".
What is said after the tree of the call, as why it ended."
  (list (car result)
        (if (string-empty-p (nth 1 result)) ""
          (concat (car (last (split-string (nth 1 result) "\n" t))) "\n"))
        (nth 2 result)))

(defun concione-test--receive (text commands &optional argv env files)
  "What concione gives for TEXT, with the object shop and the functions: (OUT ERR CODE).
ARGV are the options of the call, ENV its environment, FILES more files."
  (seq-take (sinopia-effect-denote
             (concione-receive '(:catalog "/catalog.eld" :functions "/functions.el")
                               (sinopia-script-input :argv (append argv (and text (list text))) :env env))
             (list :commands commands
                   :files (append files (concione-test--files commands)
                                  `(("/catalog.eld" . "((shop . \"git+ssh://git.example/shop\"))")
                                    ("/functions.el" . ,concione-test--functions)))))
            3))

(ert-deftest concione-a-reading-of-an-object-is-asked-of-its-flake ()
  (should (equal (concione-test--receive
                  "(shop/version :at \"main\" :env \"staging\")"
                  (concione-test--object nil "version" '(:autonomy read)
                                         '(("env=staging") . (ok "\"1.0.7-staging.abcdef\"\n"))))
                 (list (concione-test--step '(shop/version (env . "staging")) '(answered "1.0.7-staging.abcdef"))
                       (concione-test--seen '(shop/version (env . "staging")) '(answered "1.0.7-staging.abcdef")) 0))))

(ert-deftest concione-a-branch-that-is-not-there-is-said-so ()
  "A branch that is not answered is asked again, without it: so a branch not there
is told from a flake that cannot be reached, by the same tool with the same access."
  (let* ((at-moon '("nix" "flake" "metadata" "--refresh" "--json" "git+ssh://git.example/shop?ref=moon"))
         (as-it-is '("nix" "flake" "metadata" "--refresh" "--json" "git+ssh://git.example/shop"))
         (not-there `((,at-moon . (err (exit 1 "" "fatal: couldn't find remote ref\nerror: Failed to fetch\n")))
                      (,as-it-is . (ok "{\"locked\":{\"rev\":\"0123\"}}"))))
         (unreached `((,at-moon . (err (exit 1 "" "error: Failed to fetch\n")))
                      (,as-it-is . (err (exit 1 "" "error: Failed to fetch\n"))))))
    ;; The caller wrote it: the message is to mend, 2.
    (should (equal (concione-test--last (concione-test--receive "(shop/version :at \"moon\")" not-there))
                   '("" "shop: no branch or tag moon\n" 2)))
    (should (equal (concione-test--last (concione-test--receive "(verbs shop :at \"moon\")" not-there))
                   '("" "shop: no branch or tag moon\n" 2)))
    ;; A function wrote it: the call failed, 1.
    (should (equal (concione-test--last (concione-test--receive "(ship :service \"shop\" :env \"moon\")"
                                                                not-there '("--dry-run")))
                   '("" "shop: no branch or tag moon\n" 1)))
    ;; Not reached: why, as the tool said it last.
    (should (equal (concione-test--last (concione-test--receive "(shop/version :at \"moon\")" unreached))
                   '("" "shop: cannot be reached: error: Failed to fetch\n" 1)))))

(ert-deftest concione-at-says-the-branch-or-the-commit-and-is-not-a-word-of-the-verb ()
  (should (equal (car (concione-test--receive
                       "(shop/version :at \"preview\" :env \"preview\")"
                       (concione-test--object "preview" "version" '(:autonomy read)
                                              '(("env=preview") . (ok "\"1.0.7-preview.abcdef\"\n")))))
                 (concione-test--step '(shop/version (at . "preview") (env . "preview")) '(answered "1.0.7-preview.abcdef"))))
  (should (equal (nth 2 (concione-test--receive
                         (format "(shop/version :at %S :env \"preview\")" concione-test--rev)
                         (concione-test--object concione-test--rev "version" '(:autonomy read)
                                                '(("env=preview") . (ok "\"1.0.7-preview.012345\"\n")))))
                 0)))

(ert-deftest concione-a-verb-that-writes-is-run-and-dry-it-is-predicted ()
  "Its standard output is what it gives, and nothing else: its story is on its error."
  (let ((build (concione-test--object nil "build" '(:autonomy write)
                                      '(("version=1") . (ok "\"shop:1\"\n"))
                                      '(("version=1" "--predict") . (ok "\"shop:1\"\n")))))
    (should (equal (concione-test--receive "(shop/build :at \"main\" :version \"1\")" build '("--yes"))
                   (list (concione-test--step '(shop/build (version . "1")) '(answered "shop:1"))
                         (concione-test--seen '(shop/build (version . "1")) '(answered "shop:1")) 0)))
    ;; Without --yes it is not run at all.
    (should (equal (concione-test--receive "(shop/build :at \"main\" :version \"1\")" build)
                   '("" "shop/build changes the world: again with --yes or --confirm, or try with --dry-run\n" 2)))
    (should (equal (concione-test--receive "(shop/build :at \"main\" :version \"1\")" build '("--dry-run"))
                   (list (concione-test--step '(shop/build (version . "1")) '(predicted "shop:1"))
                         (concione-test--seen '(shop/build (version . "1")) '(predicted "shop:1")) 0)))))

(ert-deftest concione-the-story-of-a-call-has-its-file ()
  "What the commands tell goes to a file of the call; with --story, it is seen here."
  (let ((story (lambda (argv env) (concione-story (sinopia-script-input :argv argv :env env)))))
    (should (string-match-p "\\`/cache/concione/calls/[0-9T-]+-[0-9]+\\.log\\'"
                            (funcall story '("(catalog)") '(("XDG_CACHE_HOME" . "/cache") ("HOME" . "/home/a")))))
    (should (string-prefix-p "/home/a/.cache/concione/calls/" (funcall story '("(catalog)") '(("HOME" . "/home/a")))))
    (should-not (funcall story '("--story" "(catalog)") '(("HOME" . "/home/a"))))
    ;; With nowhere to keep it, or a call that does not parse, it stays on the error.
    (should-not (funcall story '("(catalog)") nil))
    (should-not (funcall story '("--moon") '(("HOME" . "/home/a"))))))

(ert-deftest concione-what-is-seen-is-the-tree-of-the-call ()
  "A function is a node, closed with its value; a step is a leaf of the node it is in."
  (let* ((shop (concione-world-object
                "shop"
                '((:name "version" :autonomy read :gives string :asks ((env string :doc "e")))
                  (("env=staging") . "1.0"))
                '((:name "build" :autonomy write :gives string :asks ((version string :doc "v")))
                  (("version=1.0") . "shop:1.0"))))
         (functions
          "(cl-defun inner (&key service) \"I.\"
             (send service 'version :at \"main\" :env \"staging\"))
           (cl-defun outer (&key service) \"O.\"
             (send service 'build :at \"main\" :version (inner :service service)))")
         (rev (substring concione-world-rev 0 7)))
    (should (equal (nth 1 (concione-world "(outer :service \"shop\")" :objects (list shop)
                                          :functions functions :options '("--dry-run")))
                   (concat "outer :service \"shop\"\n"
                           "├─ inner :service \"shop\"\n"
                           "│  ├─ shop/version :env \"staging\" @" rev " → \"1.0\"\n"
                           "│  └─ done \"1.0\"\n"
                           "├─ shop/build :version \"1.0\" @" rev " → \"shop:1.0\" (predicted)\n"
                           "└─ done \"shop:1.0\"\n")))))

(ert-deftest concione-with-confirm-each-change-is-asked ()
  "The person at the terminal says yes to each change; no one there is no yes."
  (let* ((shop (concione-world-object
                "shop"
                '((:name "build" :autonomy write :gives string :asks ((version string :doc "v")))
                  (("version=1") . "shop:1"))))
         (call (lambda (options person)
                 (concione-world "(shop/build :at \"main\" :version \"1\")" :objects (list shop)
                                 :options options :person person)))
         (asked (format "(shop/build :version \"1\") at %s: change the world? [y/N] "
                        concione-world-rev)))
    (should (equal (funcall call '("--confirm") '("y"))
                   (list (format "(step (shop/build :version \"1\") (at %S) (answered \"shop:1\"))\n"
                                 concione-world-rev)
                         (concat asked (concione-tree-leaf (concione-tree) '(shop/build :version "1") concione-world-rev
                                                           'answered "shop:1"))
                         0)))
    (should (equal (funcall call '("--confirm") '("n"))
                   (list "" (concat asked "shop/build: not confirmed\n") 2)))
    (should (equal (nth 2 (funcall call '("--confirm") nil)) 2))
    ;; One of the three at most.
    (should (equal (nth 2 (funcall call '("--yes" "--confirm") nil)) 2))))

(ert-deftest concione-a-verb-gives-one-value-and-a-string-on-one-line ()
  (let ((answer (lambda (printed)
                  (concione-test--receive "(shop/config :at \"main\")"
                                          (concione-test--object nil "config" '(:autonomy read)
                                                                 `(() . (ok ,printed)))))))
    ;; A string with newlines comes as one line, and goes out as one line: it reads back.
    (should (equal (funcall answer "\"a\\nb\"\n")
                   (list (format "(step (shop/config) (at %S) (answered \"a\\nb\"))\n" (concione-test--rev-of nil))
                         (concione-test--seen '(shop/config) '(answered "a\nb")) 0)))
    (should (equal (car (last (read (car (funcall answer "\"a\\nb\"\n"))))) '(answered "a\nb")))
    ;; Text that is not one value is not an answer.
    (should (equal (funcall answer "one\ntwo\n")
                   '("" "shop/config: did not give one value: the repository is to mend it\n" 1)))
    (should (equal (funcall answer "")
                   '("" "shop/config: did not give one value: the repository is to mend it\n" 1)))))

(ert-deftest concione-what-the-verb-refuses-is-passed-on-with-its-code ()
  (should (equal (concione-test--receive
                  "(shop/version :at \"main\" :moon \"full\")"
                  (concione-test--object nil "version" '(:autonomy read)
                                         '(("moon=full") . (err (exit 2 "" "version: unknown-word moon (asks: env)\n")))))
                 '("" "version: unknown-word moon (asks: env)\nshop/version: exit 2: version: unknown-word moon (asks: env)\n" 2))))

(ert-deftest concione-a-call-that-is-not-of-the-verb-is-not-started ()
  "What the verb says it asks is checked before it is started: the world has no answer for a call."
  (let* ((build (concione-test--object nil "build" '(:autonomy write :types ((env (dev) (prod)))
                                                     :asks ((version string :doc "the version") (env env)))))
         (login (concione-test--object nil "enter" '(:autonomy read :asks ((access string :secret t)))))
         (said (lambda (words &rest argv) (concione-test--receive (format "(shop/build :at \"main\"%s)" words) build argv)))
         (asks "  version, string: the version\n  env, env\n"))
    ;; With --yes, without, and dry: the same, with how the message is written.
    (dolist (argv '(nil ("--yes") ("--dry-run")))
      (should (equal (apply said " :env \"(dev)\"" argv)
                     (list "" (concat "shop/build: version is missing: it was not started; who calls is to mend it\n" asks
                                      "  as (shop/build :at \"main\" :version \"TEXT\" :env \"(dev)\")\n")
                           2))))
    (should (string-prefix-p "shop/build: it does not ask moon: it was not started; who calls is to mend it\n"
                             (nth 1 (funcall said " :version \"1\" :env \"dev\" :moon \"full\"" "--yes"))))
    (should (string-prefix-p "shop/build: env=moon is not env: one of (dev) (prod): it was not started; who calls is to mend it\n"
                             (nth 1 (funcall said " :version \"1\" :env \"moon\"" "--yes"))))
    ;; A secret written as a text is not taken, and its text is not said.
    (let ((answer (concione-test--receive "(shop/enter :at \"main\" :access \"TOKEN\")" login)))
      (should (equal answer '("" "shop/enter: access is missing: it was not started; who calls is to mend it\n  access, a secret\n  as (shop/enter :at \"main\")\n  and :access, the answer of the verb that gives it, as a login\n" 2))))))

(ert-deftest concione-many-messages-are-checked-before-the-first-is-done ()
  "A second message that is wrong leaves the first undone, and its answer unsaid."
  (let* ((build (concione-test--object nil "build" '(:autonomy write :asks ((version string)))
                                       '(("version=1") . (ok "\"shop:1\"\n"))))
         (said (lambda (second)
                 (concione-test--receive (concat "(shop/build :at \"main\" :version \"1\")" second) build '("--yes")))))
    (should (equal (nth 2 (funcall said "(shop/build :at \"main\" :version \"1\")")) 0))
    (dolist (second '("(shop/build :at \"main\")" "(shop/build :version \"1\")" "(shop/build :at \"main\" :moon \"1\")"))
      (pcase-let ((`(,out ,err ,code) (funcall said second)))
        (should (equal (list out code) '("" 2)))
        (should (string-prefix-p "shop/build: " err))))))

(ert-deftest concione-a-word-with-no-value-is-not-sent ()
  "nil is a value that was not there: it does not go as the text nil."
  (should (equal (concione--pairs '(:color nil :n 3)) '((color) (n . "3"))))
  (should (equal (concione--pairs-wrong '((color))) ":color has no value")))

(ert-deftest concione-an-answer-goes-where-a-text-goes ()
  "A message in the place of a value is its answer, and `let*' gives it a name."
  (let* ((world (append (concione-test--object nil "version" '(:autonomy read :asks ((env string)))
                                               '(("env=prod") . (ok "\"1.0\"\n")) '(("env=prod" "--dry-run") . (ok "\"1.0\"\n")))
                        (concione-test--object nil "build" '(:autonomy write :asks ((version string)))
                                               '(("version=1.0") . (ok "\"shop:1.0\"\n"))
                                               '(("version=1.0" "--predict") . (ok "\"shop:1.0\"\n")))))
         (steps (lambda (how) (concat (concione-test--step '(shop/version (env . "prod")) '(answered "1.0"))
                                      (concione-test--step '(shop/build (version . "1.0")) (list how "shop:1.0")))))
         (nested "(shop/build :at \"main\" :version (shop/version :at \"main\" :env \"prod\"))")
         (named "(let* ((at \"main\") (v (shop/version :at at :env \"prod\"))) (shop/build :at at :version v))"))
    (should (equal (concione-test--out-code (concione-test--receive nested world '("--yes")))
                   (list (funcall steps 'answered) 0)))
    (should (equal (concione-test--out-code (concione-test--receive named world '("--dry-run")))
                   (list (concat (funcall steps 'predicted) "(done \"shop:1.0\")\n") 0)))
    ;; A change inside is a change: it stops there.
    (should (equal (nth 2 (concione-test--receive nested world)) 2))
    ;; All the calls are checked before the first is made.
    (dolist (wrong '("(shop/build :at \"main\" :vresion (shop/version :at \"main\" :env \"prod\"))"
                     "(shop/build :at \"main\" :version (shop/version :at \"main\"))"
                     "(let* ((at (pin shop \"main\"))) (shop/build :at at :moon (shop/version :at at :env \"prod\")))"))
      (pcase-let ((`(,out ,_ ,code) (concione-test--receive wrong world '("--yes"))))
        (should (equal (list wrong out code) (list wrong "" 2)))))))

(ert-deftest concione-a-message-is-never-given-to-emacs ()
  (dolist (message '("(delete-file \"/\")" "(shop/build :at \"main\" :version (delete-file \"/\"))"
                     "(let* ((x (kill-emacs))) (shop/version :at x))" "(let ((x \"a\")) (shop/version :at x))"
                     "(send shop 'version :at \"main\")" "(wait \"9\")" "(shop/version :at (concat \"ma\" \"in\"))"
                     "(shop/version :at 'main)" "(shop/version . \"x\")" "(let* (x) (shop/version :at x))"))
    (pcase-let ((`(,out ,err ,code) (concione-test--receive message nil '("--yes"))))
      (should (equal (list message out code) (list message "" 2)))
      (should-not (string-empty-p err)))))

(ert-deftest concione-a-call-stands-wherever-a-form-is-evaluated ()
  "What a function says is as Lisp says it, with a call in the place of a value."
  (let ((value (lambda (body)
                 (car (last (split-string
                             (car (concione-world "(f :x \"1\")" :functions (format "(cl-defun f (&key x) %s)\n(cl-defun two (&key n) (pin shop \"main\") n)" body)
                                                  :objects (list (concione-world-object "shop"))))
                             "\n" t))))))
    (pcase-dolist (`(,body . ,expected)
                   '(("(let ((a (two :n \"2\")) (b x)) (list a b))" . ("2" "1"))
                     ("(let ((x \"9\") (y (two :n x))) (list x y))" . ("9" "1"))
                     ("(if (two :n nil) \"a\" (two :n \"b\") \"c\")" . "c")
                     ("(and (two :n x) (two :n \"b\"))" . "b") ("(and (two :n nil) (error \"no\"))" . nil)
                     ("(or (two :n nil) (two :n \"b\"))" . "b") ("(or (two :n x) (error \"no\"))" . "1")
                     ("(cond ((two :n nil) \"a\") ((two :n \"v\")) (t \"c\"))" . "v")
                     ("(when (two :n x) (two :n \"2\") (concat x \"!\"))" . "1!")
                     ("(prog1 (two :n x) (two :n \"2\"))" . "1")
                     ("(pcase (two :n x) (\"1\" (two :n \"one\")) (_ \"other\"))" . "one")
                     ("(mapcar (lambda (n) (two :n (concat x n))) '(\"a\" \"b\"))" . ("1a" "1b"))
                     ("(let ((case-fold-search nil)) (two :n x) case-fold-search)" . nil)
                     ("(condition-case nil (progn (two :n x) (error \"no\")) (error (two :n \"2\")))" . "2")
                     ;; Said as data, it is no call.
                     ("(list (two :n x) '(pin shop))" . ("1" (pin shop)))
                     ;; A body that is reached by more than one way, which pcase puts in a lambda.
                     ("(pcase (list x x \"c\") (`(,a ,b \"d\") (two :n a)) ((and `(,a ,b ,c) (guard (equal a \"9\"))) (two :n c)) (_ (two :n (concat x \"-\")) (two :n (concat x \"+\")) (list x (two :n \"z\"))))" . ("1" "z"))
                     ("(let* ((shop \"shop\")) (two :n x) (length (pin shop \"main\")))" . 40)
                     ("(let ((seen 0)) (two :n x) (setq seen (1+ seen)) (two :n x) (mapcar (lambda (n) (+ n seen)) '(1)))" . (2))))
      (should (equal (list body (read (funcall value body))) (list body (list 'done expected)))))))

(ert-deftest concione-a-loop-goes-round-hundreds-of-times ()
  "What waits for the world asks it many times, and does not run out of depth."
  (should (equal (nth 2 (concione-world
                         "(often :n \"1000\")" :objects (list (concione-world-object "shop"))
                         :functions "(cl-defun often (&key n)
                           (let ((left (string-to-number n)))
                             (while (> left 0) (pin shop \"main\") (setq left (1- left)))))"))
                 0)))

(ert-deftest concione-a-function-that-cannot-run-is-said-when-it-is-read ()
  "And not halfway, after a change."
  (pcase-dolist (`(,body . ,why)
                 '(("(mapcar (lambda (b) (pin shop)) x)" . "(pin shop) is not a call")
                   ("(g x)" . "g: \"?x")
                   ("(g :y x)" . "g: asks no :y; asks :x")
                   ("(g)" . "g: says no :x; asks :x")
                   ("(pin shop)" . "(pin shop) is not a call: (pin OBJECT BRANCH)")
                   ("(list (shop/version :env x))" . "shop/version: says no :at")))
    (pcase-let ((`(,_ ,err ,code) (concione-world "(catalog)" :functions (format "(cl-defun f (&key x) %s)\n(cl-defun g (&key x) (wait x))" body))))
      (should (equal (list body code) (list body 2)))
      (should (string-match-p (concat "\\`the functions do not read: f: " (if (string-search "\"?" why) "g: " (regexp-quote why))) err)))))

(ert-deftest concione-a-function-that-ends-leaves-no-thread ()
  "Done, failed or wrong, what ran it is gone."
  (dolist (body '("(pin shop x)" "(ignore-errors (pin shop x) (fail x))" "(progn (pin shop x) (car 1))"))
    (let ((before (length (all-threads))))
      (concione-world "(f :x \"main\")" :objects (list (concione-world-object "shop"))
                      :functions (format "(cl-defun f (&key x) %s)" body))
      (thread-yield)
      (should (equal (list body (length (all-threads))) (list body before))))))

(ert-deftest concione-a-line-of-the-catalog-is-told-how-its-thing-is-called ()
  "Who sends back a line of the catalog is told the form of the message."
  (should (equal (concione-test--receive "(cl-defun ship (&key service env) \"Ship.\")" nil)
                 '("" "cl-defun: a line of the catalog; a function is called by its name: (ship :service \"TEXT\" :env \"TEXT\")\n" 2)))
  (should (equal (concione-test--receive "(object shop \"git+ssh://git.example/shop\")" nil)
                 '("" "object: a line of the catalog; an object is asked by its verbs: (shop/VERB :at \"BRANCH\" ...)\n" 2)))
  (should (equal (concione-test--receive "(moon :a \"b\")" nil) '("" "moon: not in the catalog\n" 2))))

(ert-deftest concione-a-wrong-message-is-2-and-nothing-is-evaluated ()
  (should (equal (nth 2 (concione-test--receive "(shop/version" nil)) 2))
  (should (equal (nth 2 (concione-test--receive "(moon/version :env \"staging\")" nil)) 2))
  (should (equal (nth 2 (concione-test--receive "(shop/version :at \"main\" :env (kill-emacs 3))"
                                                (concione-test--object nil "version" '(:autonomy read))))
                 2))
  (should (equal (nth 2 (concione-test--receive "version" nil)) 2)))

(ert-deftest concione-comments-do-not-cost-more-than-their-length ()
  ;; Twenty lines of comment before a message are read at once, not in 2^20 ways: a second
  ;; is far more than they need, and far less than the ways would take.
  (let ((text (concat (mapconcat (lambda (_) ";; a line ; of comment\n") (number-sequence 1 20) "")
                      "(a)\n;; and after\n; the last, with no end of line"))
        (start (float-time)))
    (should (equal (concione-messages text) '(ok ((a)))))
    (should (< (- (float-time) start) 1))
    (should (equal (concione-messages "(a) b (") '(err " (")))))

(ert-deftest concione-the-standard-input-is-a-sequence-of-messages ()
  (let ((world (concione-test--object nil "version" '(:autonomy read)
                                      '(("env=staging") . (ok "\"1.0\"\n"))
                                      '(("env=moon") . (err (exit 1 "" "no moon\n"))))))
    (should (equal (concione-test--receive nil world nil nil
                                           `((,sinopia-effect-stdin
                                              . "; two\n(shop/version :at \"main\" :env \"staging\")\n(shop/version :at \"main\" :env \"staging\")\n")))
                   (list (concat (concione-test--step '(shop/version (env . "staging")) '(answered "1.0"))
                                 (concione-test--step '(shop/version (env . "staging")) '(answered "1.0")))
                         (concat (concione-test--seen '(shop/version (env . "staging")) '(answered "1.0"))
                                 (concione-test--seen '(shop/version (env . "staging")) '(answered "1.0")))
                         0)))
    ;; A verb that fails leaves the rest undone.
    (should (equal (concione-test--receive nil world nil nil
                                           `((,sinopia-effect-stdin
                                              . "(shop/version :at \"main\" :env \"moon\")\n(shop/version :at \"main\" :env \"staging\")\n")))
                   '("" "no moon\nshop/version: exit 1: no moon\n" 1)))
    ;; Nothing is done if a message does not read.
    (should (equal (concione-test--receive nil world nil nil
                                           `((,sinopia-effect-stdin . "(shop/version :at \"main\" :env \"staging\")\n(shop/version")))
                   '("" "the message does not read: (shop/version\n" 2)))
    (should (equal (car (concione-test--receive nil world nil nil
                                                `((,sinopia-effect-stdin . "(shop/version :at \"main\" :env \"staging\")\n(moon)"))))
                   ""))
    (should (equal (nth 2 (concione-test--receive nil world nil nil `((,sinopia-effect-stdin . "  \n")))) 2))
    (should (equal (nth 2 (concione-test--receive nil world '("--moon"))) 2))))

(ert-deftest concione-the-catalog-lists-the-objects-and-the-functions ()
  (let ((catalog (car (concione-test--receive "(catalog)" nil))))
    (should (string-search "(object shop \"git+ssh://git.example/shop\")\n" catalog))
    (should (string-search "(cl-defun ship (&key service env) \"Ship the last commit of the branch of ENV.\")\n"
                           catalog))))

(ert-deftest concione-without-a-world-there-is-nothing ()
  (should (equal (seq-take (sinopia-effect-denote
                            (concione-receive nil (sinopia-script-input :argv '("(catalog)"))))
                           3)
                 '("" "" 0))))

;;;; Functions

(defconst concione-test--ship
  (append
   `((("nix" "flake" "metadata" "--refresh" "--json" "git+ssh://git.example/shop?ref=prod")
      . (ok ,(format "{\"locked\":{\"rev\":%S}}" concione-test--rev))))
   (concione-test--object concione-test--rev "version" '(:autonomy read)
                          '(("env=prod") . (ok "\"1.0\"\n"))
                          '(("env=prod" "--dry-run") . (ok "\"1.0\"\n")))
   (concione-test--object concione-test--rev "build" '(:autonomy write)
                          '(("version=1.0") . (ok "\"shop:1.0\"\n"))
                          '(("version=1.0" "--predict") . (ok "\"shop:1.0\"\n")))
   (concione-test--object concione-test--rev "publish" '(:autonomy write)
                          '(("image=shop:1.0" "to=registry/shop:1.0") . (ok "\"registry/shop:1.0\"\n"))
                          '(("image=shop:1.0" "to=registry/shop:1.0" "--predict")
                            . (ok "\"registry/shop:1.0\"\n"))))
  "The world in which shop is shipped to prod.")

(ert-deftest concione-a-function-binds-each-answer-into-the-next-message ()
  (let ((at `(at . ,concione-test--rev)))
    (should (equal (concione-test--out-code
                    (concione-test--receive "(ship :service \"shop\" :env \"prod\")" concione-test--ship '("--yes")))
                   (list (concat
                          (concione-test--step '(pin shop "prod") `(answered ,concione-test--rev))
                          (concione-test--step `(shop/version ,at (env . "prod")) '(answered "1.0"))
                          (concione-test--step `(shop/build ,at (version . "1.0")) '(answered "shop:1.0"))
                          (concione-test--step `(shop/publish ,at (image . "shop:1.0") (to . "registry/shop:1.0"))
                                               '(answered "registry/shop:1.0"))
                          "(done \"registry/shop:1.0\")\n")
                         0)))
    ;; Without --yes, it stops at the first change, before it is made.
    (should (equal (cdr (concione-test--last (concione-test--receive "(ship :service \"shop\" :env \"prod\")" concione-test--ship)))
                   '("shop/build changes the world: again with --yes or --confirm, or try with --dry-run\n" 2)))))

(ert-deftest concione-a-dry-function-is-its-prediction ()
  (let ((at `(at . ,concione-test--rev)))
    (should (equal (concione-test--out-code
                    (concione-test--receive "(ship :service \"shop\" :env \"prod\")" concione-test--ship
                                            '("--dry-run")))
                   (list (concat
                          (concione-test--step '(pin shop "prod") `(answered ,concione-test--rev))
                          (concione-test--step `(shop/version ,at (env . "prod")) '(answered "1.0"))
                          (concione-test--step `(shop/build ,at (version . "1.0")) '(predicted "shop:1.0"))
                          (concione-test--step `(shop/publish ,at (image . "shop:1.0") (to . "registry/shop:1.0"))
                                               '(predicted "registry/shop:1.0"))
                          "(done \"registry/shop:1.0\")\n")
                         0))))
  ;; An object that a prediction changed is not asked again.
  (should (equal (concione-test--out-code
                  (concione-test--receive "(rebuild :service \"shop\")"
                                         (append (concione-test--object nil "build" '(:autonomy write)
                                                                        '(("version=1.0" "--predict") . (ok "\"shop:1.0\"\n")))
                                                 (concione-test--object nil "version" '(:autonomy read)))
                                         '("--dry-run")))
                 (list (concat (concione-test--step '(shop/build (version . "1.0")) '(predicted "shop:1.0"))
                               (concione-test--step '(shop/version (env . "staging")) '(unpredictable)))
                       ;; The dry run could not see further: 3, not 0.
                       3))))

(ert-deftest concione-a-verb-that-fails-ends-the-function ()
  (should (equal (concione-test--last
                  (concione-test--receive "(rebuild :service \"shop\")"
                                         (concione-test--object nil "build" '(:autonomy write)
                                                                '(("version=1.0") . (err (exit 1 "step 1\n" "no disk\n"))))
                                                                '("--yes")))
                 '("" "shop/build: exit 1: no disk\n" 1))))

(ert-deftest concione-a-function-decides-on-the-values-and-goes-round ()
  (let ((world (cons '(("sleep" "30") . (ok ""))
                     (concione-test--object nil "version" '(:autonomy read) '(("env=staging") . (ok "\"0.9\"\n"))))))
    (should (equal (concione-test--last (concione-test--receive "(settled :service \"shop\" :tries \"2\")" world))
                   (list (concat (concione-test--step '(shop/version (env . "staging")) '(answered "0.9"))
                                 (concione-test--step '(shop/version (env . "staging")) '(answered "0.9")))
                         "it does not come\n" 1)))))

(ert-deftest concione-a-value-of-a-sum-goes-to-the-verb-as-lisp ()
  (should (equal (concione-test--out-code
                  (concione-test--receive
                  "(aim :service \"shop\")"
                  (concione-test--object nil "version" '(:autonomy read)
                                         '(("target=(commit \"0123\")") . (ok "\"1.0\"\n")))))
                 (list (concat (concione-test--step '(shop/version (target . "(commit \"0123\")"))
                                                    '(answered "1.0"))
                               "(done \"1.0\")\n")
                       0))))

(ert-deftest concione-an-answer-is-of-the-type-the-verb-gives ()
  (let ((count (lambda (answer)
                 (concione-test--receive "(shop/count :at \"main\")"
                                         (concione-test--object nil "count" '(:autonomy read :gives nat)
                                                                `(() . (ok ,answer)))))))
    (should (equal (funcall count "7\n")
                   (list (concione-test--step '(shop/count) '(answered 7)) (concione-test--seen '(shop/count) '(answered 7)) 0)))
    (should (equal (funcall count "seven\n")
                   '("" "shop/count: did not give one value of nat: the repository is to mend it\n" 1)))))

(ert-deftest concione-dry-a-wait-is-said-and-not-waited ()
  (should (equal (car (concione-test--receive
                       "(settled :service \"shop\" :tries \"1\")"
                       (concione-test--object nil "version" '(:autonomy read)
                                              '(("env=staging" "--dry-run") . (ok "\"1.0\"\n")))
                       '("--dry-run")))
                 (concat (concione-test--step '(shop/version (env . "staging")) '(answered "1.0"))
                         (concione-test--step '(wait 30) '(predicted nil))
                         "(done \"1.0\")\n"))))

(ert-deftest concione-an-access-is-a-secret-and-goes-by-the-input ()
  (let* ((asked (lambda (words) (concione--argv (concione-test--built (concione-test--rev-of nil))
                                                 "publish" words)))
         (to "registry.example/shop:1")
         (words (list "image=shop:1" (concat "to=" to)))
         (world
          (append
           (concione-test--object nil "login" '(:autonomy read :secret t)
                                  '(("to=registry.example/shop") . (ok "\"PASS\"\n"))
                                  '(("to=registry.example/shop" "--dry-run") . (ok "\"PASS\"\n")))
           (concione-test--object nil "publish" '(:autonomy write))
           `(((input "PASS" ,(funcall asked words))
              . (ok ,(concat (prin1-to-string to) "\n")))
             ((input "PASS" ,(funcall asked (append words '("--predict"))))
              . (ok ,(concat (prin1-to-string to) "\n"))))))
         (login '(shop/login (to . "registry.example/shop")))
         (publish (lambda (secret) `(shop/publish (image . "shop:1") (to . ,to) (access . ,secret))))
         (real (concione-test--receive "(publish-there :service \"shop\")" world '("--yes")))
         (dry (concione-test--receive "(publish-there :service \"shop\")" world '("--dry-run"))))
    ;; The access is said by its name; its text is nowhere.
    (should (equal (concione-test--out-code real)
                   (list (concat (concione-test--step login '(answered (secret shop/login)))
                                 (concione-test--step (funcall publish '(secret shop/login)) `(answered ,to))
                                 (format "%S\n" (list 'done to)))
                         0)))
    (should-not (string-search "PASS" (car real)))
    ;; Dry, the login is done, since it is a question, and publish is predicted with it.
    (should (equal (car dry)
                   (concat (concione-test--step login '(answered (secret shop/login)))
                           (concione-test--step (funcall publish '(secret shop/login)) `(predicted ,to))
                           (format "%S\n" (list 'done to)))))))

(ert-deftest concione-a-function-is-called-with-its-words ()
  (should (equal (concione-test--receive "(ship :service \"shop\")" nil)
                 '("" "ship: says no :env; asks :service :env\n" 2)))
  ;; Each wrong word is named, and the right form said where it can be.
  (should (equal (concione-test--receive "(ship :service \"shop\" :env \"prod\" :moon \"x\")" nil)
                 '("" "ship: asks no :moon; asks :service :env\n" 2)))
  (should (equal (concione-test--receive "(ship :service shop :env \"prod\")" nil)
                 '("" "shop: not a value here; a text is written \"shop\"\n" 2)))
  (should (equal (concione-test--receive "(ship (service . \"shop\") :env \"prod\")" nil)
                 '("" "ship: (service . \"shop\") is not a word: write :service \"shop\"; asks :service :env\n" 2)))
  (should (equal (concione-test--receive "(ship :service \"a\" :service \"b\" :env \"prod\")" nil)
                 '("" "ship: says :service twice; asks :service :env\n" 2))))

(ert-deftest concione-an-error-in-a-translation-is-a-wrong-call ()
  (should (equal (concione-test--receive "(moor :env \"moon\")" nil)
                 '("" "moor: no branch for moon\n" 2))))

(ert-deftest concione-an-error-after-the-first-message-ends-the-call-with-1 ()
  (should (equal (concione-test--last
                  (concione-test--receive
                  "(bump :service \"shop\")"
                  (concione-test--object nil "version" '(:autonomy read) '(("env=staging") . (ok "\"1.0\"\n")))))
                 (list (concione-test--step '(shop/version (env . "staging")) '(answered "1.0"))
                       "after shop/version: Wrong type argument: number-or-marker-p, \"1.0\"\n"
                       1))))

(ert-deftest concione-a-word-with-a-default-may-be-left-out ()
  (should (equal (concione-test--out-code (concione-test--receive "(greet :name \"you\")" nil))
                 '("(done \"hello you\")\n" 0)))
  (should (equal (car (concione-test--receive "(greet :greeting \"ciao\" :name \"you\")" nil))
                 "(done \"ciao you\")\n"))
  (should (equal (concione-test--receive "(greet :greeting \"ciao\")" nil)
                 '("" "greet: says no :name; asks :name [:greeting]\n" 2)))
  (should (equal (nth 2 (concione-test--receive "(greet :name \"a\" :name \"b\")" nil)) 2))
  (should (string-search "(cl-defun greet (&key name (greeting \"hello\"))"
                         (car (concione-test--receive "(catalog)" nil)))))

(ert-deftest concione-a-function-that-gives-a-value-is-done ()
  (should (equal (concione-test--receive "(feeder :env \"prod\")" nil)
                 '("(done \"main\")\n" "" 0))))

(ert-deftest concione-a-function-is-called-by-its-words-or-does-not-read ()
  (should (equal (cdr (seq-take (sinopia-effect-denote
                                 (concione-receive '(:functions "/c.el")
                                                   (sinopia-script-input :argv '("(catalog)")))
                                 (list :files '(("/c.el" . "(cl-defun all (&rest xs) xs)"))))
                                3))
                 '("the functions do not read: all: its arguments are (&key WORD... (WORD DEFAULT)...), and not (&rest xs)\n"
                   2))))

(ert-deftest concione-how-a-function-is-called-is-in-how-it-is-written ()
  "Not in its body: one that speaks to no object is called by its words too, and a `defun' helps."
  (let ((said (lambda (functions)
                (concione-world "(f :x \"1\")" :objects (list (concione-world-object "shop")) :functions functions))))
    (should (equal (car (funcall said "(defun h (x) (concat x \"!\"))\n(cl-defun g (&key x (y (h x))) (list x y))\n(cl-defun f (&key x) (g :x x))"))
                   "(done (\"1\" \"1!\"))\n"))
    (pcase-dolist (`(,functions . ,why)
                   '(("(defun f (x) x)" . "f: not in the catalog\n")
                     ("(defun h (x) (pin shop x))" . "the functions do not read: h speaks to the objects: write it (cl-defun h (&key ...) ...)\n")
                     ("(cl-defun f (&key x) x)\n(defun h (x) (f :x x))" . "the functions do not read: h speaks to the objects: write it (cl-defun h (&key ...) ...)\n")
                     ("(cl-defun f (x) x)" . "the functions do not read: f: its arguments are (&key WORD... (WORD DEFAULT)...), and not (x)\n")))
      (should (equal (list functions (funcall said functions)) (list functions (list "" why 2)))))))

(ert-deftest concione-at-is-a-text ()
  "A value is a text or a secret: t is neither, and nothing else is looked at."
  (should (equal (concione-test--receive "(shop/version :at t :env \"staging\")" nil)
                 '("" "t: not a value here; a text is written \"t\"\n" 2))))

(ert-deftest concione-an-address-with-a-query-keeps-it ()
  (should (equal (concione--at-url "git+ssh://h/shop?dir=svc" "main") "git+ssh://h/shop?dir=svc&ref=main"))
  (should (equal (concione--at-url "git+ssh://h/shop" "main") "git+ssh://h/shop?ref=main"))
  (should (equal (concione--at-url "git+ssh://h/shop?dir=svc" concione-test--rev)
                 (concat "git+ssh://h/shop?dir=svc&rev=" concione-test--rev)))
  (should (equal (concione--at-url "git+ssh://h/shop?dir=svc" nil) "git+ssh://h/shop?dir=svc"))
  ;; And the verb is asked there.
  (should (equal (concione-test--out-code
                  (seq-take (sinopia-effect-denote
                            (concione-receive '(:catalog "/k.eld")
                                              (sinopia-script-input :argv '("(sub/version :at \"main\")")))
                            (list :files '(("/k.eld" . "((sub . \"git+ssh://h/shop?dir=svc\"))")
                                           ("/nix/store/sub/share/concione/verbs"
                                            . "(:name \"version\" :interface \"1.0\" :autonomy read)\n"))
                                  :commands
                                  `((("nix" "flake" "metadata" "--refresh" "--json" "git+ssh://h/shop?dir=svc&ref=main")
                                     . (ok ,(format "{\"locked\":{\"rev\":%S}}" concione-test--rev)))
                                    (("nix" "build" "--no-link" "--print-out-paths"
                                      ,(concat "git+ssh://h/shop?dir=svc&rev=" concione-test--rev "#object"))
                                     . (ok "/nix/store/sub\n"))
                                    (("/nix/store/sub/bin/verb" "version") . (ok "\"2.0\"\n")))))
                           3))
                 (list (format "%S\n" `(step (sub/version) (at ,concione-test--rev) (answered "2.0"))) 0))))

;;;; One commit, and what is said of it

(defun concione-test--asked (text commands)
  "The commands that concione asks for TEXT in the world of COMMANDS, in order."
  (let ((asked nil))
    (sinopia-effect--fold
     (concione-receive '(:catalog "/catalog.eld" :functions "/functions.el")
                       (sinopia-script-input :argv (list text)))
     nil
     (lambda (_ path)
       (pcase path
         ("/catalog.eld" (sinopia-ok "((shop . \"git+ssh://git.example/shop\"))"))
         ("/functions.el" (sinopia-ok concione-test--functions))
         (_ (pcase (assoc path (concione-test--files commands))
              (`(,_ . ,text) (sinopia-ok text))
              (_ (sinopia-err (list 'no-file path)))))))
     #'ignore
     (lambda (_ told _emit _streams)
       ;; What a command tells is not what it is: the world knows it by its words.
       (setq told (pcase told (`(told ,_ ,command) command) (_ told)))
       (push told asked)
       (or (cdr (assoc told commands)) (sinopia-err (list 'no-answer told))))
     (lambda (state) (cons (sinopia-err 'no-person) state))
     #'ignore)
    (reverse asked)))

(ert-deftest concione-a-verb-is-described-and-called-at-one-commit ()
  ;; The branch is made a commit once, and at it the repository is built: what it says of
  ;; itself and the call are both of what is built, and what is pushed after the commit was
  ;; asked does not change what runs.  Nix is asked twice, the commit and the building; the
  ;; verb is asked of what is built, and it is what it is asked first.
  (let ((built (concione-test--built (concione-test--rev-of "preview"))))
    (should (equal (concione-test--asked
                    "(shop/version :at \"preview\" :env \"preview\")"
                    (concione-test--object "preview" "version" '(:autonomy read)
                                           '(("env=preview") . (ok "\"1.0\"\n"))))
                   `(("nix" "flake" "metadata" "--refresh" "--json" "git+ssh://git.example/shop?ref=preview")
                     ,(concione--built-argv "git+ssh://git.example/shop" (concione-test--rev-of "preview"))
                     (,(concat built "/bin/verb") "version" "env=preview"))))))

(ert-deftest concione-what-a-commit-says-of-itself-is-asked-once ()
  ;; The same verb twice, of a function called twice: built once, called twice.
  (let* ((world (concione-test--object nil "version" '(:autonomy read) '(("env=staging") . (ok "\"1.0\"\n"))))
         (url "git+ssh://git.example/shop")
         (rev (concione-test--rev-of nil))
         (asked (concione-test--asked "(twice :service \"shop\")" world)))
    (should (= (seq-count (lambda (command) (equal command (concione--built-argv url rev))) asked) 1))
    (should (= (seq-count (lambda (command)
                            (equal command (concione--argv (concione-test--built rev) "version" '("env=staging"))))
                          asked)
               2))
    ;; And of nix nothing else is asked than the commit of the branch, each time, and the building.
    (should-not (seq-find (lambda (command)
                            (and (equal (car command) "nix")
                                 (not (member (seq-take (cdr command) 2) '(("flake" "metadata") ("build" "--no-link"))))))
                          asked))
    (should (equal (concione-test--out-code (concione-test--receive "(twice :service \"shop\")" world))
                   (list (concat (concione-test--step '(shop/version (env . "staging")) '(answered "1.0"))
                                 (concione-test--step '(shop/version (env . "staging")) '(answered "1.0"))
                                 "(done (\"v1.0\" \"v1.0\"))\n")
                         0)))))

(ert-deftest concione-a-verb-that-fails-says-what-its-command-said ()
  "The last line of a verb is its own: why is in those before it, two and no more."
  (pcase-dolist (`(,error . ,said)
                 '(("long ago\n\nno key\nrun login\nlogin: it exits with 253\n"
                    . "  no key\n  run login\nshop/login: exit 1: login: it exits with 253\n")
                   ("no key\n" . "shop/login: exit 1: no key\n")
                   ("" . "shop/login: exit 1\n")))
    (should (equal (seq-take (sinopia-effect-denote
                              (funcall (concione--answer "shop/login" #'ignore) `(err (exit 1 "" ,error))) nil)
                             3)
                   (list "" said 1)))))

(ert-deftest concione-a-verb-that-leaves-says-so-and-one-that-left-says-whose-turn-it-is ()
  ;; The three steps of a change: beside, announced, gone.  The story says who is to move.
  (let* ((function "(cl-defun declared (&key place) \"D.\" (infra/tag :at (pin infra \"main\") :place place))")
         (story (lambda (&rest verbs)
                  (let ((answer (concione-world "(declared :place \"shop\")" :functions function
                                                :objects (list (apply #'concione-world-object "infra" verbs)))))
                    (list (nth 1 answer) (nth 2 answer))))))
    (pcase-let ((`(,said ,code)
                 (funcall story '((:name "tag" :autonomy read :gives string :leaves "2027-03-01" :for "version"
                                   :asks ((place string)))
                                  (("place=shop") . "1.4")))))
      (should (equal code 0))
      (should (string-search "infra/tag: leaves on 2027-03-01, for version: who calls is to move before\n" said))
      (should (string-search "→ \"1.4\"" said)))
    (pcase-let ((`(,said ,code) (funcall story '((:name "tag" :left "version")))))
      (should (equal code 1))
      (should (string-search "infra/tag: has left, for version: who calls is to ask that\n" said)))
    (pcase-let ((`(,said ,code) (funcall story '((:name "tag" :left t)))))
      (should (equal code 1))
      (should (string-search "infra/tag: has left: who calls is to ask it no more\n" said)))
    ;; The repository itself, asked a verb that has left, says so: a wrong call.
    (should (equal (seq-take (sinopia-effect-denote
                              (concione-verb-answer '(((:name "tag" :left "version"))) nil
                                                    (sinopia-script-input :argv '("tag" "place=shop")))
                              nil)
                             3)
                   '("" "tag: has left, for version\n" 2)))))

(ert-deftest concione-a-verb-the-repository-has-not-is-not-asked ()
  ;; What the repository says of itself has version alone: build is not run to find out.
  (let ((world (concione-test--object nil "version" '(:autonomy read))))
    (should (equal (concione-test--last (concione-test--receive "(shop/build :at \"main\")" world))
                   '("" "shop/build: is not a verb that the repository has at that commit, nor one it says has left: the repository broke what it offers, or the name is wrong\n" 1)))
    (should-not (seq-find (lambda (command) (string-suffix-p "/bin/verb" (car command)))
                          (concione-test--asked "(shop/build :at \"main\")" world))))
  ;; What is not a line of interfaces is not taken for one; nor what is not a place, for one.
  (let* ((rev (concione-test--rev-of nil))
         (commit `(("nix" "flake" "metadata" "--refresh" "--json" "git+ssh://git.example/shop?ref=main")
                   . (ok ,(format "{\"locked\":{\"rev\":%S}}" rev))))
         (built (lambda (out) (cons (concione--built-argv "git+ssh://git.example/shop" rev) (list 'ok out))))
         (said (lambda (text) (cons (list 'file (concione--said-path (concione-test--built rev))) text)))
         (verbs (lambda (&rest world)
                  (concione-test--last (concione-test--receive "(verbs shop :at \"main\")" (cons commit world))))))
    (should (equal (funcall verbs (funcall built (concat (concione-test--built rev) "\n")) (funcall said "hello\n"))
                   '("" "shop: does not say its verbs\n" 1)))
    ;; Built, and with no file of what it says: it is no object of concione.
    (should (equal (funcall verbs (funcall built (concat (concione-test--built rev) "\n")))
                   '("" "shop: does not say its verbs\n" 1)))
    (should (equal (funcall verbs (funcall built "\n"))
                   '("" "shop: nix does not say where it is built\n" 1)))
    ;; One not brought to `object' yet is told so; any other failure of nix is said as it is.
    (dolist (case `(("error: flake 'git+ssh://h/shop' does not provide attribute 'packages.x86_64-linux.object' or 'object'"
                     . ,(format "shop: does not answer this gateway at %s: its flake has no package `object', as lib.object makes\n"
                                (substring rev 0 7)))
                    ("error: no network" . "shop: exit 1: error: no network\n")))
      (should (equal (funcall verbs (cons (concione--built-argv "git+ssh://git.example/shop" rev)
                                          `(err (exit 1 "" ,(car case)))))
                     ;; What nix told comes first, as of any command that fails.
                     (list "" (concat (car case) (cdr case)) 1))))
    ;; A repository that says no verb has none.
    (should (equal (funcall verbs (funcall built (concat (concione-test--built rev) "\n")) (funcall said ""))
                   '("" "" 0)))))

(ert-deftest concione-a-verb-of-another-interface-is-not-asked ()
  (let ((world (lambda (interface)
                 (concione-test--object nil "version" interface '(("env=staging") . (ok "\"1.0\"\n"))))))
    (should (equal (concione-test--receive "(shop/version :at \"main\" :env \"staging\")"
                                           (funcall world '(:interface "2.0" :autonomy read)))
                   '("" "shop/version: speaks interface \"2.0\", and this gateway 1\n" 1)))
    (should (equal (concione-test--receive "(shop/version :at \"main\" :env \"staging\")"
                                           (funcall world '(:autonomy reads)))
                   '("" "shop/version: says autonomy reads: read or write\n" 1)))
    (should (equal (nth 2 (concione-test--receive "(shop/version :at \"main\" :env \"staging\")"
                                                  (funcall world '(:interface "1.3" :autonomy read))))
                   0))))

(ert-deftest concione-dry-a-verb-that-reads-is-asked-dry ()
  ;; One that only reads answers as ever; one that is not what it says, says what it would do.
  (should (equal (concione-test--receive
                  "(shop/version :at \"main\" :env \"staging\")"
                  (concione-test--object nil "version" '(:autonomy read)
                                         '(("env=staging" "--dry-run") . (ok "\"1.0\"\n")))
                  '("--dry-run"))
                 (list (concione-test--step '(shop/version (env . "staging")) '(answered "1.0"))
                       (concione-test--seen '(shop/version (env . "staging")) '(answered "1.0")) 0))))

(ert-deftest concione-a-verb-that-writes-and-prints-nothing-has-not-answered ()
  (let ((build (concione-test--object nil "build" '(:autonomy write)
                                      '(("version=1") . (ok ""))
                                      '(("version=1" "--predict") . (ok "")))))
    (should (equal (concione-test--receive "(shop/build :at \"main\" :version \"1\")" build '("--yes"))
                   '("" "shop/build: did not give one value: the repository is to mend it\n" 1)))
    (should (equal (nth 2 (concione-test--receive "(shop/build :at \"main\" :version \"1\")" build '("--dry-run")))
                   1))))

;;;; The verbs of an object

(ert-deftest concione-the-verbs-of-an-object-are-what-it-says-of-itself ()
  "Nix is asked to build the repository at the commit, once: what it says of
itself is there, every verb, and nothing of the repository is run."
  (let* ((world (append (concione-test--object nil "version" '(:autonomy read :asks ((env string))))
                        (concione-test--object nil "build" '(:autonomy write))
                        (concione-test--object nil "old" '(:interface "0.9" :autonomy read))))
         (asked (concione-test--asked "(verbs shop :at \"main\")" world)))
    (should (equal (concione-test--receive "(verbs shop :at \"main\")" world)
                   (list (concat
                          "(verb shop/build (:name \"build\" :autonomy write :interface \"1.0\"))\n"
                          "(verb shop/old (wrong \"speaks interface \\\"0.9\\\", and this gateway 1\"))\n"
                          "(verb shop/version (:name \"version\" :autonomy read :asks ((env string)) :interface \"1.0\"))\n")
                         "" 0)))
    ;; To know its verbs nothing of it is run: the commit, and the building, once.
    (should (equal asked
                   (list '("nix" "flake" "metadata" "--refresh" "--json" "git+ssh://git.example/shop?ref=main")
                         (concione--built-argv "git+ssh://git.example/shop" (concione-test--rev-of nil)))))
    (should (equal (nth 2 (concione-test--receive "(verbs moon :at \"main\")" world)) 2))))

(ert-deftest concione-help-says-how-and-what-it-says-is-right ()
  "--help answers on the standard output, with 0; a wrong call is told the same, with 2."
  (pcase-let ((`(,out ,err ,code) (concione-test--receive nil nil '("--help"))))
    (should (equal (list err code) '("" 0)))
    (should (equal (seq-take (sinopia-effect-denote
                              (concione-receive nil (sinopia-script-input :argv '("--moon"))))
                             3)
                   (list "" out 2)))
    ;; Each message it shows is one, where there are a shop and a ship.
    (let ((context (list :objects '(("shop" . "url")) :functions '((ship (&key service env) "" (wait 1)))))
          (start 0) (shown 0))
      (while (string-match "concione \\(?:--dry-run \\)?'\\((\\(?:[^']\\)*)\\)'" out start)
        (let ((message (car (read-from-string (match-string 1 out)))))
          (setq start (match-end 0) shown (1+ shown))
          (should-not (concione--message-wrong context message))))
      (should (= shown 6)))))

(ert-deftest concione-no-branch-is-taken-for-granted ()
  "A message to an object, a list of verbs and a send all say their at: a wrong call, else."
  (should (equal (concione-test--receive "(shop/version :env \"staging\")" nil)
                 '("" "shop/version: says no :at, a branch, a tag or a commit, as :at \"BRANCH\"\n" 2)))
  (should (equal (concione-test--receive "(verbs shop)" nil)
                 '("" "verbs shop: says no :at, as (verbs shop :at \"BRANCH\")\n" 2)))
  ;; A function with a send that says no :at is refused when its file is read, before
  ;; anything is done.
  (should (equal (seq-take (sinopia-effect-denote
                            (concione-receive '(:functions "/c.el")
                                              (sinopia-script-input :argv '("(catalog)")))
                            (list :files '(("/c.el" . "(cl-defun v (&key s) (send s 'version :env \"x\"))"))))
                           3)
                 '("" "the functions do not read: v: (send s 'version ...): says no :at, a branch, a tag or a commit, as :at \"BRANCH\"\n" 2))))

(ert-deftest concione-functions-that-do-not-read-are-a-wrong-call ()
  (should (equal (nth 2 (seq-take (sinopia-effect-denote
                                   (concione-receive '(:functions "/c.el")
                                                     (sinopia-script-input :argv '("(catalog)")))
                                   (list :files '(("/c.el" . "(defun broken (x)"))))
                                  3))
                 2)))

;;;; The book

(defconst concione-test--root
  (file-name-directory (directory-file-name (file-name-directory (or load-file-name buffer-file-name))))
  "The root of the repository.")

(ert-deftest concione-libro-is-current ()
  "The answers written in the book (libro/*.org) are what Emacs answers now.
The examples are evaluated again in a clean Emacs (tools/libro.el); `make libro'
writes them back after a change."
  (let* ((out (with-temp-buffer
                (list (apply #'call-process (expand-file-name invocation-name invocation-directory) nil t nil
                             `("--batch" "-Q"
                               ,@(seq-mapcat (lambda (dir) (list "-L" dir)) load-path)
                               "-l" ,(expand-file-name "tools/libro.el" concione-test--root)
                               "-f" "concione-libro-check"))
                      (buffer-string)))))
    (should (equal out (list 0 (cadr out))))
    (should (string-match-p "the book is current" (cadr out)))))

;;;; The skill

(defconst concione-test--skill (expand-file-name ".agents/skills/concione/" concione-test--root)
  "The skill for who uses concione: its page, and its references.")

(defun concione-test--blocks (page language)
  "The blocks of code in LANGUAGE that PAGE of the skill has, in order."
  (with-temp-buffer
    (insert-file-contents (expand-file-name page concione-test--skill))
    (let ((blocks nil))
      (while (re-search-forward (format "^ *```%s\n\\(\\(?:.*\n\\)*?\\) *```$" language) nil t)
        (push (match-string 1) blocks))
      (nreverse blocks))))

(defun concione-test--block (block)
  "Do BLOCK, of the skill: a file, if its first line names one, or forms.
A form with a comment => VALUE under it gives that value.  How many have one."
  (with-temp-buffer
    (insert block)
    (goto-char (point-min))
    (if (looking-at ";;; \\([a-z]+\\.el\\) ---")
        (progn (write-region nil nil (match-string 1) nil 'silent) 0)
      (let ((said 0))
        (while (progn (forward-comment (point-max)) (not (eobp)))
          (let ((value (eval (read (current-buffer)) t)))
            (when (looking-at "\n;; => ")
              (goto-char (match-end 0))
              (setq said (1+ said))
              (should (equal value (read (current-buffer)))))))
        said))))

(ert-deftest concione-skill-examples-are-current ()
  "The examples of the skill, done in order in an empty directory, give what it says."
  (pcase-dolist (`(,page . ,said) '(("references/verbs.md" . 4) ("references/functions.md" . 4)))
    (let ((default-directory (file-name-as-directory (make-temp-file "skill" t)))
          (text-quoting-style 'grave))
      (unwind-protect
          (should (equal (cons page said)
                         (cons page (apply #'+ (mapcar #'concione-test--block
                                                       (concione-test--blocks page "elisp"))))))
        (delete-directory default-directory t)))))

(ert-deftest concione-skill-messages-are-answered ()
  "Each message that the skill sends is one that its own shop answers."
  (let* ((shop (concione-world-object
                "shop"
                '((:name "version" :autonomy read :gives string :asks ((env string)))
                  (("env=prod") . "1.0"))
                '((:name "build" :autonomy write :gives string :asks ((version string)))
                  (("version=1.0") . "shop:1.0"))))
         (functions (car (concione-test--blocks "references/functions.md" "elisp")))
         (sent 0))
    (dolist (block (append (concione-test--blocks "SKILL.md" "sh")
                           (concione-test--blocks "references/functions.md" "sh")))
      (let ((start 0))
        (while (string-match "concione +\\(--[a-z-]+\\)? *'\\([^']+\\)'" block start)
          (setq start (match-end 0) sent (1+ sent))
          (let ((option (match-string 1 block)) (message (match-string 2 block)))
            (should (equal (list message 0)
                           (list message (nth 2 (concione-world message :objects (list shop) :functions functions
                                                                :options (and option (list option)))))))))))
    (should (= sent 8))))

(ert-deftest concione-skill-names-what-is-there ()
  "What the skill names of concione, a function, a library or an error, is there."
  (dolist (page '("SKILL.md" "references/verbs.md" "references/functions.md"))
    (with-temp-buffer
      (insert-file-contents (expand-file-name page concione-test--skill))
      (while (re-search-forward "\\_<concione-[a-z-]+" nil t)
        (let ((name (intern (match-string 0))))
          (should (equal (cons name t)
                         (cons name (and (or (fboundp name) (featurep name) (get name 'error-conditions)) t)))))))))

;;;; The vocabulary of a verb

(ert-deftest concione-the-vocabulary-of-a-verb-holds ()
  "The functions of the interface 1.0 in Lisp are there, with the arity they had."
  (pcase-dolist (`(,function . ,arity) concione-verb-vocabulary)
    (should (equal (cons function (func-arity function)) (cons function arity)))))

(ert-deftest concione-the-steps-of-a-verb-compose-as-lisp-does ()
  (let* ((git (lambda (&rest words) (concione-ask (cons "git" words))))
         (world '(:commands ((("git" "a") . (ok "1\n")) (("git" "b") . (ok "2\n")) (("git" "1" "2") . (ok "3"))
                             (("git" "no") . (err (exit 7 "" "why\n"))) (("push") . (ok "pushed"))
                             ((input "SECRET" ("enter")) . (ok "in"))
                             ((input "SECRET" ("shut")) . (err (exit 1 "" ""))))
                  :files (("/f" . "text"))))
         (try (lambda (function &rest argv)
                (concione-verb-try '(:name "v" :interface "1.0" :autonomy write) function argv world)))
         (secret (lambda (word) (concione-input (sinopia-secret "s" "SECRET") (list word)))))
    ;; In a `mapcar', in a function that helps, the answer of one in another.
    (should (equal (funcall try (lambda (_ _) (apply git (mapcar git '("a" "b"))))) '("\"3\"\n" "" 0)))
    (should (equal (funcall try (lambda (_ _) (concione-say "now") (concione-read "/f"))) '("\"text\"\n" "now\n" 0)))
    (should (equal (funcall try (lambda (_ _) (concione-write "/g" "new") (concione-read "/g"))) '("\"new\"\n" "" 0)))
    (should (equal (funcall try (lambda (_ _) (concione-ask (funcall secret "enter")))) '("\"in\"\n" "" 0)))
    ;; Dry, a change is said and not made.
    (should (equal (funcall try (lambda (_ _) (concione-live '("moon")) "done") "--predict")
                   '("\"done\"\n" "would run moon\n" 0)))
    ;; What fails ends the verb and is said, without its secret; or it is caught.
    (should (equal (funcall try (lambda (_ _) (funcall git "no") (funcall git "a")))
                   '("" "why\ngit no: it exits with 7\n" 1)))
    (should (equal (funcall try (lambda (_ _) (concione-ask (funcall secret "shut")))) '("" "shut: it exits with 1\n" 1)))
    (should (string-match-p "\\`/no: " (nth 1 (funcall try (lambda (_ _) (concione-read "/no"))))))
    (should (equal (car (funcall try (lambda (_ _) (condition-case why (funcall git "no") (concione-command (nth 1 why))))))
                   "7\n"))
    ;; The end is the end, from any depth, also where errors are ignored.
    (should (equal (funcall try (lambda (_ _) (ignore-errors (mapc (lambda (_) (concione-fail "stop" 2)) '(1))) 1))
                   '("" "stop\n" 2)))
    ;; Outside a verb nothing is asked.
    (should-error (concione-ask '("git" "a")))
    ;; A verb that says it reads is held to it.
    (should (equal (nth 2 (concione-verb-try '(:name "v" :interface "1.0" :autonomy read)
                                             (lambda (_ _) (concione-live '("push"))) nil world))
                   1))))

(ert-deftest concione-live-gives-what-is-not-a-text-as-it-is ()
  "Predicted, a command that changes has no answer.
Sinopia gives the verb, in its place, a value that is not a text: it comes as
it is, so that a verb that does nothing of it goes on, and one that takes it
apart is refused by what takes it apart.  A text is trimmed, as ever."
  (let ((answering (lambda (answer) (lambda (_steps) (sinopia-ok answer)))))
    (let ((concione-turns--do (funcall answering 'not-a-text)))
      (should (eq (concione-live '("moon")) 'not-a-text)))
    (let ((concione-turns--do (funcall answering " built\n")))
      (should (equal (concione-live '("moon")) "built")))))

(ert-deftest concione-a-verb-removes-what-it-made-however-it-ends ()
  "Also where a change is said and not made: the rest of the verb is not done, its removal is."
  (let ((try (lambda (autonomy change &rest argv)
               (concione-verb-try
                `(:name "v" :interface "1.0" :autonomy ,autonomy)
                (lambda (_ _) (unwind-protect (progn (funcall change) (concione-say "after") "done")
                                (concione-say (concione-ask '("rm" "t")))))
                argv '(:commands ((("rm" "t") . (ok "removed")) (("push") . (ok "")))))))
        (push (lambda () (concione-live '("push"))))
        (write (lambda () (concione-write "/f" "x"))))
    (should (equal (funcall try 'write push) '("\"done\"\n" "after\nremoved\n" 0)))
    (should (equal (funcall try 'write push "--dry-run") '("" "would run push\nremoved\n" 0)))
    (should (equal (funcall try 'write write "--dry-run") '("" "would write /f\nremoved\n" 0)))
    (should (equal (funcall try 'write push "--predict") '("\"done\"\n" "would run push\nafter\nremoved\n" 0)))
    (dolist (argv '(nil ("--dry-run") ("--predict")))
      (should (equal (apply try 'read push argv) '("" "refused, this only reads: run push\nremoved\n" 1))))))

(ert-deftest concione-a-script-of-verbs-keeps-to-the-vocabulary ()
  (let ((file (make-temp-file "verbs" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "#!/usr/bin/env giornata\n"
                    "(defun v (_pairs input) (concione-ask '(\"ls\")))\n"
                    "(concione-verb-main `(((:name \"v\") . v)))\n"))
          (should-not (concione-verb-check file))
          (with-temp-file file
            (insert "(defun v (_pairs input)\n"
                    "  (list (sinopia-effect-ask '(\"ls\") (lambda (a) (sinopia-effect-say a)))))\n"))
          (should (equal (concione-verb-check file) '(sinopia-effect-ask sinopia-effect-say))))
      (delete-file file))))

(ert-deftest concione-verb-try-feeds-a-secret-word ()
  (should (equal (concione-verb-try
                  '(:name "v" :interface "1.0" :autonomy read :asks ((access string :doc "" :secret t)))
                  (lambda (pairs _input) (alist-get 'access pairs))
                  nil '(:stdin "TOKEN"))
                 '("\"TOKEN\"\n" "" 0))))

(ert-deftest concione-verb-files-are-those-after-the-verb ()
  (should (equal (concione-verb-files
                  '(:name "v" :interface "1.0" :autonomy write)
                  (lambda (_pairs _input) (concione-write "/f" "new") "ok")
                  nil '(:files (("/f" . "old")) :stdin "S"))
                 '(("/f" . "new")))))

(ert-deftest concione-a-command-tells-what-it-says ()
  "Told nothing, a reading is quiet while it goes well; failed, it tells why, and the verb too."
  (let ((verb '(:name "v" :interface "1.0" :autonomy read))
        (ask (lambda (streams) (lambda (_pairs _input)
                                 (concione-ask (concione-told streams '("nix" "eval")))))))
    (should (equal (concione-verb-try verb (funcall ask nil) nil
                                      '(:commands ((("nix" "eval") . (ok "1\n")))))
                   '("\"1\"\n" "" 0)))
    (should (equal (concione-verb-try verb (funcall ask '(out err)) nil
                                      '(:commands ((("nix" "eval") . (ok "1\n")))))
                   '("\"1\"\n" "1\n" 0)))
    (should (equal (concione-verb-try verb (funcall ask nil) nil
                                      '(:commands ((("nix" "eval") . (err (exit 1 "" "no\n"))))))
                   '("" "no\nnix eval: it exits with 1\n" 1)))))

(ert-deftest concione-name-is-what-was-on-the-command-line ()
  (should (equal (concione-name '(dev)) "dev"))
  (should-error (concione-name '(branch "main")))
  (should-error (concione-name "dev")))


;;; concione-test.el ends here
