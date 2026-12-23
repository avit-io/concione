# What `nix flake check' holds.
{ pkgs, lib, site, skills, root }:
let
  # A repository of one verb, as another flake would be: its source, and a commit.
  shop = lib.object pkgs { self = source; };
  source = {
    outPath = pkgs.writeTextDir "verbs.el" ''
      ;;; -*- lexical-binding: t -*-
      (require 'concione-verb)
      (concione-verb-main
       `(((:name "version" :interface "1.0" :autonomy read :asks ((env string :doc "where")) :gives string)
          . ,(lambda (pairs input)
               (format "1.0-%s.%s" (alist-get 'env pairs)
                       (plist-get (concione-self input) :count))))))
    '';
    rev = "0123456789abcdef0123456789abcdef01234567";
    revCount = 12;
  };
in
{
  inherit site;
  # The skills in the repository: those of others are those of flake.lock, and ours is well made.
  inherit skills;

  # No warning is let through, and the laws as tests.
  lisp = pkgs.runCommand "concione-test-lisp"
    { nativeBuildInputs = [ (lib.emacs pkgs) ]; } ''
    export HOME=$TMPDIR
    for dir in lisp bin test libro tools .agents; do cp -r ${root}/$dir $dir; done
    chmod -R u+w .
    emacs --batch -Q -L lisp --eval '(setq byte-compile-error-on-warn t)' \
      -f batch-byte-compile lisp/*.el
    rm -f lisp/*.elc
    emacs --batch -Q -L lisp -l test/concione-test.el -l test/ob-concione-test.el -f ert-run-tests-batch-and-exit
    touch $out
  '';

  # A gateway made with a catalog and functions knows them, and only them.
  gateway = pkgs.runCommand "concione-test-gateway"
    {
      nativeBuildInputs = [
        (lib.gateway pkgs {
          catalog = pkgs.writeText "catalog.eld" ''((shop . "git+ssh://git.example/shop"))'';
          functions = pkgs.writeText "functions.el" ''
            (cl-defun hello (&key name) "Say hello." (concat "hello " name))
          '';
        })
      ];
    } ''
    export HOME=$TMPDIR
    test "$(concione '(catalog)')" = '(object shop "git+ssh://git.example/shop")
    (cl-defun hello (&key name) "Say hello.")'
    test "$(concione '(hello :name "you")')" = '(done "hello you")'
    touch $out
  '';

  # A repository that answers, built: what it says of itself is there, and its bin/verb does
  # the verb it is asked first, knowing its commit from what Nix said.
  object = pkgs.runCommand "concione-test-object" { } ''
    export HOME=$TMPDIR
    test "$(cat ${shop}/share/concione/verbs)" = '(:name "version" :interface "1.0" :autonomy read :asks ((env string :doc "where")) :gives string)'
    test "$(${shop}/bin/verb version env=staging)" = '"1.0-staging.12"'
    touch $out
  '';
}
