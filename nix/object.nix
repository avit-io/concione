# A repository that answers.
#
# Nix says three things of it, and no more: where its source is at this commit, with what
# programs its verbs run, and that what it says of itself is built closed off from the world.
# Which verbs there are, what they ask and what they do is in its script, in Lisp: Nix names
# none of them.
#
#   let object = concione.lib.object pkgs { inherit self; programs = [ pkgs.git ]; }; in {
#     apps.${system}.verb = object.app;         # nix run FLAKE#verb -- VERB WORD=VALUE...
#     packages.${system}.verbs = object.verbs;  # what it says of itself at this commit
#   }
#
# `self' is the flake of the repository: it answers for that repository at that commit, from
# wherever it is called.  `script' is its verbs, whose last line is `concione-verb-main';
# `loadPath' is where the script finds what it requires.
{ sinopia, lisp }:
pkgs: { self, script ? "${self}/verbs.el", programs ? [ ], loadPath ? [ ] }:
let
  verb = sinopia.lib.giornata pkgs {
    name = "verb";
    inherit script;
    runtimeInputs = programs;
    loadPath = [ lisp ] ++ loadPath;
    # The one value that Nix says to Lisp: lisp/concione-self.el reads it, and nothing else
    # does.  A tree with uncommitted changes has no commit.
    runtimeEnv.CONCIONE_SELF = builtins.toJSON {
      root = "${self}";
      rev = self.rev or null;
      count = self.revCount or null;
    };
  };
in
{
  # The repository, answering: the verb is its first argument.
  app = {
    type = "app";
    program = "${verb}/bin/verb";
    meta.description = "The repository, answering: the verb is its first argument";
  };

  # What the repository says of itself: every verb, a line each.  It depends on the commit
  # and on nothing else, so it is a derivation: built once for a commit, with no network and
  # no world to read, and never again on a machine that has it.
  verbs = pkgs.runCommand "verbs" { } ''
    export HOME=$TMPDIR
    ${verb}/bin/verb describe > $out
  '';
}
