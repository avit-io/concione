# A repository that answers, built: one package of its flake.
#
#   packages.${system}.object = concione.lib.object pkgs { inherit self; programs = [ pkgs.git ]; };
#
#   bin/verb                  the repository, answering: verb VERB WORD=VALUE...
#   share/concione/verbs      what it says of itself at this commit: every verb, a line each
#
# Nix is asked of a repository once for a commit: to build this.  Then the gateway speaks to
# what is built, and Nix is not asked again.  So Nix says three things, and no more: where
# the source is at this commit, with what programs its verbs run, and that what the
# repository says of itself is written closed off from the world.  Which verbs there are,
# what they ask and what they do is in its script, in Lisp: Nix names none of them.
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
pkgs.runCommand "object"
{
  # nix run FLAKE#object -- VERB WORD=VALUE..., for who asks by hand.
  meta.mainProgram = "verb";
  meta.description = "The repository, answering concione: bin/verb, and what it says of itself";
} ''
  export HOME=$TMPDIR
  mkdir -p $out/bin $out/share/concione
  ln -s ${verb}/bin/verb $out/bin/verb
  # It depends on the commit and on nothing else: here there is no network, and no world to read.
  $out/bin/verb describe > $out/share/concione/verbs
''
