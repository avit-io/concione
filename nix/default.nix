# The outputs of the flake, each from the file that makes it.
#
#   emacs.nix    ConciOne as a package of Emacs
#   object.nix   a repository that answers, built: one package
#   gateway.nix  the gateway made someone's
#   checks.nix   what `nix flake check' holds
#
# The site is the book (libro/), a page a chapter, as Ocra writes a folder of Org.
#
# What crosses from Nix to Lisp is one value in each of object.nix and gateway.nix, and
# lisp/concione-self.el is the one place that reads it.  Nix names no verb.
{ self, nixpkgs, sinopia, ocra, taccuino, ... }:
let
  # ponytail: x86_64-linux only, like Sinopia; genAttrs over systems when needed.
  system = "x86_64-linux";
  lisp = ../lisp;

  emacs = import ./emacs.nix { inherit nixpkgs sinopia lisp; };
  pkgs = import nixpkgs { inherit system; overlays = [ emacs.overlay ]; };
  site = import "${ocra}/nix/libro.nix" pkgs { name = "concione"; src = ../libro; };

  # The skills for who works here: ours is in .agents/skills, these are of Sinopia, how code is
  # written and how it is changed. nix run .#skills writes them there.
  skills = taccuino.lib.compose pkgs {
    root = ../.;
    from = { inherit (sinopia.lib.skills) good-parts law-first refactoring; };
  };
in
{
  # The engine as a package of every Emacs: (require 'concione), (require 'ob-concione).
  overlays.default = emacs.overlay;

  lib = {
    # The Emacs that has the engine, for the pkgs of the caller.
    emacs = emacs.withEngine;
    # A repository that answers: `lib.object pkgs { inherit self; }' is the package that the
    # gateway builds once for a commit, and then speaks to: bin/verb, and what it says of itself.
    object = import ./object.nix { inherit sinopia lisp; };
    # The gateway made someone's: `lib.gateway pkgs { catalog; functions; }' is a package
    # whose bin/concione answers with those objects and those functions, and nothing else.
    gateway = import ./gateway.nix { inherit sinopia lisp; script = ../bin/concione.el; };
    # The skill for who uses it: how to send a message, offer a verb, bind verbs. Another
    # repository takes it with github:avit-io/taccuino.
    skills.concione = ../.agents/skills/concione;
  };

  packages.${system} = {
    default = pkgs.emacs-nox.pkgs.concione;
    # nix build .#site → the book as a site (https://avit-io.github.io/concione/)
    inherit site;
    # nix run .#skills → the skills of others, as flake.lock has them, in .agents/skills
    skills = skills.program;
  };

  checks.${system} = import ./checks.nix { inherit pkgs site; skills = skills.check; lib = self.lib; root = ../.; };

  devShells.${system}.default = pkgs.mkShell { packages = [ (emacs.withEngine pkgs) pkgs.gnumake ]; };

  formatter.${system} = pkgs.nixpkgs-fmt;
}
