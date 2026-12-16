# The outputs of the flake, each from the file that makes it.
#
#   emacs.nix    ConciOne as a package of Emacs
#   object.nix   a repository that answers, built: one package
#   verbs.nix    the same, as the apps of before: for the passage
#   gateway.nix  the gateway made someone's
#   checks.nix   what `nix flake check' holds
#   site.nix     the book as a site
#
# What crosses from Nix to Lisp is one value in each of object.nix and gateway.nix, and
# lisp/concione-self.el is the one place that reads it.  Nix names no verb.
{ self, nixpkgs, sinopia, ocra, ... }:
let
  # ponytail: x86_64-linux only, like Sinopia; genAttrs over systems when needed.
  system = "x86_64-linux";
  lisp = ../lisp;

  emacs = import ./emacs.nix { inherit nixpkgs sinopia lisp; };
  pkgs = import nixpkgs { inherit system; overlays = [ emacs.overlay ]; };
  site = import ./site.nix { inherit pkgs ocra; root = ../.; };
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
    # The old way, an app a verb, beside `object' until every gateway is this one.
    verbs = import ./verbs.nix { inherit (self.lib) object; };
    # The gateway made someone's: `lib.gateway pkgs { catalog; compositions; }' is a package
    # whose bin/concione answers with those objects and those compositions, and nothing else.
    gateway = import ./gateway.nix { inherit sinopia lisp; script = ../bin/concione.el; };
  };

  packages.${system} = {
    default = pkgs.emacs-nox.pkgs.concione;
    # nix build .#site → the book as a site (https://avit-io.github.io/concione/)
    inherit site;
  };

  checks.${system} = import ./checks.nix { inherit pkgs site; lib = self.lib; root = ../.; };

  devShells.${system}.default = pkgs.mkShell { packages = [ (emacs.withEngine pkgs) pkgs.gnumake ]; };

  formatter.${system} = pkgs.nixpkgs-fmt;
}
