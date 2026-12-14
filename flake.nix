{
  description = "ConciOne: messages to repositories that answer for themselves, in Emacs Lisp";

  inputs.sinopia.url = "github:avit-io/sinopia";
  inputs.nixpkgs.follows = "sinopia/nixpkgs";
  # Ocra, for the colours of the site: the one Sinopia has.
  inputs.ocra.follows = "sinopia/ocra";

  outputs = { self, nixpkgs, sinopia, ocra }:
    let
      # ponytail: x86_64-linux only, like Sinopia; genAttrs over systems when needed.
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; overlays = [ self.overlays.default ]; };

      # The site: the book (libro/), a page a chapter, with Org's own HTML export, in the colours
      # of Ocra (make site). Nothing is evaluated: the answers are in the files.
      site = pkgs.runCommand "concione-site"
        {
          nativeBuildInputs = [ pkgs.emacs-nox pkgs.gnumake ];
          src = pkgs.lib.fileset.toSource {
            root = ./.;
            fileset = pkgs.lib.fileset.unions [ ./libro ./site ./tools/sito.el ./Makefile ];
          };
        } ''
        export HOME=$TMPDIR
        cp -r $src src && chmod -R u+w src && cd src
        make site OCRA=${ocra}/lisp
        cp -r _build/concione $out
      '';
    in
    {
      # The engine as a package of every Emacs: (require 'concione), (require 'ob-concione).
      overlays.default = nixpkgs.lib.composeExtensions sinopia.overlays.default (final: prev: {
        emacsPackagesFor = emacs: (prev.emacsPackagesFor emacs).overrideScope (efinal: eprev: {
          concione = efinal.trivialBuild {
            pname = "concione";
            version = "1.0.0";
            src = ./lisp;
            packageRequires = [ efinal.sinopia ];
          };
        });
      });

      # The Emacs that has the engine, for the pkgs of the caller.
      lib.emacs = pkgs:
        (pkgs.extend self.overlays.default).emacs-nox.pkgs.withPackages (epkgs: [ epkgs.concione ]);

      # The gateway made someone's: `lib.concione pkgs { catalog; compositions; }` is a package
      # whose bin/concione answers with those objects and those compositions, and nothing else.
      # loadPath is where the compositions find what they `require'; runtimeInputs the programs
      # they call besides nix, which is the caller's.
      lib.concione = pkgs: { catalog ? null, compositions ? null, loadPath ? [ ], runtimeInputs ? [ ] }:
        sinopia.lib.giornata pkgs {
          name = "concione";
          inherit runtimeInputs;
          loadPath = [ ./lisp ] ++ loadPath;
          script = pkgs.writeText "concione.el" ''
            ;;; -*- lexical-binding: t -*-
            (require 'concione)
            (sinopia-script-main
             (lambda (input)
               (concione-receive '(${pkgs.lib.optionalString (catalog != null) ":catalog \"${catalog}\""}
                                   ${pkgs.lib.optionalString (compositions != null) ":compositions \"${compositions}\""})
                                 input))
             (function concione-story))
          '';
        };

      # The verbs a repository offers, as apps of its flake: each NAME of NAMES runs SCRIPT, whose
      # last line is `concione-verb-main'.  `self' is the flake of the repository: the verb
      # answers for that repository at that commit, from wherever it is called.
      lib.verbs = pkgs: { self, script, names, runtimeInputs ? [ ], loadPath ? [ ] }:
        pkgs.lib.genAttrs names (name:
          let
            package = sinopia.lib.giornata pkgs {
              inherit name script runtimeInputs;
              loadPath = [ ./lisp ] ++ loadPath;
              runtimeEnv = {
                CONCIONE_VERB = name;
                CONCIONE_ROOT = "${self}";
                # A tree with uncommitted changes has no commit: they stay empty.
                CONCIONE_REV = self.rev or "";
                CONCIONE_COUNT = if self ? revCount then toString self.revCount else "";
              };
            };
          in
          {
            type = "app";
            program = "${package}/bin/${name}";
            # meta.concione: the gateway asks only the apps that have it.
            meta = {
              description = "The verb ${name}";
              concione = true;
            };
          });

      packages.${system} = {
        default = pkgs.emacs-nox.pkgs.concione;
        # nix build .#site → the book as a site (https://avit-io.github.io/concione/)
        inherit site;
      };

      checks.${system} = {
        inherit site;
        # No warning is let through, and the laws as tests.
        lisp = pkgs.runCommand "concione-test-lisp"
          { nativeBuildInputs = [ (self.lib.emacs pkgs) ]; } ''
          export HOME=$TMPDIR
          cp -r ${./lisp} lisp && cp -r ${./test} test && cp -r ${./libro} libro && cp -r ${./tools} tools
          chmod -R u+w .
          emacs --batch -Q -L lisp --eval '(setq byte-compile-error-on-warn t)' \
            -f batch-byte-compile lisp/*.el
          rm -f lisp/*.elc
          emacs --batch -Q -L lisp -l test/concione-test.el -l test/ob-concione-test.el -f ert-run-tests-batch-and-exit
          touch $out
        '';

        # A gateway made with a catalog and compositions knows them, and only them.
        app = pkgs.runCommand "concione-test-app"
          {
            nativeBuildInputs = [
              (self.lib.concione pkgs {
                catalog = pkgs.writeText "catalog.eld" ''((shop . "git+ssh://git.example/shop"))'';
                compositions = pkgs.writeText "compositions.el" ''
                  (defun hello (name) "Say hello." (plan (done (concat "hello " name))))
                '';
              })
            ];
          } ''
          export HOME=$TMPDIR
          test "$(concione '(catalog)')" = '(object shop "git+ssh://git.example/shop")
          (composition hello (name) "Say hello.")'
          test "$(concione '(hello (name . "you"))')" = '(done "hello you")'
          touch $out
        '';
      };

      devShells.${system}.default = pkgs.mkShell { packages = [ (self.lib.emacs pkgs) pkgs.gnumake ]; };

      formatter.${system} = pkgs.nixpkgs-fmt;
    };
}
