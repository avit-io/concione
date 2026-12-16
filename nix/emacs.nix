# ConciOne as a package of Emacs, beside Sinopia, which it needs.
{ nixpkgs, sinopia, lisp }:
rec {
  overlay = nixpkgs.lib.composeExtensions sinopia.overlays.default (final: prev: {
    emacsPackagesFor = emacs: (prev.emacsPackagesFor emacs).overrideScope (efinal: eprev: {
      concione = efinal.trivialBuild {
        pname = "concione";
        version = "1.0.0";
        src = lisp;
        packageRequires = [ efinal.sinopia ];
      };
    });
  });

  # The Emacs that has the engine, for the pkgs of the caller.
  withEngine = pkgs: (pkgs.extend overlay).emacs-nox.pkgs.withPackages (epkgs: [ epkgs.concione ]);
}
