# The gateway made someone's.
#
# Nix says where the catalog and the compositions are, and with what programs the compositions
# run besides nix, which is the caller's.  The script is bin/concione.el, the same for every
# gateway: what differs is the one value it is told.
#
#   concione.lib.gateway pkgs { catalog = ./catalog.eld; compositions = ./compositions.el; }
#
# `loadPath' is where the compositions find what they `require'.
{ sinopia, lisp, script }:
pkgs: { catalog ? null, compositions ? null, programs ? [ ], loadPath ? [ ] }:
sinopia.lib.giornata pkgs {
  name = "concione";
  inherit script;
  runtimeInputs = programs;
  loadPath = [ lisp ] ++ loadPath;
  # The one value that Nix says to Lisp: lisp/concione-self.el reads it.
  runtimeEnv.CONCIONE_HAS = builtins.toJSON {
    catalog = if catalog == null then null else "${catalog}";
    compositions = if compositions == null then null else "${compositions}";
  };
}
