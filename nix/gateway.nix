# The gateway made someone's.
#
# Nix says where the catalog and the functions are, and with what programs the functions
# run besides nix, which is the caller's.  The script is bin/concione.el, the same for every
# gateway: what differs is the one value it is told.
#
#   concione.lib.gateway pkgs { catalog = ./catalog.eld; functions = ./functions.el; }
#
# `loadPath' is where the functions find what they `require'.
{ sinopia, lisp, script }:
pkgs: { catalog ? null, functions ? null, programs ? [ ], loadPath ? [ ] }:
sinopia.lib.giornata pkgs {
  name = "concione";
  inherit script;
  runtimeInputs = programs;
  loadPath = [ lisp ] ++ loadPath;
  # The one value that Nix says to Lisp: lisp/concione-self.el reads it.
  runtimeEnv.CONCIONE_HAS = builtins.toJSON {
    catalog = if catalog == null then null else "${catalog}";
    functions = if functions == null then null else "${functions}";
  };
}
