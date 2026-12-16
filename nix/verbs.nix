# The old way to answer, for a gateway that does not know `object' yet: an app for each verb.
#
#   apps.${system} = concione.lib.verbs pkgs { inherit self; script = ./verbs.el; names = [ "version" ]; };
#
# A repository offers both while it is brought over: whoever calls it, with the gateway of
# before or with this one, is answered, so repositories are merged in any order and the
# gateways change last.  The verb is the one of `lib.object', and CONCIONE_ROOT, _REV and _COUNT
# are there for a script that does not read `concione-self' yet.
#
# shortcut: only for the passage, goes away before 1.0, when no gateway asks for apps.
{ object }:
pkgs: { self, script, names, runtimeInputs ? [ ], loadPath ? [ ] }:
let
  built = object pkgs { inherit self script loadPath; programs = runtimeInputs; };
in
pkgs.lib.genAttrs names (name: {
  type = "app";
  program = "${pkgs.writeShellScript name ''
    export CONCIONE_ROOT=${self} CONCIONE_REV=${self.rev or ""} CONCIONE_COUNT=${toString (self.revCount or "")}
    exec ${built}/bin/verb ${name} "$@"
  ''}";
  # meta.concione: the gateway of before asks only the apps that have it.
  meta = { description = "The verb ${name}"; concione = true; };
})
