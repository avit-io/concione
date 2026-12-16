# The book (libro/), a page a chapter, with Org's own HTML export, in the colours of Ocra
# (make site).  Nothing is evaluated: the answers are in the files.
{ pkgs, ocra, root }:
pkgs.runCommand "concione-site"
{
  nativeBuildInputs = [ pkgs.emacs-nox pkgs.gnumake ];
  src = pkgs.lib.fileset.toSource {
    inherit root;
    fileset = pkgs.lib.fileset.unions [ (root + "/libro") (root + "/site") (root + "/tools/sito.el") (root + "/Makefile") ];
  };
} ''
  export HOME=$TMPDIR
  cp -r $src src && chmod -R u+w src && cd src
  make site OCRA=${ocra}/lisp
  cp -r _build/concione $out
''
