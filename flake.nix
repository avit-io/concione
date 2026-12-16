{
  description = "ConciOne: messages to repositories that answer for themselves, in Emacs Lisp";

  inputs.sinopia.url = "github:avit-io/sinopia";
  inputs.nixpkgs.follows = "sinopia/nixpkgs";
  # Ocra, for the colours of the site: the one Sinopia has.
  inputs.ocra.follows = "sinopia/ocra";

  # Nix says where things are at a commit, with what they run, and how closed off; what they
  # mean is in lisp/.  Each of those is a file of nix/, and this is their index.
  outputs = inputs: import ./nix inputs;
}
