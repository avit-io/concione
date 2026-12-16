;;; concione.el --- The gateway, as a script  -*- lexical-binding: t; -*-
;; The gateway of whoever made it theirs: it answers with the catalog and the compositions
;; that Nix says it has (see `concione-self-has'), and nothing else.
(require 'concione)
(sinopia-script-main
 (lambda (input) (concione-receive (concione-self-has input) input))
 #'concione-story)
