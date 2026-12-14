# ConciOne

Messaggi a repository che rispondono da sé. Un repository offre i suoi verbi come app del suo
flake; ConciOne gli manda messaggi, lega le risposte di uno nelle domande dell'altro, e dice
ogni passo come una riga di Lisp. È scritto in Emacs Lisp sopra
[Sinopia](https://github.com/avit-io/sinopia), da cui prende i piani: ogni giro si può fare a
secco, e una scrittura si legge come la sua previsione.

```sh
concione '(catalog)'                                       # che cosa c'è
concione '(verbs shop)'                                    # i verbi di un oggetto, e che cosa dicono di sé
concione '(shop/version (env . "staging"))'                # un verbo di un oggetto
concione --dry-run '(ship (service . "shop") (env . "prod"))'  # una composizione, a secco
```

```
(step (pin "shop" "prod") (answered "0123…"))
(step (shop/version (at . "0123…") (env . "prod")) (answered "1.0"))
(step (shop/build (at . "0123…") (version . "1.0")) (predicted "shop:1.0"))
(done "registry/shop:1.0")
```

Il motore non conosce nessun repository e nessuna procedura: è essenziale, e chi lo usa lo
estende.

Il libro, [Parlare in piazza](https://avit-io.github.io/concione/), lo racconta un capitolo per
volta, con esempi che si rieseguono (`libro/`, `make libro`).

| che cosa                | dove                                                            |
|-------------------------|-----------------------------------------------------------------|
| il motore               | questo repository: `lisp/concione.el`                           |
| il protocollo dei verbi | `lisp/concione-verb.el`: `describe`, `--dry-run`, `--predict`   |
| i blocchi Org           | `lisp/ob-concione.el`                                           |
| gli oggetti             | un catalogo, `((shop . "git+ssh://…/shop"))`, di chi lo usa     |
| le composizioni         | un file di `defun`, di chi lo usa                               |
| i verbi                 | in ogni repository, con `lib.verbs`                             |

## Che cosa esce

Un verbo e il gateway escono allo stesso modo:

| dove            | che cosa                                                          |
|-----------------|-------------------------------------------------------------------|
| uscita standard | solo valori, una riga di Lisp ciascuno, da rileggere con `read`   |
| errore standard | il racconto, per chi guarda: ciò che i comandi dicono, e perché è fallito |
| codice          | 0 fatto, 1 fallito, 2 messaggio sbagliato e niente fatto, 3 a secco non si vede oltre |

Un verbo dà un valore solo, con `concione-give`; il gateway dà un `(step …)` per messaggio e
per ultimo `(done VALORE)`. Chi fallisce non dà niente: lo dicono il codice e il racconto.

## Farlo proprio

```nix
concione.lib.concione pkgs {
  catalog = ./catalog.eld;
  compositions = ./compositions.el;
  loadPath = [ ./lisp ];          # ciò che le composizioni richiedono
}
```

dà un pacchetto con `bin/concione`, che risponde con quegli oggetti e quelle composizioni e
con nient'altro. Un repository espone i suoi verbi con `lib.verbs`.

## Un verbo

Un verbo è un'app del flake del suo repository. Dice di sé un'interfaccia, `1.x`, e la sua
autonomia, `read` o `write`; riceve le parole come `PAROLA=VALORE` e dà un valore.

```elisp
;;; verbs.el --- I verbi di shop  -*- lexical-binding: t; -*-
(require 'concione-verb)

(concione-verb-main
 `(((:name "version" :interface "1.0" :autonomy read
     :doc "La versione per un ambiente." :asks ((env string :doc "l'ambiente")) :gives string)
    . ,(lambda (pairs input)
         (let ((count (or (concione-get "CONCIONE_COUNT" (sinopia-script-input-env input)) "0")))
           (concione-give (format "1.0.%s-%s" count (alist-get 'env pairs)))))))
```

```nix
apps.x86_64-linux = concione.lib.verbs pkgs {
  inherit self;
  script = ./verbs.el;
  names = [ "version" ];
};
```

Il gateway chiede ogni verbo a un solo commit: un ramo, o il ramo del flake, diventa prima
un commit, e `describe` e la chiamata girano lì. A secco, anche un verbo che legge è chiamato
con `--dry-run`: legge come sempre, e se non è ciò che dice, dice che cosa cambierebbe invece
di cambiarlo.

## Le composizioni

Una composizione è un `defun` del file delle composizioni. Le parole dopo `&optional` si
possono omettere e valgono `nil`; `&rest` non ha nomi, e un messaggio dà ogni parola per nome.
`send`, `pin`, `confirm` e `wait` sono di quel file soltanto: una libreria che parla agli
oggetti li riceve, come ogni funzione, e fa i suoi passi con `sinopia-steps`, che è `plan`.

```elisp
;; lisp/shop-lib.el, sul loadPath
(require 'sinopia-steps)
(defun shop-lib-version (send service)
  (sinopia-steps
    (use version (funcall send service 'version :env "staging"))
    (done (concat "v" version))))

;; compositions.el
(require 'shop-lib)
(defun release (service)
  "La versione di SERVICE, con la v."
  (plan (shop-lib-version #'send service)))
```

## Le prove

`nix flake check`, o `make test` con Sinopia clonato accanto. Il test `concione-libro-is-current`
controlla che le risposte scritte nel libro siano ancora quelle; `make libro` le riscrive.
