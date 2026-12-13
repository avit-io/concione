# ConciOne

Messaggi a repository che rispondono da sé. Un repository offre i suoi verbi come app del suo
flake; ConciOne gli manda messaggi, lega le risposte di uno nelle domande dell'altro, e dice
ogni passo come una riga di Lisp. È scritto in Emacs Lisp sopra
[Sinopia](https://github.com/avit-io/sinopia), da cui prende i piani: ogni giro si può fare a
secco, e una scrittura si legge come la sua previsione.

```sh
concione '(catalog)'                                       # che cosa c'è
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

| che cosa                | dove                                                            |
|-------------------------|-----------------------------------------------------------------|
| il motore               | questo repository: `lisp/concione.el`                           |
| il protocollo dei verbi | `lisp/concione-verb.el`: `describe`, `--dry-run`, `--predict`   |
| i blocchi Org           | `lisp/ob-concione.el`                                           |
| gli oggetti             | un catalogo, `((shop . "git+ssh://…/shop"))`, di chi lo usa     |
| le composizioni         | un file di `defun`, di chi lo usa                               |
| i verbi                 | in ogni repository, con `lib.verbs`                             |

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

## Le prove

`nix flake check`, o `make test` con Sinopia clonato accanto.
