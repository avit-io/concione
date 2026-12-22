# ConciOne

Messaggi a repository che rispondono da sé. Un repository offre i suoi verbi come app del suo
flake; ConciOne gli manda messaggi, lega le risposte di uno nelle domande dell'altro, e dice
ogni passo come una riga di Lisp. È scritto in Emacs Lisp sopra
[Sinopia](https://github.com/avit-io/sinopia), da cui prende i piani: ogni giro si può fare a
secco, e una scrittura si legge come la sua previsione.

```sh
concione '(catalog)'                                       # che cosa c'è
concione '(verbs shop :at "main")'                      # i verbi di un oggetto, e che cosa dicono di sé
concione '(shop/version :at "main" :env "staging")' # un verbo di un oggetto
concione --dry-run '(shop/build :at "main" :version (shop/version :at "main" :env "prod"))'  # la risposta di uno nell'altro
concione --dry-run '(ship :service "shop" :env "prod")'     # una funzione, a secco
```

```
(step (pin shop "prod") (answered "0123…"))
(step (shop/version :env "prod") (at "0123…") (answered "1.0"))
(step (shop/build :version "1.0") (at "0123…") (predicted "shop:1.0"))
(done "registry/shop:1.0")
```

Il motore non conosce nessun repository e nessuna procedura: è essenziale, e chi lo usa lo
estende.

Il libro, [Parlare in piazza](https://avit-io.github.io/concione/), lo racconta un capitolo per
volta, con esempi che si rieseguono (`libro/`, `make libro`).

| che cosa                | dove                                                            |
|-------------------------|-----------------------------------------------------------------|
| il motore               | questo repository: `lisp/concione.el`                           |
| ciò che Nix dice a Lisp | `nix/`, un file per cosa; lo legge solo `lisp/concione-self.el` |
| la lingua               | `lisp/concione-lang.el`: una, dei messaggi e delle funzioni     |
| un passo che si aspetta | `lisp/concione-turns.el`: lo stesso per le funzioni e per i verbi |
| il protocollo dei verbi | `lisp/concione-verb.el`: `describe`, `--dry-run`, `--predict`   |
| i blocchi Org           | `lisp/ob-concione.el`                                           |
| gli oggetti             | un catalogo, `((shop . "git+ssh://…/shop"))`, di chi lo usa     |
| le funzioni             | un file di `cl-defun`, di chi lo usa                            |
| i verbi                 | in ogni repository, con `lib.object`                            |

## Che cosa esce

Un verbo e il gateway escono allo stesso modo:

| dove            | che cosa                                                          |
|-----------------|-------------------------------------------------------------------|
| uscita standard | solo valori, una riga di Lisp ciascuno, da rileggere con `read`   |
| errore standard | il racconto, per chi guarda: ciò che i comandi dicono, e perché è fallito |
| codice          | 0 fatto, 1 fallito, 2 messaggio sbagliato e niente fatto, 3 a secco non si vede oltre |

Un verbo dà un valore solo, quello della sua funzione; il gateway dà un `(step …)` per messaggio e
per ultimo `(done VALORE)`. Chi fallisce non dà niente: lo dicono il codice e il racconto.

## Farlo proprio

```nix
concione.lib.gateway pkgs {
  catalog = ./catalog.eld;
  functions = ./functions.el;
  loadPath = [ ./lisp ];          # ciò che le funzioni richiedono
}
```

dà un pacchetto con `bin/concione`, che risponde con quegli oggetti e quelle funzioni e
con nient'altro. Un repository risponde con `lib.object`.

## Nix e Lisp

Nix non sa niente di ConciOne. Dice tre cose: **dove** sta un repository a un commit, **con
che cosa** girano i suoi verbi, e **quanto chiuso** al mondo è ciò che si costruisce. Che
cosa vogliono dire sta in Lisp. Da Nix a Lisp passa un valore solo, e lo legge un file solo:

| chi            | che cosa gli dice Nix                               | come             |
|----------------|-----------------------------------------------------|------------------|
| un repository  | dove sta il suo sorgente, e a che commit            | `CONCIONE_SELF`  |
| un gateway     | dove stanno il suo catalogo e le sue funzioni       | `CONCIONE_HAS`   |

A Nix il gateway fa due domande, e per un repository a un commit una volta sola:

| che cosa                              | come                                                  |
|---------------------------------------|-------------------------------------------------------|
| a che commit è un ramo                | `nix flake metadata`                                  |
| il repository a quel commit, costruito | `nix build … #object`, che dice dove l'ha messo       |

Poi parla a ciò che è costruito, senza più chiedere a Nix:

| che cosa                         | dove                                             |
|----------------------------------|--------------------------------------------------|
| ciò che il repository dice di sé | `share/concione/verbs`: ogni verbo una riga, scritta mentre lo si costruiva, chiuso al mondo |
| un verbo                         | `bin/verb VERBO PAROLA=VALORE`                   |

Ciò che è a un commit non cambia: costruito una volta, non si ricostruisce, e un giro a un
commit già visto non costa niente di Nix.

## Un verbo

Un repository che risponde è un pacchetto solo del suo flake, `object`: dentro c'è `bin/verb`, e
un verbo è ciò che gli si chiede per primo. Un verbo dice di sé un'interfaccia, `1.x`, e la sua autonomia, `read` o
`write`; riceve le parole come `PAROLA=VALORE` e dà un valore.

```elisp
;;; verbs.el --- I verbi di shop  -*- lexical-binding: t; -*-
(require 'concione-verb)

(concione-verb-main
 `(((:name "version" :interface "1.0" :autonomy read
     :doc "La versione per un ambiente." :asks ((env string :doc "l'ambiente")) :gives string)
    . ,(lambda (pairs input)
         (let ((count (or (plist-get (concione-self input) :count) 0)))
           (format "1.0.%s-%s" count (alist-get 'env pairs))))))
```

```nix
packages.x86_64-linux.object = concione.lib.object pkgs { inherit self; };   # lo script è ./verbs.el
```

I nomi dei verbi stanno nel Lisp e basta: il flake non ne nomina nessuno. Il gateway chiede
ogni verbo a un solo commit: un ramo o un tag diventa prima un commit, lì il repository si
costruisce, e di ciò che è costruito si legge che cosa dice di sé e si chiama il verbo. A mano:
`nix run .#object -- version env=staging`. A secco, anche un verbo che legge è chiamato
con `--dry-run`: legge come sempre, e se non è ciò che dice, dice che cosa cambierebbe invece
di cambiarlo.

## Le funzioni

Ciò che si rifà ha un nome: una `cl-defun` con `&key`, scritta nella lingua dei messaggi. Un verbo
si chiama come una funzione, e la sua risposta va dove va un valore.

```elisp
(cl-defun release (&key service env)
  "Porta in ENV l'ultimo commit di SERVICE."
  (let* ((at      (pin service "main"))
         (version (send service 'version :at at :env env)))
    (if (equal version (shop-lib-last service))
        (fail "niente di nuovo")
      (send service 'build :at at :version version))))
```

`(shop/version :at …)` chiama un verbo di un oggetto che si sa; `send` quello di un oggetto che è
un parametro. Con `pin`, `wait`, `fail` e le altre funzioni, chiamate con le loro parole, è
tutto ciò che parla agli oggetti; il resto è Emacs Lisp. Una chiamata sta dovunque, anche
in un `mapcar` o in un `while`: a ogni chiamata la funzione si ferma, e riparte con la risposta. Una
scritta male è detta quando si legge il file, prima di fare qualunque cosa.

Una parola scritta da sola va detta; una scritta `(env "staging")` si può omettere, e vale quello. Un
`defun`, di quel file o del `loadPath` come `shop-lib-last`, aiuta: non parla agli oggetti, e un messaggio
non lo chiama. Come si chiama una funzione lo dice com'è scritta, non che cosa fa.

## La skill

Come si usa ConciOne è scritto anche per un agente, in `.agents/skills/concione`: mandare un messaggio,
e in due pagine a parte offrire un verbo e legarne due. I suoi esempi sono fra le prove. Un altro
repository la prende con [Taccuino](https://github.com/avit-io/taccuino):

```nix
from.concione = concione.lib.skills.concione;
```

## Le prove

`nix flake check`, o `make test` con Sinopia clonato accanto. Il test `concione-libro-is-current`
controlla che le risposte scritte nel libro siano ancora quelle; `make libro` le riscrive.
