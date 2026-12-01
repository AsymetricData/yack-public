# Extensions de langage écrites en Yack

Une extension est un **programme Yack**. Le compilateur le compile avec le
même `yack`, met son binaire en cache, lui envoie une requête JSON sur stdin,
lit sa réponse sur stdout et parse le source Yack rendu à la place de la
construction. C'est l'équivalent des ppx d'OCaml, avec un binaire par
extension au lieu d'un greffon dans le compilateur.

```yack
val page = [%embed "templates/index.html"]
val sha  = [%env "GIT_SHA"]

type user = { id : int, name : string } [@@deriving eq, show]
```

`[%nom payload]` est une expression (un atome). `[@@nom payload]` se place
après une déclaration `type`, `datatype` ou `fun` et en porte une ou plusieurs.
Le nom est un identifiant avec éventuellement des points (`deriving`,
`sql.query`) ; le payload est le texte brut jusqu'au `]` correspondant, en
comptant les crochets et en sautant les chaînes. `yack fmt` le réimprime à
l'identique. Le source rendu est parsé sous un fichier virtuel
`<ext nom @ fichier:ligne>` ; c'est là que pointent ses erreurs de syntaxe.

## Trouver une extension

1. La section `[extensions]` du `yack.toml` **du projet** :

   ```toml
   [package]
   name = "mon_app"
   version = "0.1.0"

   [extensions]
   upper = "extensions/upper.yack"
   ```

   Les chemins sont relatifs à la racine du projet. Les extensions déclarées
   par les dépendances ne sont pas lancées en v1 (sécurité).

2. Sinon `lib/yack/ext/<nom>.yack` de la stdlib. La v1 fournit `embed`
   (contenu d'un fichier relatif au fichier source), `env` (variable
   d'environnement, avec une valeur par défaut) et `json` (chaîne JSON
   échappée à la compilation).

Introuvable : `E2016`, avec un indice montrant la ligne à ajouter au
`yack.toml`.

## Écrire une extension

Le module `yack/ext` fournit le serveur et les accesseurs. Voici `upper`,
l'exemple complet : `[%upper "abc"]` devient la chaîne `"ABC"`.

```yack
(* extensions/upper.yack *)
import yack/ext
import yack/json
import yack/string

fun expand (request : &ext.request) : string result =
    let val payload = ext.payload (request)
        val value = json.parse (&payload)?
        val text = json.as_string (value)?
        val upper = string.to_upper (&text)
    in
        Ok (ext.string_literal (&upper))
    end

fun main () : unit = ext.serve (expand)
```

`ext.serve` lit stdin, décode la requête, appelle `expand`, puis écrit
`{"ok": "<source Yack>"}` ou `{"error": "<message>"}` sur stdout. Les
champs utiles de `ext.request` sont `kind`, `name`, `payload`, `file`, `dir`,
`line`, `column` et `decl` (optionnel, gardé sous forme JSON brute en v1).
Une extension qui veut aussi compléter son payload utilise
`ext.serve_with (expand, complete)`, avec
`complete : &ext.request -> ext.completion list` et
`ext.completion = { label : string, insert : string, detail : string }`.
`ext.prefix` et `ext.cursor` donnent le payload tapé jusqu'au curseur et son
offset en octets. `ext.serve` reste valable : il répond `{"items": []}` aux
requêtes de complétion.
`ext.string_literal (text)` délègue à `string.quote` : il rend la chaîne entre
guillemets en échappant `\`, `"`, `$` devant `{`, `\n`, `\t`, `\r` et `\0`.
Sans lui, un contenu avec des guillemets ou `${` casse le source produit.
Le code rendu doit être du Yack idiomatique et passer `yack fmt --check` sans
changement.

## Protocole

Le compilateur lance le binaire, écrit **une** requête JSON sur stdin, ferme
stdin, puis lit stdout jusqu'à EOF. Le délai maximum est de 10 s (2 s dans le
LSP) ; au-delà, le processus est tué et c'est `E2017`.

Requête :

```json
{ "version": 1,
  "kind": "expr" | "decl",
  "name": "embed",
  "payload": "\"templates/index.html\"",
  "file": "/abs/path/main.yack",
  "dir": "/abs/path",
  "line": 3, "column": 16,
  "imports": ["yack/json", "yack/string"],
  "declared": ["user", "main"],
  "decl": null | { "kind": "record", "name": "user", "params": [],
                   "fields": [ { "name": "id", "type": "int" } ] }
                 | { "kind": "datatype", "name": "shape", "params": [],
                     "constructors": [ { "name": "Rect", "arg": "int * int" },
                                       { "name": "Empty", "arg": null } ] }
                 | { "kind": "fun", "name": "f", "source": "..." } }
```

`imports` donne les chemins importés par le fichier (par exemple
`yack/json`) : une extension ne peut pas voir les imports autrement, car elle
ne reçoit que la déclaration qui porte l'attribut. Le champ est optionnel
pour les requêtes écrites à la main ; les accesseurs `ext.imports` et
`ext.decl` (le texte JSON brut de la déclaration) et `ext.declared` (les noms
déjà déclarés dans le fichier) le rendent disponibles. Le champ `declared`
sert par exemple à refuser une fonction générée qui écraserait une fonction
écrite à la main : le typage accepte une seconde clause `fun f` et en fait
seulement une branche inatteignable.

Les types sont imprimés par l'imprimeur de types de `yack fmt`. Réponse :

```json
{ "ok": "source Yack" }
```

ou :

```json
{ "error": "message", "hint": "optionnel" }
```

Une erreur donne `E2017` avec le message de l'extension, pointé sur la
construction. Une sortie qui n'est pas du JSON valide, ou un code de sortie
non nul, donne `E2017` avec les 20 premières lignes de stderr en note ; écrire
autre chose que la réponse sur stdout casse le JSON. Un `ok` qui ne parse pas
donne `E2018` avec la sortie en note et la position de l'erreur dans cette
sortie.

### Complétion du payload

Quand le curseur est dans le payload d'une construction, le LSP envoie la
même requête avec `"kind": "complete"`, plus deux champs :

```json
{ "version": 1, "kind": "complete", "name": "deriving",
  "payload": " eq, ", "prefix": " eq, ", "cursor": 5,
  "file": "/abs/path/main.yack", "dir": "/abs/path", "line": 3, "column": 16 }
```

`prefix` est le payload tapé jusqu'au curseur et `cursor` son offset en octets
dans ce payload (le compilateur les envoie égaux à la taille de `prefix`). La
réponse est :

```json
{ "items": [ { "label": "show", "insert": "show", "detail": "pretty-printer" } ] }
```

`insert` remplace le **mot en cours** du payload, depuis le dernier séparateur
(espace, virgule, guillemet, `/`, …) jusqu'au curseur : `[@@deriving eq, `
garde son `eq, ` et `[%embed "ext/` voit son `ext/` remplacé par
`ext/hello.txt"`. Une extension qui n'implémente pas la complétion répond
`{"items": []}` : c'est le cas de toutes les anciennes extensions. Le LSP ne
compile jamais d'extension pendant une complétion ; il n'interroge que le
binaire déjà en cache, avec le délai de 2 s. Si le binaire n'est pas encore
en cache, la complétion ne propose rien (le diagnostic construira le binaire).

Les extensions de la stdlib complètent ainsi leur payload : `deriving` propose
les dérivations absentes (`eq`, `show`, `json`), `embed` les fichiers et
dossiers relatifs au répertoire du source filtrés par le chemin tapé, et `env`
les **noms** des variables d'environnement définies (jamais leurs valeurs),
filtrés par préfixe.

Une réponse peut contenir à son tour une extension : le compilateur la
développe jusqu'à une profondeur de 8, puis rend `E2017`. En revanche le
**source d'une extension ne peut pas utiliser d'extension** (`E2017`
« extensions cannot use extensions ») : les processus fils portent
`YACK_EXT_ACTIVE=1` et refusent tout lancement, ce qui coupe les boucles de
build. Un compteur borne aussi le nombre de builds d'extensions par processus
`yack` à 16.

## Cache et déterminisme

Le binaire est écrit dans `$XDG_CACHE_HOME/yack/ext/<nom>-<hash>`, ou
`~/.cache/yack/ext/...` si la variable n'est pas définie. Le hash porte sur
le contenu du source **et** la version de `yack`. Une écriture dans un
fichier temporaire suivie d'un `rename` permet deux builds simultanés. Le
cache porte sur le **binaire**, pas sur la réponse : une extension qui lit
l'environnement (`env`) est relancée à chaque compilation.

## `deriving`

`lib/yack/ext/deriving.yack` dérive `eq`, `show` et `json` pour un `type` ou
un `datatype` :

```yack
import yack/json
import yack/string

datatype shape = Circle of int | Rect of int * int | Empty
[@@deriving eq, show]

type user = { id : int, name : string, admin : bool }
[@@deriving eq, show, json]
```

Les fonctions sont insérées juste après la déclaration : `t_eq (&a, &b)`,
`t_to_string (&v)`, et pour `json` `t_to_json (v)` / `t_from_json (value)`.
Le compilateur ne contient aucune logique de dérivation : l'extension lit
la déclaration décrite dans la requête et rend le source.

| type (texte) | `eq` | `show` | `json` |
|---|---|---|---|
| `int`, `intN` | `=` | `int_to_string`, `intN_to_string` | `json.int` (int seulement) |
| `float` | fonction auxiliaire `_float_eq` (`float_to_string` + `string.equals`) | interpolation | non |
| `bool` | `=` | `"true"` / `"false"` | `json.bool` |
| `string` | `string.equals` | `string.quote` (littéral échappé) | `json.string` |
| autre identifiant `t` | `t_eq` | `t_to_string` | `t_to_json` / `t_from_json` |
| `t list` | non | non | `json.list` / `json.take_list` |
| `t option` | non | non | `json.nullable` / `json.take_option` |
| `a * b` (argument de constructeur) | composante par composante | `(a, b)` | non |

Tout autre type donne une erreur qui nomme le champ ou le constructeur et le
type, suivie de « write the function by hand ». `json` sur un datatype, un
type à paramètres, un tuple, ou un nom déjà déclaré dans le fichier est refusé
de la même façon. `json` accepte un type nommé, `t list` et `t option` (un
seul niveau de conteneur) : `t list list` demande une fonction auxiliaire,
car une fermeture Yack ne capture pas la fonction d'encodage et l'extension
refuse ce cas explicitement. Un payload inconnu donne
`unknown derivation \`foo\``.

`eq` et `show` sur un champ `string` produisent du code qui appelle
`string.equals` / `string.quote` : le fichier doit importer `yack/string`.
Comme pour `json` (qui exige `import yack/json`), l'extension lit le champ
`imports` de la requête : si `show` génère un appel à `string.quote` sans que
`yack/string` soit importé, la dérivation échoue avec `add \`import yack/string\``.
Les chaînes sont échappées (`\\`, `\"`, `\n`, `\t`, `\r`, `\0` et `$` devant
`{`) : un champ valant `a"b` donne `name = "a\"b"`, soit un littéral Yack
valide.

`[@@deriving json]` remplace l'action LSP « Generate JSON encoder and
decoder » : le code produit est le même que celui de l'action, sans passer
par l'éditeur.

Les fonctions `eq` générées restent récursives : un `datatype tree`
dérivé de `eq` a été testé sur une profondeur de 10 000 sous
`ulimit -v 4000000`, sans débordement de pile.

## `json`

`lib/yack/ext/json.yack` construit une chaîne JSON à la compilation :

```yack
let val n = 7
in [%json {"n": ${int_to_string (n)}, "ok": true}] end
```

Le texte statique est échappé une fois pour toutes (`"`, `\`, et `$` devant
`{`), et chaque `${expr}` est inséré **tel quel** : une expression composée
doit être parenthésée (`${(a ^ b)}`). Les accolades et les chaînes de
l'expression sont comptées pour trouver le `}` fermant. Un `${` non fermé ou
vide donne `E2017`. Sans splice, le résultat est un seul littéral : aucune
allocation à l'exécution.

## LSP

Le serveur de langage utilise le même cache. Une extension lente ou en échec
donne un diagnostic et ne bloque pas l'éditeur : le délai de la réponse est
de 2 s. Le survol de `[%embed ...]` montre le source produit, tronqué à 20
lignes ; survoler le **nom** de l'extension montre en plus le premier
commentaire de son source. La complétion propose les noms d'extensions connues
(stdlib et `[extensions]` du projet, avec le même commentaire comme
documentation), puis le payload fourni par l'extension elle-même.
