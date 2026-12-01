# FFI : déclarer des bibliothèques, pas des builtins

Une fonction C s'appelle avec une déclaration `extern` dans un module Yack.
Le symbole C et la bibliothèque qui le fournit sont écrits dans la source ; la
façon de trouver ou de compiler cette bibliothèque est écrite dans le
`yack.toml` du paquet. Le compilateur ne contient aucun nom de bibliothèque en
dur et ne devine rien en parcourant le texte LLVM : seuls les symboles
réellement appelés sont liés.

## 1. Syntaxe

```yack
(* libc : pas de `from`, rien à ajouter sur la ligne de lien. *)
extern fun getpid_raw () : int = "getpid"

(* bibliothèque logique "m" : -lm, ou une section [native.m]. *)
extern fun cos_raw (value : float) : float = "cos" from "m"

(* handle opaque : un c_ptr nominal, distinct de tout autre extern type. *)
extern type my_handle
```

`from "<lib>"` accepte un nom non vide composé de `[A-Za-z0-9_.+-]` ; toute
autre valeur donne `E2002`. `<lib>` est un **nom logique**, pas un drapeau de
lien : `"crypto"`, `"sqlite3"`, `"yyjson"`, `"m"`, ou le nom d'une section
`[native.<lib>]` du manifeste.

Un `extern` est **privé au module qui le déclare**, partout, y compris dans la
stdlib (`E3043`). Un autre module doit importer un wrapper Yack public écrit
dans ce module.

## 2. La porte `unsafe-extern`

La stdlib (`yack`) peut déclarer des externs sans condition. Un paquet
utilisateur doit ouvrir explicitement la porte dans son `yack.toml` :

```toml
[package]
name = "mon_paquet"
version = "0.1.0"
unsafe-extern = true
```

- absente : la porte est fermée (`false`) ;
- `true` / `false` (ou `"true"` / `"false"`) sont les seules valeurs admises ;
  toute autre valeur donne `E3056` et le message nomme le chemin du manifeste ;
- sans porte, `extern fun` et `extern type` donnent `E3042` ; le message
  indique la ligne exacte à ajouter :
  `add \`unsafe-extern = true\` under [package] in <chemin du yack.toml>`.

Même avec la porte ouverte, restent réservés à la stdlib (`E3042`) :
`extern record`, `extern_view` / `extern_view_ptr`, les primitives
`array_kernel_*`, les écritures brutes de bytes, les marqueurs d'arène et les
primitives `sys.*` qui créent, ferment ou manipulent un descripteur.

## 3. Section `[native.<lib>]` et résolution

```toml
[native.m]
libs = ["m"]                 # défaut si la section n'existe pas : -l<lib>

[native.mon_c]
sources = ["native/mon_c.c"] # compilé par yack, un .o par source
include = ["native"]         # -I, relatif à la racine du paquet
cflags  = ["-O2"]
ldflags = ["-Wl,--as-needed"]

[native.autre]
pkg-config = "libautre"      # --cflags --libs, une seule requête par build
```

Clés acceptées : `libs`, `pkg-config`, `sources`, `include`, `cflags`,
`ldflags`. Ce sont des tableaux de chaînes sur **une seule ligne** (le lecteur
de manifeste est volontairement petit, ce n'est pas un parseur TOML complet).
Une clé inconnue donne `E3052` ; une valeur mal formée donne `E3054`. Les
chemins de `sources` et d'`include` sont relatifs à la racine du paquet qui
déclare la section, pas au répertoire courant ; un fichier absent donne
`E3055`. `pkg-config` absent ou paquet introuvable donne `E3053`, sans repli
silencieux sur `-l<lib>` et sans lancer clang.

Règles de résolution d'un nom logique `L` vu dans un `from "L"` d'un fichier
du paquet `P` :

1. `[native.L]` dans le `yack.toml` de `P` : cette section est utilisée ;
   une faute de frappe dans une section non utilisée ne casse pas le build.
2. Sinon : `-lL`, rien d'autre. Aucune recherche dans les autres paquets :
   chaque paquet est responsable de ses bibliothèques.
3. Avec `pkg-config`, une sortie non nulle est une erreur de build qui nomme
   le paquet pkg-config et le paquet Yack demandeur.

La collecte part des symboles réellement appelés (`calledSymbols`). Un module
importé mais dont aucun extern n'est appelé n'ajoute aucun `-l`. Le même
symbole C déclaré avec deux `from` différents donne `E3051`.

Seul un alias de dépendance chargé fait partie du paquet d'un extern (premier
composant de son nom interne, `$cb.ext.f` → `cb`) ; tout autre préfixe, y compris
celui d'un module local du paquet d'entrée, et l'absence de préfixe dans le
fichier d'entrée désignent le paquet d'entrée et sa section `[native.*]`.

## 4. Types acceptés et refusés

Paramètres : `int8`, `int16`, `int` (32 bits), `int64`, `float32`, `float64`,
`&string`, `&int8 array`, `&mut int8 array`, `c_ptr` (hérité) et les handles
déclarés par `extern type`. Résultats : les mêmes entiers et flottants, `unit`,
`c_ptr` et les handles déclarés. Un type non supporté donne `E3045` (paramètre)
ou `E3046` (résultat).

Un buffer écrit par C doit être emprunté **mutable** (`&mut int8 array`), sinon
le vérificateur d'emprunts ment sur ce que l'appel peut faire. Les entiers
étroits sont signe-étendus ; les flottants passent par `double` / `float` sans
conversion intermédiaire.

Hors périmètre, refusé explicitement :

- callbacks C → Yack (pointeur de fonction passé à C) ;
- struct passée par valeur (paramètre ou résultat) : passez un buffer et un
  `extern record` écrit dans la stdlib ;
- varargs (`printf`, `ioctl`, …) ;
- `dlopen` / chargement dynamique ;
- bindgen / `@cImport`.

## 5. Chaînes et NUL

Une chaîne Yack est `{ptr, longueur, drapeau}` et n'est **pas** terminée par
NUL. À chaque appel d'extern, le compilateur copie l'argument `string` ou
`&string` dans un temporaire terminé par NUL (`cString`) avant l'appel. Le
code C reçoit donc un `const char *` valide, mais deux points à connaître :

- un octet NUL *dans* la chaîne tronque silencieusement la vue C. Quand le sens
  change (chemin de fichier, nom d'hôte), le wrapper Yack doit refuser le NUL
  et rendre `Error` — c'est déjà le cas de `file.open`, `fs.*`, `net.*` ;
- la copie est faite même quand l'extern reçoit aussi la longueur. Pour un
  très gros message, préférez un buffer d'octets passé avec sa longueur.
  Le type `&bytes_view` (pointeur brut sans copie) n'est pas implémenté.

## 6. Exemple complet

Paquet `native_demo/` avec un C local et `libm` :

```toml
# native_demo/yack.toml
[package]
name = "native_demo"
version = "0.1.0"
unsafe-extern = true

[native.demo]
sources = ["demo.c"]

[native.m]
libs = ["m"]
```

```c
/* native_demo/demo.c */
int demo_triple (int value) { return value * 3; }
```

```yack
(* native_demo/src/native_demo.yack *)
extern fun triple_raw (value : int) : int = "demo_triple" from "demo"
extern fun cos_raw (value : float) : float = "cos" from "m"

fun triple (value : int) : int = triple_raw (value)
fun cosine (value : float) : float = cos_raw (value)
```

```yack
(* native_demo/src/main.yack *)
import native_demo

fun main () : unit =
    let
        val _ = print_int (native_demo.triple (14))
    in
        print_string (float_to_string (native_demo.cosine (0.0)))
    end
```

`yack build native_demo/src/main.yack demo` compile `demo.c`, puis lie les
deux objets avec `-lm`. Le wrapper reste le seul point public : les externs
privés ne s'importent pas (`E3043`).

Voir aussi [`docs/errors.md`](errors.md) pour les codes `E3042`–`E3056` et
[`docs/design/plan-ffi.md`](design/plan-ffi.md) pour le plan et ses décisions.
