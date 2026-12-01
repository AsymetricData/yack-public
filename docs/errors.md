# Codes de diagnostic

Yack rend chaque diagnostic sous la forme `error[E3004]: message`, suivi de la
position (`--> fichier:ligne:colonne`) et du texte source. Les lignes `= note:`
donnent le contexte, les lignes `= hint:` proposent une correction. Les
avertissements utilisent `warning[W....]` et ne bloquent ni `yack check` ni
`yack build`.

`yack explain <code>` affiche l'explication longue d'un code (par exemple
`yack explain E0501`), et `yack explain` seul liste les codes documentés. La
sortie s'arrête par un rappel `try 'yack explain <code>'` quand un diagnostic
a une explication.

Les codes `E09xx` sont des erreurs internes : ils signalent un bug du
compilateur, pas du programme. Signalez-les, avec la commande et le fichier
concernés, sur <https://github.com/AsymetricData/yack-public/issues>.

`yack check` rend le statut 0 quand le programme est accepté, 1 quand un
diagnostic d'erreur est émis, et 70 sur une erreur interne `E0902`.

## Lexique et syntaxe (E20xx)

### E2001 — erreur lexicale
Le lexeur ne reconnaît pas un caractère, ou un commentaire `(*` n'est pas
terminé. Vérifiez le jeton autour du curseur ; un commentaire se ferme par
`*)`.

### E2002 — erreur de syntaxe
Le parseur attendait une autre forme : parenthèse, mot-clé, déclaration ou
expression. Lisez le jeton signalé et corrigez la forme ; `yack fmt` montre la
disposition attendue quand le fichier est encore lisible.

```yack
fun main () =
    print_int (1
```

### E2010 — `?` mal placé
L'opérateur `?` ne peut être que le membre droit entier d'un `val` (ou d'un
pattern) dans un bloc `let`/`arena` en position terminale de la fonction. Un
`?` imbriqué dans une expression, dans le corps `in` du bloc ou dans un bloc
interne ne sortirait pas de la fonction. Écrivez plutôt `(a |> f)?` pour un
pipe, ou liez d'abord la valeur : `val x = ...?`.

```yack
fun load (path : borrow string) : string result = Ok (path)

fun main () : unit =
    print_string (load ("a")?)
```

### E2011 — type de retour attendu pour `?`
`?` choisit sa forme (`Ok`/`Error` ou `Some`/`None`) d'après le type de
retour déclaré de la fonction englobante : `result` ou `option`. Sans
annotation, ou avec un autre type, le compilateur ne peut pas choisir.
Annotez explicitement (`: int result`) ; les alias de type ne sont pas
reconnus, et une lambda ne peut pas déclarer de retour.

```yack
fun total (n : int) =
    let val value = double (n)?
    in value
    end
```

### E2012 — déclaration d'opérateur invalide
Un opérateur infixe se déclare entre parenthèses, `fun (<+>) (a, b) = ...`,
avec exactement deux paramètres. Ce code signale une tentative de redéfinir
un opérateur intégré (`+`, `|>`, `::`…), un opérateur réservé, ou un nombre
de paramètres différent de deux.

```yack
fun (+) (a : int, b : int) : int = a - b
```

Renommez l'opérateur avec au moins deux caractères d'opérateur :
`fun (<+>) (a : int, b : int) : int = a + b`.

### E2013 — interpolation imbriquée
Une chaîne interpolée ne peut pas contenir une autre chaîne interpolée dans
l'expression entre `${` et `}`. Le code peut contenir des records, des
chaînes ordinaires et des accolades, mais pas un second `${`.

```yack
val msg = "outer ${f ("inner ${x}")}"
```

Calculez la valeur intérieure séparément, ou utilisez `sprintf` pour la
construire, puis interpolez le résultat.

### E2014 — or-pattern invalide
En v1, les alternatives d'un or-pattern ne sont autorisées qu'en tête de
branche de `case`, entre le motif et la garde éventuelle :
`Circle (r) | Square (r) if r > 0 => r`. Un `|` imbriqué (`Some (A | B)`),
ou un or-pattern dans un `val` ou un paramètre, est refusé. Toutes les
alternatives doivent aussi lier exactement les mêmes noms : le compilateur
duplique la branche, donc le corps doit être valable dans chaque copie.
Écrivez une branche par alternative, ou donnez le même nom aux valeurs liées.

```yack
datatype shape = Circle of int | Square of int

fun size (s : shape) : int =
    case s of
        Circle (r) | Square (side) => r
```

### E2016 — extension inconnue
Le compilateur ne trouve pas l'extension demandée par `[%nom ...]` ou
`[@@nom ...]`. Il cherche d'abord `nom` dans la section `[extensions]` du
`yack.toml` du projet, puis `lib/yack/ext/nom.yack` dans la stdlib. Les
extensions déclarées par les dépendances ne sont pas lancées en v1.

### E2017 — échec d'une extension
L'extension a refusé la requête, n'a pas répondu dans le délai imparti, a
échoué, a écrit autre chose que du JSON sur sa sortie standard, ou tente
elle-même d'utiliser une extension. Le message de l'extension est repris tel
quel ; la sortie d'erreur du processus est jointe en note quand elle existe.

### E2018 — code produit invalide
L'extension a répondu `{ "ok": ... }`, mais le source Yack rendu ne parse pas.
La position indiquée est celle de l'erreur dans la réponse de l'extension,
sous le fichier virtuel `<ext nom @ fichier:ligne>`.

### E2019 — protocole `?` incomplet
Une fonction déclare un retour de module (`Reply.t`, par exemple) : `?` sort
alors avec `Reply.try_none ()` sur `None` ou `Reply.try_error (e)` sur `Error e`.
Ce code est émis quand la fonction de sortie n'existe pas et que l'explication
ne peut pas être ajoutée comme note à l'erreur de résolution. Définissez
`try_none` / `try_error` dans le module, ou utilisez `?:`.

```yack
fun load () : Reply.t =
    let val value = find ()?
    in Reply.ok (value)
    end
```

### E2020 — forme de l'opérande de `?` inconnue
Dans une fonction qui sort par le protocole d'un module, le compilateur doit
savoir si l'opérande de `?` est une `option` ou un `result` pour choisir entre
`try_none` et `try_error`. Quand l'appel n'est pas reconnu (builtin, valeur non
annotée), annotez d'abord un `val` puis appliquez `?` sur ce nom.

```yack
val parsed : int option = string_to_int (text)
val value = parsed?
```

## Noms et types (E30xx)

### E3001 — variable inconnue
Un nom utilisé comme valeur n'est ni un paramètre, ni un `val`, ni un nom
importé. Vérifiez l'orthographe ou définissez le nom avec `val`/`fun` avant son
utilisation.

```yack
fun main () =
    print_int (missing)
```

### E3002 — fonction inconnue
Un nom appelé comme une fonction n'existe pas au niveau module. Vérifiez
l'orthographe, ou définissez `fun nom (...) = ...` au niveau module.

```yack
fun main () =
    print_int (missing (1))
```

### E3003 — mauvais nombre d'arguments
L'appel ne fournit pas le nombre d'arguments de la fonction. Passez tous les
arguments en une fois : `f (a, b)`.

```yack
fun double (x : int) : int = x + x

fun main () =
    print_int (double (1, 2))
```

### E3004 — incompatibilité de type
La valeur ne correspond pas au type attendu à cet endroit : argument, retour,
condition ou opérateur. Rendez le type voulu explicite par une annotation, ou
convertissez la valeur.

```yack
fun main () =
    print_int ("text")
```

Quand les deux types diffèrent seulement par un argument (unité, état d'un
type fantôme), le diagnostic montre les types **complets**, arguments
compris : `expected: meters length` / `found: feet length`, ou
`expected: closed door` / `found: opened door`. Voir
[`docs/phantom-types.md`](phantom-types.md).

### E3008 — paramètre dupliqué
Deux paramètres d'une même fonction portent le même nom. Renommez l'un des
paramètres.

### E3009 — fonction dupliquée
Deux fonctions de niveau module portent le même nom. Renommez l'une des
définitions, ou appelez celle qui existe déjà.

### E3010 — `main` absente ou invalide
Le programme n'a pas de `fun main () : unit` utilisable. Définissez
`fun main () : unit = ...` au niveau module.

### E3011 — builtin redéfini
Un nom réservé du prélude (`print_int`, `print_bool`, `new_token`,
`consume_token`, `new_resource`, `drop_resource`) est redéfini. Renommez la
fonction : les builtins sont réservés.

### E3012 — type inconnu
Un type nommé n'est pas déclaré, ou un type de record se référence lui-même
directement. Vérifiez l'orthographe, ou déclarez le type avec `type` /
`datatype`.

### E3013 — type ou champ dupliqué
Deux déclarations de type portent le même nom, ou deux champs d'un record ou
d'un `extern record` portent le même nom. Renommez l'une des déclarations.

### E3014 — champ ou accès de champ invalide
Le champ demandé n'existe pas, ou l'accès `valeur.champ` s'applique à une
valeur qui n'est pas un record. Utilisez un des champs listés par le
diagnostic, ou déclarez le champ manquant.

### E3015 — type `Copy` avec des composants non-Copy
Un type est déclaré `Copy` alors qu'un de ses champs possède une propriété
`Affine` ou `Linear`. Retirez l'annotation `Copy`, ou rendez tous les champs
`Copy`.

### E3016 — type `Affine` avec un composant `Linear`
Un type est déclaré `Affine` alors qu'un de ses champs est `Linear`. Retirez le
champ `Linear`, ou déclarez le type contenant `Linear`.

### E3017 — type de record ou de tuple non inférable
L'accès à un champ ou à un index de tuple se fait sur une valeur dont la forme
n'est pas encore connue. Ajoutez une annotation de type pour que la forme de la
valeur soit fixée.

### E3018 — champ de record dupliqué dans un motif
Un motif de record nomme deux fois le même champ. Retirez le champ en double.

### E3019 — erreur de tuple
La taille du motif ne correspond pas à celle du tuple, un index de tuple est
hors bornes, ou un motif de tuple s'applique à une valeur qui n'est pas un
tuple. Utilisez un index ou un motif compatible avec l'arité du tuple.

### E3020 — variable de motif dupliquée
Un même nom est lié deux fois dans un motif. Renommez l'une des variables ; un
nom ne peut être lié qu'une fois par motif.

### E3021 — `case` non exhaustif
Un `case` ne couvre pas tous les constructeurs du type examiné, ou pas tous
leurs arguments. Ajoutez une branche `_ => ...` ou couvrez les constructeurs
manquants.

```yack
datatype color = Red | Green

fun label (c : color) : int =
    case c of
        Red => 1

fun main () =
    print_int (label (Green))
```

### E3022 — branche de `case` inatteignable
Une branche ne peut jamais être choisie, parce qu'une branche précédente
couvre déjà les mêmes valeurs. Retirez la branche inutile, ou réordonnez les
branches.

### E3023 — constructeur sans majuscule
Un constructeur de `datatype` doit commencer par une majuscule. Renommez-le
avec une initiale majuscule.

### E3024 — constructeur dupliqué
Deux constructeurs portent le même nom. Renommez l'un des constructeurs ; les
constructeurs partagent un espace de noms unique.

### E3025 — nom déjà utilisé par un constructeur
Une fonction ou une valeur porte le nom d'un constructeur. Renommez la
fonction pour éviter la collision.

### E3026 — arité de constructeur incorrecte
Un constructeur est appliqué avec un argument alors qu'il n'en attend pas, ou
l'inverse. Écrivez `Nom` sans argument, ou `Nom (valeur)` avec un argument.

### E3027 — constructeur inconnu
Le nom utilisé comme constructeur n'est pas déclaré dans un `datatype`.
Vérifiez l'orthographe, ou déclarez le constructeur.

### E3028 — variables de type interdites dans une déclaration de type
Une déclaration de type contient des variables de type à un endroit où elles
ne sont pas encore supportées. Retirez les variables ; les déclarations de ce
genre sont monomorphes pour l'instant.

### E3029 — mauvais nombre d'arguments de type
Un type paramétré est utilisé sans argument, ou avec un nombre d'arguments
différent de sa déclaration. Fournissez le nombre d'arguments de type attendu.

### E3030 — conflit de qualificatif ou de nom importé
Deux imports lient le même qualificatif ou le même nom non qualifié, ou un nom
importé masque un nom du prélude ou une définition locale. Renommez l'import
avec `as`, ou utilisez un nom qualifié.

### E3031 — nom ou type importé absent du module
Le module importé n'exporte pas le nom ou le type demandé. Vérifiez le chemin,
le nom, ou exportez la déclaration depuis ce module.

### E3040 — `array_make` exige des éléments `Copy`
`array_make` ne peut pas dupliquer un élément `Affine` ou `Linear`. Utilisez un
type d'élément `Copy`, ou construisez le tableau avec `array_new` et
`array_push`.

### E3041 — lecture qui copierait un élément `Affine`
`array_get`, `array_get_unchecked`, `array_kernel_load` ou
`array_get_copy_borrow` ne peuvent pas copier un élément `Affine`. Utilisez
`array_get_borrow` pour lire l'élément sans en prendre possession.

### E3042 — primitive réservée à la stdlib
`extern fun` et `extern type` sont autorisés dans la stdlib (`yack`) et dans
un paquet utilisateur dont le manifeste contient `unsafe-extern = true` sous
`[package]`. Sans cette porte, le diagnostic nomme la ligne à ajouter au
manifeste. Les primitives qui restent réservées à la stdlib même avec la
porte sont `extern record`, les vues C (`extern_view`, `extern_view_ptr`), les
primitives `array_kernel_*`, les écritures brutes de bytes, les marqueurs
d'arène et les primitives `sys.*` qui créent, ferment ou manipulent un
descripteur. Importez le wrapper public du module au lieu de la primitive
privée : `yack/array`, `yack/bytes`, `net` ou `yack/net`. Les scalaires et les
horloges (`sys.errno`, `sys.monotonic_ms`, `sys.sleep_ms`, …) restent publics.

### E3043 — `extern` privé à son module
Un `extern` est déclaré dans un module mais importé ou appelé depuis un autre
fichier. Un `extern` n'est jamais exporté, même dans la stdlib : importez le
wrapper public du module.

### E3044 — `map_get` copierait une valeur `Affine`
`map_get` ou `map_get_copy_borrow` ne peuvent pas copier une valeur `Affine`.
Utilisez `map_get_borrow` (ou `map_get_borrow_view`) pour lire la valeur sans
en prendre possession.

### E3045 — type de paramètre `extern` non supporté
Un paramètre d'`extern` n'est ni `int8`, `int16`, `int`, `int64`, `float32`,
`float64`, ni `&string`, `&int8 array`, `&mut int8 array`, ni un handle
déclaré par `extern type`. Utilisez un de ces types et laissez le wrapper
Yack interpréter les données. Un buffer écrit par C doit être `&mut int8
array`.

### E3046 — type de résultat `extern` non supporté
Un `extern` n'a pas de type de retour explicite, ou retourne autre chose que
`int8`, `int16`, `int`, `int64`, `float32`, `float64`, `unit` ou un handle
déclaré par `extern type`. Pour remplir un buffer, retournez le nombre
d'octets et interprétez le tableau dans le wrapper.

### E3047 — disposition d'`extern record` invalide
Un champ d'`extern record` a un type non supporté, dépasse la taille déclarée,
ou le record contient un champ non-`Copy`. Vérifiez l'offset et la `size` ;
seuls les champs de largeur fixe et les autres `extern record` sont admis.

### E3048 — `?` sur une valeur qui n'est pas du bon type
L'opérateur `?` s'applique à une valeur qui n'a pas la forme attendue par la
fonction englobante : un `option` dans une fonction qui rend un `result`, ou
un `result` dans une fonction qui rend un `option`. La forme du `?` est
choisie par le type de retour déclaré. Convertissez la valeur avec `Ok` /
`Error` ou un `case`, ou faites rendre à la fonction le type de la valeur.

### E3049 — type de record inconnu dans une mise à jour
La base de `{ p with x = e }` n'a pas un type de record connu : c'est un type
variable, un type non-record, ou un type dont les champs ne sont pas visibles.
Annotez la valeur de base, par exemple `val p : point = ...`, puis réécrivez la
mise à jour.

### E3050 — champ inconnu dans une mise à jour
Une mise à jour `{ p with z = e }` cite un champ `z` qui n'existe pas dans le
type de `p`. Le diagnostic liste les champs disponibles. Corrigez le nom ou
ajoutez le champ au type du record.

### E3051 — symbole C déclaré avec deux bibliothèques différentes
Deux modules déclarent le même symbole C avec des `from "lib"` différents.
La table des externs ne peut pas choisir une bibliothèque sans risquer de lier
la mauvaise : utiliser le même `from` dans les deux déclarations, ou donner des
noms de symbole distincts.

### E3052 — clé inconnue dans une section `[native.*]`
Le manifeste `yack.toml` d'un paquet contient une clé que le lecteur de
sections natives ne connaît pas (par exemple `sorces` au lieu de `sources`).
L'erreur nomme la clé, la section, le paquet et le manifeste. Elle n'est
signalée que si un extern réellement appelé résout cette section : une faute
de frappe dans une section inutilisée ne casse pas les autres programmes.

### E3053 — paquet pkg-config indisponible
La section `[native.x]` demande `pkg-config = "nom"` mais l'outil ou le paquet
est absent. Le message nomme le paquet pkg-config et le paquet Yack qui le
demande. Aucun repli silencieux sur `-lx` n'est tenté, et clang n'est pas lancé.

### E3054 — valeur invalide dans une section `[native.*]`
Une valeur de section native n'est pas une chaîne entre guillemets ou un
tableau de chaînes sur une seule ligne. Le lecteur de manifeste est
volontairement limité à cette forme.

### E3055 — fichier ou répertoire C introuvable
Un chemin de `sources` ou d'`include` d'une section `[native.*]` n'existe pas.
Les chemins sont relatifs à la racine du paquet qui déclare la section, pas au
répertoire courant ni au paquet du programme principal.

### E3056 — valeur invalide pour `unsafe-extern`
La clé `unsafe-extern` de la section `[package]` du manifeste n'est ni
`true` ni `false`. Le message nomme le chemin du manifeste. La porte est
désactivée quand la clé est absente.

### E3057 — `clone` ne peut pas copier ce type
`clone` copie en profondeur les types possédés : scalaires, chaînes, tuples,
records, datatypes (même récursifs) et fonctions sans capture. Il refuse les
types qui ne peuvent pas être dupliqués sans créer un second propriétaire :

- les valeurs `Linear` (`token`, datatypes `Linear`, fonctions `!`), car les
  copier donnerait deux propriétaires de la même ressource ;
- les `array` et les `map`, dont `copyValue` ne duplique pas le tampon :
  utilisez `array.copy_int` ou copiez les éléments à la main ;
- les `resource`, les pointeurs `extern type` et les fermetures `@`, qui ont
  un propriétaire unique.

Le message nomme le type fautif, même enfoui : `(int * token) list` nomme
`token`. Dans une fonction générique, la vérification a lieu à
l'instanciation, sur le type concret.

```yack
fun main () =
    let val token = new_token ()
    in print_int (clone (&token))       (* refusé : E3057 *)
    end
```

```yack
fun main () =
    let val values = Cons ((1, Cons ((2, Nil))))
        val copy = clone (&values)
    in print_int (list_length (copy))
    end
```

## Types et naturels (E01xx)

### E0101 — paramètre naturel hors de portée
Un `#n` est lu comme une valeur, mais aucun paramètre naturel `#n` n'est en
portée dans la signature de la fonction ou du datatype courant. Déclarez-le
dans un type, par exemple `(float, #n) vec`, ou utilisez une taille
concrète.

### E0102 — contrainte naturelle insoluble
Une équation entre tailles (`#n + #m = #k`, ou une taille négative) n'a pas
de solution en entiers positifs, ou plusieurs tailles restent inconnues à la
fin de la fonction. Annotez les tailles au site d'appel, par exemple
`(int, 5) vec`, ou ajoutez le paramètre naturel manquant à la signature.

## Propriété et emprunts (E04xx, E05xx)

### E0402 — utilisation après transfert
Une valeur est lue ou déplacée après avoir déjà été transférée à un autre
propriétaire, ou après qu'un de ses champs a été déplacé. Déplacez
l'utilisation avant le transfert, ou copiez la valeur si son type est `Copy`.

```yack
fun main () =
    let val token = new_token ()
        val first = consume_token (token)
    in consume_token (token)
    end
```

### E0403 — valeur `Linear` non consommée
Une valeur `Linear` n'est consommée sur aucun chemin, ou seulement sur un des
branches d'un `if`/`case`, ou elle est abandonnée par un motif `_`. Consommez-la
exactement une fois sur chaque chemin.

Un `?` peut aussi retourner avant la consommation : si une valeur `Linear`
est liée avant un `?` et consommée seulement après, le chemin d'échec
l'abandonne. Le diagnostic ajoute alors une note « `?` at L:C may return early
before the value is consumed » et pointe l'opérateur. Fermez la valeur avant
le `?`, ou traitez le résultat à la main avec un `case` qui la consomme sur
les deux branches.

```yack
fun main () =
    let val token = new_token ()
    in if true then consume_token (token) else ()
    end
```

### E0500 — opérande de `borrow` invalide
`borrow` s'applique à une variable locale ou à un champ de variable locale, pas
à une expression temporaire ni à un littéral de chaîne mutable. Empruntez une
variable : `borrow user` ou `borrow user.name`.

```yack
fun main () =
    print_int (string_length (borrow ("a" ^ "b")))
```

### E0501 — déplacement d'une valeur empruntée
Le propriétaire est déplacé alors qu'un emprunt de cette valeur est encore
utilisé après. Terminez l'emprunt avant le déplacement, ou déplacez la valeur
avant de l'emprunter.

```yack
fun eat (s : string) : unit = ()

fun main () =
    let val s = "hello" ^ " world"
        val b = borrow s
        val _ = eat (s)
    in print_int (string_length (b))
    end
```

### E0502 — conflit d'emprunts
Deux emprunts incompatibles se chevauchent : un emprunt mutable avec un autre
emprunt, une lecture pendant un emprunt mutable, ou une mutation pendant un
emprunt. Terminez l'emprunt conflictuel d'abord ; les lectures partagées
peuvent se chevaucher, un emprunt mutable est exclusif.

```yack
type cell : Affine = { value : int }

fun touch (c : borrow mut cell) : unit = ()

fun main () =
    let val c : cell = { value = 1 }
        val m = borrow mut c
        val x = c.value
        val _ = touch (m)
    in print_int (x)
    end
```

### E0503 — provenance d'emprunt retourné absente ou ambiguë
Une fonction retourne un `borrow` sans indiquer de quel paramètre il provient.
Ajoutez `from <paramètre>` au type de retour, ou retournez une valeur possédée.

### E0504 — index `from` hors bornes
L'index `from` d'un type de retour emprunté ne désigne aucun paramètre. Utilisez
un index entre 1 et le nombre de paramètres.

### E0505 — source d'emprunt invalide
Le nom donné à `from` n'est pas un paramètre, le paramètre n'est pas un
`borrow`, ou la mutabilité ne correspond pas. Nommez un paramètre `borrow` dans
`from`, ou déclarez le paramètre comme `borrow`.

### E0506 — retour qui ne provient pas du paramètre annoncé
Le `borrow` retourné vient d'un autre paramètre que celui annoncé par `from`,
ou il s'échappe d'une valeur locale. Retournez le paramètre nommé dans `from`,
ou mettez `from` à jour.

### E0507 — emprunt qui s'échappe de son propriétaire
Un `borrow` est utilisé après la fin de la portée qui possède la valeur
empruntée. Déclarez le propriétaire dans un `let` englobant, ou gardez
l'emprunt local.

### E0508 — lecture d'un champ non-`Copy` à travers un emprunt
Un champ `Affine` ou `Linear` est lu à travers un `borrow` ; cette lecture
devrait en copier la valeur. Copiez un champ `Copy`, ou accédez au champ via
une valeur possédée.

### E0511 — capture dans une fonction anonyme
Une lambda qui utilise une variable de son environnement ne peut devenir une
valeur de fonction que si la **position** a un type gradé écrit : `!(A -> B)`
(appelée exactement une fois), `@(A -> B)` (appelée au plus une fois) ou
`consume T -> R` (callback qui possède son paramètre). La lambda devient alors
une **fermeture stockée** qui possède ses captures. Les positions qui donnent
le grade sont la liaison annotée, le résultat d'une fonction, un champ de
record, un élément de tuple, l'argument d'un constructeur, un élément de
`list` et `thread.spawn`.

Ailleurs — `val f = lambda` sans annotation, un résultat ou un paramètre
`A -> B` ordinaire, un `extern` ou un builtin `A -> B` — la capture reste
refusée : passez la valeur en argument explicite, annotez la position en
`!(...)`/`@(...)`, ou déclarez une fonction de module avec `fun`.

Une lambda capturante passée directement à une fonction Yack qui **appelle**
son callback est spécialisée au site d'appel : la capture est déplacée une
seule fois (pas de bloc).

Accepté (la position est gradée) :

```yack
fun make (n : int) : !(int -> int) =
    x => x + n                       (* fermeture stockée, capture possédée *)

fun main () =
    let val f = make (2)
    in print_int (f (3))             (* exactement une fois *)
    end
```

Accepté (spécialisation par appel) :

```yack
import yack/list

fun scale_all (values : int list, k : int) : int list =
    list.map (values, x => x * k)   (* le callback est appelé par list.map *)
```

Refusé (`int -> int` n'est pas gradé) :

```yack
fun make (n : int) : int -> int =
    x => x + n                       (* E0511 : capture de n *)
```

### E0512 — paramètre emprunté déplacé dans un callback
Un paramètre de callback est seulement prêté, mais le corps le déplace vers une
fonction qui en prend possession. Si le callback doit consommer son argument,
écrivez `consume T -> ...` dans le type de fonction ; sinon lisez la valeur, ou
passez une fonction nommée.

### E0513 — fonction nommée possédante passée comme callback empruntant
La fonction nommée possède son paramètre, mais le type de callback ne le prête
qu'au callback : les deux côtés libéreraient la même valeur. Marquez le
paramètre du callback `consume T -> ...`, ou passez une lambda qui ne fait que
lire.

### E0514 — lambda empruntante passée à un callback qui consomme
Une lambda liée par `val` ne lit son paramètre, mais le callback attendu
transfère la valeur au callback. Inlinez la lambda au site d'appel, où le type
de callback décide de la propriété, ou passez une fonction nommée dont le
paramètre est possédé.

### E0515 — emprunt stocké dans un conteneur
Un tableau ou une map ne peut pas contenir un `borrow` : le conteneur peut
vivre plus longtemps que l'emprunt. Copiez les données empruntées avant de les
stocker, ou gardez l'emprunt local.

### E0516 — emprunt mutable d'un conteneur non supporté
`borrow mut` sur un tableau, une map ou une liste n'est pas encore supporté.
Utilisez `borrow` pour une traversée en lecture seule.

### E0517 — lambda empruntante appelée avec une valeur possédée
La lambda liée par `val` a un paramètre emprunté, mais l'appel lui passe une
valeur possédée : le transfert ne libérerait pas la valeur. Inlinez la lambda
pour que le type de callback décide, ou passez la valeur à une fonction nommée.

### E0518 — fonction locale capturante utilisée comme valeur
Une fonction locale qui capture des variables ne peut pas être retournée ni
stockée comme valeur de fonction ; Yack n'a pas de fermetures capturantes. Elle
peut être appelée directement, ou passée directement en argument d'une fonction
spécialisable (`list.map`, par exemple). Dans les autres cas, appelez-la
directement ou extrayez-la au niveau module avec les captures en paramètres.

### E0519 — un binding masque une variable capturée
Un `val` ou un paramètre masque une variable capturée par une fonction locale,
ce qui rend le site d'appel ambigu. Renommez le binding, ou déplacez la fonction
locale au-dessus du binding qui masque.

### E0520 — fonction à appel unique utilisée comme valeur
Un paramètre typé `!(A -> B)` est une fonction que le destinataire appelle
exactement une fois. Il doit donc soit l'appeler, soit le stocker dans une
position qui conserve le grade, soit le transmettre à un autre paramètre
`!(...)`. Le même code s'applique à `@(A -> B)` (au plus une fois).

Positions **autorisées** depuis C6 : liaison annotée (`val g : !(…) = f`),
retour d'une fonction, champ de record, élément de tuple, argument de
constructeur, élément de `list`, paramètre `!(...)`/`@(...)` et
`thread.spawn`.

Positions **refusées** : `val g = f` **sans annotation**, un `array`, une
`map`, et un paramètre ordinaire `A -> B` (la garantie d'appel serait perdue).

```yack
fun run_once (f : !(unit -> int)) : int =
    let val g = f        (* refusé : liaison sans annotation *)
    in g (())
    end
```

```yack
fun run_once (f : !(unit -> int)) : int = f (())

fun forward (f : !(unit -> int)) : int = run_once (f)   (* accepté *)

type box = { run : !(unit -> int) }

fun store (f : !(unit -> int)) : box =
    { run = f }          (* accepté : champ de record *)
```

### E0521 — fonction à appel unique passée à `@(...)`
Une valeur `!(A -> B)` doit être appelée exactement une fois. Un paramètre
`@(A -> B)` peut ne jamais être appelé, donc lui transmettre la valeur
perdrait la garantie : c'est refusé. Appelez la fonction ici, ou passez-la à
un paramètre `!(...)`.

```yack
fun call_at_most (f : @(unit -> int)) : int =
    if true then f (()) else 0

fun bad (f : !(unit -> int)) : int =
    call_at_most (f)        (* refusé : E0521 *)
```

```yack
fun run_once (f : !(unit -> int)) : int = f (())

fun ok (f : !(unit -> int)) : int = run_once (f)   (* accepté *)
```

### E0522 — capture linéaire dans une lambda qu'un callback peut ne pas appeler
Une lambda passée à un paramètre `@(A -> B)`, ou à un paramètre de fonction
ordinaire `A -> B`, capture une valeur `Linear`. Ces paramètres peuvent ne
jamais être appelés : la valeur capturée ne serait alors jamais consommée, et
le compilateur ne peut pas la libérer implicitement. Consommez la valeur hors
de la lambda, ou déclarez le paramètre `!(A -> B)` : le destinataire doit alors
appeler la lambda exactement une fois, ce qui consomme la capture.

```yack
fun maybe (b : bool, f : @(unit -> unit)) : unit =
    if b then f (()) else ()

fun main () =
    let val t = new_token ()
    in maybe (true, u => consume_token (t))   (* refusé : E0522 *)
    end
```

```yack
fun run_once (f : !(unit -> unit)) : unit = f (())

fun main () =
    let val t = new_token ()
    in run_once (u => consume_token (t))      (* accepté *)
    end
```

### E0523 — capture linéaire dans une fermeture `@` stockée
Une valeur `Linear` est capturée par une fermeture liée à un type `@(A -> B)`
(par exemple `val g : @(unit -> unit) = u => ...`). La fermeture peut ne
jamais être appelée : la valeur capturée ne serait alors jamais consommée, et
son bloc ne peut pas la libérer implicitement. Déclarez la fermeture
`!(A -> B)` : elle doit alors être appelée exactement une fois, ce qui
consomme la capture. Sinon, consommez la valeur en dehors de la fermeture.

```yack
fun main () =
    let
        val t = new_token ()
        val g : @(unit -> unit) = u => consume_token (t)   (* refusé : E0523 *)
    in
        g (())
    end
```

```yack
fun main () =
    let
        val t = new_token ()
        val g : !(unit -> unit) = u => consume_token (t)   (* accepté *)
    in
        g (())
    end
```

### E0524 — fermeture capturante créée dans un bloc `arena`
Un bloc de fermeture capturante est possédé par la racine, alors que les
valeurs capturées peuvent être construites dans la mémoire que le bloc
`arena` rembobine à sa sortie : le bloc survivrait à ses captures. Créez la
fermeture **avant** le bloc `arena` (elle sera capturée par le bloc comme une
valeur ordinaire), ou n'utilisez pas d'`arena` pour ce code.

```yack
fun main () =
    let
        val name = string_copy (borrow "payload")
    in
        arena
            val g : @(unit -> unit) = u => print_string (name)   (* refusé : E0524 *)
        in
            g (())
        end
    end
```

```yack
fun main () =
    let
        val name = string_copy (borrow "payload")
        val g : @(unit -> unit) = u => print_string (name)       (* accepté *)
    in
        arena
            val _ = ()
        in
            g (())
        end
    end
```

### E0525 — fermeture capturante envoyée à un thread en mode stack

`thread.spawn (body)` en mode `--memory=stack` refuse une fermeture
**capturante** : ses captures vivent dans les régions du thread courant
(activation, racine ou arène), que le thread enfant ne possède pas et que le
parent peut libérer pendant que l'enfant tourne. Construisez le programme en
mode tas (`--memory=heap`), ou envoyez une fonction sans capture : elle
devient un bloc constant du module et ne référence aucune région.

```yack
import yack/thread

fun main () =
    let
        val name = string_copy (borrow "payload")
    in
        thread.spawn (u => print_string (name))   (* refusé en stack : E0525 *)
    end
```

```yack
import yack/thread

fun worker (u : unit) : unit =
    print_string ("worker")

fun main () =
    let val t = thread.spawn (worker)    (* accepté : pas de capture *)
        val _ = thread.join (t)
    in ()
    end
```

### E0526 — résultat de thread non-`unit` en mode stack

En mode `--memory=stack`, `thread.spawn` n'accepte qu'un corps qui rend
`unit`. Un résultat non-`unit` (`E0526`) porterait des cellules ou des chaînes
allouées dans les régions du thread enfant : le parent ne les posséderait pas
au `join`. Compilez avec `--memory=heap`.

```yack
import yack/thread

fun main () =
    let val t = thread.spawn (u => 42)     (* refusé en stack : E0526 *)
        val n = thread.join (t)
    in print_int (n)
    end
```

En mode tas, le même programme est accepté : le résultat voyage dans un slot
`malloc` rendu par `pthread_join` et `thread.join` transfère sa propriété à
l'appelant.

### E0527 — canaux en mode stack

`yack/channel` demande `--memory=heap`. La file et ses messages vivent au-delà
du producteur : en mode stack, les valeurs envoyées resteraient dans les
régions du thread courant et le consommateur ne les posséderait pas. Tous les
builtins `sys.chan_*` sont refusés dès l'appel, y compris ceux atteints par
les fonctions génériques de la bibliothèque.

```yack
import yack/channel

fun main () =
    case channel.create (8) of       (* refusé en stack : E0527 *)
        Error message => print_string (message)
      | Ok (tx, rx) =>
            let val _ = channel.close_sender (tx)
                val _ = channel.close_receiver (rx)
            in ()
            end
```

## IR et monomorphisation (E06xx)

### E0600 — type non supporté par le backend
La première tranche IR ne sait pas représenter ce type. Utilisez un type que le
backend supporte.

### E0601 — monomorphisation impossible
Une fonction ou un appel conserve des variables de type non résolues au moment
de l'abaissement. Ajoutez des annotations pour que chaque variable de type soit
résolue avant la génération de code. Un des diagnostics de ce code
(« destructuring binding survived desugaring ») est interne et signale un bug
du compilateur.

### E0602 — type de retour d'appel incohérent dans l'IR
Le site d'appel et la spécialisation appelée ne rendent pas le même type : le
vérificateur de types et l'abaissement ne sont pas d'accord sur l'instanciation
d'un appel générique. Générer l'appel produirait du code machine dont l'ABI ne
correspond pas à celle du callee. C'est un bug du compilateur : signalez le
fichier et la commande.

### E0603 — type d'expression manquant dans l'IR
Le type checker n'a pas enregistré le type de cette expression. C'est
normalement un bug du compilateur : simplifiez l'expression et signalez-la.

### E0604 — information d'appel manquante dans l'IR
L'abaissement ne retrouve pas la cible d'un appel ou d'une valeur de fonction.
Appelez une fonction de niveau module directement ; les valeurs de fonction ne
sont pas encore abaissées. Si l'appel est direct, c'est un bug du compilateur.

### E0605 — datatype inconnu à l'abaissement
L'IR ne retrouve pas la déclaration du datatype utilisé. Vérifiez le nom, ou
redéclarez le type dans ce module. Sinon, signalez le bug.

### E0606 — littéral incompatible avec son type IR
Un littéral entier n'a pas de type numérique après résolution. Ajoutez une
annotation de type numérique au littéral.

### E0607 — constructeur inconnu dans un motif
Un motif de `case` utilise un constructeur que l'IR ne connaît pas. Vérifiez le
nom, ou déclarez-le dans un `datatype`. Un constructeur valide qui produit ce
code révèle un bug du compilateur.

### E0608 — constructeur utilisé comme valeur alors qu'il attend un argument
Le constructeur est écrit sans son argument. Écrivez `Nom (valeur)` ; ce
constructeur a besoin d'un argument.

### E0609 — champ de record inconnu à l'abaissement
L'IR ne retrouve pas ce champ dans le type du record. Utilisez un champ déclaré
par le type de record. Un champ valide qui produit ce code révèle un bug du
compilateur.

### E0610 — directive `sprintf` inconnue
La chaîne de format contient une directive non supportée, ou le nombre de
valeurs ne correspond pas aux directives. Utilisez une chaîne littérale et
passez une valeur par directive (`%d`, `%i`, `%s`, `%b`, `%f`, `%c`, `%ld`,
`%lld`, `%%`).

## Régions, arène et échappement (E07xx)

### E0701 — valeur de la région d'activation échappante
Le vérificateur de régions voit une valeur construite dans la région
d'activation qui peut survivre à l'appel : retour, argument d'un appel qui la
conserve, ou stockage dans un conteneur. Construisez la valeur dans la région
de destination, ou enracinez-la avant qu'elle ne s'échappe. Ce diagnostic
appartient à la vérification interne de la stdlib en mode stack ; le rencontrer
dans du code utilisateur est un bug du compilateur.

### E0702 — stockage dont la durée de vie n'est pas prouvée
Un tableau ou une map recevrait une valeur qui peut ne pas vivre aussi
longtemps que le conteneur : valeur `Copy` allouée sur le tas, ou valeur de la
région courante en mode stack. Stockez une valeur fraîchement construite,
scalaire, ou allouée dans une région racine.

### E0703 — l'arène se ferme alors qu'une valeur est encore empruntée
Un `borrow` d'une valeur allouée dans l'arène est encore utilisé après la fin
du bloc `arena`, qui libère toute la région. Utilisez ou copiez les données
empruntées à l'intérieur de l'arène, ou gardez la valeur possédée à l'extérieur
et empruntez celle-là.

### E0704 — valeur allouée sur la pile native échappante
Le vérificateur de régions voit une valeur allouée sur la pile qui peut
survivre à l'appel. Construisez la valeur dans la région de destination ; une
`alloca` ne peut pas s'échapper. Comme `E0701`, ce diagnostic appartient à la
vérification interne de la stdlib en mode stack.

### E0708 — mémoire temporaire utilisée sans bloc `arena`
Le programme appelle une primitive de mémoire temporaire interne au compilateur
hors d'un bloc `arena`. Remplacez l'appel par `arena val ... in ... end` ; tout
ce qui est alloué dans le bloc est libéré d'un coup à `end`.

## Erreurs internes (E09xx)

### E0900 — validation d'ownership du graphe SSA
La validation d'ownership du graphe SSA refuse un programme que le frontend a
accepté. C'est un bug de Yack : le frontend a laissé passer un programme que
son propre abaissement ne peut pas libérer correctement. Signalez le fichier et
la commande.

### E0901 — validation des emprunts du graphe SSA
La validation des emprunts du graphe SSA refuse un programme que le frontend a
accepté. C'est un bug de Yack : le frontend a accepté un emprunt que le graphe
ne peut pas prouver sûr. Signalez le fichier et la commande, avec
`yack ssa --loans` si possible.

### E0902 — erreur interne du compilateur
Une exception SML a échappé à une phase du compilateur : parsing, typage,
vérification d'ownership, abaissement ou génération de code. Le message nomme
la phase en cours (`while ...`). Ce n'est jamais un problème du programme :
signalez la commande et le fichier sur
<https://github.com/AsymetricData/yack-public/issues>. Le statut de sortie est
70.

### E0903 — validation de la réutilisation de cellule
La passe de réutilisation (`docs/design/plan-ownership-reuse.md`) a produit un
jeton de cellule qui n'est pas consommé exactement une fois sur chaque chemin.
C'est un bug de Yack : l'abaissement libérerait une cellule réutilisée, ou
laisserait fuir la cellule consommée. Signalez le fichier et la commande.

## Valeurs de fonction (E10xx)

### E1001 — syntaxe `fn` non supportée
Les fonctions anonymes s'écrivent `x => corps`, pas `fn`. Écrivez
`list.map (values, x => x * 2)`, ou passez une fonction par son nom.

### E1003 — appel complet requis
Une fonction est utilisée sans tous ses arguments, par exemple pour obtenir une
fonction partielle. Écrivez `nom (x)` ou `nom (x, y)` ; l'application partielle
n'est pas supportée.

### E1004 — liste de paramètres requise
Une déclaration de fonction n'a pas de liste de paramètres. Écrivez
`fun nom () = ...` ; le currying et les paramètres implicites ne sont pas
supportés.

## Avertissements (W3xxx)

### W3001 — fonction jamais utilisée
Une fonction de niveau module n'est appelée nulle part. Supprimez sa
définition, ou appelez-la depuis le code qui en a besoin. L'avertissement ne
bloque pas la compilation.

### W3101 — copie d'un conteneur possédé à chaque appel
Une fonction chaude (récursive, ou atteignable depuis une fonction récursive)
reçoit un conteneur possédé, le déconstruit avec un motif et en reconstruit un
de même forme à partir de ce que le motif lie, ce qui copie un nœud par
élément. Placer le conteneur entier dans un nouveau constructeur
(`n :: acc`) est O(1) et ne déclenche pas l'avertissement. Prenez le paramètre
en `borrow`, passez le conteneur à travers les appels, ou utilisez un
tableau/`ilist` d'éléments `Copy`.

### W3102 — conteneur possédé seulement lu
Un paramètre de type conteneur est possédé, mais le corps ne le consomme
jamais : l'appelant transfère la propriété sans nécessité. Prenez
`borrow nom` pour que l'appelant garde la propriété, puis enveloppez l'argument
avec `borrow (...)` aux sites d'appel.

### W3103 — allocation dans la région racine hors arène
En mode stack, une allocation a lieu dans la région racine en dehors d'un bloc
`arena` ; elle se répète à chaque exécution de la fonction. Déplacez
l'allocation dans un bloc `arena`, prenez un `borrow` du conteneur au lieu de le
reconstruire, ou figez la valeur une fois au démarrage.

### W3104 — concaténation dans une fonction récursive sous arène
Une fonction récursive reconstruit une chaîne avec `^` ou `string.repeat`, et
elle est appelée depuis un bloc `arena` (ou en ouvre un). Chaque tour alloue
une nouvelle chaîne et copie la précédente : le temps est O(n²) hors arène, et
la mémoire aussi devient O(n²) dans une arène, car les chaînes intermédiaires
ne sont pas rendues avant `end`. Accumulez dans `yack/string_builder`
(`write_string`, puis `finish`) ou dans un seul `int8 array` pré-dimensionné,
et convertissez une fois à la fin.

```yack
import yack/string_builder as B

fun loop (k : int, b : B.builder, chunk : borrow string) : B.builder =
    if k = 0 then b
    else loop (k - 1, B.write_string (b, chunk), chunk)

fun build () : string =
    let val b = loop (1000, B.create (1024), borrow chunk)
    in B.finish (b)
    end
```
