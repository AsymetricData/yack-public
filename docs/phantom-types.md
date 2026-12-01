# Types fantômes, unités et typestate

Un **paramètre fantôme** est un paramètre de `datatype` qu'aucun constructeur
ne stocke. Le vérificateur de types le contrôle comme les autres arguments,
mais il ne coûte rien à l'exécution : le lowering l'efface, et toutes les
instances partagent une seule disposition.

```yack
datatype meters = Meters
datatype feet = Feet
datatype 'u length = Length of float

fun add (a : meters length, b : meters length) : meters length =
    case (a, b) of
        (Length x, Length y) => Length (x + y)
```

`meters length` et `feet length` ont la même représentation (`Length of
float`), mais ne s'unifient pas : passer un `feet length` à `add` est une
erreur `E3004`, avec les deux types complets dans le message.

## Typestate

Un état est un datatype ordinaire à un constructeur. Combiné à un paramètre
fantôme et à `Linear`, il donne une machine à états vérifiée à la
compilation :

```yack
datatype opened = Opened
datatype closed = Closed
datatype 's door : Linear = Door of int

fun open_door (d : closed door) : opened door =
    case d of Door (n) => Door (n)

fun close_door (d : opened door) : closed door =
    case d of Door (n) => Door (n)

fun destroy (d : closed door) : unit =
    case d of Door _ => ()
```

- `destroy` sur une porte ouverte est une erreur de type (`E3004`) ;
- une porte jamais détruite est une fuite Linear (`E0403`) ;
- `open_door` ne peut pas être appelé deux fois de suite : la deuxième
  appelle attend une `closed door`.

Le constructeur `Opened`/`Closed` n'est jamais lu : il n'existe que pour
donner un nom au type. C'est la forme recommandée tant qu'une déclaration
`type opened` sans constructeur n'existe pas.

## Ce que le lowering efface

Le paramètre est effacé du nom spécialisé et des arguments de l'IR :

```
%yack_data_door = type { i32, i1, i64 }
```

Une seule copie de `door`, pas de `yack_data_door__data_opened` ni
`__data_closed`. La jointure Linear ne regarde que les paramètres réels : un
argument fantôme Linear ne rend pas l'instance Linear.

Un paramètre qui n'apparaît que pour se réinstancier lui-même reste fantôme.
L'analyse de réalité atteint un point fixe :

```yack
datatype 's t = T of 's t option   (* 's n'est jamais stocké : fantôme *)
```

Les fonctions, elles, restent spécialisées sur leur signature complète : le
partage ne concerne que la disposition du datatype.

## Tailles au niveau du type

Un second paramètre fantôme peut être un **naturel** : `('a, #n) vec` dans
`yack/vec` enveloppe un `'a array`, et `#n` est la taille. La syntaxe courte
`int 3 vec.vec` est équivalente à `(int, 3) vec.vec` ; `fmt` écrit les
littéraux et les variables sous cette forme, et garde la forme à deux
arguments pour les sommes (`(int, #n + 1) vec.vec`).

```yack
import yack/vec
import yack/fin

fun size (v : int #n vec.vec) : int = #n

val v : int 3 vec.vec = vec.Vec (array_make (0, 3))
```

`yack/fin` fournit `#n fin` : un indice dont le type garantit
`0 <= i < n`. `fin.check (i, n)` est le seul test à l'exécution ;
`vec.get_int`/`vec.get_float` et `vec.set` ne testent pas les bornes ;
`vec.get_int_checked`/`get_float_checked`/`set_checked` les testent pour un
`int` venu de l'extérieur ; `vec.for_each_index` parcourt tout le vecteur
avec des `#n fin`. `vec.from_array` vérifie la longueur une fois, et
`vec.map_int`/`map_float`/`dot`/`zip_int` travaillent sans test de taille.

Les tailles sont de l'arithmétique linéaire : `#n + 1`, `#n + #m`,
`2 * #n`. Une équation à deux inconnues non annotée est refusée (`E0102`).

**Limites actuelles.** Le langage n'a pas de contrainte `Copy` : les accès
qui rendent un élément (`get`, `map`, `zip`) sont spécialisés `int`/`float`.
Un vecteur littéral `[1, 2, 3]` ne prend pas encore sa taille au type, et
`vec.get (v, 5)` avec un littéral d'indice n'est pas encore typé au niveau
du singleton `#k nat` (N4c). `#n fin` est un datatype `Copy` encore boxé :
son constructeur `Fin` alloue une cellule que le drop Copy ne libère pas ;
les tests de fuite évitent donc `for_each_index`.

## Tests et références

- `test/phantom_basic.yack` : unités et argument fantôme ;
- `test/typestate_file.yack` : porte ouverte/fermée, avec les rejets
  `test/reject/typestate_wrong_state.yack` et `typestate_leak.yack` ;
- `test/phantom_recursive.yack` : point fixe de l'effacement ;
- `docs/design/plan-phantom-and-nat-types.md` : plan et mesures.
