# Yack : bibliothèque standard (`yack/*`)

> **Statut : référence de l'API livrée, avec un plan pour le reste.**
> Le paquet vit dans `lib/yack/`, pas dans `Driver.preludeText`. Les 29 modules
> de `lib/yack/src` compilent avec le compilateur actuel et sont documentés pour
> le LSP ; les entrées marquées ⏳ ci-dessous décrivent des modules encore à
> écrire. Pour déclarer vos propres symboles C, voir [`docs/ffi.md`](ffi.md).

## 1. Principes

La stdlib de Go est un bon catalogue de référence, mais elle n'est pas
directement portable. Go s'appuie sur des interfaces, la réflexion, les
goroutines, les closures et un GC, et Yack n'a aujourd'hui aucune de ces
briques. La stdlib Yack suit donc quelques règles :

- **explicite** : pas de prélude magique, pas d'import global implicite ;
- **possédée** : les signatures disent qui possède, qui emprunte, qui consomme ;
- **totale** : les erreurs sont des `result`, pas des exceptions ni des panics ;
- **sans état caché** : pas de singleton, pas de buffer global, pas de GC ;
- **spécialisée par type** quand les type classes manquent : `sort_int`,
  `contains_string`, etc. ;
- **pensée pour le LSP** : JSON, décodage dynamique et génération de code sont
  des priorités, pas des annexes. Chaque déclaration publique de
  `lib/yack/src` est documentée par un commentaire `(* ... *)` adjacent,
  avec un résumé, les paramètres nommés et le résultat. C'est cette
  documentation qui alimente le hover et la complétion de `yack lsp`, et
  `make test-stdlib-docs` vérifie la couverture.

## 2. « Pas dans la prelude » : ce que cela veut dire

Aujourd'hui `Driver.preludeText` injecte :

- les datatypes `option`, `result`, `list` ;
- les fonctions `list_length`, `list_tail`, `list_head`, `option_is_some`,
  `result_is_ok`.

Le plan sort **toute l'API de bibliothèque** de la prelude et la place dans
`lib/yack/`. La prelude doit rester le noyau du langage :

- types primitifs (`int`, `float`, `bool`, `string`, `unit`, …) ;
- builtins (`print_int`, `print_int64`, `clone`, `array_*`, `map_*`, `io_*`,
  `sys.*`, conversions, `sprintf`) ;
- éventuellement les trois datatypes universels (`option`, `result`, `list`),
  parce que les builtins les retournent (`string_to_int`, `io.read_file`, …).

Deux options pour la suite :

| Option | Avantage | Coût |
|---|---|---|
| Garder `option`/`result`/`list` comme datatypes du noyau | les builtins restent utilisables partout | la prelude contient encore des types |
| Les déplacer dans `yack/core`, auto-importé | prelude vraiment minimale | il faut un import implicite ou `import yack/core` dans chaque fichier |

Recommandation : garder les **types** dans le noyau, sortir toutes les
**fonctions** vers `yack/*`. Le mot « stdlib » désigne l'API, pas les types
fondamentaux.

## 3. Espace de noms et imports

Le paquet s'appelle `yack`. Les modules sont en minuscules :

```yack
import yack/int
import yack/string
import yack/float
import yack/list
import yack/json

fun main () =
    let val text = "42"
        val value = int.parse (borrow text)
    in case value of
           None => print_int (0)
         | Some (n) => print_int (n)
    end
```

Règles :

- `import yack/string` lie le qualificatif `string` ; on écrit
  `string.trim (borrow text)`.
- Un import sélectif reste possible :
  `import yack/string.{trim, join}`.
- Pas de `open`, pas de glob.
- Les helpers internes sont préfixés `internal_` tant que `pub`/privé n'existe
  pas.
- À terme, `yack` doit être un alias réservé du compilateur, résolu vers le
  paquet embarqué `lib/yack`, sans `[dependencies]` dans `yack.toml`.

Le compilateur et le LSP découvrent déjà `lib/yack` en remontant les parents du
fichier source : un projet placé sous l'arbre de Yack peut donc écrire
`import yack/...` sans dépendance. Hors de cet arbre, un projet déclare :

```toml
[dependencies]
yack = { path = "../../lib/yack" }
```

## 4. Contraintes du langage qui dictent l'API

Ces contraintes expliquent la forme de chaque module.

### 4.1 Fonctions passées par nom, sans capture

Une fonction de niveau module peut être passée comme valeur
(`list.map (values, predicate)`), et une fonction inline sans capture peut être
écrite `x => ...`. Une fonction ne capture aucun environnement : une variable
libre est rejetée avec `E0511`. Voici ce que cela implique :

- `list.map`, `list.filter`, `list.filter_map`, `list.foldl`, `list.foldr`
  et `list.zip` existent ;
- `option.map`, `option.and_then`, `result.map`, `result.map_error` et
  `result.and_then` existent ;
- `sort.sort_by` et `sort.sort_int_by` trient une liste avec un comparateur ;
- `Decoder(t)` comme fonction `Dynamic -> Result(t, …)` reste hors modèle ;
- `http.handler` avec callback capturant reste hors modèle.

Conséquences :

- `yack/list` fournit les opérations structurelles polymorphes (`reverse`,
  `append`, `concat`, `nth`, `take`, `drop`), les combinateurs
  (`map`, `filter`, `filter_map`, `foldl`, `foldr`, `zip`) et des opérations spécialisées
  (`sum_int`, `contains_string`, …).
- `yack/sort` expose `sort_int`, `sort_int_list`, `sort_string_list`,
  `sort_by`, `sort_int_by`, etc.
- Le décodage JSON utilise un `decoder` **datatype** (defunctionalisation), pas
  une fonction. Voir §9.
- Les callbacks appelés **au plus une fois** sont annotés `@(...)` :
  `option.map`, `option.and_then`, `result.map`, `result.map_error`,
  `result.and_then`, `json.nullable`, `json.take_option`, `json.take_object`,
  `json.field_decode`, `json.decode_option`, `json.decode`,
  `alpage/Extract.json` (paramètre `next`), `alpage/Extract.path_int`,
  `alpage/Extract.query_int`, `ext.serve_with` (`expand` et `complete`) et
  `alpage/Middleware.apply_after_reply` (`hook`).
- `alpage/Extract.json` garde en plus
  `decoder : !(borrow string -> 'a result)` : ce callback est appelé
  exactement une fois. `list.map`, `list.filter`, `list.foldl`, `list.foldr`
  et `list.filter_map` ne sont pas annotés : ils appellent `f` une fois par
  élément, donc ni `!` (exactement une fois) ni `@` (au plus une fois) ne
  s'appliquent.

### 4.2 Pas d'interfaces ni de type classes

Pas de `io.Reader`, `io.Writer`, `fmt.Stringer`, `Comparator`, `Hashable`,
`ToJson`. Les APIs sont concrètes :

- `yack/io` read/write des fichiers et du stdin ;
- `yack/json` des fonctions par type ;
- `yack/map` une map à clés `string` seulement.

Une map générique exigerait `hash` et `eq` pour la clé : ce sera possible avec
des type classes ou des dictionnaires explicites, pas avant.

### 4.3 Collections Affine : le threading est explicite

Un `array`, un `map`, un `string` et la plupart des datatypes sont **Affine**.
Une fonction utilisateur qui reçoit un `array` le **déplace**. Les builtins,
eux, ne déplacent pas (`array_length (values)` puis `array_get (values, 0)`
fonctionne). Mais on ne peut pas passer un `borrow array` à `array_get` :

```yack
(* Rejeté : array_get attend 'a array, pas borrow 'a array *)
fun length_of (values : borrow int array) : int =
    array_length (values)
```

Donc les helpers de collection suivent deux styles :

1. **Mutation threadée** : la fonction rend la collection.

```yack
val values = array.set_int (values, 0, 42)
val values = sort.sort_int (values)
```

2. **Builtin direct** pour les lectures non consommatrices :

```yack
val n = array_length (values)
val x = array_get (values, 0)
```

Les opérations qui ne rendent pas la collection (`sum_int`, `to_string`, …)
sont documentées comme **consommatrices**.

### 4.4 Emprunt nommé puis déplacement

Le vérificateur suit la valeur qui porte un emprunt : un emprunt nommé meurt à
son dernier usage (alias et agrégats compris), et non à la fin de sa portée. Le
programme suivant est donc accepté :

```yack
fun first_and_owner (line : string) : string =
    let val borrowed = borrow line
        val size = string_length (borrowed)
    in
        if size >= 0 then line else line
    end
```

Un emprunt qui n'est jamais lu est mort dès sa création : deux `borrow`
successifs sur la même place ne se chevauchent que si le premier est encore
utilisé. La mutation d'un conteneur est autorisée après le dernier usage d'un
`array_get_borrow`/`map_get_borrow`.

Restent conservateurs : une projection de champ ou de constructeur dont la
sélection n'est pas suivie garde le loan jusqu'au dernier usage du porteur
entier ; les builtins hors de l'allowlist `releasesLoanAtCall` ne rendent pas
un emprunt d'argument avant la fin de l'appel.

L'exemple `strip_cr` ci-dessous passe : `string_length`,
`string_char_at_unchecked` et `string_slice` font partie des builtins dont les
emprunts d'arguments sont relâchés à la fin de l'appel.

```yack
fun strip_cr (line : string) : string =
    let val size = string_length (borrow line)
    in if size > 0 then
           if string_char_at_unchecked (borrow line, size - 1) = 13 then
               string_slice (borrow line, 0, size - 1)
           else line
       else line
    end
```

Conséquences concrètes :

- `string.strip_cr` copie toujours la chaîne et ne rend jamais l'original.
- `sort_string_list` trie une **liste** de chaînes : comparer deux `string`
  exige `borrow`, et NLL termine l'emprunt avant de déplacer la cellule. Le tri
  d'un **tableau** de chaînes reste absent, car il demande `array_swap`.
- Les modules qui inspectent puis rendent une valeur possédée peuvent éviter
  la copie quand le dernier usage de l'emprunt précède le retour.

### 4.5 Pas de boucles, mais une récursion terminale garantie

Pas de `while`/`for`. Les boucles sont des récursions terminales. Un appel
terminal à la fonction elle-même devient un saut vers l'en-tête de la
fonction dans le backend, avec un `phi` par paramètre : la pile ne grandit
pas, même à `-O0` ou sous ASan. Les appels terminaux entre fonctions
différentes restent un indice `tail`, non garanti. La stdlib est écrite dans
ce style.

### 4.6 Détails syntaxiques à retenir

- Pas de `and` pour la récursion mutuelle : les fonctions d'un module sont
  toutes mutuellement visibles, il suffit de les déclarer séparément.
- `val (a, b) = …` et `val { x = px, y = py } = …` déstructurent un tuple ou un
  record ; le motif doit être exhaustif.
- Les constructeurs à argument tuple demandent des doubles parenthèses :
  `Cons ((value, rest))`, pas `Cons (value, rest)`.
- `borrow` s'applique à une place locale ou à un littéral de chaîne
  (`val key = "name"` puis `borrow key`, ou directement `borrow "name"`), mais
  pas à un appel : `borrow (f x)` est rejeté avec `E0500`.
- `print_int` et `print_string` ajoutent un saut de ligne ; `io.print_raw` écrit
  sans.
- `map_get` rend la valeur zéro si la clé manque ; tester `map_has` d'abord.

## 5. Arborescence

```text
lib/yack/
  yack.toml
  README.md
  src/
    bool.yack       ✅
    int.yack        ✅
    char.yack       ✅
    float.yack      🟡
    option.yack     ✅
    result.yack     ✅
    list.yack       ✅
    string.yack     ✅
    bytes.yack      🟡
    math.yack       ✅
    fmt.yack        ✅
    path.yack       ✅
    array.yack      🟡
    map.yack        🟡
    sort.yack       🟡
    io.yack         🟡
    fs.yack         ✅
    file.yack       ✅
    process.yack    🟡
    net.yack        🟡
    time.yack       ✅
    random.yack     ✅
    ansi.yack       ✅
    args.yack       ✅
    cli.yack        ✅
    os.yack         🟡
    term.yack       🟡
    tui.yack        🟡
    json.yack       🟡
    json_fast.yack  ✅
    crypto.yack     ✅
    openssl.yack    ✅

  prévus (⏳) :
    dynamic.yack
    encoding/hex.yack
    encoding/base64.yack
    csv.yack
    toml.yack
    url.yack
    set.yack
    http.yack
    server.yack
    buffer.yack
    lsp.yack
    lsp/rpc.yack
    log.yack
    test.yack
```

`✅` compilable et utilisable aujourd'hui, `🟡` partiel ou avec limites
documentées, `⏳` pas encore écrit.

## 6. Catalogue complet, aligné sur Go

| Go | Yack | État | Notes |
|---|---|---|---|
| `strings` | `yack/string` | ✅ | octets, pas Unicode complet |
| `strconv` | `yack/int`, `yack/float`, `yack/fmt` | 🟡 | float parse/format manquants |
| `bytes` | `yack/bytes` | 🟡 | API consommatrice |
| `slices` | `yack/list`, `yack/array` | ✅ | fonctions sans capture |
| `maps` | `yack/map` | 🟡 | clés `string` seulement |
| `sort` | `yack/sort` | 🟡 | int et listes ; tableau de chaînes attendant `array_swap` (voir §4.4) |
| `math` | `yack/math` | ✅ | sqrt Newton ; floor/ceil manquants |
| `path/filepath` | `yack/path` | ✅ | POSIX |
| `fmt` | `yack/fmt` | ✅ | pas de varargs |
| `io` | `yack/io` | 🟡 | fichiers/stdin ; `yack/file` pour les handles en flux |
| `os` | `yack/os` | 🟡 | args/env via /proc, `exit`, `cwd` ; chdir manquant, `yack/fs` pour stat/mkdir/list_dir |
| `io/fs` | `yack/fs` | ✅ | `exists`, `stat`, `mkdir_all`, `remove`, `rename`, `list_dir`, `append_file` |
| `os.File` | `yack/file` | ✅ | handle Linear : `open`, `read_chunk`, `write_all`, `seek`, `sync`, `close` |
| `os/exec` | `yack/process` | 🟡 | `run` par popen/pclose ; `run_with` pour stdin texte/fd et stdout/stderr vers un fd |
| `time` | `yack/time` | ✅ | horloges milliseconde, `sleep_ms`, `format_utc` ; UTC seulement |
| `encoding/json` | `yack/json`, `yack/json_fast` | 🟡 | arbre (`json`) ou lecture zéro-copie (`json_fast`) ; voir §9 |
| `encoding/hex` | `yack/encoding/hex` | ⏳ | pur, facile |
| `encoding/base64` | `yack/encoding/base64` | ⏳ | pur, facile |
| `encoding/csv` | `yack/csv` | ⏳ | pur |
| `net` | `yack/net` | 🟡 | `resolve`, `connect`, `connect_timeout` ; TCP seulement |
| `net/http` | `yack/http`, `yack/server` | 🟡 | existe dans `lib/net` |
| `net/http` (framework) | `web/*` | 🟡 | `lib/web` : Router, Response, Middleware, Cookie, Session, Html |
| `net/url` | `yack/url` | 🟡 | existe dans `lib/net` |
| `database/sql` | `yack/sqlite`, `sql/Sql`, `sql/Pool` | 🟡 | FFI SQLite déclarée dans la stdlib ; `lib/sql` garde les alias de types et le pool, voir `docs/sql.md` |
| `flag` | `yack/args`, `yack/cli` | ✅ | flags, options, positionnels, aide |
| `ansi` | `yack/ansi` | ✅ | couleurs, curseur, écran |
| terminal | `yack/term`, `yack/tui` | 🟡 | rendu ; raw mode manquant |
| `log` | `yack/log` | ⏳ | stderr + time |
| `testing` | `yack/test` | ⏳ | assertions ; exit/argv |
| `regexp` | `yack/regexp` | ⏳ | moteur à écrire |
| `crypto/*` | `yack/crypto`, `yack/openssl` | ✅ | SHA-256, HMAC-SHA256, base64url en Yack pur ; même API par libcrypto dans `openssl` (dépendance externe, `-lcrypto`) ; constant-time compare manquant |
| `crypto/rand` | `yack/random` | ✅ | `bytes`, `token_hex`, `int_below` par getrandom |
| `compress/*` | `yack/compress` | ⏳ | bitwise |
| `archive/*` | `yack/archive` | ⏳ | bitwise + IO |
| `image/*` | `yack/image` | ⏳ | bas niveau |
| `unicode/utf8` | `yack/utf8` | ⏳ | décodage UTF-8 |
| `reflect` | aucun | ❌ | pas de réflexion |
| `unsafe` | aucun | ❌ | hors modèle mémoire |
| `context`, `sync`, goroutines | `sys.thread_*`, `yack/thread`, `yack/channel`, `yack/pool` | 🟡 | threads POSIX, canaux bornés et pool de workers (`--memory=heap`) ; voir `docs/threads.md` |
| slices de taille fixe | `yack/vec`, `yack/fin` | 🟡 | `('a, #n) vec`, indices `#n fin`, accès `int`/`float` sans test de bornes ; écriture courte `int 3 vec` |
| `go/*` | `yack/ast`, `yack/format` | ⏳ | outillage futur |
| `database/sql` | `yack/db` | ⏳ | drivers + IO |
| `html/template` | `yack/template` | ⏳ | closures/interfaces |

## 7. API du noyau implémenté

### `yack/bool`

```yack
not : bool -> bool
and : bool * bool -> bool
or : bool * bool -> bool
xor : bool * bool -> bool
to_string : bool -> string
from_string : borrow string -> bool option
compare : bool * bool -> int
```

### `yack/int`

```yack
abs, min, max, clamp, sign : int ...
wrapping_add, wrapping_sub, wrapping_mul : int * int -> int
wrapping_add64, wrapping_sub64, wrapping_mul64 : int64 * int64 -> int64
is_even, is_odd : int -> bool
pow : int * int -> int
gcd, lcm : int * int -> int
parse : borrow string -> int option
to_string : int -> string
compare : int * int -> int
```

`+`, `-` et `*` échouent au débordement. `wrapping_*` rendent le résultat
modulo 2³², pour les hachages et les checksums ; le calcul passe par `int64`,
donc il ne peut pas échouer. `wrapping_*64` font de même en `int64`, modulo
2⁶⁴ (FNV-1a 64 bits, par exemple).

Les variantes `int8`/`int64` restent à dupliquer depuis les builtins
(`int8_to_string`, `string_to_int64`, …).

### `yack/char`

```yack
code : borrow string -> int
from_code : int -> string
is_digit_code, is_alpha_code, is_alnum_code,
is_space_code, is_upper_code, is_lower_code,
is_printable_code : int -> bool
to_upper_code, to_lower_code : int -> int
is_digit, is_alpha, is_alnum, is_space, is_upper, is_lower :
    borrow string -> bool
to_upper, to_lower : borrow string -> string
compare : borrow string * borrow string -> int
```

`char` est un octet, pas un scalaire Unicode.

### `yack/string`

```yack
copy, length, is_empty : ...
char_at : borrow string * int -> int option
char_at_unchecked : borrow string * int -> int
slice : borrow string * int * int -> string
equals, compare : borrow string * borrow string -> ...
starts_with, ends_with, contains : ...
index_of, last_index_of : ...
trim, trim_left, trim_right : borrow string -> string
repeat : borrow string * int -> string
quote : &string -> string
join : string list * string -> string
split : borrow string * int -> string list
split_on : borrow string * borrow string -> string list
lines : borrow string -> string list
to_upper, to_lower, reverse : borrow string -> string
replace : borrow string * borrow string * borrow string -> string
count : borrow string * borrow string -> int
pad_left, pad_right : borrow string * int * int -> string
```

`string.quote (text)` rend `text` entre guillemets sous forme de littéral Yack
valide : `\\`, `\"`, `\n`, `\t`, `\r`, `\0` et `$` devant `{` sont échappés. La
taille est calculée avant l'allocation unique du résultat.

Limites : indexation par octet, pas de `string_builder`, concaténation `^`
O(n) par appel. `lines` accepte `\n` et retire un `\r` final.

### `yack/list`

Structurel et polymorphe :

```yack
length, is_empty : &('a list) -> ...
head, tail, reverse, append, concat,
nth, take, drop, range, repeat_int
```

`length` et `is_empty` parcourent la liste **empruntée** : `list.length (&xs)`
laisse `xs` utilisable. Il en va de même des fonctions spécialisées qui ne font
que lire (`sum_int`, `max_int`, `min_int`, `contains_int`, `index_of_int`,
`count_int`) et des combinateurs `borrow_map`/`borrow_map_int`. En revanche,
`head`, `tail`, `nth`, `take`, `drop`, `reverse`, `append`, `concat`, `map`,
`filter`, `foldl`, `foldr`, `zip`, `filter_map` déplacent des cellules et
consomment toujours leur argument.

Combinateurs :

```yack
map, filter, filter_map, foldl, foldr, zip,
borrow_map, borrow_map_int
```

Les listes s'écrivent entre crochets : `[1, 2, 3]`. La liste vide est `[]`.

Un callback qui reçoit deux valeurs prend **deux arguments**, pas un tuple :
`foldl` passe `(accumulateur, élément)`, `foldr` passe `(élément,
accumulateur)`.

```yack
val total = list.foldl (values, 0, (acc, x) => acc + x)
val product = list.foldr (values, 1, (x, acc) => x * acc)
```

`borrow_map` et `borrow_map_int` parcourent une liste empruntée (`borrow values`)
et la laissent disponible. `borrow_map` passe chaque élément comme `borrow 'a`
(utile pour les éléments Affine comme `string`) ; `borrow_map_int` passe les
entiers Copy par valeur, car un `borrow int` ne peut pas être relu comme `int`.

Pour trier une liste empruntée sans la consommer, copiez-la explicitement avec
le builtin du noyau : `clone (values) |> sort.sort_int_list`. La copie est
profonde et possédée ; l'original reste utilisable.

`count_int (values, needle)` compte les occurrences de `needle` dans une liste
d'entiers empruntée (`&int list`) sans la consommer : la liste reste utilisable
ensuite. Le parcours est terminal, donc sa pile reste constante.

`dedup_int` retire les doublons qui se suivent (`[1, 1, 2, 1]` donne
`[1, 2, 1]`) ; après un tri, il reste un exemplaire de chaque valeur :
`values |> sort.sort_int_list |> list.dedup_int`.

Spécialisé :

```yack
sum_int, max_int, min_int : &int list -> ...
contains_int, index_of_int, count_int : &int list * int -> ...
dedup_int
contains_string, index_of_string
any_true, all_true
zip_int_string
```

`sum_int`, `max_int`, `min_int`, `contains_int` et `index_of_int` prennent un
`&int list` : `list.sum_int (&xs)` ne consomme pas `xs`. `sum_int` fait deux
parcours terminaux sans rien allouer : une somme exacte en `int64`, puis la
vérification des sommes de suffixes dans l'ordre du pli de droite à gauche, ce
qui garde les points de débordement de l'addition vérifiée (voir
`test/list_sum_order.yack`).

`list.head`/`tail` consomment la liste, comme les helpers actuels de la
prelude. `reverse`, `append`, `concat`, `nth`, `take`, `drop` déplacent les
cellules sans dupliquer les éléments.

### `yack/option`, `yack/result`

```yack
option.is_some, option.is_none : &('a option) -> bool
option.compare : &('a option) * &('a option) -> int
option.unwrap_or, to_result, from_result, map, and_then

result.is_ok, result.is_error : &('a result) -> bool
result.unwrap_or, error_or, to_option, from_option, map, map_error, and_then
```

Les tests de variante (`is_some`, `is_none`, `compare`, `is_ok`, `is_error`)
empruntent leur argument : la même option ou le même résultat répond à
plusieurs questions et reste possédé, par exemple pour un `unwrap_or` ensuite :

```yack
val some = Some (42)
val present = option.is_some (&some)
val still_present = option.is_some (&some)
val value = option.unwrap_or (some, 0)
```

Un temporaire ne peut pas être emprunté (`E0500`) : liez-le d'abord,
`val found = getenv ("CI")` puis `option.is_some (&found)`.

`unwrap_or`, `map`, `and_then`, `to_result`, `from_result`, `to_option`,
`from_option` et `error_or` consomment toujours : ils rendent ou déplacent le
contenu. `unwrap_or` suppose que la valeur par défaut peut être abandonnée
(Copy ou Affine). Les valeurs `Linear` demandent une API dédiée.

### `yack/math`, `yack/float`

```yack
math.abs_int, min_int, max_int, clamp_int, sign_int
math.is_even, is_odd, gcd, lcm, pow_int
math.abs_float, min_float, max_float, clamp_float, sqrt
math.pi, math.e

float.abs, min, max, clamp, sign, is_zero, pow, sqrt, pi, e
```

`float` n'a ni parse, ni format, ni `floor`/`ceil`/`round`/`is_nan`. `sqrt` est
une itération de Newton. Pour le texte, utiliser les builtins
`float_to_string` et `string_to_float` ; `float_to_string` imprime le texte
`%g` le plus court qui relit le même double.

### `yack/fmt`

```yack
format_int, format_int64, format_float, format_bool, format_char
string_to_string : borrow string -> string
newline, tab
print_line, print_bool_line, print_string_line
join, concat, repeat, pad_left, pad_right, quote
```

`sprintf` est un builtin du noyau, pas une fonction variadique de `yack/fmt` :

```yack
sprintf ("%s = %d", (name, count))
```

Le format doit être un littéral. Pour les cas dynamiques, composer avec `^`,
`int_to_string`, `float_to_string` et `string.join`. L'interpolation
`"a ${x} b"` est le sucre de `sprintf ("a %s b", x)` : elle utilise la même
conversion et le même `^` interne, sans fonction de chaîne supplémentaire
(voir `docs/core-v0.md`, « Interpolation de chaînes »).

Les conversions de texte du noyau sont `int_to_string` / `string_to_int`
(pour chaque largeur entière), plus `float_to_string` et `string_to_float`.
`float_to_string` imprime le texte `%g` le plus court qui relit exactement le
même double (`0.1 + 0.2` donne `0.30000000000000004`, `4.0` donne `4`,
`1e-10` reste `1e-10`), et `string_to_float` le relit avec `strtod`.

### `yack/path`

```yack
is_absolute, base, dir, extension, strip_extension,
join, join_all
```

POSIX uniquement (`/`).

### `yack/array`

La couche publique est écrite en Yack au-dessus d'un petit noyau de
primitives (`array_kernel_*`, réservé à la stdlib). Les tests de bornes et la
politique de croissance sont donc dans `lib/yack/src/array.yack`, vus par le
vérificateur et le graphe ; le noyau LLVM ne garde que l'accès mémoire générique
d'un élément, sa destruction typée, le rooting arène/pile et l'abandon du
runtime.

```yack
new : unit -> 'a array
make : ''a * int -> ''a array
make_uninit : int -> ''a array
make_float : float * int -> float array
length, capacity : borrow 'a array -> int
reserve : 'a array * int -> 'a array
shrink : 'a array -> 'a array
shrink_to : 'a array * int -> 'a array
try_make_uninit : int * int -> 'a array option
get : borrow ''a array * int -> ''a
get_int : borrow int array * int -> int
get_float : borrow float array * int -> float
get_borrow : borrow 'a array * int -> borrow 'a from 1
set : 'a array * int * 'a -> 'a array
set_int, set_int_unchecked : int array * int * int -> int array
put : 'a array * int * 'a -> 'a array
take : 'a array * int -> 'a array * 'a
push, push_unchecked : 'a array * 'a -> 'a array
free : 'a array -> unit
```

```yack
reverse_int : int array -> int array
copy_int : borrow int array -> int array
sum_int, max_int, min_int : borrow int array -> ...
index_of_int, contains_int : borrow int array * int -> ...
```

`free` libère un tableau dont les éléments peuvent porter du `Linear` : il
faut avoir vidé chaque case (`take`, `set`) ou n'y laisser que des valeurs que
le runtime peut détruire. La fonction ne ferme rien ; elle libère le buffer de
données et l'en-tête. Sans elle, le validateur d'ownership refuse tout `Drop`
d'un type qui contient du `Linear` (`E0900`), et un tableau de connexions ne
peut donc jamais être rendu.

`reserve` ne fait que grandir ; `shrink` ramène la capacité à la longueur
courante et `shrink_to` à une capacité bornée par `[length, capacity]`. C'est le
`shrink_to_fit` d'un tableau qui a grandi par `push`. En heap, la partie non
touchée de la capacité n'était de toute façon pas résidente ; le gain est
l'espace d'adressage et la place rendue pour les écritures suivantes. En stack,
l'ancien bloc est recyclé dans la région du propriétaire.

`try_make_uninit (count, element_bytes)` est la variante fallible : elle
consomme `count * element_bytes` du budget de requête (`sys.mem_budget_take`)
et rend `None` sans allouer si le budget est insuffisant, au lieu d'abandonner
le processus.

`push` contrôle la capacité et double le buffer (minimum 4) avant d'écrire ;
`push_unchecked` s'arrête si le tableau est plein. `set` et `take` vérifient
l'indice puis laissent le compilateur détruire l'ancienne valeur. Tous les
accès par index arrêtent le programme hors bornes avec
`index N out of bounds (length L)` sur stderr, en heap comme en stack.

Le noyau reste accessible aux builtins historiques (`array_get`, `array_set`,
`array_push`, …), qui gardent leur implémentation LLVM le temps de comparer
les deux.
Un programme utilisateur qui appelle directement
`array_kernel_*` est refusé (`E3042`) : ces primitives lisent et écrivent une
case sans tester l'indice.

`array_take` déplace l'élément hors du tableau et laisse un trou dans le
slot ; `array_put` écrit une nouvelle valeur sans tenter de détruire ce trou.
Lire un trou qui tient un pointeur (datatype, array, map, closure, ou un
record ou tuple qui en contient un) arrête le programme
(`array element N was already taken`) au lieu de rendre un pointeur nul.

Tout accès par index (`array_get`, `array_get_borrow`, `array_set`,
`array_take`, `array_put` et leurs `_unchecked`) vérifie les bornes : hors
du tableau, le programme s'arrête avec `index N out of bounds (length L)`
sur stderr. Il n'y a plus de valeur zéro de repli.
Ils permettent de sortir et remettre un contexte Affine sans le cloner.
`array_put` normalise immédiatement la valeur vers la racine : elle peut donc
survivre à une arène qui l'a produite.

Pour les tableaux internes dont le tableau lui-même est normalisé à la sortie
d'une arène, `array_put_arena` diffère cette normalisation. C'est un builtin
interne réservé aux tableaux qui restent dans l'arène courante. Le compilateur normalise les
tableaux écrits avant `scratch_leave`, donc un tableau extérieur ne garde pas
de pointeur scratch même s'il n'est pas la valeur retournée par l'arène.

### `yack/map`

```yack
new : unit -> 'v map
set : 'v map * string * 'v -> 'v map
remove : 'v map * string -> 'v map
keys : &'v map -> string array
has : borrow 'v map * borrow string -> bool
find_copy : borrow ''a map * borrow string -> ''a option
```

Clés `string` uniquement. `map_get` rend zéro si absent ; `map_has` pour
distinguer. `map_get` refuse les valeurs Affine ; `map_get_borrow` est le
builtin à utiliser. `keys` emprunte la map et rend une copie possédée des
clés : la map n'est pas consommée et reste utilisable (mutations comprises).
`has` et `find_copy` prennent une clé empruntée : le
builtin consomme une clé possédée, donc la fonction en copie une (deux pour
`find_copy`, qui teste puis lit). `find_copy` est réservé aux valeurs Copy et
rend `None` quand la clé est absente.

### `yack/bytes`

```yack
from_string : borrow string -> int8 array
to_string : int8 array -> string
to_string_range : borrow int8 array * offset * count -> string
header_end : borrow int8 array * start * limit -> int
try_make : int -> int8 array option
write_string : borrow int8 array * offset * limit * borrow string -> int
write_int : borrow int8 array * offset * limit * int -> int
set, set_unchecked : int8 array * int * int8 -> int8 array
copy, equal, compare, slice : ...
```

`to_string_range (values, offset, count)` copie `count` octets à partir de
l'indice `offset` ; la borne de fin est `offset + count`, pas une borne
absolue. Le buffer est emprunté, pas consommé.

`try_make (count)` est l'allocation fallible d'un buffer d'octets : elle
consomme `count` octets du budget de requête et rend `None` si le budget est
insuffisant. Le budget est fixé par `sys.mem_budget_set` et remis à `-1`
(illimité) par l'appelant ; le serveur HTTP le règle par requête avec
`Server.request_budget`.

`header_end`, `write_string` et `write_int` sont les primitives des
réponses HTTP et des buffers de processus ; `limit` est une borne absolue
dans le tableau. Ils rendent le prochain offset, ou `-1` si la valeur ne
tient pas. Les builtins `bytes_*` correspondants restent internes au
compilateur.

### `yack/string_builder`

```yack
type builder
create, with_capacity : int -> builder
length, capacity : borrow builder -> int
reset : builder -> builder
write_string : builder * borrow string -> builder
write_char : builder * int -> builder
write_int : builder * int -> builder
finish : builder -> string
```

Un builder garde un seul `int8 array` qui double de capacité et écrit dedans
avec `bytes.write_string`. Il remplace `s = s ^ chunk` dans une boucle :
`^` recopie toute la chaîne à chaque tour (O(n²) en temps, et O(n²) en mémoire
dans une arène, où les intermédiaires ne sont pas rendus avant `end`). Le
builder copie chaque octet une seule fois ; `finish` matérialise la chaîne en
une copie de la longueur logique. Le warning `W3104` propose ce remplacement.

### `yack/io`

```yack
read_file : borrow string -> string result
write_file : borrow string * string -> unit result
read_stdin : unit -> string result
print_raw, print, print_line : borrow string -> unit
print_lines : string list -> unit
eprint, eprint_line : borrow string -> unit
```

`read_file` et `write_file` empruntent le chemin : l'appelant peut le
réutiliser après l'appel. Les builtins sous-jacents exigent un chemin possédé,
donc le wrapper en copie un (court, libéré par le builtin). `write_file`
déplace en revanche `contents`, qui peut être aussi grand que le fichier.

`print_string` ajoute un saut de ligne ; `print_raw` utilise `print_span` et
écrit brut. C'est ce qu'il faut pour le TUI et les séquences ANSI.
`print_lines` écrit une ligne par élément, pour une liste de résultats déjà
calculée.

`read_stdin` lit **tout** stdin. Pour lire un flux par morceaux, passer par
`yack/file`.

### `yack/fs`

Opérations sur les chemins, sans handle ouvert :

```yack
datatype kind = File | Directory | Symlink | Other
type info = { size : int64, mtime_ms : int64, kind : kind }
exists : borrow string -> bool
stat : borrow string -> info result
mkdir : borrow string -> unit result
mkdir_all : borrow string -> unit result
remove : borrow string -> unit result
rename : borrow string * borrow string -> unit result
list_dir : borrow string -> string list result
append_file : borrow string * borrow string -> unit result
```

`exists` ne suit pas les liens symboliques, donc un lien cassé existe.
`mkdir_all` accepte `EEXIST` quand le chemin est déjà un répertoire. `stat`
suit les liens et rend la taille, la date de modification en millisecondes et
le type de l'entrée. `remove` essaie `unlink` puis `rmdir` : il enlève un
fichier, un lien ou un répertoire vide. `list_dir` lit `getdents64` et ne garde
pas de `DIR*` ouvert. Les échecs rendent `Error` avec l'opération et, quand
`errno` en donne un, son numéro.

### `yack/file`

Descripteurs en flux. `handle` est **Linear**, donc `close` est obligatoire sur
chaque chemin :

```yack
datatype mode = Read | Write | Append
datatype whence = Start | Current | End
type handle : Linear = { descriptor : int, owned : bool }
open : borrow string * mode -> handle result
stdin, stdout, stderr : unit -> handle
seek : borrow handle * int64 * whence -> int64 result
read_chunk : borrow handle * borrow int8 array -> int result
write_all : borrow handle * int8 array -> int result
write : borrow handle * borrow int8 array -> int result
sync : borrow handle -> unit result
close : handle -> unit result
```

`read_chunk` remplit un buffer fourni par l'appelant et rend le nombre d'octets
lus ; `0` signale la fin du fichier. `write_all` reprend sur `EINTR` et sur une
écriture partielle, `write` s'arrête au premier `write (2)`. Les handles
`stdin`/`stdout`/`stderr` ne possèdent pas le descripteur du processus :
`close` les accepte et ne ferme rien. Une lecture ou une écriture ne prend
qu'un `borrow handle`, l'offset avance côté noyau.

### `yack/process`

```yack
type output = { stdout : string, stderr : string, status : int }
datatype input = Inherit | Text of string | Fd of int
datatype destination = Capture | To_fd of int
type options = { input : input, output : destination, errors : destination }
shell_quote : borrow string -> string result
run : borrow string * string list -> output result
run_with : borrow string * string list * options -> output result
```

`run` et `run_with` passent par `/bin/sh -c` et `popen`/`pclose`. `stdout` est
lu en flux, `stderr` passe par un fichier temporaire créé en `0600` avec
`O_EXCL | O_CLOEXEC` sous `TMPDIR`, puis supprimé sur tous les chemins.
`shell_quote` entoure l'argument de quotes simples et échoue sur un octet NUL ;
`run` l'applique à chaque argument, donc un argument ne peut pas devenir du
shell. `run_with` choisit en plus l'entrée (héritée, texte ou descripteur) et
la destination de `stdout`/`stderr` (capturée ou descripteur existant). Un flux
envoyé par `To_fd` n'est pas capturé et sa chaîne est vide. Une commande de
plus de 131071 octets est refusée.

### `yack/net`

```yack
type connection : Linear = { descriptor : int }
resolve : borrow string -> string list result
connect : borrow string * int -> connection result
connect_timeout : borrow string * int * int -> connection result
connection_fd : borrow connection -> int
unsafe_into_fd : connection -> int
close : connection -> unit
```

`resolve` passe par `getaddrinfo` et rend les adresses sous forme de chaînes.
`connect` essaie chaque adresse et rend une connexion **Linear**, donc `close`
est obligatoire ; `connect_timeout` rend `errno 110` quand le délai expire.
`connection_fd` lit le descripteur sans fermer, `unsafe_into_fd` en transfère
la propriété à l'appelant, qui doit le fermer ; il sert à `net/Net` pour
envelopper la connexion dans son propre type Linear. Le module ne fait que du
TCP. Il ne définit plus `net.list_reverse` : `yack/net` importe `yack/list` et
appelle `list.reverse`.

### `net/Net`

```yack
type listener : Linear = { fd : int }
type stream : Linear = { fd : int }
type poller : Linear = { fd : int }
listen : int -> listener result
listen_shared : int -> listener result
connect : borrow string * int -> stream result
connect_loopback : int -> stream result
accept : borrow listener -> stream result
local_port : borrow listener -> int
listener_fd : borrow listener -> int
stream_fd : borrow stream -> int
close_listener : listener -> unit
close : stream -> unit
poller_create : unit -> poller result
poller_close : poller -> unit
watch_read : borrow poller * borrow stream -> unit result
unwatch : borrow poller * borrow stream -> unit result
wait : borrow poller * int32 array * int32 array * int * int -> int result
```

`listener`, `stream` et `poller` sont **Linear** : `close_listener`, `close`
et `poller_close` sont obligatoires sur chaque chemin. `listener_fd` et
`stream_fd` rendent un descripteur emprunté : ne pas le fermer, ne pas le
garder au-delà de la vie de la valeur. `wait` valide `maxevents` (positif et
au plus la longueur des deux tableaux) avant l'appel ; `EINTR` rend `Ok 0`
(aucun événement), jamais `Error`.

### `yack/time`

```yack
monotonic_ms : unit -> int64
now_ms : unit -> int64
sleep_ms : int -> unit
format_utc : int64 -> string
```

`monotonic_ms` sert aux durées, `now_ms` lit `CLOCK_REALTIME` en millisecondes
depuis l'époque Unix. `sleep_ms` ne dort pas pour une valeur nulle ou négative.
`format_utc` est du calcul pur en Yack et rend une date ISO 8601 avec
millisecondes, en UTC seulement.

### `yack/random`

```yack
bytes : int -> int8 array result
token_hex : int -> string result
int_below : int -> int result
```

Les octets viennent de `getrandom` et le wrapper vérifie la lecture. `token_hex`
rend `2 * n` caractères hexadécimaux, pour un nom de fichier temporaire ou un
identifiant de session. `int_below` rejette les tirages hors de la plage pour
rester uniforme.

### `yack/sort`

```yack
sort_int : int array -> int array
sort_int_list : int list -> int list
insert_string : string list * string -> string list
sort_string_list : string list -> string list
sort_by : 'a list * ((&'a, &'a) -> int) -> 'a list
sort_int_by : int list * ((int, int) -> int) -> int list
binary_search_int : int array * int -> int option * int array
```

`sort_string_list` trie une liste par ordre des octets (`string.compare`). Le
tri d'un **tableau** de chaînes exige encore `array_swap` pour déplacer un
élément Affine ; voir §4.4.

`sort_by` trie une liste selon un comparateur : `cmp (a, b)` rend un entier
négatif si `a` vient avant `b`, positif s'il vient après, `0` s'ils sont égaux.
Le comparateur reçoit deux **emprunts** et ne consomme rien, ce qui permet de
trier des éléments Affine (`string`, records). Comme pour `borrow_map` et
`borrow_map_int`, un `&int` ne se relit pas comme `int` : pour une `int list`,
utiliser `sort_int_by`, dont le comparateur reçoit les entiers par valeur. Les
deux tris sont des fusions de bas en haut, stables, en O(n log n) et à pile
constante. Un tuple emprunté ne s'indexe pas avec `.0` : le lire par motif.

```yack
val desc = values |> sort.sort_int_by ((a, b) => int.compare (b, a))
val names = sort.sort_by (names, (a, b) => string.compare (a, b))

fun count_of (p : &(int * int)) : int = case p of (_, n) => n
val byCount = sort.sort_by (pairs, (a, b) => int.compare (count_of (b), count_of (a)))
```

## 8. CLI, ANSI et mini-TUI

Le paquet fournit de quoi écrire un CLI sans dépendance :

| Module | Rôle |
|---|---|
| `yack/args` | parsing pur de `string list` : flags, options, positionnels, `--`, `--name=value`, aide |
| `yack/cli` | aide globale, erreurs, versions, codes de sortie conventionnels |
| `yack/ansi` | couleurs, styles, curseur, écran alterné, effacement |
| `yack/term` | largeur/hauteur via `COLUMNS`/`LINES`, helpers d'écran |
| `yack/tui` | rendu de boîtes, menus, barres de progression, spinner |
| `yack/os` | `args`, `env`, `getenv`, `cwd`, `exit` |
| `yack/io` | `read_file`, `write_file`, `print`, `eprint`, `eprint_line` |

### 8.1 Arguments

`yack/args` ne dépend pas du processus : `parse` prend une `string list`.

Mini-tuto pas à pas : [`docs/args-tutorial.md`](args-tutorial.md).

```yack
import yack/args
import yack/os

fun specs () : args.spec list =
    [
        args.Flag (("verbose", Some ("v"), "verbose output")),
        args.Opt (("output", Some ("o"), "output file", None)),
        args.Positional (("file", "input file", true))
    ]

fun main () =
    let val argv = os.command_args ()
        val parsed = args.parse (argv, specs ())
    in
        case parsed of
            Error (message) => cli.print_error (message)
          | Ok (value) =>
                let val pair = args.take_flag (value, "verbose")
                    val verbose = pair.0
                    val rest = pair.1
                in ...
                end
    end
```

Les accesseurs `take_*` rendent `(valeur, parsed restant)` :

- `take_flag : parsed * string -> bool * parsed`
- `take_option : parsed * string -> string option * parsed`
- `take_option_or : parsed * string * string -> string * parsed`
- `positionals : &parsed -> string list` (copie la liste, ne consomme pas)
- `take_positionals : parsed -> string list` (consomme le `parsed`, sans copie)

Les lecteurs empruntent le `parsed` et peuvent donc être appelés plusieurs
fois sur la même valeur ; seule la valeur trouvée est copiée :

- `has_flag : &parsed * &string -> bool`
- `get_option : &parsed * &string -> string option`
- `get_option_or : &parsed * &string * string -> string`

```yack
val verbose = args.has_flag (&parsed, &"verbose")
val output = args.get_option_or (&parsed, &"output", "stdout")
```

Les listes sont Affine : `take_*` reste le chemin sans copie quand on veut
extraire plusieurs champs à la suite. Le style `pair.0` / `pair.1` est
explicite et compatible avec le vérificateur actuel.

Syntaxe reconnue : `--long`, `--long=value`, `--long value`, `-s`,
`-s value`, `-s=value`, `-abc`, `--`, puis les positionnels. Un cluster
`-abc` est accepté quand chaque lettre est l'alias court d'un `Flag` : c'est
ce qui rend `ls -al` littéral. Un alias d'`Opt` dans un cluster reste une
erreur (donner la valeur séparément). `--help` et `--version` désactivent la
validation des positionnels requis, pour que l'aide fonctionne sans argument.

### 8.2 Sortie standard, erreurs et code de sortie

- `print_string` écrit sur stdout **avec** un saut de ligne (le runtime utilise
  `%.*s\n`).
- `yack/io.print_raw` (alias `print`) écrit sans saut de ligne via
  `print_span` ; `yack/io.print_line` ajoute exactement un `\n`. Utiliser
  `print_raw` pour un TUI, du JSON compact ou des séquences ANSI.
- `yack/io.eprint` / `eprint_line` écrivent sur `/dev/stderr` (Unix). Ce n'est
  pas un builtin : le module ouvre `/dev/stderr`, écrit, referme.
- `os.exit : int -> unit` est un builtin (`exit(3)`), donc `os.exit_ok`,
  `os.exit_usage` et `os.exit_failure` sont disponibles.
- `yack/cli.print_error` ajoute le préfixe `error:` et écrit sur stderr.
- `yack/cli.print_help`, `print_global_help`, `print_version` écrivent sur
  stdout.

Exemple de code de sortie :

```yack
case args.parse (os.command_args (), specs ()) of
    Error (message) =>
        let val _ = cli.print_error (message)
        in os.exit_usage ()
        end
  | Ok (value) => ...
```

### 8.3 ANSI

`yack/ansi` rend des chaînes, jamais des effets de bord :

```yack
print_string (ansi.fg_green () ^ "ok" ^ ansi.reset () ^ "\n");
print_string (ansi.bold () ^ "title" ^ ansi.reset () ^ "\n");
print_string (ansi.cursor_to (3, 1) ^ "ligne 3");
```

Disponible : `bold`, `dim`, `italic`, `underline`, `reverse`, couleurs 8/16,
`color256`, `rgb`, `clear_screen`, `clear_line`, `home`, `cursor_to`,
`cursor_up/down/left/right`, `hide/show_cursor`, `alternate_screen`,
`save/restore_cursor`.

### 8.4 Mini-TUI

`yack/tui` construit un écran texte :

```yack
print_string (tui.box ("cli-demo", body, 60) ^ "\n");
print_string (tui.progress (2, 5, 24) ^ "\n");
print_string (tui.menu (items, selected, 24));
```

- `box (title, body, width)` : cadre UTF-8, lignes paddées ;
- `menu (items, selected, width)` : marqueur `>`, inversion ANSI sur la ligne
  sélectionnée ;
- `progress (current, total, width)` : barre `█/░` et pourcentage ;
- `spinner (frame)` : frames Braille ;
- `status_bar (text, width)` ;
- `render (screen)` : efface l'écran, imprime le rendu ;
- `menu_step (key, selected, count)` : `j`/`down`, `k`/`up`, borné.

Ce n'est pas encore une boucle interactive : il manque `io.read_line` et le
mode raw (`termios`). On peut déjà rendre un écran, un menu, une barre de
progression et un spinner, et lire une ligne avec `io.read_stdin` quand
l'entrée est un pipe/fichier.

Important : `string_of_char` est **octet** (0 à 255). Pour les caractères UTF-8
de cadre (`─`, `│`, `┌`, …), utiliser des littéraux de chaîne, pas
`string_of_char 9472`. `tui` le fait déjà.

### 8.5 os.args sans primitive dédiée

`os.args ()` lit `/proc/self/cmdline` et découpe sur NUL. `io.read_file` a été
modifié pour lire en chunks : les fichiers non seekables (`/proc`, pipes)
retournent leur contenu même si `ftell` rend 0.

```yack
fun main () =
    print_int (os.argc ());
    print_string (string.join (os.command_args (), " "))
```

`os.env` / `os.getenv` lisent `/proc/self/environ`. C'est Linux-only pour
l'instant ; macOS/BSD demanderont des primitives ou un autre chemin.

### 8.6 Démo

[`examples/cli`](../examples/cli/) contient quatre programmes complets,
décrits pas à pas dans [`site/cli.html`](../site/cli.html) :

```sh
cd examples/cli
../../yack build src/ls.yack ls
../../yack build src/wc.yack wc
../../yack build src/cat.yack cat
../../yack build src/main.yack cli

./ls -al README.md src/ls.yack
./wc src/*.yack
./cat README.md
./cli -v -o out.txt a.yack b.yack
./cli --nope        # code 2
```

`ls` combine `-a` et `-l` en cluster, trie les noms, lit les tailles par
`io.read_file` et sort en 1 sur un chemin illisible. Sans `readdir`/`stat`
(§11), il liste les chemins nommés et ne voit ni mode, ni propriétaire, ni
date. `make test-cli` construit et vérifie les quatre programmes.

## 9. JSON, dynamic et génération de décodeurs

### 9.1 Ce que fait Gleam

Gleam sépare deux paquets :

- `gleam/json` : type opaque `Json`, builders (`object`, `array`, `string`,
  `int`, `float`, `bool`, `null`), `to_string`, et
  `parse(from:, using: decoder)` ;
- `gleam/dynamic` + `gleam/dynamic/decode` : type `Dynamic`, type opaque
  `Decoder(t)`, et les combinateurs `field`, `optional_field`, `list`,
  `optional`, `at`, `one_of`, `recursive`, `map`, `then`, `success`, `run`.

Un décodeur Gleam est une **fonction** `Dynamic -> #(t, List(Error))`. Le
langage server génère automatiquement un décodeur pour un type personnalisé
(code action « generate dynamic decoder »). C'est l'équivalent Gleam des tags
de struct de Go.

Exemple Gleam :

```gleam
let cat_decoder = {
  use name <- decode.field("name", decode.string)
  use lives <- decode.field("lives", decode.int)
  use nicknames <- decode.field("nicknames", decode.list(decode.string))
  decode.success(Cat(name:, lives:, nicknames:))
}
json.parse(from: json_string, using: cat_decoder)
```

### 9.2 Adaptation Yack

Yack n'a ni `use`, ni closure capturante, ni `Decoder(t)` fonction. Le plan
reprend la **séparation en deux couches** et remplace les fonctions par des
valeurs.

#### `yack/json` : arbre, syntaxe et curseur

```yack
datatype value =
    Null
  | Bool of bool
  | Number of string
  | String of string
  | Array of value list
  | Object of (string * value) list

parse : &string -> value result
to_string : value -> string

object : (string * value) list -> value
array : value list -> value
list : ('a list, !'a -> value) -> value
string : string -> value
int : int -> value
int64 : int64 -> value
float : float -> value
number : string -> value
bool : bool -> value
null : unit -> value
nullable : ('a option, !'a -> value) -> value
entry : string * value -> string * value
```

`Number` conserve le **lexème** (`"42"`, `"-1.5e3"`) : le document rendu ne
perd ni précision ni notation. `as_float` accepte un entier JSON comme un
littéral décimal ou exponentiel. Il vérifie d'abord la grammaire JSON, puis
convertit avec `string_to_float` (donc `strtod`, arrondi correct), rejette
les restes non consommés, les espaces de tête, `inf`, `nan` et un
débordement (`1e999`) ; un sous-flux donne `0.0`. `float` utilise
`float_to_string`, dont le texte se relit à l'identique ; une valeur non
finie (`inf`, `nan`) est rendue `null`, comme `JSON.stringify`.

Aides typées :

```yack
as_null, as_bool, as_int, as_float, as_string, as_array, as_object
field, required, find_field
field_int, field_string, field_bool, field_array, field_object
```

Lecteurs typés empruntés — la même liste de champs reste utilisable après
chaque lecture, sans `clone` :

```yack
get_int, get_float, get_bool, get_string :
    (&((string, value) list), &string) -> t option
```

`get_int` accepte et refuse exactement les lexèmes de `as_int` (`7` oui,
`1.5` et `1e3` non) ; `get_float` suit `as_float` et accepte donc un entier
JSON. Un champ absent ou d'un autre type donne `None`, le premier doublon
gagne, et `get_string` ne copie que la chaîne rendue. Pour décoder tout un
objet, `take_*` dans l'ordre source reste le plus rapide.

```yack
val a = json.get_int (&fields, &"id")
val b = json.get_int (&fields, &"id")   (* la même valeur, relue *)
val c = json.get_string (&fields, &"name")
```

### 9.2.1 Curseur de champs `take_*`

Une liste est Affine : `field_*` consomme l'objet, donc un seul champ par
objet. Le curseur rend le reste et permet de décoder plusieurs champs :

```yack
take : ((string, value) list, &string) -> (value option * (string, value) list)
take_int, take_float, take_bool, take_string :
    ((string, value) list, &string) -> (t * (string, value) list) result
take_option : ((string, value) list, &string, !value -> 'a result)
              -> ('a option * (string, value) list) result
take_list   : ((string, value) list, &string, !value -> 'a result)
              -> ('a list * (string, value) list) result
take_object : ((string, value) list, &string, !value -> 'a result)
              -> ('a * (string, value) list) result
```

```yack
fun user_from_json (value : json.value) : user result =
    case json.as_object (value) of
        Error (message) => Error (message)
      | Ok (fields) =>
            case json.take_string (fields, &"name") of
                Error (message) => Error (message)
              | Ok (name, afterName) =>
                    case json.take_int (afterName, &"age") of
                        Error (message) => Error (message)
                      | Ok (age, rest) =>
                            let val ignored = json.discard_fields (rest)
                            in Ok ({ name = name, age = age })
                            end
```

Le premier doublon gagne ; les clés inconnues et les doublons restent dans
le reste, dans l'ordre, jusqu'à `json.discard_fields (rest)`. Le reste est
libéré par le `take_*` lui-même quand il rend `Error`, donc l'appelant ne
libère que le message.

Les erreurs portent un chemin :

```text
missing field `age`
age: expected int, found string
user.zip: expected string, found null
items[2]: expected int, found string
items[2].name: expected string, found null
```

`take_option` rend `None` si le champ est absent **ou** vaut `null`.
`take_list` préfixe l'index, `take_object` préfixe la clé des erreurs d'un
décodeur imbriqué.

### 9.2.2 Aides de décodage

```yack
decode_list   : (value, !value -> 'a result) -> 'a list result
decode_option : (value, !value -> 'a result) -> 'a option result
decode        : (&string, !value -> 'a result) -> 'a result
```

`decode (text, f)` enchaîne `parse` puis `f`. `decode_list` rend
`[i]: …` pour un élément fautif et libère le suffixe dès la première
erreur. Toutes ces fonctions prennent une fonction **nommée** ou `x => …`
sans capture : une fonction Yack ne porte pas d'environnement.

Les combinateurs d'ordre supérieur restent disponibles pour les cas
particuliers :

```yack
array_map, array_filter_map, array_foldl, array_decode
object_map, object_map_values, object_decode_values
field_decode
```

`array_foldl` prend un callback à deux arguments `(accumulateur, valeur)` et
`object_map` un callback `(clé, valeur)`, comme `list.foldl`.

### 9.2.3 Ce qui est abandonné

Le curseur `reader` et `yack/dynamic` des versions précédentes de ce
document ne sont pas réalisés : `take_*` les remplace sans datatype
décodeur à maintenir. `alpage/Decode` est supprimé ; ses appels deviennent
`json.parse`, `json.decode_list` ou les `take_*`.

La génération automatique des fonctions `t_to_json` / `t_from_json` n'est
plus une commande `yack json derive` : c'est une action LSP (voir
`docs/design/plan-json-codecs.md`, section 2), qui écrit le code dans le
fichier pour qu'il reste lisible et modifiable. Depuis les extensions de
langage, `[@@deriving json]` produit le même codec sans passer par l'éditeur
(voir `docs/extensions.md`, section `deriving`). Le fichier doit importer
`yack/json`.

#### `yack/json_fast` : lecture zéro-copie

`yack/json` construit un arbre. Sur un gros document, cet arbre coûte plus
cher que l'analyse : sur 5,4 Mo (50 000 objets), `json.parse` + `take_*`
prend environ 51 ms et 100 Mo, contre 13 ms et 30 Mo pour le même décodage
avec `json_fast`. Le module s'appuie sur yyjson (vendorisé, MIT, dans
`lib/yack/vendor/yyjson`).

```yack
type user = { id : int, name : string, active : bool }

fun user_of (document : borrow json_fast.doc, node : json_fast.node) : user result =
    let val id = json_fast.int_field (document, node, borrow "id")?
        val name = json_fast.string_field (document, node, borrow "name")?
        val active = json_fast.bool_field (document, node, borrow "active")?
    in
        Ok ({ id = id, name = name, active = active })
    end
```

Contrat :

- `parse (buffer, length)` consomme le `int8 array` et le prête à yyjson :
  l'entrée n'est pas copiée ;
- `doc` est `Linear` : `close` est obligatoire et libère le DOM et le
  buffer ;
- tout accès exige `borrow document` ; un nœud gardé après `close`, ou
  utilisé avec un autre document, arrête le programme ;
- les itérateurs (`array_iter`, `object_iter`) sont `Linear` et rendent des
  nœuds ; `object_next` rend une entrée `{ key, value }` ;
- pas d'accès par indice : `yyjson_arr_get` est linéaire en l'indice sur un
  document parsé. Itérez avec `array_iter`.

`as_int` ne rend un `int` que si la valeur tient dans 32 bits signés ;
`as_int64` couvre le reste. `as_number_text` rend le texte canonique du
nombre, pas le lexème d'origine. Les fichiers C ne sont compilés et liés que
si le programme appelle la frontière ; l'objet est mis en cache dans
`$XDG_CACHE_HOME/yack` (ou `$HOME/.cache/yack`).

Le `int8 array` passé à `parse` est alloué dans la région courante (ou la
destination quand la valeur s'échappe), donc le bloc `arena` d'une requête le
récupère au release : le serveur du bench `http_json` reste à 2,7 Mo de RSS
(`test/stack/bytes_from_string_loop`, 1e6 itérations). Le DOM C est libéré
par `close` sur tous les chemins (`test/alloc`, ASan).

### 9.3 JSON pour le LSP

Le LSP est le premier consommateur réel. Il impose :

- objets et tableaux imbriqués ;
- chaînes avec `\"`, `\\`, `\/`, `\n`, `\r`, `\t`, `\b`, `\f` ;
- échappements `\uXXXX` (l'implémentation actuelle gère le BMP, pas les paires de surrogates) ;
- entiers (`id`, `line`, `character`, `Content-Length`) ;
- `null` ;
- union `id : int | string` (JSON-RPC) ;
- messages volumineux, donc un parseur linéaire et sans allocation inutile ;
- erreurs localisées (position) pour diagnostiquer un message malformé.

`yack/json` couvre ces points, y compris les flottants (`as_float`, `float`),
sauf les paires de surrogates. `Number` en texte permet de garder
`Content-Length` et les entiers LSP sans conversion flottante.

## 10. Paquet LSP

> **Note (0.2).** Le compilateur embarque un LSP natif en SML (`yack lsp`,
> voir `docs/lsp.md`). Cette section décrit un futur LSP auto-hébergé écrit en
> Yack, avec `yack/lsp/rpc` et `yack/jsonderive`. Les deux peuvent coexister,
> et le serveur natif reste la référence pour les diagnostics et les types.

```text
yack/lsp/rpc     lecture/écriture des trames JSON-RPC
yack/lsp/types   Position, Range, Diagnostic, TextEdit, messages
yack/lsp/server  boucle principale et dispatch
yack/lsp/capabilities
```

### 10.1 Framing JSON-RPC

```text
Content-Length: 123\r\n
\r\n
{...}
```

Le module `yack/lsp/rpc` doit :

- lire les en-têtes ligne par ligne ;
- parser `Content-Length` (insensible à la casse) ;
- lire exactement N octets ;
- écrire `Content-Length` + corps sur stdout ;
- ignorer les en-têtes inconnus ;
- gérer `\r\n` et `\n`.

Il manque encore `io.read_line`, `io.read_exact` et `io.flush`. `yack/file`
fournit déjà `stdout` et `read_chunk`, donc un serveur interactif est
possible, mais la couche `io` ligne à ligne reste à écrire.

### 10.2 Types et décodeurs

Les messages LSP sont des records avec beaucoup de champs. C'est le cas
d'usage idéal de `yack json derive` :

```yack
type position = { line : int, character : int }
type range = { start : position, end : position }

(* généré *)
fun position_from_json (value : json.value) : position result
fun range_from_json (value : json.value) : range result
```

Pour les unions (`id : int | string`, `params` polymorphe), le générateur émet
un `one_of` ou un `dynamic` laissé à l'utilisateur.

### 10.3 Boucle serveur

Le serveur LSP reste mono-thread : une boucle récursive terminale lit une
trame, dispatche, écrit la réponse, recommence. `sys.thread_spawn` existe pour
les services qui veulent plusieurs threads explicites. Les notifications (`textDocument/didOpen`, …) ne
produisent pas de réponse. Les requêtes produisent une réponse avec le même
`id`.

Les handlers sont des fonctions de module, pas des valeurs : le dispatch est un
`case` sur `method` qui appelle la fonction correspondante.

## 11. Ce qui manque encore

Classé par impact sur la stdlib.

### Pour le LSP et le terminal

- `io.read_line` et `io.read_exact` : `yack/file.read_chunk` couvre le
  streaming, mais `yack/io` n'a pas encore de lecture ligne à ligne ;
- `io.is_tty` et la taille du terminal (`ioctl TIOCGWINSZ`) ;
- mode raw / `termios`, `io.read_key`, `io.read_line` non bloquant ;
- décodage complet des paires de surrogates `\uD800\uDC00` ;
- `string_of_codepoint` et UTF-8, car `string_of_char` est un octet.

### Pour les collections

- `array_swap : 'a array * int * int -> unit`, qui bloque le tri d'un tableau
  de chaînes ;
- `map_values`, `map_entries` (itération) ;
- une map générique (hash/eq de clé).

### Pour les types et l'ergonomie

- ✅ durées de vie non lexicales (emprunt nommé qui meurt au dernier usage) ;
- `clone`/`copy` explicite pour les types Affine ;
- `pub`/privé pour cacher `internal_*` ;
- alias de types (`type byte = int8`) ;
- `string_builder` pour la concaténation amortie ;
- fermetures capturantes (`E0511`) ;
- interfaces / type classes ;
- attributs (`@json`, `@derive`) ou macro pour `yack json derive`.

### Pour crypto/compress

- ✅ opérateurs bitwise `land`, `lor`, `lxor`, `lsl`, `lsr`, `asr` (voir
  `docs/core-v0.md`) : `yack/crypto` n'a besoin de rien d'autre ;
- ✅ comparaison à temps constant (`string.eq_constant_time`,
  `crypto.hmac_sha256_verify`, `openssl.hmac_sha256_verify`) : aucun saut sur
  le contenu, seule la longueur (publique) décide du coût ;
- `compress` attend encore les accès bitwise aux flux d'octets.

### Pour os/time

- `chdir` ;
- `argv`/`env` natifs (aujourd'hui `yack/os` passe par `/proc` sur Linux) ;
- fuseaux horaires et formats de date locaux, `format_utc` ne rend que l'UTC.

## 12. Conventions

- Module : minuscules, nom singulier (`yack/string`, `yack/list`).
- Fichier : `src/<module>.yack`, sous-dossiers pour les familles
  (`encoding/hex`).
- Fonction : `snake_case`.
- Sujet toujours premier : la collection (`list`, `array`, `map`, …) ou la
  valeur travaillée vient avant le callback, l'aiguille ou l'accumulateur
  initial (convention Gleam) — `list.map (values, f)`,
  `list.foldl (values, init, f)`, `sort.insert_int (values, value)`.
- Prédicat : `is_*`.
- Conversion : `to_*`, `from_*`, `as_*`.
- Constructeur : `make_*` ou nom court (`json.object`).
- Variante sans repli : suffixe `_unchecked`. Les bornes sont toujours
  vérifiées : un index hors bornes arrête le programme
  (`index N out of bounds (length L)`), avec ou sans suffixe. Pour les
  arrays, seul `array_push_unchecked` diffère encore : il ne fait pas
  grandir le tableau et s'arrête s'il est plein.
- Variante avec offset : suffixe `_from`.
- Variante avec défaut : suffixe `_or`.
- Helper interne : préfixe `internal_`.
- Type : minuscules ; constructeur : UpperCamel.
- Erreur : `string result` aujourd'hui ; `error` structuré plus tard.
- Lecture : `borrow` ; retour possédé ; collection Affine threadée.
- Sujet en premier (convention Gleam) : la valeur travaillée est le premier
  paramètre ; séparateur, callback, option ou clé de recherche viennent après
  (`string.join (values, separator)`, `string.split (text, separator)`,
  `string.split_on (text, separator)`, `fmt.join (values, separator)`,
  `args.parse (argv, specs)`, `cli.parse (argv, specs)`,
  `ansi.style (text, codes)`, `args.find_flag (flags, name)`,
  `os.getenv_from (entries, name)`). Le pipe `x |> f (arg)` abaisse alors en
  `f (x, arg)`, comme documenté dans `docs/core-v0.md`.
- Aucun état global, aucun buffer caché, aucune allocation non documentée.
- Toute fonction qui consomme une valeur le dit dans son nom ou sa doc.

## 13. Migration depuis la prelude

Phase 0 (état actuel) :

- `lib/yack` existe et compile ;
- la prelude reste inchangée ;
- `examples/stdlib` montre l'usage ;
- les helpers de la prelude restent pour compatibilité.

Phase 1 :

- déprécier `list_length`, `list_tail`, `list_head`, `option_is_some`,
  `result_is_ok` au profit de `yack/list`, `yack/option`, `yack/result` ;
- mettre à jour les exemples et tests ;
- ajouter un avertissement de dépréciation dans `yack check`.

Phase 2 :

- `yack` devient un alias réservé résolu vers `lib/yack` sans dépendance
  déclarée ;
- la prelude ne garde que les types du noyau et les builtins ;
- `yack/core` peut être auto-importé si l'on veut sortir aussi les datatypes.

## 14. Tests

- `test/stdlib/` : un paquet par module, `main` qui imprime un résultat
  stable ;
- `yack check` sur chaque module et sur `examples/stdlib` ;
- tests de round-trip JSON : `parse (to_string value) = value` (quand `value`
  est comparable) ;
- tests d'échappements : `"`, `\`, `\n`, `\r`, `\t`, `\b`, `\f`, `\u00E9` ;
- tests d'erreurs : objet non terminé, virgule finale, champ manquant, type
  incorrect, `Content-Length` invalide ;
- ASan (`make test-asan`) et stack mode (`make test-stack`) sur les modules
  collection ;
- `examples/cli` : `--help`, option courte/longue, positionnels, `--`, code de
  sortie 2 sur erreur ;
- un test LSP de framing avec un flux `Content-Length` synthétique.

Pas de framework de test pour l'instant : `yack/test` n'existe pas encore. Les
tests de la stdlib sont des programmes qui impriment un résultat stable, et
`test/run.sh` compare cette sortie.

## 15. Roadmap

| Phase | Contenu | Dépendances |
|---|---|---|
| 0 | `bool`, `int`, `char`, `string`, `list`, `option`, `result`, `math`, `float`, `fmt`, `path` | aucune |
| 1 | `array`, `map`, `bytes`, `sort`, `io`, `json` | threading, primitives IO |
| 2 | `dynamic`, `json derive`, `lsp/rpc` | génération de code, `io.read_line` |
| 3 | `os`, `time`, `random`, `fs`, `file`, `process`, `log`, `test`, `flags` | syscalls ; `os`, `time`, `random`, `fs`, `file` et `process` sont livrés |
| 3bis | `ansi`, `args`, `cli`, `term`, `tui` | déjà en place ; TUI interactif = `io.read_line`/termios |
| 4 | `encoding/hex`, `base64`, `csv`, `toml`, `utf8` | pur |
| 5 | `net`, `http`, `server`, `url` | syscalls réseau ; `yack/net` est livré, `lib/net` fournit epoll |
| 6 | `crypto`, `compress`, `archive`, `image` | bitwise, RNG, IO |
| 7 | `regexp`, `template`, `db` | closures/interfaces |

## 16. Décisions ouvertes

1. **Datatypes dans la prelude ou dans `yack/core` ?** Recommandation : noyau.
2. **`yack` implicite ou dépendance déclarée ?** Recommandation : alias réservé.
3. **`decoder` datatype fermé ou génération systématique ?** Recommandation :
   les deux ; datatype pour les primitives, génération pour les records.
4. **Tags JSON dans la syntaxe ou sidecar ?** Recommandation : attributs
   `@json(...)` quand le parser les supportera ; sidecar en attendant.
5. **Erreurs JSON : `string` ou type structuré ?** Recommandation : type
   `json.error` avec position, kind et chemin, dès que les datatypes suffisent.
6. **NLL ou `clone` explicite ?** Tranché : NLL local est livré (emprunt
   nommé jusqu'au dernier usage). `clone`/`copy` explicite reste utile pour les
   cas conservateurs et les agrégats copiés volontairement.

## 17. Références

- Gleam `gleam/json` : builders, `parse(from:, using:)`, `to_string`.
- Gleam `gleam/dynamic/decode` : `Dynamic`, `Decoder(t)`, `field`,
  `optional_field`, `list`, `optional`, `at`, `one_of`, `recursive`, `run`,
  génération de décodeurs par le language server.
- Go `encoding/json` : `Marshal`/`Unmarshal`, tags de struct, `MarshalJSON`
  custom.

`docs/sys-plan.md` décrit le plan des fonctions système (`time`, `random`,
`fs`, `os`, `process`, `file`, `net`), toutes bâties sur un `extern` réservé à
la stdlib.
