# SQLite

`yack/sqlite` est un module de la stdlib : ses `extern` portent
`from "sqlite3"`. Le build ajoute `-lsqlite3` quand l'un de ces symboles est
réellement appelé (règle par défaut d'un nom logique sans section
`[native.sqlite3]`). Il n'y a plus de builtin SQLite dans le compilateur.

`lib/sql` est un package optionnel au-dessus de ce module : `sql/Sql` fournit
les alias de types et `sql/Pool` le pool 1 writer / N readers.

## Types

```yack
datatype Sqlite.value =
    Null
  | Int of int
  | Text of string

type Sqlite.row = (string, Sqlite.value) list
```

`sql/Sql` alias `Sql.value`, `Sql.row` et `Sql.result` (= `Sqlite.row list`)
sur ces types ; les constructeurs restent `Sqlite.Null`, `Sqlite.Int` et
`Sqlite.Text` (un alias de type ne réexporte pas les constructeurs).

Les flottants et les blobs passent par `Text`, pour ne pas dépendre d'un format
binaire.

## API SQLite

```yack
open         : string -> db result
close        : db -> unit
exec         : &db * string -> unit result
changes      : &db -> int
prepare      : &db * string -> statement result
step         : &statement -> int
finalize     : statement -> unit
query        : &db * string -> (row list) result
query_handle : int64 * string -> (row list) result
handle       : &db -> int64
```

`db` et `statement` sont **Linear**. Une connexion se termine par `close`,
une requête préparée par `finalize`, une fois et une seule sur chaque chemin :

- fermer deux fois, ou utiliser `db` après `close`, est rejeté (E0402) :
  libsqlite lirait de la mémoire libérée ;
- oublier `close` ou `finalize` sur un chemin est rejeté (E0403).

Les opérations qui ne ferment pas empruntent la connexion : `exec (&db, ...)`.
Un statement préparé par `prepare` garde lui aussi un emprunt de la base dans
son champ `owner` : `close (db)` est refusé (E0501) tant qu'il n'est pas
finalisé. Le statement rendu par `query_handle` n'a pas de base à emprunter
(`None` dans son champ `owner`) ; ce chemin brut reste non vérifié, comme ci-dessous.

### Handles bruts (non vérifiés)

```yack
handle       : &db -> int64
query_handle : int64 * string -> (row list) result
```

`sys.thread_spawn` ne transporte qu'un `int64`. Pour prêter une connexion à
un thread, on passe son handle brut, et le worker fait ses requêtes avec
`query_handle`. Ce chemin n'est **pas vérifié** : rien ne lie le handle au
`db` d'origine. Le propriétaire garde le `db` ouvert jusqu'au `thread_join`
du worker, et un seul thread utilise la connexion à la fois. Le worker ne
peut pas fermer la connexion : aucune fonction ne ferme un handle brut, et
aucune ne refait un `db` à partir d'un `int64`.

Les fonctions `open_raw`, `close_raw`, `exec_raw`, `prepare_raw`, `step_raw`,
`finalize_raw`, `column_*_raw`, `changes_raw` et `errmsg_raw` sont les
wrappers FFI immédiats ; elles prennent des handles `int64` et rendent les
codes/brutes de sqlite. Elles sont utiles pour un code bas niveau, mais ne
vérifient pas les durées de vie.

## Pool 1 writer / N readers

`sql/Pool` ajoute un pool SQLite :

```yack
open           : string * int -> pool result
close          : pool -> unit
reader_count   : &pool -> int
acquire_reader : pool -> reader option * pool
release_reader : pool * reader -> pool
reader_handle  : &reader -> int64
query_reader   : pool * string -> Sql.result result * pool
query_writer   : pool * string -> Sql.result result * pool
exec_writer    : pool * string -> unit result * pool
```

`pool` et `reader` sont Linear. `acquire_reader` sort une connexion du pool
(tour à tour) dans un `reader`, ou rend `None` si tous les readers sont
dehors ; `release_reader` la remet au bout de la file. Tant qu'un `reader`
est dehors, personne d'autre ne l'obtient : chaque thread a sa connexion.
`close` ferme le writer et les readers présents, donc les readers sortis
doivent être rendus avant. `query_reader` prend un reader et le rend, ou
interroge le writer si aucun reader n'est libre. `reader_handle` donne le
handle brut d'un reader pour `sys.thread_spawn` (non vérifié, voir plus
haut) : on ne rend le reader qu'après le `thread_join`.

`open (path, 10)` ouvre un writer et 10 readers sur le même fichier. Le writer
active WAL, `busy_timeout` et `synchronous=normal` ; les readers sont ouverts
en `query_only` avec un `busy_timeout`.

Le pool garde **un seul writer**, parce que SQLite ne sait pas écrire en
parallèle sur une base classique. Les readers peuvent lire en parallèle avec
WAL.

`bench/sqlite_pool/main.yack` montre 10 threads lecteurs utilisant chacun une
connexion du pool, avec le writer dans le thread principal. Chaque reader est
tenu par un appel récursif pendant que son thread tourne, puis rendu après
`thread_join`.

## Exemple

```yack
import yack/sqlite as Sqlite

fun main () =
    case Sqlite.open (":memory:") of
        Error message => print_string (message)
      | Ok db =>
            let val _ = Sqlite.exec (&db, "create table t(id integer, name text);")
                val _ = Sqlite.exec (&db, "insert into t values (1, 'alice');")
                val _ = Sqlite.exec (&db, "insert into t values (2, 'bob');")
                val result = Sqlite.query (&db, "select id, name from t order by id;")
                val _ = Sqlite.close (db)
            in
                case result of
                    Error message => print_string (message)
                  | Ok rows => ...
            end
    end
```

## Symboles C déclarés

```text
sqlite3_open, sqlite3_close, sqlite3_exec, sqlite3_prepare_v2,
sqlite3_finalize, sqlite3_step, sqlite3_column_count, sqlite3_column_name,
sqlite3_column_type, sqlite3_column_int, sqlite3_column_text,
sqlite3_column_bytes, sqlite3_changes, sqlite3_errmsg
```

Ce sont des `extern ... from "sqlite3"` dans `lib/yack/src/sqlite.yack`, pas
des builtins du compilateur (voir [`docs/ffi.md`](ffi.md) pour la syntaxe et la
résolution des bibliothèques). `memcpy` et `strlen` sont déclarés sans `from`
(libc). Les pointeurs de sortie sont lus avec `extern_view` sur un buffer de
8 octets, comme `yack/net`, puis convertis avec `c_ptr.of_int`. Les chaînes
rendues par C sont copiées dans un `int8 array` puis converties avec
`bytes.to_string_range` ; un pointeur NULL donne une chaîne vide.

## Limites

- pas encore de binding typé paramétré (`?`) ;
- pas de transactions explicites ;
- pas de BLOB binaire ;
- `close`/`finalize` ne sont pas automatiques (pas de destructeur), mais leur
  oubli est rejeté à la compilation ;
- SQLite est chargé dynamiquement via `-lsqlite3`, ajouté automatiquement par
  le driver quand un extern `from "sqlite3"` est appelé : la machine de build
  doit avoir le développement SQLite installé.

## Test

```sh
make test-sql
```
