# Threads

Le module `yack/thread` lance une **fermeture** dans un thread :

```yack
import yack/thread

fun main () =
    let
        val name = string_copy (borrow "worker")
        val t = thread.spawn (u => print_string (name))
        val _ = thread.join (t)
    in ()
    end
```

```yack
thread.spawn (body : !(unit -> 'a)) : 'a thread
thread.join  (t : 'a thread) : 'a
```

`'a thread` est **Linear** : `join` le consomme, et un thread jamais joint est
refusé (`E0403`). La fermeture est `!` : l'enfant l'appelle exactement une
fois et consomme ses captures, qui doivent être possédées (capturer un
`borrow` est `E0511`). Le bloc de la fermeture est alloué par `malloc` et
libéré par `free` dans l'enfant, jamais par les listes de cellules (propres à
chaque thread).

Le résultat `'a` sort du thread par la valeur de sortie de `pthread` : le
codegen génère une entrée enfant par type LLVM, qui stocke le résultat dans un
slot `malloc`. `join` attend le thread, charge la valeur, libère le slot et la
rend à l'appelant (propriété transférée). `unit` garde le chemin historique,
sans slot.

```yack
fun compute (u : unit) : int = 42

fun main () =
    let val t = thread.spawn (compute)
        val n = thread.join (t)
    in print_int (n)
    end
```

En mode `--memory=stack`, une fermeture **capturante** ne peut pas partir
dans un thread (`E0525`) : ses captures vivent dans les régions du thread
courant, que l'enfant ne possède pas. Une fonction sans capture est un bloc
constant et reste acceptée. Un résultat non-`unit` est refusé (`E0526`) :
ses cellules et chaînes vivraient dans les régions de l'enfant.

## Canaux entre threads

`yack/channel` fournit une file **bornée** partagée par plusieurs producteurs
et un consommateur :

```yack
import yack/channel
import yack/thread

fun producer (tx, n : int) : unit =
    if n <= 0 then channel.close_sender (tx)
    else
        let val _ = channel.send (&tx, n)
        in producer (tx, n - 1)
        end

fun main () =
    case channel.create (64) of
        Error message => print_string (message)
      | Ok (tx, rx) =>
            let val worker = thread.spawn (u => producer (tx, 10))
                fun receive (r, acc : int) : int =
                    case channel.recv (r) of
                        None => acc
                      | Some value => receive (r, acc + value)
                val total = receive (&rx, 0)
                val _ = thread.join (worker)
                val _ = channel.close_receiver (rx)
            in print_int (total)
            end
```

```yack
channel.create     : int -> ('a sender * 'a receiver) result
channel.create_pollable : int -> ('a sender * 'a receiver * int) result
channel.send       : &'a sender * 'a -> 'a sent
channel.recv       : &'a receiver -> 'a option
channel.try_recv   : &'a receiver -> 'a polled
channel.clone      : &'a sender -> 'a sender
channel.close_sender   : 'a sender -> unit
channel.close_receiver : 'a receiver -> unit
channel.drain      : 'a receiver -> 'a list
```

La capacité doit être au moins 1 ; sinon `create` rend
`Error "channel.create: capacity must be >= 1 (got N)"`. `send` bloque quand
la file est pleine ; si le récepteur a été fermé, il rend `Closed value` :
une valeur possédée n'est jamais perdue silencieusement (cela marche aussi
pour un type `Linear`). `recv` bloque tant que la file est vide et qu'il
reste un émetteur, puis rend `None` quand tous les émetteurs sont fermés.
`try_recv` rend `Message v`, `Empty` ou `Ended` sans bloquer. `drain` attend
la fin de **tous** les émetteurs (`recv` jusqu'à `None`), rend les messages
dans l'ordre d'envoi, puis ferme le récepteur : il bloque donc si un
producteur tourne encore. `close_receiver` est au contraire **non bloquant** :
il refuse les nouveaux messages, réveille les émetteurs bloqués, vide ce qui
est déjà en file et abandonne la liste.

`'a sender` et `'a receiver` sont des datatypes **Linear** à paramètre
fantôme (un enregistrement générique ne peut pas porter `Linear`, E2002) :
chaque extrémité doit être fermée ou consommée par un `thread.spawn`, sinon
`E0403`. `clone` ajoute un émetteur ; le dernier émetteur réveille le
récepteur bloqué. Le bloc du canal est un `malloc` avec un mutex et deux
variables de condition ; chaque message est un nœud `malloc` dont la charge
est transférée au récepteur. Les cellules reviennent à leur thread
propriétaire par la file de retour de l'allocateur, comme pour `'a thread`.

**Canaux et mode stack.** Tout canal est refusé en `--memory=stack`
(`E0527`) : voir `docs/errors.md`.

**Réveil `epoll`.** `create_pollable` attache un `eventfd`
(`EFD_CLOEXEC|EFD_NONBLOCK`, créé par la stdlib via `extern`, pas un builtin)
et rend en troisième position le descripteur à surveiller. L'émetteur écrit
dans l'`eventfd` sous le verrou après chaque enfilement, à la fermeture du
dernier émetteur et à la fermeture du récepteur ; le runtime lit le compteur
quand la file se vide (et sur `Ended`). La boucle n'a donc rien à acquitter :
à la lisibilité, elle appelle `try_recv` jusqu'à `Empty` ou `Ended`. Le
descripteur appartient au canal et ne doit pas être fermé par l'appelant.

Les tests couvrent un producteur, des chaînes et listes, quatre émetteurs
clonés, un consommateur durable à 10⁶ messages (RSS plate), la fermeture du
récepteur avant l'envoi, les messages en attente, `try_recv`, `drain` (avec
et sans producteur encore actif), la capacité, les types qualifiés avec
argument et un message de 2 Mio, sous `run.sh`, `asan.sh`, `threads.sh` et
`thread_tsan.sh`.

## Pool de workers (`yack/pool`)

```yack
datatype task : Linear = Task of !(unit -> unit)

pool.create   : int -> pool result          (* 1..1024 workers *)
pool.submit   : &pool * task -> unit
pool.shutdown : pool -> unit
```

`create` lance N threads qui reçoivent des tâches sur un canal borné
(`8 * size` messages) et les exécutent. `submit` bloque quand la file est
pleine : c'est la contre-pression, la mémoire du pool reste bornée.
`shutdown` ferme l'émetteur, laisse les workers vider la file, les joint,
puis libère le récepteur ; le pool est Linear, donc l'oublier est `E0403`.

Une tâche se construit avec une lambda littérale, et doit être liée à un
`val` avant `submit` :

```yack
val job = pool.Task (u => handle (request))
val _ = pool.submit (&pool, job)
```

La liaison intermédiaire est nécessaire : le passage de spécialisation des
lambdas refuse une lambda capturante nichée dans un argument d'appel
(`E0511`). Les workers partagent le handle brut du récepteur (la file est
protégée par le mutex du canal) ; le pool reste le seul à le fermer, après
la jointure. `channel.close_receiver` n'est pas utilisable sur une file de
tâches (payload Linear), d'où `shutdown`/`release` directs dans le module.

Le motif serveur est dans `test/pool_wake.yack` : la tâche répond par un
canal pollable, la boucle `epoll` est réveillée par l'`eventfd`, vide la file
et se rendort. Le pool ne crée pas un thread par tâche.

## Serveur HTTP asynchrone

`http_server/Server` accepte un dispatcher **asynchrone** en plus du
dispatcher synchrone historique :

```yack
type deferred : Copy = { fd : int, channel : int64 }
datatype 'state outcome =
    Done of response * 'state
  | Pending of 'state * deferred

type 'state async_dispatcher = {
    run : (...) -> 'state outcome
  , receive : int64 -> response received
  , close_reply : int64 -> unit
}

Http.server_listen_async : int * bool * limits * 'state async_dispatcher
                           * 'state -> 'state server result
```

Le handler rend `Pending` avec l'`eventfd` d'un canal pollable et le handle
du récepteur ; la boucle désinscrit la connexion, surveille ce fd avec le
jeton du slot et complète la réponse quand le worker écrit
(`try_recv` via `receive`). `close_reply` est appelée au timeout et à
l'arrêt. Le serveur ne dépend pas de `yack/channel` : une application
synchrone reste compilable en mode stack, seules les applications
asynchrones sont heap-only.

Un état Linear n'est pas encore possible (`close_all` abandonne l'état) :
le pool d'une application async vit dans `main`, et les boucles partagent
`pool.sender_handle` + `pool.submit_to`.

**Arène de requête.** Une fermeture `Reply.Defer` survit à la requête : elle
ne doit pas capturer une chaîne allouée dans l'arène de requête, sinon
l'arène est libérée avant le worker (`free(): invalid size`). Compiler un
serveur asynchrone avec `--memory=heap` **sans** `--arena=on`, ou ne capturer
que des valeurs allouées sur le tas. Exemple complet :
`test/http_server_pool_app/src/main.yack` et `test/http_server_pool.sh`
(1 et 4 boucles `SO_REUSEPORT`, une requête lente ne retarde pas une rapide,
arrêt SIGINT).

## Serveur multi-boucles

Une boucle epoll par cœur : `Http.server_listen (port, true, limits,
dispatcher, state)` puis `Http.serve` dans chaque thread, avec
`SO_REUSEPORT` pour partager le port. alpage expose la même chose sans que
l'application monte les threads elle-même :

```yack
Alpage.run_with : (() -> Alpage.t) * Alpage.config -> unit result

Alpage.run_with
    (Application.application,
     Alpage.workers (Alpage.config (18093), 4))
```

`Alpage.t` est **Affine** : chaque boucle reçoit une application neuve
(`make ()`), jamais une copie partagée. `settings.workers` vaut 1 par défaut ;
plus d'une boucle force `SO_REUSEPORT` (et `settings.reuse_port` reste
utilisable pour plusieurs processus). `run_with` installe les signaux une
fois, lance les boucles, les joint et rend la première erreur. `Alpage.run`
reste le chemin une boucle et le seul compilable en mode stack.
`Alpage.request_budget` relaie le plafond mémoire par requête (`-1` :
aucune limite). Le test `test/alpage_workers_app` vérifie 1 et 2 boucles,
le nombre de threads, les réponses et l'arrêt SIGINT (`test/alpage.sh`).

### Handlers différés (`alpage/Async`)

`alpage/Async` ajoute un pool de workers au serveur alpage. Un handler rend
`Reply.defer (u => ...)` : la boucle epoll ne calcule pas la réponse, elle
soumet la fermeture au pool et complète la connexion au réveil du canal.

```yack
import alpage/Async

fun slow (ctx : Ctx.t, request : consume Request.t) : Reply.t =
    Reply.defer
        (u =>
             let val _ = sys.sleep_ms (300)
             in Response.text ("slow") end)

Async.run_with (Application.application, settings, 4)  (* 4 workers *)
```

Le module est **heap-only** (`E0527`) : il importe `yack/channel` et
`yack/pool`, tandis que `alpage/Alpage` ne les importe pas, donc
`Alpage.run`/`run_with` restent utilisables en mode stack. Le pool est
possédé par `run_with` et fermé après la jointure des boucles ; chaque boucle
ne partage que son handle d'émetteur. Un `after` de middleware ne s'applique
pas à une réponse différée (elle n'existe pas encore). Détails et décisions :
`docs/design/plan-alpage-async.md`.

## Builtins bas niveau

Deux builtins POSIX restent disponibles pour les cas qui ne transfèrent
qu'un handle `int64` :

```yack
sys.thread_spawn : ((int64) -> unit) * int64 -> int64
sys.thread_join  : int64 -> unit
```

Le worker est une fonction statique `int64 -> unit`, sans environnement.
Pour transférer un handle, on encode son `int64` (par exemple un handle
SQLite). `lib/sql/src/Pool.yack` l'utilise.

```yack
fun worker (id : int64) : unit =
    print_string ("worker " ^ int_to_string (int64_to_int (id)))

fun main () =
    let val thread = sys.thread_spawn (worker, int_to_int64 (1))
        val _ = sys.thread_join (thread)
    in ()
    end
```

Heap et stack sont supportés. En stack, chaque thread reçoit sa propre
`%region` et son `@yack_root_region` thread-local.

Un échec de `pthread_create` libère le contexte de 16 octets et arrête le
programme avec `[yack] cannot create thread`; un échec de `pthread_join`
arrête avec `[yack] cannot join thread`. `join` ne lit donc jamais un `tid`
non initialisé. `test/threads.sh` force l'échec de création avec
`ulimit -u 1` et vérifie le message.

## Allocation

Les globales d'arène, de scratch, de réserve root et `yack_store_root` sont
`thread_local`. Deux threads ne partagent donc ni bump pointer, ni free-list,
ni profondeur d'arène.

En heap, `yack_alloc`/`yack_free` utilisent `malloc`/`free`, déjà thread-safe.
En stack, chaque thread a sa réserve root thread-local. La réserve par défaut
est 1 GiB **par thread** : pour beaucoup de workers, compiler avec
`--arena-reserve=64M` ou une valeur adaptée.

## Ce qui traverse réellement un thread

Trois chemins :

| chemin | ce qui passe | ce qui le garantit |
|--------|--------------|--------------------|
| `thread.spawn` | un bloc de fermeture `{ code, drop, captures… }` et ses captures | le type `!(unit -> 'a)` ; les captures sont **possédées** (un `borrow` est `E0511`), le bloc est `malloc`/`free`, et l'enfant l'appelle exactement une fois |
| `thread.join` | le résultat `'a` dans un slot `malloc`, rendu par `pthread_join` | une entrée enfant par type LLVM ; le parent charge, libère le slot et possède la valeur |
| `sys.thread_spawn` | un pointeur de code statique (nom de fonction) et un `int64` | le type `(int64) -> unit` et la copie par valeur du payload |
| `sys.thread_join` | l'identifiant `int64` du thread | copie par valeur, aucune valeur de retour |
| `channel.send` / `channel.recv` | la valeur `'a` dans un nœud `malloc`, sous un mutex | un nœud `{ ptr, T }` par message ; la valeur est déplacée, le nœud libéré par `chan_take` |
| handles SQLite | `int64` brut (`Pool.reader_handle`, `Sqlite.handle`), lu par `Sqlite.query_handle` | copie par valeur, **non vérifié** : le `reader` Linear reste hors du pool jusqu'au `thread_join`, donc aucun autre thread ne reçoit la connexion ; le worker ne peut pas la fermer |
| état de l'allocateur | rien | arène, scratch, réserve root et `yack_store_root` sont `thread_local` |

Une fermeture traversée par `thread.spawn` emporte ses captures possédées :
le parent ne doit plus les utiliser, et l'enfant les libère. Le bloc est
alloué par `malloc` et libéré par `free` dans l'enfant (pas par les listes de
cellules thread-locales). Le résultat suit le chemin inverse : alloué par
l'enfant, libéré par le parent ; les cellules reviennent à leur propriétaire
par la file de retour de l'allocateur. En mode stack, seules les fonctions
sans capture (blocs constants) traversent ; une capture vivrait dans une
région du parent (`E0525`). Un résultat non-`unit` y est refusé (`E0526`).

**Décision : pas de type `Send`/`Shared` pour l'instant.** La frontière est
soit une fermeture `!` à captures possédées, soit un `int64`, soit une valeur
déplacée dans un nœud de canal. Une propriété
`Send` deviendra utile le jour où une API accepte un payload polymorphe,
par exemple un `thread_spawn : ('a -> unit) * 'a`. Le cas se discutera alors
avec les mêmes règles que `Copy` (étape 6 du plan de sûreté).

## Ce qui est vérifié

- `test/reject/thread_spawn_{string,record,borrow,worker_type}.yack` :
  chaque valeur non scalaire est refusée par le typage (E3004).
- `test/thread_spawn_closure.yack` (capture `string` + `int` puis `join`),
  `test/thread_spawn_fn.yack` (fonction sans capture, heap et stack),
  `test/thread_spawn_loop.yack` (100 spawn/join, `--debug-alloc` net=0).
- `test/thread_result_{int,string,list,record}.yack` (résultats `int`,
  `string`, `int list` et record), `test/thread_result_loop.yack` (10⁵ tours :
  `net=0` sous `--debug-alloc` et pic RSS sous 8 Mio dans `test/threads.sh`).
  Les compteurs debug sont atomiques, donc ce test peut être utilisé pour les
  deux vérifications.
- `test/reject/thread_not_joined.yack` (E0403),
  `test/reject/thread_result_linear_drop.yack` (E0403 sur le résultat),
  `test/reject/thread_stack_capture.yack` (E0525 en stack),
  `test/reject/thread_result_stack.yack` (E0526 en stack),
  `test/reject/thread_capture_borrow.yack` (E0511).
- `test/thread_tsan.sh`, lancé par `make test-threads` :
  `bench/sqlite_pool/main.yack` sous ThreadSanitizer, puis sous
  AddressSanitizer avec `--arena-quarantine=strict`,
  `test/thread_spawn_closure.yack` et les quatre programmes
  `test/thread_result_*.yack` sous les deux sanitizers. Aucune course, aucune
  erreur mémoire.

## Exemple SQLite

`bench/sqlite_pool/main.yack` ouvre un pool `sql/Pool` avec 1 writer et 10
readers. Le thread principal remplit la table via le writer, puis sort
chaque reader du pool (`acquire_reader`) et transfère son handle brut à un
thread qui exécute son `SELECT`. Le reader, Linear, est tenu par un appel
récursif et ne revient dans le pool (`release_reader`) qu'après le
`thread_join` : une connexion n'est utilisée que par un thread à la fois, et
`Pool.close` ne peut pas la fermer pendant qu'un thread s'en sert.

```sh
./yack build --memory=heap bench/sqlite_pool/main.yack /tmp/sqlite-pool
/tmp/sqlite-pool
```

Les tests associés :

```sh
make test-threads
make test-sqlite-pool
```
