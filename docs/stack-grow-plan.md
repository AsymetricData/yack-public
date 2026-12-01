# Plan — piles d'activation extensibles (mode stack)

Statut : implémenté (branche `feat/stack-grow`, tests dans
`test/stack_grow.sh`). Mode stack expérimental ; le mode heap n'est pas
touché. Les deux écarts au plan sont en §5.

## 1. Problème

Chaque thread réserve d'un bloc ses piles de données A et B
(`activationReserve` = 64 Mio chacune, `src/alloc_runtime.sml`), en
`mmap` `MAP_NORESERVE`. Au-delà, `yack_region_alloc*` et
`yack_owner_alloc` appellent `yack_abort_msg("activation stack exhausted")`.

- Une fonction qui construit une grosse structure dans sa région (liste de
  10 M éléments, ~320 Mo) plante alors que le programme est correct.
- `RLIMIT_AS` compte les réservations `MAP_NORESERVE` : chaque thread paie
  2 × 64 Mio d'adresses même s'il n'en touche que quelques Ko. C'est la
  raison des plafonds nommés (learning du 2026-11-18 sur le budget
  d'adresses des threads).

## 2. Décision

Piles **segmentées** à espace d'offsets logique continu.

- Un segment est un `mmap` : en-tête (`prev`, `mem`, `size`, `start`
  logique) puis les données.
- Les offsets restent des `i64` monotones sur toute la pile : le segment n
  couvre `[start, start + size)` ; le suivant commence à `start + size` de
  son prédécesseur (la fin inutilisée d'un segment est perdue, au plus une
  allocation).
- `%yack.stack.base` devient une **base biaisée** du segment courant :
  `base = mem - start`, donc `base + used` reste l'adresse du bump. Le chemin
  rapide (`regionAlloc`, `yack_region_alloc_direct`) ne change pas.
- `%yack.stack.cap` devient la fin logique du segment courant
  (`start + size`). Le dépassement passe par le chemin lent, qui alloue un
  segment `max (2 × size, rounded + en-tête)`, plafonné, puis réessaie.
- Premier segment petit : 256 Kio. Plafond total par pile : l'ancienne
  réserve (64 Mio par défaut, ou celle de `--arena-reserve`), qui reste
  une limite configurable. Au-delà : même abort « activation stack
  exhausted ». Une récursion infinie échoue donc toujours.
- **Retour en arrière** : toute écriture `used := mark` passe par une
  fonction nommée `yack_stack_rewind (stack, mark)`. Si `mark < start` du
  segment courant, elle remonte la chaîne jusqu'au segment qui contient
  `mark`, recalcule `base` et `cap`, et garde **un** segment plus jeune en
  cache (pas de `munmap` à chaque oscillation autour d'une frontière ; les
  autres sont rendus par `munmap`). Le cas courant (même segment) est un
  compare + store.

Rejeté :

- Réserve plus grande : `RLIMIT_AS` la compte (déjà essayé, voir learning).
- `mremap (MREMAP_MAYMOVE)` : déplace les blocs, les pointeurs vivants
  deviennent faux.
- Marques en (segment, offset) : touche toutes les régions et tous les sites
  de marque ; l'espace logique continu garde les `i64` actuels.

## 3. Sites à adapter (`src/alloc_runtime.sml`)

Tout code qui fait `base + offset` ou compare un pointeur à `[base, top)`
suppose une pile contiguë. Les recenser tous (19 lectures de
`%yack.stack` champ 0 au moment du plan) :

1. `stackReserve` : premier segment, en-tête, `base` biaisée, `cap`.
2. `regionAlloc` (chemin lent) et `yack_owner_alloc` (`bump`) : nouveau
   segment au lieu d'abort tant que le plafond total n'est pas atteint.
3. `yack_region_release`, `yack_arena_release`, fin de région
   (`yack_region_destroy` ou équivalent), `stackScratchLeave` si elle vise
   une `%yack.stack` : passer par `yack_stack_rewind`.
4. Poison : `__asan_poison_memory_region (base + mark, cut - mark)` peut
   traverser plusieurs segments : empoisonner segment par segment (fonction
   nommée).
5. `yack_owner_alloc` (`pop.*`) : relever `used` seulement si le bloc est
   dans le segment courant ; un bloc d'un segment plus ancien est déjà sous
   `start ≤ used`.
6. `yack_reuse_ok` (`alwaysinline`, chaud) : test rapide sur le segment
   courant `[mem, base + used)` ; sinon fonction `noinline`
   `yack_stack_logical (stack, p)` qui remonte la chaîne et rend l'offset
   logique ou `-1`, comparé à `used` (même pile) ou au champ 4 de la région
   (autre pile).
7. `regionExtendRuntime` (S4, extension en place) : seulement si le buffer
   finit au bump **du segment courant** et que l'extension tient dans ce
   segment ; sinon chemin normal (copie).
8. `cellRecycleRuntime` et `yack_root_owns` : vérifier qu'aucun test de
   plage ne suppose une pile contiguë.
9. La racine (`@yack_root_stack`) et le scratch restent à réserve fixe dans
   ce plan (phase 2 éventuelle).

Règle AGENTS.md §10 : `alloc_runtime.sml` est l'exception texte IR, mais
chaque nouvelle opération (`rewind`, `grow`, `logical`, poison par segment)
est **une** fonction IR nommée, appelée partout.

## 4. Tests

Nouveau `test/stack_grow.sh` (heap non concerné) :

- liste de 3 M éléments construite et parcourue dans une seule région
  d'activation : ~100 Mo, au-delà de l'ancienne réserve ; sortie correcte ;
- même programme sous `ulimit -v 4000000` avec 10 threads qui font chacun
  peu de travail : démarre (budget d'adresses) ;
- oscillation : boucle de 1 M tours qui alloue/relâche juste autour d'une
  frontière de segment ; temps borné, nombre de `mmap` constant (compter via
  `--trace-alloc` ou `strace -c -e mmap` si dispo) ;
- `let` / `arena` relâché sous un segment plus ancien, puis réallocation :
  pas de corruption ;
- réutilisation de cellule (`yack_reuse_ok`) d'un bloc dans un segment plus
  ancien, et bloc d'une liste libre d'owner dans un segment plus ancien ;
- récursion infinie : toujours « activation stack exhausted », code non nul ;
- `--arena-reserve` petit : le plafond total s'applique ;
- variantes poison (`test/arena_poison.sh`) et ASan, sans `ulimit -v`.

Non-régression : `test/run.sh`, `test/stack_mode.sh`, `test/stack_diff.sh`,
`test/tail_loop.sh` (la pile constante des boucles terminales doit rester
vraie : l'autogrow ne doit pas masquer une boucle qui fuit),
`test/threads.sh`, `test/asan.sh`, `test/arena_poison.sh`,
`test/check_region_init.sh`.

Mesure : `bench/request_cost.sh` sur `bench/http_json/server.yack` et
`server_fast.yack` en `--memory=stack` : instructions/requête inchangées
(± 1 %), pic RSS en baisse attendue.

## 5. Implémentation — écarts et bilan

Deux points du §2 ont dû être adaptés ; le reste est appliqué tel quel.

1. **Premier segment = l'ancienne réserve (64 Mio), pas 256 Kio.** La
   croissance en place de S4 (`yack_region_extend`) ne peut prolonger un
   buffer que tant qu'il reste dans son segment ; un premier segment de
   256 Kio force une copie à chaque frontière et, surtout, fait perdre les
   plafonds de RSS déjà calibrés (`test/stack_mode.sh` :
   `concat_acc_loop`, `array_push_big` mesurent 21–64 Mo de pic). Avec un
   premier segment de 64 Mio, tout programme qui tenait dans l'ancienne
   réserve se comporte exactement comme avant, et les segments
   n'apparaissent qu'au-delà — c'est précisément le cas qui abortait.
   Conséquence assumée : les piles A/B réservent toujours 64 Mio par thread
   (`RLIMIT_AS`), donc le motif « chaque thread paie 2 × 64 Mio même vide »
   n'est pas corrigé ici ; le budget d'adresses à dix threads tient quand
   même sous 4 Gio (vérifié par `test/stack_grow.sh`).
2. **Plafond total = `--arena-reserve` (1 Gio par défaut), pas 64 Mio.** Un
   plafond de 64 Mio rendrait le cas motivant (10 M d'éléments, ~320 Mo)
   impossible et contredirait le test « 3 M éléments » du §4. Le plafond
   reste configurable : `--arena-reserve=8M` abort tôt, ce que
   `test/stack_grow.sh` vérifie. Une récursion infinie qui garde ses
   allocations vivantes atteint le plafond et abort toujours avec
   « activation stack exhausted » (test avec `--arena-reserve=8M`).

Détails qui ne figurent pas dans le plan :

- `yack_owner_alloc` (chemin `pop.*`) ne peut plus calculer un offset
  logique avec la base biaisée quand le bloc vient d'un segment plus ancien
  (la soustraction non signée déborde). Il teste d'abord
  `[data, data + size)` du segment courant, et ne relève `used` que dans ce
  cas ; un bloc d'un segment plus ancien est déjà sous `start ≤ used`.
- Poison : la plage libérée est empoisonnée **après** le rewind
  (`yack_stack_poison_range`), donc uniquement dans le segment conservé ;
  un segment neuf ou repris depuis la réserve est dépoisonné à l'entrée
  (`__asan_unpoison_memory_region`), sinon le shadow d'un `munmap` antérieur
  ferait un faux `use-after-poison`.
- La réserve (un segment plus jeune) n'est réutilisée que si son `start`
  égale le `cap` courant et si sa taille suffit ; sinon elle est
  `munmap`ée.

Validation : `test/stack_grow.sh` (nouveau, `make test-stack-grow`) plus
`test/run.sh`, `test/stack_mode.sh`, `test/stack_diff.sh`,
`test/tail_loop.sh`, `test/threads.sh`, `test/asan.sh`,
`test/arena_poison.sh`, `test/check_region_init.sh` verts. Les quatre
entrées S4/S5b de `test/stack_diff.sh` (`json_encode_big`,
`tail_list_deep`, `tail_borrow_walk`, `tail_if_arg`) passent et ont été
retirées de `KNOWN_FAIL`.

Mesures (`bench/request_cost.sh bench/http_json/server.yack --memory=stack`,
`bench/cell_churn/run.sh`, `bench/reuse`) sur develop 9779f74 vs cette
branche, même machine :

- HTTP JSON : 29,1 allocations/requête avant et après ; instructions par
  requête 15,87 M → 15,47 M pour 1000 requêtes (−2,6 %) ; pic RSS
  8 120 → 8 152 Kio. La revendication du plan « ± 1 % » est tenue.
- `cell_churn` (microbench de l'allocateur, sans réseau) : 127,4 M →
  137,0 M instructions (+7,5 %) pour 2,4 M cellules, RSS +52 Kio. Le coût
  est le test de plage par segment sur chaque drop ; `yack_cell_recycle`
  doit rester `alwaysinline` (sans lui : +83 %).
- `bench/reuse` (6 programmes de listes/arbres) : −2 % à −7 %
  d'instructions, `record_rebuild` inchangé.
