# Coût par requête des binaires `--memory=stack` — mesures et pistes

Branche `perf/stack-ir`, base `develop` 431a172. But : réduire les
instructions par requête des binaires `--memory=stack` en changeant l'IR
**émis**, sans toucher à la stdlib `.yack` ni aux sémantiques.

Banc : `bench/request_cost.sh`, `POST /sum` sur `bench/http_json/server.yack`,
corps `bench/http_json/body.json`. `yack build` compile à `clang -O2`.

## État initial (mesuré, 2026-11-19)

| mode  | instr/req | allocs/req |
|-------|-----------|------------|
| heap  | 39 616    | 169,1      |
| stack | 53 727    | 144,1      |

Soit +36 % en stack, ce qui reproduit le chiffre de la tâche (39 589 /
53 724) à la charge machine près.

## Où part le surplus

### Constat 1 : ce ne sont pas les arguments `%region`/`%dest`

Le profil callgrind en coût **self** (fonctions non inlinées) pour la stack :

```
6324  yack__yack_json_parse_number
6288  yack__yack_json_as_int
5251  yack__yack_json_parse_array_items
4946  yack__yack_json_parse_value'2
3383  yack__yack_json_array_decode__int32__hof1_yack__yack_json_as_int'2
3074  yack__http_server_Server_scan_headers_from
2529  yack_string_alloc_in
1660  yack__http_server_Server_internal_equals_ci
1479  yack_sum
1373  yack__http_server_Server_internal_copy_headers
```

Ces fonctions n'apparaissent pas dans le profil heap **parce qu'elles y sont
inlinées** : leur coût est alors compté dans l'appelant, pas parce que le
travail disparaît. Comparer les coûts self d'un mode à l'autre ne mesure donc
rien : seule la somme (l'instr/req total) est comparable.

### Constat 2 : un `alloca` dynamique par appel bloque l'inlineur

`opt -O2 -pass-remarks-analysis=inline` sur l'IR stack dit, pour chaque
fonction du chemin chaud :

```
'yack__http_server_Server_scan_headers_from' not inlined into
  'yack__http_server_Server_parse_head' because it should never be inlined
  (cost=never): dynamic alloca
'yack__http_server_Server_internal_copy_headers' has uninlinable pattern
  (dynamic alloca) and cost is not fully computed
'yack__http_server_Server_internal_content_length' not inlined into
  'yack__http_server_Server_scan_headers_from' ... dynamic alloca
... (idem internal_last_coding, internal_tokens_all_from,
         internal_tokens_contain_from)
```

L'IR émis, en mode stack, alloue un `%yack.region` **par site d'appel**, à
l'endroit du corps où l'appel se trouve (`src/llvm_call.sml`,
`src/llvm_expr.sml`) :

```
%callregion20259 = alloca %yack.region
%call20260 = call i32 @yack__yack_json_number_end(ptr %callregion20259,
                   ptr %region, ...)
```

Un `alloca` hors du bloc `entry` rend la taille de cadre dynamique, ce qui
interdit l'inline (et le tail call garanti). Toute fonction qui appelle une
autre fonction Yack — c'est-à-dire presque tout — devient non inlinable en
stack, alors qu'en heap elle n'a aucun `alloca` de région. C'est la cause
mécanique du +36 %.

Le coût direct de l'alloca est faible ; le coût indirect est la perte de
l'inline sur tout le chemin chaud (`prepare_request`, `parse_head`,
`scan_headers_from`, le parseur JSON entier).

### Constat 3 : la région d'appel est morte avant chaque appel suivant

Le slot est bien passé comme `%region` du callee (premier argument :
`regionSlot` ; second : `dest` = `%region` ou `%dest` de l'appelant). Il est
malgré tout sûr de le hoister : le callee n'en est propriétaire que pendant
l'appel. Il exécute `yack_region_init` à l'entrée (ou `B.regionClear` pour
une fonction sans région) et `yack_region_destroy` avant chaque retour
(`llvm_function.sml` ~261, `llvm_tail.sml` ~565) ; rien de retourné ne pointe
dedans, les résultats qui s'échappent vont dans `dest`. Les arguments sont
abaissés **avant** la création du slot (`lowerCall` : `lowered` d'abord), donc
`f(g(x))` n'a jamais deux slots vivants en même temps.

Conséquence : un slot par site d'appel peut vivre dans le bloc `entry` ;
LLVM fusionne les slots de même taille (stack coloring). Le slot n'est pas
partagé manuellement entre sites, ce qui garde le code simple.

## Pistes initiales

1. Le slot de région d'appel (`%yack.region`) hoisté dans le bloc `entry` au lieu d'un `alloca` par site d'appel : supprime l'`alloca` dynamique, donc rétablit l'inline et les tail calls. Mise en œuvre et mesure à l'étape 1 (a) ci-dessous.
2. Les attributs de paramètre (`nonnull`, `dereferenceable`, `noalias`) sur `%region`/`%dest` : LLVM les déduit déjà en partie (`nofree nonnull captures(none) initializes((0, 8))` sur `%region` dans `opt -O2`), donc gain marginal attendu ; à mesurer avant de complexifier l'émission.
3. `yack_string_alloc_in` pèse 2529 instr/req (4,7 %) en self : c'est une fonction à part entière (pas inlinée) sur le chemin des chaînes. À regarder seulement si le profil la désigne encore après l'étape 1.

## Étape 1 (a) — slot de région d'appel hoisté dans `entry`

Changement : `B.alloca (cx, "callregion", "%yack.region")` (`src/llvm_call.sml`)
et `B.alloca (cx, "applyregion", "%yack.region")` (`src/llvm_expr.sml`)
deviennent `B.allocaEntry`. Un slot par site d'appel, dans le bloc `entry` ;
LLVM fusionne les slots de même taille (stack coloring). Pas de partage
manuel entre sites.

Vérification préalable : aucun `tail call` n'est émis aujourd'hui. `B.tailCall`
et `B.tailCallVoid` ne sont appelés nulle part dans le lowering (seul
`B.call`/`B.callVoid` servent ; le tail call vers soi devient un saut vers
l'en-tête de boucle, `LlvmCtx.selfLoop`). Il n'y a donc aucun `tail call` avec
un slot d'appel en argument.

### Résultats

| mode  | avant   | après   | delta          |
|-------|---------|---------|----------------|
| stack | 53 727  | 50 725  | −3 002 (−5,6 %) |
| heap  | 39 616  | 39 621  | 0 (±5, bruit de mesure ; le chemin heap n'émet aucun slot de région) |

Effet sur l'inline (`opt -O2`, IR du même programme) : 135 définitions
deviennent 83. `scan_headers_from` et `internal_copy_headers`, qui étaient
`cost=never: dynamic alloca`, sont maintenant inlinés (on ne les voit plus
que comme `....exit.i`). Les fonctions Yack encore hors ligne en stack sont
toutes hors ligne en heap aussi (`parse_number`, `as_int`,
`parse_array_items`, `parse_value` : `too costly to inline`, identique dans
les deux modes). Les 18 symboles restants propres à la stack sont le runtime
d'allocation (`yack_string_alloc_in`, `yack_stack_alloc`,
`yack_region_alloc*`, `yack_owner_*`, `yack_cell_*`, `yack_large_*`).

### Ce qui reste (mesuré)

`yack_net_listen`, `yack_net_unwatch_fd` et `yack_net_wait_try_fd` gardent un
`alloca` dynamique :

| site | `alloca` | taille |
|------|----------|--------|
| `src/llvm_builtin_sys.sml` (`bind`) | `sys.sockaddr` | 16 o fixe |
| `src/llvm_builtin_sys.sml` (`epollControl`) | `sys.epoll.event` | 12 o fixe |
| `src/llvm_builtin_sys.sml` (`epollWait`) | `sys.epoll.buffer` + 2 slots | 768 o fixe |

Ils sont fixes, donc convertibles en `allocaEntry`, mais le profil ne les
désigne pas : `yack_net_unwatch_fd` coûte 93 instr/req, `yack_net_listen`
tourne une fois au démarrage, `yack_net_wait_try_fd` est sous le seuil du
top 25 en coût self. Non convertis (à faire seulement si un profil ultérieur
les remonte).

Reste du surplus, en coût **inclusif** : le handler `/sum` (JSON) coûte
33 406 instr/req en stack contre 21 751 en heap (+11 655), tandis que le reste
du serveur est à −547. Les fonctions JSON sont hors ligne dans les deux modes,
mais leur corps stack est plus gros : `parse_number` 6 324 vs 4 308,
`as_int` 6 320 vs 4 848, `parse_array_items` 5 218 vs 2 808,
`parse_value'2` 4 908 vs 2 711, le `hof` d'`array_decode` 3 196 vs 1 521.
C'est le coût structurel du modèle : `yack_region_init`/`destroy` par appel
plus les tests de propriétaire au drop (`in.region` / `in.dest`,
`yack_reuse_ok`). `as_int` : 365 lignes IR optimisées contre 266 en heap,
soit ~45 instructions par appel sur 33 appels par requête.

`yack_string_alloc_in` (2 528 instr/req) n'est pas un surcoût stack : son
équivalent heap `yack_string_alloc` coûte 2 436 instr/req dans le même banc.

### Validation

`./test/run.sh` (all tests passed), `./test/stack_mode.sh` (all stack mode
checks passed), `./test/stack_diff.sh` (614 ok, 1 stack_reject allowlisté,
0 skip), `./test/tail_loop.sh` (no stack growth), `./test/asan.sh` (all asan
checks passed).

## Étape (b1) — design : init/destroy paresseux de la région d'appel

Aucun code n'est modifié à cette étape.

### Ce qui est payé aujourd'hui

`LlvmFunction.lowerFunction` émet `yack_region_init` dès le bloc `entry` de
toute fonction dont `StackPlan.needsRegion` est vrai, et `yack_region_destroy`
sur chaque chemin de retour (`llvm_function.sml` ~159/~261,
`llvm_tail.sml` ~565). Une seule branche qui alloue — souvent une branche
d'erreur (`internal_type_error` dans `as_int`) — suffit à faire payer les deux
à **chaque appel**.

Coût mesuré sur l'IR optimisé de `as_int` (`opt -O2`) :

| séquence | instructions (chemin nominal) |
|----------|-------------------------------|
| `yack_region_init` inliné (prologue `entry`) | 28 |
| `yack_region_destroy` inliné (épilogue) | 22 |
| total par appel | **50** |

Appels par requête (callgrind, profil stack après (a)) et gain maximal si le
chemin nominal ne payait plus que `regionClear` (2) + un `destroy` gardé (6) :

| fonction | appels/req | `init`+`destroy` ? | gain @44/appel |
|----------|-----------:|--------------------|---------------:|
| `yack_json_parse_number` | 32 | oui | 1 408 |
| `yack_json_as_int` | 32 | oui | 1 408 |
| `yack_json_parse_value` (`'2`) | 33 | oui (`parse_value`) | 1 452 |
| `yack_json_parse_array_items` | 1 | oui (2 retours) | 44 |
| `yack_json_parse_string`, `parse_object_items`, `join_chunks`, `parse_value` (non cloné), `chunks_value_into` | 1–3 | oui | ~250 |
| `Server_internal_equals_ci`, `hof` d'`array_decode` | 33 / 32 | **non** (`regionClear` seul) | 0 |

Total estimé : **3 400 à 4 600 instr/req** (6,7 à 9 % de 50 725), soit
50 725 → ~46 100–47 300. À confirmer par la mesure après implémentation.

Note : `parse_value'2` dans le profil callgrind est le même symbole que
`parse_value` (suffixe d'agrégation de callgrind, `nm` ne montre qu'un seul
symbole) ; ses 33 appels/req s'ajoutent à l'appel direct, d'où la ligne.

### Option A (recommandée) — init paresseuse, garde dynamique `stack == null`

Principe :

1. à l'entrée d'une fonction `needsRegion`, `B.regionClear` (déjà utilisé pour
   les fonctions sans région) au lieu de `yack_region_init` ;
2. un nouveau helper d'émission `B.regionEnsure (cx, "%region", "%dest")`
   inséré juste avant chaque opération qui **alloue ou écrit** dans la région
   courante :
   `load field0 ; icmp eq null ; br init/skip ; init: call yack_region_init(r,d)`,
   soit 4 instructions sur le chemin qui saute (le cas courant : région déjà
   initialisée) et 4 + init sur le premier site atteint ;
3. `yack_region_destroy` reste appelé sans condition sur les chemins de
   retour, mais son test `stack == null` passe **avant** la lecture de la
   liste des gros blocs (champ 5), sinon il lit un champ non initialisé.

Ce que ça coûte sur le chemin qui alloue : 4 instructions par site d'allocation
atteint, une seule fois (les sites suivants sautent). Sur le chemin qui
n'alloue pas : 2 (`regionClear`) + 6 (`destroy` gardé) = 8 au lieu de 50.

#### Sites qui exigent un `regionEnsure`

Ce sont exactement les appels runtime qui reçoivent `%region` et qui lisent ou
écrivent la région sans garde (liste obtenue sur l'IR réel, pas à la main) :

| site d'émission | appel runtime | pourquoi |
|---|---|---|
| `llvm_ctor.sml` (site `Current`) | `yack_region_alloc` | lit champ 3 (free list), écrit le bump |
| `llvm_builtin_array/bytes/map.sml` (site `Current`, `_direct`) | `yack_region_alloc`, `yack_region_alloc_direct` | idem |
| `llvm_local.sml` `allocStringForSite` (site `Current`) | `yack_string_alloc_in` | chemin owner : `yack_owner_alloc` lit champ 3 |
| `llvm_match.sml` (motif `bytes`) | `yack_region_alloc` | idem ctor |
| `llvm_call.sml` (appel non échappant → `dest = %region`) | appel Yack | le callee alloue dans `dest` avant tout |
| `LlvmRoot.storeValueIn` / `arena_keep` (`%region`) | `yack_owner_alloc`, `yack_store_*` | écrit la table de propriétaires |
| `llvm_local.sml` `arenaMark` | `yack_arena_mark` | lit/écrit champ 3 avant de tester champ 0 |
| `yack_large_alloc` (S5) | `yack_large_alloc` | chaîne les gros blocs (champ 5) |

`yack_region_extend` n'en a pas besoin : il teste déjà `stack == null`.
`yack_cell_recycle` non plus : il lit le champ 0 puis retourne vers `dest`/root
quand il est nul.

#### Sites qui exigent une garde dans le runtime (pas un `ensure`)

Ces fonctions reçoivent `%region` **sans** `%dest` : elles ne peuvent pas
initialiser (il leur manque la région parente), et elles n'ont rien à faire si
la région n'a jamais alloué. Leur ajouter un retour anticipé
`stack == null` est équivalent à l'existant (région non initialisée = aucune
allocation dedans ⇒ rien à recycler, rien à comparer) et coûte 2 instructions
sur un chemin qui a déjà chargé le champ 0 :

| fonction | état actuel | changement |
|---|---|---|
| `yack_owner_recycle_string` | déréférence `%stack` (chemin `owner`) → **crash** si nul | test nul avant `owner`, retour `done` |
| `yack_owner_recycle_block` | idem | idem |
| `yack_string_store` | idem | idem |
| `yack_region_owns` (mode store) | `logicalOf` sur pile nulle → **crash** | idem |
| `yack_region_release` | restaure le champ 3 **puis** teste la pile | tester la pile d'abord ; si nulle, ne rien restaurer |
| `yack_region_destroy` | lit le champ 5 **puis** teste la pile | inverser (obligatoire : champ 5 non initialisé) |

#### Marks de `let` et d'`arena`

`yack_region_mark` (scopes `let` qui peuvent rembobiner,
`llvm_expr.sml` ~190, `llvm_tail.sml` ~609) et `yack_arena_mark`
(`llvm_local.sml` ~85) lisent le champ 3 avant le champ 0. Deux choix :

- **A1** : `yack_region_mark` teste la pile d'abord et rend `-1` quand elle est
  nulle ; `yack_region_release` ne fait rien si `mark < 0`. Coût : 1 `cmp` de
  plus sur le chemin de release. Effet de bord assumé : un `let` dont le corps
  initialise la région ne rembobine pas à sa sortie (les allocations restent
  jusqu'au `destroy` de la fonction) — borné à un `let` par fonction, puisque
  les suivants voient la région initialisée.
- **A2** : `regionEnsure` avant `yack_region_mark`, ce qui initialise
  éagerment toute fonction contenant un tel `let` (perte du gain pour elle).

Recommandation : **A1** pour les `let`, **A2** pour `arenaMark` (une arène
alloue par construction, et l'eager init y est de toute façon payé).

#### Obligations de sûreté (à vérifier à l'implémentation)

1. **Toute allocation voit une région initialisée.** Chaque site du tableau
   `regionEnsure` précède l'appel. L'inventaire est fait sur l'IR émis
   (`grep -oE '@[a-z_0-9]+\(ptr %region'`), pas à la main : sur ce programme,
   92 symboles reçoivent `%region` en premier argument — 14 primitives runtime
   (`region_init/destroy/alloc/extend/owns`, `string_alloc_in`, `string_store`,
   `cell_recycle`, `owner_alloc/push/recycle_string/recycle_block`,
   `arena_mark/release`), les fonctions générées `yack_store_*`,
   `yack_owner_drop_*`, `yack_arena_keep__*` (qui transmettent toutes à une
   primitive déjà classée), et 359 appels Yack `yack__*` dont le premier
   argument est le slot du **callee** (initialisé par lui), pas la région de
   l'appelant. Aucune autre écriture de région n'existe.
2. **`%dest` est toujours initialisée** : `main` initialise
   `@yack_main_region` (`llvm_module.sml` ~321) ; un appel qui passe `%region`
   comme `dest` est précédé de `regionEnsure` (tableau) ; un appel échappant
   passe `%dest`, initialisé par induction ; une fonction `needsRegion=false`
   ne passe jamais `%region` (c'est la définition de `needsRegion` dans
   `stack_plan.sml`, inchangée).
3. **Chaque retour détruit exactement ce qui a été initialisé** : `destroy`
   est déjà appelé sur tous les chemins de retour (`llvm_function.sml` ~261,
   `llvm_tail.sml` ~565) ; gardé par `stack == null`, il ne fait rien quand
   rien n'a été initialisé. `destroy` ne remet pas le champ 0 à zéro : le slot
   n'est réutilisé que par le callee suivant, qui commence par `regionClear`.
4. **Boucles et `stacksave`** : l'en-tête de boucle d'une fonction
   auto-récursive garde son `yack_region_init` inconditionnel
   (`llvm_function.sml` ~195) ; les `ensure` du corps sautent ensuite. La
   réclamation ne change pas : rien ne rembobine au milieu d'une boucle
   aujourd'hui (le `init` d'en-tête ne fait qu'avancer le watermark), le
   `destroy` de retour rembobine au premier mark, donc ≤ tout mark d'en-tête.
5. **Marques d'arène** : `arenaMark` fait un `ensure` (A2) ; `arena_keep`
   passe par `storeValueIn(%region)` (tableau).
6. **Une seule initialisation par appel** : le test `stack == null` est le
   seul chemin vers `yack_region_init` dans une fonction ; aucun autre site
   n'appelle `init`. `regionClear` n'écrit que le champ 0.

### Option B — `regionEnsure` devant *tous* les appels runtime recevant `%region`

Plus simple à raisonner, mais elle initialise la région dans toute fonction qui
**drop** quelque chose (`yack_cell_recycle`, 54 sites dans ce programme), donc
`as_int` et `parse_number` — qui dropent leur argument et n'allouent que sur
erreur — paieraient l'init comme aujourd'hui. Gain ≈ 0. Rejetée.

### Option C — placement statique par branche

Il faudrait une variable de décision et un phi à chaque jointure : l'émetteur
est linéaire et ne connaît pas le graphe (`LlvmExpr` émet au fil de l'eau).
Un placement purement statique sur-initialiserait (deux `init` sur le même
slot déplacent le watermark vers le haut et perdent la réclamation du
premier), ce qui est pire que la garde dynamique. Rejetée.

### Coût / bénéfice

| | aujourd'hui | option A |
|---|---|---|
| chemin nominal sans allocation | 50 | 8 |
| chemin qui alloue | 50 | 8 + 4 + init (donc ~54 au premier site) |
| surface | — | 1 helper `B.regionEnsure`, ~10 sites d'émission, 6 gardes runtime, 1 sentinelle, 1 réordonnancement |

Gain attendu **3 400 à 4 600 instr/req** ; la stack passerait de 50 725 à
46 100–47 300 (le heap ne bouge pas : ces chemins n'existent qu'en stack).

### Second levier, distinct : les tests de propriétaire au drop

`yack_cell_recycle` (alwaysinline, 54 sites) décide, pour chaque cellule
détruite, si elle vit dans `%region`, dans `%dest` ou dans le root
(`logicalOf` ×2 + `yack_owner_push`). Ce n'est **pas** couvert par (b1) : les
fonctions concernées sont déjà `regionClear` seul.

Ordre de grandeur, par soustraction des deltas self mesurés :

| fonction | delta self stack−heap | dont init/destroy | reste (drop + args) |
|---|---:|---:|---:|
| `hof` d'`array_decode` (region-free, 32 appels) | 1 675 | 0 | 1 675 |
| `parse_array_items` (1 appel, boucle sur 32 items) | 2 410 | 44 | 2 366 |
| `parse_value'2` (region-free, 33 appels) | 2 197 | 0 | 2 197 |
| `as_int` | 1 472 | 1 408 | 64 |
| `parse_number` | 2 016 | 1 408 | 608 |

Soit **~6 200 instr/req** dans les tests de drop et le passage des arguments
`%region`/`%dest`, plus que (b1). Mais c'est le mécanisme qui rend le
réemploi possible : le supprimer, c'est ne plus recycler les blocs et laisser
la mémoire monter dans la requête. À traiter comme un sujet séparé (par
exemple : un test de plage unique au lieu de deux `logicalOf`, ou un cache du
« suis-je dans ma région » par fonction). `yack_reuse_ok` (réemploi à la
construction, 7 sites statiques, 1 `yack_owner_push` par requête) est
négligeable sur ce banc.

## Bilan après push (2026-11-19) et suites à faire

Comparaison 431a172 → 56b647e (`bench/request_cost.sh`, instr/req) :

| serveur | heap avant | heap après | stack avant | stack après |
|---|---:|---:|---:|---:|
| http_json | 39 619 | 39 588 | 53 723 | 42 136 (−21,6 %) |
| http_json fast | 27 482 | 27 155 | 31 888 | 25 569 (−19,8 %) |
| http_web | 13 921 | 13 925 | 15 597 | 13 149 (−15,7 %) |

Benchs CLI en stack : `option_result_json` −32 %, `json_roundtrip` −22 %,
`stdlib_json_ops` −21 %, `option_result_csv` −9 %.

Régression trouvée par bisection : 6338683 (un appelé qui n'écrit pas sa
destination reçoit le `%dest` de l'appelant) envoyait chaque cellule
recyclée par l'appelé (`list.length`) sur le chemin lent de
`yack_cell_recycle`. Corrigée par 2df4ce4 (`StackPlan.recyclesCells`) :

| bench (stack) | 431a172 | 56b647e | 2df4ce4 |
|---|---:|---:|---:|
| reuse/list_reverse | 13,07 M | 15,87 M | 13,07 M |
| cell_churn/churn | 137,0 M | 168,2 M | 129,8 M |
| alloc_churn/benchmark | 147,5 M | 170,9 M | 153,4 M |

À faire :

- [x] 2df4ce4 a été commité **sans** les suites : lancer sur le build MLton
      `test/run.sh`, `test/stack_mode.sh`, `test/stack_diff.sh`,
      `test/check_region_init.sh`, `test/tail_loop.sh`, `test/asan.sh`,
      `test/http_server.sh`. Fait : les 7 suites passent (`stack_diff.sh` :
      626 ok / 1 stack_reject allowlisté). `tail_loop.sh` compile aussi des
      binaires ASan : le lancer **sans** `ulimit -v`, sinon ASan ne peut pas
      réserver son espace d'ombre et chaque `asan run` échoue. Après nettoyages :
      `make yack`, `test/stack_mode.sh` et `test/run.sh` revérifiés PASS.
- [x] Remesurer `request_cost.sh` en stack sur http_json et http_web
      (attendu ≈ 42 100 et ≈ 13 150 instr/req) : vérifier que 2df4ce4 ne
      reprend pas le gain de 6338683. Fait : http_json **41 951 instr/req**,
      **144,1 allocs/req** (−0,35 % vs 42 100) ; http_web **13 264 instr/req**,
      **29,0 allocs/req** (+0,87 % vs 13 150). Écarts < 2 % : le gain est
      conservé. (`ROUNDS=1 DURATION=2 THREADS=2 WRK_CORES=1-2 SERVER_CORE=3`.)
- [x] `src/stack_plan.sml` ajoute une quatrième copie de `expressionType`
      (déjà dans `ownership.sml`, `lower_trace.sml`,
      `lower_escape_summary.sml`) : réutiliser `LowerTrace.exprType`. Fait :
      les 31 cas des deux définitions sont identiques, `LowerTrace.exprType`
      est exporté (structure sans signature opaque, déjà utilisé par
      `lower_guard.sml` et `lower_sprintf.sml`) et `src/lower_trace.sml` est
      compilé avant `src/stack_plan.sml` dans `yack.mlb` (lignes 56 et 67).
      La copie est supprimée, le site d'appel utilise `LowerTrace.exprType`.
- [x] Faute de frappe « unrewwed » dans le commentaire de
      `dest_pass_recycling_callee` (`test/stack_mode.sh`). Corrigé en
      « unrewound ».
- [ ] `alloc_churn` reste à +4 % sur 431a172 : la bisection montre +5 % à
      7dc7f6d (démarrage paresseux de la région dans les boucles terminales).
- [x] Commentaire `src/llvm_ctor.sml` ~152 : « dies with an earlier
      activation » → la cellule vit dans une région plus jeune que la
      destination ; parenthèses inutiles `Reuse.annotate (program)` dans
      `src/driver_commands.sml`. Fait : les deux modifications sont appliquées,
      sans changement de code.

## Binary trees : le stack perd (2026-11-20)

`bench/binary_trees/results.md` : en instructions, stack fait +23 % sur heap
quand `check` consomme l'arbre, +10 % quand il l'emprunte, et +14 % sur `fib`
qui n'alloue rien. Pistes, par gain attendu :

- [ ] **(1) Jeter sans parcourir.** Une valeur dont toutes les cellules vivent
      dans une région rembobinée juste après (région du tour d'une boucle
      terminale, région de la fonction à sa sortie) n'a pas besoin de
      `yack_drop_*` : le rembobinage la libère. Aujourd'hui le drop parcourt
      l'arbre et tente de recycler chaque cellule (`borrow.yack` : 413 M
      instructions dans `yack_drop_yack_data_tree`). Il faut prouver que la
      valeur ne contient aucune cellule hors région (racine, arena, `!T`
      venu de l'appelant) : s'appuyer sur l'analyse d'échappement.
- [x] **(2) Pas de région pour qui ne s'en sert pas.** `StackPlan.regionUnused` :
      fonction qui n'écrit jamais sa région et ne la passe à aucun appelé comme
      destination. L'appelé saute `regionClear`, l'appelant ne réserve pas de
      `callregion` et passe `poison`. Fait : `fib 32` stack 116,5 M → 102,4 M
      instructions (= heap) ; `borrow.yack` 1 137 M → 1 108 M ; `benchmark.yack`
      inchangé (994 M). Le prédicat est prudent : `make` est exclu parce qu'un
      appelé écrit sa destination, même quand l'appel s'échappe et reçoit
      donc `%dest` ; l'affiner sur `escaping` gagnerait `make`. Test :
      `region_unused_ir` (`test/stack_mode.sh`).
      Affiné (2026-11-20) : un appel `escaping` reçoit `%dest`, il ne compte
      plus contre `regionUnused` ; une fonction qui recycle elle-même une
      cellule garde sa région (`yack_cell_recycle` lit `%region`). `make`
      n'a plus de slot : `benchmark.yack` 994 M → 964 M (−3,0 %),
      `borrow.yack` 1 108 M → 1 078 M (−2,7 %). Garde-fou : `releaseCell`
      échoue à la compilation s'il est émis dans une fonction `regionUnused`.
- [x] **(3) Destination d'un recycleur récursif.** (écarté) Un appelé qui recycle
      reçoit le `%region` de l'appelant (2df4ce4) ; dans une récursion ce
      `%region` est vide et chaque `yack_cell_recycle` rate. Transmettre la
      destination où vivent les cellules (le `%dest` reçu) pour un appel
      récursif direct. **Essayé et écarté (2026-11-20)** : `benchmark.yack`
      964 M → 1 030 M (+6,8 %). Le recyclage réussit, mais la cellule repart
      par la liste libre de la région de `run`, et la réallocation par cette
      liste coûte ~33 instructions de plus par cellule que l'allocation par
      incrément qu'elle remplace. Ne pas retenter sans rendre la liste
      libre moins chère que le bump.
