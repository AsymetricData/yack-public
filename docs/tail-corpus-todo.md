# Tail corpus: reste à faire

État au 2026-11-19 (branche `fix/tail-corpus`, mergée dans develop).

## Fait

- `tail_corpus` : 11 -> 0 fonction qui ouvre `loop.stack` et garde un appel à
  elle-même. `MAX_SELF_CALLS` passe de 4 à 0. `string.join_from` ne s'appelle
  plus (réécrite dans la migration de `string.yack`).
- Stdlib réécrite pour que l'appel terminal devienne une boucle :
  `fs.internal_entries`, `fs.internal_list_dir_from`,
  `json.internal_chunks_array_from`, `json.internal_chunks_object_from`,
  `net.internal_collect`, `net.internal_connect`, `os.env_pairs`,
  `process.internal_chunks`.
- Garde `src/llvm_tail.sml` :
  - un champ scalaire (ou `c_ptr`) lu dans une vue est copié par valeur,
    donc accepté comme argument terminal (`scalarLoadType`) ;
  - `bytes_to_string` / `bytes_to_string_range` (noms exacts) rendent une
    chaîne neuve possédée : acceptés comme `stringProduces`.
- Nouveau test piège `test/tail_trap_field_scalar.yack` (heap + stack).
- Stdlib : `alpage.scan_from` est devenue une boucle. L'inspection est isolée
  dans une fonction locale `scan_inspect` ; les tables de routes sont des
  emprunts immuables paramètres de `scan_from` (racines), et l'état ne porte
  plus ces tables. Comportement inchangé (405, exact avant pattern, params).
- Garde `src/llvm_tail.sml` : `pointerFreeType` accepte comme argument
  terminal une valeur sans pointeur : scalaires, `TFun`, records et tuples de
  ces types, `option`/`result` inline dont toutes les charges sont sans
  pointeur. Preuve :
  - Yack n'a pas de closure à capture (`src/local_fun.sml`) : un `TFun` est
    une adresse de code statique ;
  - records et tuples sont des structs LLVM par valeur ; une donnée est une
    struct si `InlineData.isInline`, sinon un `ptr` (`src/llvm_types.sml`),
    et `pointerFreeType` teste le même prédicat ;
  - `llvm.stackrestore` et le rewind de région ne libèrent que la mémoire du
    tour ; des bits copiés sur le backedge ne pointent pas dedans.
  Une donnée en boîte (dont `--inline-data=off`) reste hors de la règle.
- Test `test/tail_trap_inline_copy.yack` : `walk_fun` passe un champ `TFun`
  lu dans un local emprunté, `walk_opt` une `cell option` construite depuis
  ce champ. Le compilateur d'avant gardait l'appel dans les deux cas. Heap et
  stack, ASan ; la variante `--inline-data=off` boucle aussi (l'option en
  boîte passe par la règle `Ctor` destination) et ASan le vérifie.
- `run_from` (alpage et web) : couche `has_after` = appel du reste de la
  chaîne puis hook, non terminale par nature ; profondeur bornée par le
  nombre de middlewares (AGENTS.md §1). Nommées dans `TAIL_ALLOWED` et
  rapportées par `tail_allowed:` hors plafond.

## Vérifié

- 2026-11-19, sous `systemd-run MemoryMax=4G`, `ulimit -v 4000000` sauf
  ASan : `run.sh`, `tail_loop.sh` (ASan), `stack_mode.sh`, `stack_diff.sh`
  (614 ok), `asan.sh`.

## Reste

Rien sur le corpus. Cible atteinte : compteur à 0 + 2 exceptions nommées.

## Ménage

- Worktrees `yack-wt/tail-grow` et `yack-wt/tail-loop` : réimplémentations
  des segments non commitées, obsolètes depuis `feat/stack-grow`. À
  supprimer après accord.
- `opencode serve --service` garde les MCP de chaque session (OOM du
  2026-11-18) : le relancer régulièrement.
