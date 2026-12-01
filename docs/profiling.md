# Profiler un programme Yack

`yack build --profile` instrumente chaque fonction Yack : elle compte ses
appels et accumule le temps qu'elle a passé à s'exécuter *elle-même*. À la
sortie du programme (y compris par `os.exit`), une table plate s'affiche sur
la sortie d'erreur :

```text
function                                          calls    self ms  self %      ns/call
-------------------------------------------------------------------------------
yack.crypto.rounds                                65540    1101.25  10.41%      16802.8
yack.crypto.extend_words                          65540     635.35   6.01%       9694.1
...
-------------------------------------------------------------------------------
function                                              0   10572.71 100.00%
```

C'est un profil *plat*, comme `gprof` : il répond à « combien de fois chaque
fonction est appelée, et combien de temps elle y passe », pas à « qui appelle
qui ».

## Usage

```sh
./yack build --profile --release src/main.yack app
./app > resultat.txt 2> profile.txt   # la table part sur stderr
```

`--release` est recommandé : sans lui le build est en `-O2`/`-O0` et les
chiffres ne représentent pas le programme de production.

## Ce que mesurent les chiffres

- **calls** : nombre d'entrées dans la fonction. Une récursion terminale
  transformée en boucle compte **une** entrée, pas une par tour.
- **self ms** : temps CPU passé dans le corps de la fonction, hors appels
  sortants. Le temps d'une fonction inlinée est attribué à la fonction qui la
  contient.
- **ns/call** : `self` divisé par les appels, pour repérer une fonction chère
  *par appel* plutôt qu'une boucle chaude.

Le temps vient du compteur de cycles (`rdtsc`), converti en nanosecondes avec
l'horloge monotone entre le départ et l'affichage.

## Limites, mesurées

**L'instrumentation empêche l'inlining des fonctions instrumentées**, comme
`gcc -pg`. Une fonction de trois instructions qui était inlinée puis repliée
par LLVM devient un appel réel payé deux `rdtsc` : sur le banc SHA-256
(128 Mio), le build profilé passe de 0,85 s à 423 s. Conséquence : la table
surévalue les petits helpers (`mask32`, `add32`, `rotr`) et sous-estime le
corps des grosses fonctions. Utilisez-la pour classer des fonctions
appelées, pas pour des durées absolues ni pour arbitrer un micro-benchmark.

Autres limites :

- la récursion non terminale réutilise le créneau de la fonction en cours ;
  si la pile d'identifiants déborde (4096), le découpage se dégrade ;
- un `abort` (index hors bornes, débordement) perd le temps de la fonction
  interrompue ;
- le coût par appel est mesurable : ~40 ns sur cette machine (`rdtsc` à
  17 ns pièce), donc un programme qui appelle beaucoup de petites fonctions
  ralentit nettement.

Aucun code n'est émis quand `--profile` est absent : l'IR est identique au
build normal.

## Pourquoi pas d'échantillonnage par pile ?

Une première version échantillonnait `SIGPROF` à 100 Hz et remontait la
chaîne de frame pointers (aucun coût par appel, forme du code inchangée).
Elle a été abandonnée pour deux raisons mesurées :

- Yack abaisse la plupart des appels en appels terminaux, qui effacent la
  frame native par construction : la pile observée est plate ;
- les helpers du runtime n'ont pas de frame pointer, et sans borne de
  fonction connue à l'édition de liens une adresse ne peut pas être validée.

Un flamegraph (piles complètes) demanderait une pile d'ombres instrumentée,
avec un `pop` explicite avant chaque appel terminal : chantier séparé.
