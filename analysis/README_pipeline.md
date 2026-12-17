# FBI pilote : pipeline d'analyse restructuré

## Installation

Dézippez **dans le dossier `analysis/`** du projet : cela crée `analysis/scripts/` et
`analysis/functions/` à côté de vos `analysis/figures/` et `analysis/tables/`.

```
analysis/
  scripts/
    run_all.R                    lance tout, pour les deux jeux de participants
  functions/
    00_setup.R                   paquets, graine, jeux de participants, dossiers de sortie
    functions.R                  fonctions réutilisées (analyses, graphiques, LMM)
    01_import_nettoyage.R        import, nettoyage, jointure des covariables
    02_selfloc.R                 auto-localisation : ANOVA, post hoc, figures
    03_selfloc_z.R               auto-localisation en scores z
    04_questionnaires.R          Q1 à Q4 : analyses + figures
    05_LMM_selfloc.R             modèles mixtes sur l'auto-localisation
    06_LMM_questionnaires.R      modèles mixtes sur Q1 à Q4
    07_perception_synchronie.R   perception de la synchronie (groupe et individuel)
    08_forest_plots.R            les deux forest plots des questionnaires
```

## Lancer

```r
source("analysis/scripts/run_all.R", encoding = "UTF-8")
```

- Chaque script de `functions/` peut aussi être lancé seul : il charge lui-même
  l'import et la configuration (jeu de participants par défaut : `all`).
- Pour un seul jeu : `current_set <- "excl_P1_P4"` avant de sourcer un script.
- `run_all.R` fait tourner chaque script dans un environnement vierge : si ça passe,
  l'ordre d'exécution suffit à reproduire les résultats.

## Deux jeux de participants

| `current_set` | Participants | Suffixe des fichiers |
|---|---|---|
| `all` | P1 à P18 | `_P1-18` |
| `excl_P1_P4` | P5 à P18 | `_P5-18` |

Sorties séparées : `analysis/figures/<jeu>/`, `analysis/tables/<jeu>/`,
`analysis/results/<jeu>/` (objets `.rds` + journal console `console_<jeu>.txt`).
Jeux modifiables dans `ANALYSIS_SETS` (`00_setup.R`).

## Wilcoxon

Un seul appel avec correction de Bonferroni donne les deux p-values, gardées dans les
tableaux : `p_uncorrected` (sans correction) et `p_bonferroni`
(`analysis/tables/<jeu>/wilcoxon_<variable>_<jeu>.docx` et `.csv`).

## Perception de la synchronie (`07_perception_synchronie.R`)

Données : essais « courts » (`0_short` ... `1000_short`). La limite P15 est réglée par
`PERC_3TRIALS_FROM` dans `00_setup.R`.

- **Niveau groupe, à partir de P15 (3 essais)** : `global_async_perc_P15-18.png`.
- **Niveau individuel, à partir de P15** : un graphique par participant,
  `async_perc_P15.png` ... `async_perc_P18.png`.
- **Avant P15 (1 essai par délai)** : graphique en facettes Oui/Non,
  `indiv_async_perc_P1-14.png` (ou `P5-14` pour le jeu sans P1 à P4).
- Tableaux : proportion de réponses « synchrone » par participant et par délai, et au
  niveau du groupe (moyenne et écart type entre participants).

Les participants concernés sont déterminés à partir du numéro, et le script avertit si
le nombre d'essais par délai n'est pas celui attendu (1 avant P15, 3 ensuite).

## Forest plots (`08_forest_plots.R`)

Les deux versions de votre code (délais en lignes, puis questions en lignes), reprises
telles quelles : `forest_plot_questions_FBI_<jeu>.png` et
`inv_forest_plot_questions_FBI_<jeu>.png`. Seul changement : `size` devient
`linewidth` dans `element_line()` (ancienne syntaxe de ggplot2).

## Points corrigés par rapport aux anciens scripts

1. Le script ne tournait pas de haut en bas : `wilcoxSLsync` / `wilcoxSLsyncZ` étaient
   utilisés avant d'être créés (ils existaient grâce à une session précédente).
2. Jointure des covariables : `merge()` réordonne les lignes, puis `synchrony` était
   copiée depuis l'objet d'avant la fusion (risque de décalage). Remplacé par
   `left_join()`, avec contrôle du nombre de lignes.
3. `cohens_d` calculé sur la colonne `selfloc` dans les sections Q1 et z : il est
   maintenant calculé sur la variable analysée.
4. Figures de l'auto-localisation : `trial_speed_selfloc` enregistrait `trial_plot`
   au lieu du graphique vitesse × asynchronie ; `indiv_plot_sync_speed` n'existait pas.
5. Perception de la synchronie : sur les graphiques P15 et P16, il manquait un `+` avant
   `labs()` (étiquettes et thème non appliqués), `ggsave()` enregistrait
   `global_perc_sync` au lieu du graphique du participant, et les niveaux du facteur
   `participants` de P16 valaient `"P15"`. Les noms de fichiers disaient « P1-15 » alors
   que les données allaient jusqu'à P16.
6. Étiquettes « mean ± SE » alors que les barres étaient des écarts types : les
   étiquettes suivent maintenant le calcul (`err = "sd"` ou `"se"`).
7. LMM `selfloc` : `anova(m0, m1, m2, m3)` comparait m2 (âge) et m3 (CDS), non
   emboîtés. Remplacé par des suites emboîtées (m0>m1>m2 ; m1>m3) + AIC/BIC pour tous.
   Tous les modèles sont ajustés sur les mêmes lignes.
8. `set.seed()` unique : bootstrap Friedman et bootstrap des LMM reproductibles.
9. Participants : plus de listes P1 à P17 écrites à la main : tout vient de
   `ANALYSIS_SETS`.
10. Les analyses Q1 à Q4 partent des mêmes données (essais avec Q1 à Q4 renseignés).
    L'ancien script LMM les restreignait aussi aux essais avec `selfloc` non manquante :
    les résultats des LMM questionnaires peuvent donc changer légèrement.
11. `library()` regroupés dans `00_setup.R`. `Rmisc` n'est plus chargé (il masque des
    fonctions de dplyr), `psych` est appelé avec `psych::`.

## À vérifier de votre côté

- Le fichier de données contient bien les 18 participants (`DATA_FILE` dans `00_setup.R`).
- `Age_centered` (fichier questionnaires) a été recalculé avec les 18 participants.
  Pour le jeu `excl_P1_P4`, il reste centré sur le groupe complet : seule l'ordonnée à
  l'origine change, pas l'effet de l'âge.
- Paquets : `uvr add see` (figures de diagnostic des LMM). Le script s'arrête avec la
  liste des paquets manquants s'il en manque d'autres.
- Paquets que ce pipeline n'utilise plus (à retirer de `uvr.toml` si aucun autre script
  ne s'en sert) : `epitools`, `Rmisc`, `multcomp`, `rcompanion`, `broom`.
- Durée : le bootstrap des LMM (`LMM_BOOT_ITER = 1000`) est la partie longue.
  `LMM_BOOT_ITER <- 0` dans `00_setup.R` pour un essai rapide.
- Dans `02_selfloc.R`, l'analyse « vitesse × asynchronie » (ANOVA + Tukey sur les essais)
  traite les essais comme indépendants : exploratoire seulement. Un LMM avec
  interaction serait l'analyse valide.
- Graphique de groupe de la perception : comme dans votre code, la moyenne et l'écart
  type portent sur tous les essais (réponses 0/1) des participants P15 et suivants,
  donc la barre d'erreur peut dépasser l'intervalle 0-1. Calculer la proportion de
  chaque participant puis la moyenne et l'écart type entre participants est une
  alternative (le tableau `perception_groupe_*.csv` le donne déjà).

## Non repris

Les courbes « simulées » de dérive de l'ancien script : elles contiennent des
**données inventées** (autres patients, PPPD). À garder dans un script d'illustration à
part, clairement marqué comme fictif, et à ne pas mélanger aux analyses.
