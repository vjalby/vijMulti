# AFD dans vijMulti : note de reprise

Mise à jour le 30 décembre 2026. Travail sur la branche `CDA` (future 1.3.0) ; `main` reste sur la 1.2.2, à
publier en janvier.

**Ne rien mettre dans un dossier `temp/` à la racine du module** : `jmvtools::install()` le vide puis le
supprime. Les fichiers de travail sont dans `dev/`, à retirer avant la fusion dans `main`.

| Fichier | Contenu |
|---|---|
| `dev/AFD-notes.md` | cette note |
| `dev/cda.R` | prototype `cda()`, sans le classement |
| `dev/penguins.csv` | données de test (344 manchots) |
| `R/discrim.b.R`, `jamovi/discrim.*.yaml` | l'analyse du module |

Pour recréer le CSV (R >= 4.5) :
`write.csv(datasets::penguins, "dev/penguins.csv", row.names = FALSE, na = "")`

```r
source("dev/cda.R")
penguins <- read.csv("dev/penguins.csv", stringsAsFactors = TRUE)
cda(penguins, vars = c("bill_len", "bill_dep", "flipper_len", "body_mass"))

devtools::load_all(".")
discrim(data = penguins, vars = c("bill_len", "bill_dep", "flipper_len", "body_mass"), groupVar = "species")
```

## Où on en est

Fait : options, panneau, tableaux, calcul et cas extrêmes, en anglais. **Pas de graphique, de classement, de
page d'aide, de traduction ni de tests** pour l'instant.

## Objectif

Ajouter l'AFD à vijMulti pour disposer d'un module autonome (ACP, AFC, ACM, AFD) pour l'enseignement.
Une analyse **factorielle** d'abord (axes, cartes, corrélations), avec le classement en complément.
snowCluster propose déjà une LDA (autour de `MASS::lda`), mais ses « Normalized loadings » dépendent des
unités de mesure et ses sorties graphiques sont limitées.

## Décidé

- **Nom** : « Canonical Discriminant Analysis », nom interne `discrim`. Axes : « Function » en anglais, « Axe »
  en français.
- **Calcul** : `MASS::lda()`, le reste en calcul direct.
- **Variables** : « Grouping Variable » puis « Discriminating Variables » (terme de Stata), en français « Variable de
  groupe » et « Variables explicatives ».
- Tous les axes sont affichés, sans option de nombre de dimensions.
- **Signe** : sur chaque axe, le groupe dont le centroïde est le plus éloigné de l'origine est positif (le
  premier en cas d'égalité, par exemple deux groupes de même effectif).
- **Variables colinéaires** : erreur, car les coefficients ne sont pas uniques.

| Tableau | Défaut | Contenu |
|---|---|---|
| Case Summary | oui | total, exclues, complètes, avec et sans groupe |
| Group Statistics | non | N, moyenne, écart-type par variable, puis par groupe, et total |
| Tests of Equality of Group Means | non | Λ, η², F, ddl1, ddl2, p (p toujours en dernier) |
| Correlation Matrices | non | intragroupe combinée, puis totale |
| Covariance Matrices | non | intragroupe combinée, puis totale (ddl en note) |
| Group Covariance Matrices | non | un bloc par groupe ; vide pour un groupe d'une observation |
| Eigenvalues | oui | valeur propre (W⁻¹B), %, % cumulé, corrélation canonique, η² |
| Wilks' Lambda | oui | Λ, F de Rao, ddl1, ddl2, p |
| Standardized Coefficients | oui | réduction par l'écart-type intragroupe (SPSS, Stata) |
| Raw Coefficients | non | avec la constante |
| Correlations | totales seules | blocs « Total » et « Pooled Within-Group », une case chacun |
| Group Centroids | oui | |

Résultats en quatre groupes à sous-titre, comme la PCA de jmv : `descriptives`, `matrices`, `functions` (valeurs
propres, Wilks, coefficients, corrélations) et `scores`. « Case Summary » reste seul en tête.

Panneau, dans l'ordre des résultats : Descriptives | Matrices, Discriminant Functions | Coefficients,
Correlations with Functions | Canonical Scores.

Raisons à ne pas rediscuter sans argument nouveau :

- **Coefficients et corrélations dans deux tableaux** : construction de l'axe d'un côté, interprétation de
  l'autre.
- **Corrélations totales par défaut** : l'intragroupe retire les différences entre groupes que l'axe cherche à
  montrer, et la totale servira au cercle des corrélations. L'intragroupe est pourtant celle qui va avec les
  coefficients (matrice de corrélation intragroupe × coefficients standardisés). À expliquer dans l'aide :
  r_totale = r_intra × √(1 − η² variable) / √(1 − η² axe).
- **Pas de tableau des sommes de carrés W, B, T** : la décomposition T = W + B est vue en cours. « Covariance
  Matrices » montre W et T à leurs ddl près, B s'en déduit : (n − 1) × totale − (n − g) × combinée. À expliquer
  dans l'aide.
- **Pas de khi-deux de Bartlett** : le F de Rao est plus précis.
- **Pas de mention « exact » ou « approché »** sous Wilks : trompeuse à partir du deuxième axe. À dire dans
  l'aide.

## Proposé (à confirmer)

- **Graphiques** : observations par groupe, avec centroïdes et ellipses (par défaut) ; cercle des
  corrélations et biplot en option, décochés (rares hors tradition française ; `ade4` trace ce cercle).
- **Classement** : a priori proportionnels par défaut (égaux en option), matrices de confusion en
  resubstitution et en leave-one-out, l'une sous l'autre.
- **Test de Box** : à revoir avec le classement.
- **Hors première version** : QDA, sélection pas à pas, découpage apprentissage/test, axes à groupes de même
  poids, corrélations par groupe.

## Règles de calcul

Notations : n observations actives, g groupes, p variables (le rang, si elles sont colinéaires).

- Nombre d'axes : min(g − 1, p).
- μ = `svd^2 * (g - 1) / (n - g)` ; η² = μ / (1 + μ) ; corrélation canonique = √η².
- Variables réduites par l'écart-type **intragroupe** avant `lda()` : les coefficients obtenus sont alors les
  coefficients standardisés, et le seuil absolu `tol` de `lda()` ne rejette plus une variable à cause de son
  unité. Tester avant les variables constantes dans tous les groupes.
- **Piège `prior`** : dans `lda()`, cet argument change aussi les axes et les valeurs propres. Ajuster donc
  avec les a priori proportionnels (défaut) et réserver ceux de l'utilisateur au classement.
- **Second piège** : `predict(..., prior = )` décale l'origine des coordonnées. Prendre les coordonnées sans
  `prior`, les classes et probabilités avec.
- Leave-one-out : `lda(..., CV = TRUE, prior = )`. Test possible : comparer à une boucle qui retire chaque
  observation, à a priori fixés.
- Signe des axes : arbitraire dans `MASS` et dans le prototype, fixé dans le module (voir « Décidé »).
- Colinéarité : même seuil que `lda()` (plus petite valeur singulière <= 1e-4, variables réduites par
  l'écart-type intragroupe).

### Valeurs manquantes

Pour l'instant, les observations sans groupe sont seulement comptées : la projection viendra avec la carte.

| Il manque | Axes, tableaux du modèle | Coordonnées, carte | Classement |
|---|---|---|---|
| une variable explicative | exclue | exclue | exclue |
| le groupe seulement | exclue | projetée, « (Manquant) » | groupe prédit |
| l'étiquette seulement | incluse | point sans texte | incluse |

- « Corrélations totales » = tous groupes confondus, mais seulement sur les observations avec groupe.
- Les observations sans groupe n'entrent ni dans la matrice de confusion ni dans le leave-one-out.
- Groupe disparu après exclusion : avertissement. Erreur s'il reste moins de deux groupes, ou moins de p + g
  observations. Groupe d'une seule observation : accepté, écart-type vide (mais pas de leave-one-out).

### Un seul axe (deux groupes, ou une seule variable)

- Observations : axe 1 en abscisse, une ligne par groupe, points dispersés verticalement, centroïde.
- Cercle et biplot masqués, avec une note.
- Ignorer un « axe Y » réglé sur 2 au lieu de provoquer une erreur.

## Valeurs de référence (manchots, 4 variables, n = 342)

Signes du module ; le prototype donne les signes opposés sur les deux axes.

| Axe | μ | % | Corr. can. | η² |
|---|---|---|---|---|
| 1 | 15,0192 | 86,60 | 0,96828 | 0,93757 |
| 2 | 2,32306 | 13,40 | 0,83611 | 0,69907 |

| Test | Λ | F | ddl | χ² | ddl |
|---|---|---|---|---|---|
| 1 à 2 | 0,018785 | 528,87 | 8 ; 672 | 1341,45 | 8 |
| 2 | 0,300927 | 260,96 | 3 ; 337 | 405,30 | 3 |

| | Coef. std. 1 | 2 | Corr. totale 1 | 2 | Corr. intra 1 | 2 |
|---|---|---|---|---|---|---|
| bill_len | 0,2614 | 1,2368 | 0,5961 | 0,7320 | 0,2755 | 0,7429 |
| bill_dep | -1,1626 | 0,0235 | -0,8422 | 0,1450 | -0,3719 | 0,1406 |
| flipper_len | 0,5723 | -0,0895 | 0,9101 | 0,0482 | 0,4829 | 0,0561 |
| body_mass | 0,6007 | -0,7912 | 0,8398 | -0,1097 | 0,3651 | -0,1047 |

Centroïdes : Adelie (-3,289 ; -1,114), Chinstrap (-1,931 ; 2,950), Gentoo (5,105 ; -0,264).

Classement, a priori proportionnels : 4 erreurs en resubstitution (98,83 % de bien classés), 5 en
leave-one-out (98,54 %), toutes entre Adelie et Chinstrap. **SPSS et Stata prennent des a priori égaux par
défaut** (de mémoire) : aligner ce réglage avant de comparer.

Test de Box : manchots M = 78,30, F = 3,839 ; iris M = 146,663, F = 7,045 (ddl 20 ; 77567).

### Vérifié

Prototype :

- `ade4::discrimin` (η², corrélations totales) et `manova()` (Λ) : identiques, sur manchots et iris.
- Stata `candisc` (manchots) : mêmes résultats, y compris les F.
- `anova()` : F de l'égalité des moyennes identiques.
- Ajouter des lignes sans groupe ou changer d'unité ne change pas le modèle.

Module :

- Tous les tableaux identiques au prototype, au signe près (manchots) ; Λ global identique à `manova()`,
  aussi sur un exemple simulé à 5 groupes.
- Cas extrêmes : deux groupes, une seule variable, groupe disparu ou d'une seule observation, variable
  constante, colinéarité, trop peu d'observations, moyennes identiques, noms de variables avec espaces.

### Pas encore vérifié

- Test de Box contre SPSS (prototype seulement).
- Le classement, absent du prototype (les chiffres ci-dessus viennent directement de `MASS`).

## Plan d'implémentation

1. **Calcul, options et tableaux** : premier jet fait. Restent la relecture dans jamovi et les cas limites
   moins extrêmes.
2. **Graphiques** : repris de l'ACP, plus le cas à un seul axe. Module utilisable en cours à ce stade.
3. **Classement et export** : l'ajouter au prototype, le comparer à Stata, puis coordonnées et groupe prédit.
4. **Tests** : valeurs de référence en dur (pas d'`ade4` dans `Suggests`, il serait embarqué dans le `.jmo`),
   instantanés des graphiques, cas à deux groupes, groupe manquant, variables colinéaires.
5. **Finitions** : `jamovi/docs/discrim.md`, message d'aide jamovi 27/28, `fr.po`, `00refs.yaml` (MASS),
   `NEWS.md`, `CLAUDE.md`. `DESCRIPTION`, `0000.yaml` et le jeu Penguins sont faits.
