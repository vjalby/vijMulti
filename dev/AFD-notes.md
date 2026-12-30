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

Fait : options, panneau, tableaux, calcul et cas extrêmes, en anglais. Graphiques faits : carte des observations, cercle des corrélations, histogrammes et densités. Classement : matrices de confusion et tableau des observations faits. Tests automatiques
faits (`tests/testthat/test-discrim.R` : valeurs SPSS, `MASS`, cas limites, 5 images). Aide faite (`jamovi/docs/discrim.md`, message pour jamovi 27/28).
**Pas de traduction** pour l'instant.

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
| Equality of Group Means | non | Λ, η², F, ddl1, ddl2, p (p toujours en dernier) |
| Correlation Matrices | non | intragroupe combinée, puis totale |
| Covariance Matrices | non | intragroupe combinée, puis totale (ddl en note) |
| Group Covariance Matrices | non | un bloc par groupe ; vide pour un groupe d'une observation |
| Eigenvalues | oui | valeur propre (W⁻¹B), %, % cumulé, corrélation canonique, η² |
| Wilks' Lambda | oui | Λ, F de Rao, ddl1, ddl2, p |
| Standardized Coefficients | oui | réduction par l'écart-type intragroupe (SPSS, Stata) |
| Raw Coefficients | non | avec la constante |
| Correlations | totales seules | blocs « Total » et « Pooled Within-Group », une case chacun |
| Group Centroids | oui | |

Résultats en cinq groupes à sous-titre, comme la PCA de jmv : `descriptives`, `matrices`, `functions` (valeurs
propres, Wilks, coefficients, corrélations, centroïdes), `plots` (dans l'ordre du panneau : observations, cercle,
histogrammes, densités), et `classification`. « Case Summary » reste seul en tête.

Panneau, dans l'ordre des résultats : Descriptives | Matrices, Discriminant Functions | Coefficients,
Correlations with Functions | Canonical Scores, puis une section repliée « Plots » :
Canonical Plots (Observations, Variables) | Canonical Axes, Distribution Plots, et Colors (la palette). Ensuite, une section repliée
« Classification » (Tables | Prior Probabilities), puis les réglages d'apparence.

Graphiques :

- **Carte des observations** (cochée, faite) : même échelle sur les deux axes, losange au centroïde, ellipses au
  taux réglable (95 %) : contour de la loi normale de même moyenne et covariance que le groupe (khi-deux, donc
  indépendant de l'effectif), aucune sous 3 observations. Observations sans groupe projetées, « (Missing) ».
  Ni étiquettes ni taille de points réglable (trop d'observations). Erreur si les axes sont égaux ou inexistants.
  Un seul axe : les densités la remplacent d'office.
- **Zones de classement** (« Classification regions », décochées, faites ; la carte territoriale de SPSS) : en fond de
  la carte, polygones exacts, selon les a priori choisis. La case est donc dans la section « Classification », sous
  « Prior Probabilities », et le tableau des a priori s'affiche avec elles.
  Caption par défaut de la carte : le type d'a priori (rien sans les zones). Ellipses réduites à leur contour. Plus de
  deux fonctions : zones calculées sur les deux axes affichés, avec avertissement. À signaler dans l'aide de la carte.
- **Cercle des corrélations** (décoché, fait) : corrélations totales, mêmes axes que la carte, présentation de l'ACP
  avec couleur et taille fixes. Un seul axe : pas de cercle, avertissement.
- Les titres d'axes saisis ne servent qu'à la carte et au cercle, pas aux histogrammes ni aux densités.
- **Histogrammes** (décochés, faits) : une ligne par groupe, une colonne par fonction, en densité, classes d'un
  demi-écart-type intragroupe, même échelle partout, trait au centroïde. « Number of functions » : 2 par défaut,
  limité sans erreur aux fonctions existantes ; commun aux densités.
- **Densités superposées** (décochées, faites) : un panneau par fonction, trait au centroïde, légende. Pas de
  courbe pour un groupe sans dispersion (une observation). Difficile à lire au-delà de 5 ou 6 groupes.
- **Pas de densité empirique sur les histogrammes** (graphique à part). Idée pour plus tard : la courbe normale.
- **Pas de biplot** : seuls candisc (corrélations) et JMP (coefficients) en font un, avec des flèches différentes.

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
- **« % of Variance » conservé** (terme de SPSS). À expliquer dans l'aide : c'est la part de l'axe dans la variance
  entre les groupes, dans la métrique intragroupe (μₖ / Σμ), et non une part de la variance totale comme en ACP.
  Ne pas confondre avec η², part de la variance de l'axe expliquée par les groupes (manchots, axe 1 : 86,6 % et
  93,8 %).
- **Pas de khi-deux de Bartlett** : le F de Rao est plus précis.
- **Pas de mention « exact » ou « approché »** sous Wilks : trompeuse à partir du deuxième axe. À dire dans
  l'aide.

## Proposé (à confirmer)

- **Classement** : a priori **égaux** par défaut (décidé le 30/12/2026, comme SPSS, SAS et Stata ; snowCluster :
  proportionnels, sans choix), proportionnels aux effectifs en option. Sur `Pima` (355/177), les proportionnels
  gagnent 0,6 point au total mais ne reconnaissent que 57,6 % des diabétiques, contre 74,0 %. Matrices de
  confusion en resubstitution (cochée) et en leave-one-out (décochée), effectifs et % de bien classés, précédées
  d'un tableau N / a priori par groupe : **fait**. Leave-one-out par formule directe (`.crossValidate`), a priori inchangés, identique à
  `lda(CV = TRUE)` et à une boucle ; une observation seule dans son groupe n'est pas classée (note).
- **Fonctions de classement** (décochées, faites ; Fisher cité en note sous le tableau, pas dans le titre : le nom prête à
  confusion avec les fonctions discriminantes) : une colonne par groupe, unités d'origine, constante avec
  ln(a priori). Coefficients non interprétables un par un.
- **Tableau des observations** (décoché, fait) : numéro de ligne, groupe réel, groupe prédit (astérisque si erreur),
  probabilités du modèle complet (pas du leave-one-out : à dire dans l'aide),
  D² au centroïde du groupe prédit et P(>D²) (jamais « p » seul, qu'on prendrait
  pour la probabilité d'appartenance ; khi-deux, ddl = nombre d'axes), comme SPSS : une petite valeur signale une
  observation atypique, même classée avec certitude (manchots, ligne 294 : D² = 16,61, p = 0,0002) ; 100 premières lignes, comme l'ACP
  et l'ACM. « Misclassified only » : seulement les erreurs,
  titre « Misclassified Observations » et pas d'astérisque. Observations sans groupe : prédites, sans astérisque.
- **Test de Box** (décoché, fait) : dans « Matrices », approximation F seule. Un groupe à covariance singulière
  (trop petit, variable constante) : tableau vide et note qui le nomme (SPSS teste les autres groupes).
- **Enregistrement** (fait) : section « Save », tout à la fin comme dans l'ACP et l'ACM. Groupe prédit, coordonnées (toutes
  les fonctions), probabilités, D² et P(>D²), pour toutes les observations complètes, avec ou sans groupe. Pas de
  groupe prédit en leave-one-out (la validation croisée juge la règle, pas chaque observation).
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
  l'écart-type intragroupe). Presque colinéaire (tolérance intragroupe 1 − R² < 0,001, seuil de SPSS de mémoire) :
  avertissement qui nomme les variables, l'analyse continue.

### Valeurs manquantes

Les observations sans groupe sont projetées sur la carte, sans entrer dans le modèle.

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

- Décidé le 30/12/2026 (fait), à la place des densités et du cercle masqué : chaque option a sa version à un axe
  (`.obsplot1()`, `.varplot1()`), comme `candisc`. Observations : une ligne par groupe et « (Missing) », intervalle
  au niveau des ellipses, zones en bandes, pas de légende. Variables : une ligne par variable, points et non flèches.
  SPSS et MASS passent aux histogrammes ; JMP garde sa carte avec un second axe fictif (écarté).
- Vérifié avec JMP (penguins, `sex`) : mêmes résultats, au signe de l'axe près.
- Un « axe Y » réglé sur 2 est ignoré, sans erreur (fait).

### Revus et laissés tels quels (30/12/2026)

- Beaucoup de groupes (30, ou 94 avec une variable continue déclarée nominale) : illisible mais correct.
- Séparation extrême : carte réduite à un trait (échelle commune), seulement avec des données artificielles.
- Pondération jamovi : ignorée, `weightsSupport = 'none'`, jamovi affiche lui-même l'avertissement.
  Ne pas passer à `'auto'` : jamovi duplique les lignes et la copie de la ligne 1 s'appelle « 11 », donc
  l'enregistrement écrirait dans la vraie ligne 11 ; et des poids de sondage fausseraient les tests.
- 50 000 observations : moins de 2 s.
- Pas de test de normalité (30/12/2026), et l'aide ne renvoie plus à Descriptives, qui ne vérifie que chaque variable
  séparément. Ne pas renvoyer non plus à la MANCOVA de jamovi : son test (mvnormtest) et son Q-Q plot portent sur les
  données brutes, sans tenir compte des groupes, et le test rejette trop souvent (45 % au seuil de 5 % pour un groupe de
  50 et 4 variables normales, simulé). Idée pour plus tard : Q-Q plot des distances de Mahalanobis de chaque
  observation à son groupe.

### Écart temporaire avec vijPlots (30/12/2026)

`R/utils.R` a ici une ligne de plus que dans vijPlots : `margin = ggplot2::margin(t = 12)` dans `plot.caption`
(`vijTitleAndLabelFormat()`), pour détacher la légende du titre de l'axe. À reporter dans vijPlots ; d'ici là, son
`build.R` signale que les deux fichiers diffèrent.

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

Classement, a priori égaux : 4 erreurs en resubstitution comme en leave-one-out (98,83 %).
A priori proportionnels : 4 erreurs en resubstitution (98,83 % de bien classés), 5 en
leave-one-out (98,54 %), toutes entre Adelie et Chinstrap. **SPSS et Stata prennent des a priori égaux par
défaut** : aligner ce réglage avant de comparer.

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

- **SPSS** (manchots, sortie du 28/12/2026, a priori égaux) : tout concorde aux 3 décimales affichées, signes
  compris : moyennes, écarts-types, covariances et corrélations, test de Box (ddl2 = 185535,378), valeurs propres, Λ,
  coefficients, corrélations intragroupe, centroïdes, fonctions de classement, matrice de confusion, et pour les
  342 observations : groupe prédit, P(D>d) (ddl = 2 = nombre d'axes), probabilités, D² et scores.
- Classement et leave-one-out : identiques à `MASS` et à une boucle (manchots, iris, `Pima`).

### Pas encore vérifié

- Contre SPSS : leave-one-out, a priori proportionnels et observations sans groupe (absents de cette sortie).

## Plan d'implémentation

1. **Calcul, options et tableaux** : premier jet fait. Restent la relecture dans jamovi et les cas limites
   moins extrêmes.
2. **Graphiques** : repris de l'ACP, plus le cas à un seul axe. Module utilisable en cours à ce stade.
3. **Classement et export** : l'ajouter au prototype, le comparer à Stata, puis coordonnées et groupe prédit.
4. **Tests** : valeurs de référence en dur (pas d'`ade4` dans `Suggests`, il serait embarqué dans le `.jmo`),
   instantanés des graphiques, cas à deux groupes, groupe manquant, variables colinéaires.
5. **Finitions** : `jamovi/docs/discrim.md`, message d'aide jamovi 27/28, `fr.po`, `00refs.yaml` (MASS),
   `NEWS.md`, `CLAUDE.md`. `DESCRIPTION`, `0000.yaml` et le jeu Penguins sont faits.
