# Canonical Discriminant Analysis

## Overview

Canonical Discriminant Analysis (CDA) is used to study differences between two
or more predefined groups on the basis of several continuous variables.

It finds **linear combinations** of these variables, called **discriminant
functions** (or canonical axes), that maximize the separation between groups
relative to the variation within groups. They are ordered from the most to the
least discriminating.

The maximum number of functions is the smaller of the number of variables and
the number of groups minus one.

The analysis answers two questions:

- **Description** — which variables separate the groups, and which groups
  differ? See the functions and the plots.
- **Classification** — to which group does an observation most likely belong,
  given its measurements? See the confusion matrix.

*Canonical* discriminant analysis refers to the first question. Answering the
second one with the same functions is known as *linear discriminant analysis*
(LDA).

## When to use it

Use it when the groups are known in advance (species, diagnoses, types of
customers) and described by several continuous variables.

- To describe observations without predefined groups, use
  [Principal Component Analysis](principal.md).
- To test whether the group means differ, with factors and covariates, use
  jamovi's **MANCOVA**, under **ANOVA**.

For descriptive purposes, the functions and the plots do not require normality.
The tests and the classification probabilities assume that:

- the variables follow a multivariate normal distribution within each group;
- their covariances are the same in all the groups (see Box's M test);
- the observations are independent.

## Options

### Variables

- **Grouping Variable** — the categorical variable defining the groups (at
  least two).
- **Discriminating Variables** — the continuous (or ordinal) variables used to
  separate them.

Observations with a missing value in one of the **Discriminating Variables** are
left out. Those where only the group is missing are not used to compute the
functions, but they are plotted, in gray, and classified. Use this to predict
the group of new observations. Data weights are ignored.

**Variable descriptions as names** uses the description of each variable, set in
the data tab, instead of its name.

### Tables

- **Case summary** — the observations used and left out.
- **Group statistics** — the size, means and standard deviations of the groups,
  and of all the observations used.
- **Equality of group means** — a one-way ANOVA for each variable.
- **Correlations**, **Covariances**, **Group covariances** — see Matrices.
- **Box's M test** — are the covariances the same in all the groups?
- **Eigenvalues**, **Wilks' Lambda** — the importance of the functions, and
  their tests.
- **Coefficients** — **Standardized**, to compare the variables, or **Raw**
  (with a constant), to compute the scores from the original variables.
- **Correlations with Functions** — **Total** or **Within-group**.
- **Group centroids** — the mean scores of each group.

### Plots

- **Observations** — the map of the observations on two functions, with the
  **Group centroids** and an ellipse around each group. If the variables are
  normally distributed, an ellipse contains about 95% of its group; the
  percentage can be changed. It is not a confidence region for the centroid.
- **Variables** — the correlation circle.
- **X-Axis** and **Y-Axis** — the two functions shown on these plots.
- **Histograms** and **Densities** — the distribution of the scores in each
  group, for the first functions (**Number of functions**).

With a single function (two groups, or one variable), these plots have a single
axis, and **X-Axis** and **Y-Axis** are ignored:

- **Observations** shows one row per group. An interval replaces the ellipse,
  with the same percentage. Within a row, the height of the points has no
  meaning: it only keeps them apart.
- **Variables** shows the correlation of each variable with the function.

The **Palette** colors the groups. The other settings are described in
[Colors and titles](topics/appearance.md).

### Classification

- **Classification functions**, **Confusion matrix**, **Cross-validation** and
  **Observations** — see Results. **Observations** is limited to the first 100
  observations. Those assigned to a wrong group are marked with an asterisk;
  **Misclassified only** lists nothing but them (the first 100).
- **Prior Probabilities** — the probability of each group before looking at the
  measurements. They only change the classification, not the functions.
  - **Equal** — no group is favored.
  - **Proportional to group sizes** — favors the large groups. Use it only if
    the sizes in the sample reflect those in the population.
- **Classification regions** — colors the observation plot according to the
  group predicted at each place (the *territorial map* of SPSS).

### Save

Adds columns to the data set: the **Predicted Group**, the **Canonical Scores**,
the **Posterior Probabilities** and the **Distance to Predicted Group** (D² and
P(>D²)).

## Results

### Matrices

The **pooled within-group** matrix measures how the variables vary together
inside the groups; the **total** matrix uses all the observations with a
group, taken together.

A significant **Box's M Test** says that the covariances differ between the
groups. It is very sensitive to large samples and to non-normal variables: do
not give up the analysis on this test alone. Compare the **Group covariances**
and the size of the ellipses, and check the classification.

The test uses the F approximation, as in SPSS. The MANCOVA of jamovi uses the
chi-square approximation: its statistic differs, but the p-values are usually
close.

### Eigenvalues and Wilks' Lambda

- **Eigenvalue** — the ratio of between-group to within-group variation along
  the discriminant function. A large eigenvalue indicates good separation
  between the groups.
- **% of Variance** — the share of the separation between the groups due to the
  function. It is *not* a share of the variance of the data, as in a PCA: a
  function can have 90% and still separate the groups poorly.
- **η²** — the share of the variance of the scores due to the differences
  between the groups, from 0 (none) to 1 (complete separation). It is the
  square of the **Canonical Correlation**, and tells how well the function
  separates the groups.
- **Wilks' Lambda** — the first line tests all the functions together, the next
  one without the first function, and so on. A line that is not significant
  means that the functions it tests show no clear separation. The lower Λ, the
  better the separation. The test uses Rao's F approximation; SPSS uses a
  chi-square approximation instead.

### Coefficients and Correlations

- The **standardized coefficients** indicate the relative weight of each variable
  in the functions, *taking the others into account*. The variables are
  standardized by their pooled within-group standard deviations. When variables
  are correlated, their individual roles are harder to distinguish, and a
  coefficient can be low or change sign.
- The **correlations** show the link of each variable with the function *on its
  own*. Use them to name the functions. **Total** correlations reflect both
  within-group and between-group variation; **Within-group** ones (the
  *structure matrix* of SPSS) are computed after removing the differences
  between the group means.

The **Correlation Circle** shows the total correlations. The closer an arrow to
the circle, the better the two functions represent the variable.
With a single function, the plot shows them on one axis, from -1 to 1.

### Group Centroids and Observation Plot

The scores have a mean of 0 and a pooled within-group variance of 1: a distance
of 3 between two centroids is three within-group standard deviations. Groups
whose ellipses hardly overlap are well separated.

The sign of each function is arbitrary, and may be reversed in another program.
Here, the group centroid farthest from the origin has a positive score.

The **regions** follow the prior probabilities. With more than two functions,
they only use the two shown, whereas the classification uses all of them: a
point can then lie outside the region of its predicted group.
With a single function, the regions are bands: a point outside the band of its
group is misclassified.

### Classification

- The **Confusion Matrix** compares the actual groups with the predicted ones.
  It is optimistic, because the observations classified are those used to
  compute the functions.
- The **Cross-Validated Confusion Matrix** classifies each observation with
  functions computed without it (leave-one-out). It is a better estimate of the
  results on new observations. Compare its percentage with simple baselines,
  such as random assignment or assigning every observation to the largest
  group.
- **Classification Function Coefficients** — Fisher's functions, one per group.
  To classify a new observation, multiply, for each group, each variable by its
  coefficient, sum the products and add the constant. The group with the highest
  result is the predicted one. Use as many decimal places as possible to avoid
  rounding errors. These coefficients are not meant to be interpreted.

The **Classification of Observations** table reports classification results for
observations with complete discriminating variables, including those without a
known group. These results are not cross-validated.

- **D²** — the squared Mahalanobis distance between the observation and the
  centroid of its predicted group, in the discriminant space only.
- **P(>D²)** — the proportion of this group expected to be farther from the
  centroid, under the normal model: the upper-tail probability of a chi-square
  distribution, with as many degrees of freedom as discriminant functions. A
  very low value shows an unusual observation, that may belong to none of the
  groups. In a large sample, a few low values are to be expected.
- **Posterior Probabilities** — the probability of each group, assuming that the
  observation belongs to one of them. A high value does not mean that the
  observation is typical of the group: check **P(>D²)**.

## Example

Using the `Penguins` dataset, put `species` into **Grouping Variable**, and
`bill_len`, `bill_dep`, `flipper_len` and `body_mass` into **Discriminating
Variables**. Two of the 344 penguins have missing values and are left out.

Both functions separate the species: Λ = 0.019 for the two together and 0.301
for the second one alone (p < .001). The first one has 86.6% of the separation
(η² = 0.94), the second one 13.4%, but its η² is still 0.70.

- **Function 1** is related to long flippers (total correlation 0.91), a high
  body mass (0.84) and shallow bills (-0.84). It sets apart the Gentoo (centroid
  5.10) from the Adelie (-3.29) and the Chinstrap (-1.93).
- **Function 2** is related to long bills (0.73). It separates the Chinstrap
  (2.95) from the Adelie (-1.11).

Box's M test is significant (F = 3.84, p < .001), but the classification is
excellent. With equal prior probabilities (the default), 338 of the 342 penguins
(98.8%) are assigned to their species, with or without cross-validation. The
four errors are between Adelie and Chinstrap.

## References

- Fisher, R. A. (1936). The use of multiple measurements in taxonomic problems.
  *Annals of Eugenics, 7*(2), 179–188.
- Rencher, A. C., & Christensen, W. F. (2012). *Methods of Multivariate
  Analysis* (3rd ed.). Wiley.

The functions are computed with the MASS package. The plots are drawn with
ggplot2 and ggrepel.

- Slowikowski, K. (2026). *ggrepel: Automatically Position Non-Overlapping Text
  Labels with 'ggplot2'* [R package].
- Venables, W. N., & Ripley, B. D. (2002). *Modern Applied Statistics with S*
  (4th ed.). Springer.
- Wickham, H. (2016). *ggplot2: Elegant Graphics for Data Analysis*. Springer.
