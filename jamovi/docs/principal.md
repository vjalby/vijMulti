# Principal Component Analysis

## Overview

Summarises several continuous variables with a few **components**. Each
component is a combination of the variables: the first one captures as much of
their variance as possible, the second one as much of what remains, and so on.

The analysis draws two maps: one for the **variables**, which shows how they
are correlated, and one for the **observations**, which shows which ones are
alike. The **biplot** puts them together.

## When to use it

Use a PCA to describe a table of measurements, scores or ratings: to see which
variables go together, to compare the observations on a few dimensions, or to
replace many correlated variables with fewer uncorrelated ones.

- To find latent factors that would explain the correlations, use jamovi's
  **Exploratory Factor Analysis**, under **Factor**.
- For categorical variables, use [Correspondence Analysis](corresp.md) (two
  variables) or [Multiple Correspondence Analysis](multcorresp.md) (more).

## Options

### Variables

- **Variables** — the continuous (or ordinal) variables to analyse. At least
  two are required.
- **Label** — a variable naming each observation, written next to its point on
  the observation plot and the biplot.
- **Group** — colors the observations by the levels of a categorical variable.
  It does not change the computation.

Observations with a missing value in one of the **Variables** are left out.

- **Standardize variables** — ticked by default: each variable counts as much
  as the others, whatever its unit (the analysis uses the correlations). Untick
  it only when the variables share the same unit and their variances matter:
  the variables with the largest variances then dominate the first components.
- **Variable descriptions as names** — uses the description of each variable,
  set in the data tab, instead of its name.

### Solution

- **Number of dimensions** — the number of components kept for the tables, the
  rotation and the saved coordinates (2 to 10).
- **X-Axis** and **Y-Axis** — the two components shown on the plots.

### Rotation

A rotation turns the kept components so that each variable is strongly linked
to one of them only, which makes them easier to name. The total variance they
explain does not change, but it is shared out differently: the rotated
components are no longer principal components, and the result depends on the
number of components kept. Only orthogonal rotations are offered: by default,
the components remain uncorrelated (see **Rotate eigenvectors** for the
exception).

- **Varimax** — the most common: each component has a few large loadings.
- **Quartimax** — each variable loads on as few components as possible; it
  often gives one general component.
- **Equamax** and **Parsimax** — compromises between the two.
- **Minimum entropy** and **Bentler T** — other simplicity criteria.

**Kaiser normalization** gives the same weight to every variable in the
rotation, even those that the components represent poorly.

### Tables

- **Summary** — the eigenvalues and the variance explained.
- **KMO & Bartlett's test** — are the variables correlated enough?
- **Variables** — the coordinates (loadings) of the variables.
- **Observations** — the coordinates (scores) of the observations, limited to
  the first 100 observations.

### Plots

- **Scree plot**, **Variables**, **Observations** — see Results.
- **Biplot** — the variables and the observations on the same plot.
  - **Form** — the distances between the observations are best
    approximated. Use it to compare the observations.
  - **Covariance** — the angles between the arrows are best approximated.
    Use it to study the variables.
  - **Arrow lines** extends each arrow with a dotted line across the plot, to
    project the observations on it.
  - **Stretch arrows by** multiplies the length of the arrows (0.1 to 10) when
    they are too short or too long compared with the cloud of points. Only
    their scale changes.

### Sizes & Colors

The size of the labels of the **Variables** and of the **Observations**, the
**Point size**, and the colors of the **Arrows**, of the **Points** (without a
group) and of their **Labels**. With a **Group** variable, the **Palette**
colors the groups. The other settings are described in
[Colors and titles](topics/appearance.md).

### Advanced Options

By default, the variables and the observations are in *principal* coordinates:
on each component, their spread reflects its importance (eigenvalue). The
options below give *standard* coordinates instead, of spread 1.

- **Standardize loadings (eigenvectors)** — the variables table and plot show
  the eigenvectors, whose squares add up to 1 on each component, instead of
  the loadings.
- **Standardize scores** — the observations table and plot, and the saved
  coordinates, have a variance of 1 on each component, as in SPSS or jmv. By
  default, their variance is the eigenvalue, as in R's `prcomp` or Stata.
- **Rotate eigenvectors** — with a rotation, it is applied to the eigenvectors
  instead of the loadings, as Stata does. The axes remain perpendicular, but
  the rotated components become correlated, and the loadings shown are no
  longer correlations: do not read them against the circle. Use it only to
  reproduce Stata's results (tick **Standardize loadings** too, to get its
  table). By default, as in SPSS or jmv, the components remain uncorrelated.

The two **Standardize** options do not affect the biplots: their type sets the
coordinates.

### Save

**Save observation coordinates** adds to the data set one column per kept
component (`Dim 1`, `Dim 2`...), in principal coordinates, or in standard ones
with **Standardize scores**.

## Results

### Summary

- **Initial Eigenvalues** — the variance captured by each component, and its
  percentage. With standardized variables, each variable has a variance of 1,
  so the eigenvalues add up to the number of variables.
- **Extraction Sums of Squared Loadings** — the same for the kept components,
  after the rotation if any.

To choose the number of components, look for the point where the eigenvalues
stop decreasing sharply (the "elbow" of the **Scree plot**), and at the
cumulative percentage. Keeping the components whose eigenvalue exceeds 1, with
standardized variables, is a rough rule that often keeps too many.

### KMO & Bartlett's Test

- **Bartlett's Test of Sphericity** tests whether the variables are
  uncorrelated. A significant test only says that some correlations are not
  zero. With a large sample, even weak correlations make it significant.
- **Kaiser-Meyer-Olkin (MSA)** compares the correlations with the partial
  correlations, from 0 to 1: the higher, the more the variables share. Kaiser
  and Rice call a value in the 0.90s marvelous, 0.80s meritorious, 0.70s
  middling, 0.60s mediocre, 0.50s miserable, and below 0.5 unacceptable.

They cannot be computed when a variable is an exact combination of others.

### Variables and Variable Plot

By default, the loading of a variable on a component is their **correlation**,
with or without a rotation. A variable is drawn as an arrow:

- the closer its end to the circle of radius 1, the better the plot represents
  it;
- two well represented arrows in the same direction show correlated variables,
  in opposite directions negatively correlated ones, at right angles
  uncorrelated ones;
- the components are named after the variables that are close to their axis.

**Extraction** is the share of the variance of each variable reproduced by the
kept components (its communality), the same with or without rotation.

### Observations and Observation Plot

The coordinates (scores) of the observations: an observation lies on the side
of the variables on which it has high values. Close points have similar
profiles; points near the origin are close to the average. **Extraction** is
the share of the observation's squared distance to the average represented by
the kept components: an observation with a low value can be misplaced on the
plot.

### Biplot

An observation projected on the direction of a variable gives an
approximation of its value: the farther in the direction of the arrow, the
higher.

## Example

Using the `Iris` dataset, put `Sepal_Length`, `Sepal_Width`, `Petal_Length` and
`Petal_Width` into **Variables**, and `Species` into **Group**. Tick
**Variable descriptions as names** to see "Sepal Length" rather than
"Sepal_Length", and the **KMO & Bartlett's test** and **Variables** tables.

The first component explains 73.0% of the variance (eigenvalue 2.92), the
second one 22.9% (0.91): together, 95.8%.
Bartlett's test is significant (χ² = 706.96, df = 6, p < .001), but the KMO is
low (0.54, "miserable"): the partial correlations remain high, up to 0.87
between petal length and petal width.

The first component is the size of the flowers: petal length (0.99), petal
width (0.96) and sepal length (0.89) have high loadings on it. The second one is
mostly sepal width (0.88). The four variables are well represented, with an
**Extraction** above 0.92.

On the observation plot, the setosa flowers are on the left (small petals,
average score -2.22 on the first component), well separated from the
versicolor (0.49) and the virginica (1.72).

With a **Varimax** rotation, the two components explain 67.5% and 28.3% of the
variance: the same 95.8% in total, more evenly shared. Sepal width now loads
almost exclusively on the second component (0.98, against -0.14 on the first).

## References

- Bartlett, M. S. (1951). The effect of standardization on a χ² approximation
  in factor analysis. *Biometrika, 38*(3/4), 337–344.
- Greenacre, M. (2010). *Biplots in Practice*. Fundación BBVA.
- Jolliffe, I. T. (2002). *Principal Component Analysis* (2nd ed.). Springer.
- Kaiser, H. F., & Rice, J. (1974). Little Jiffy, Mark IV. *Educational and
  Psychological Measurement, 34*(1), 111–117.

The components are computed with R's `prcomp` function, the rotations with the
GPArotation package. The plots are drawn with ggplot2 and ggrepel.

- Bernaards, C. A., & Jennrich, R. I. (2005). Gradient projection algorithms
  and software for arbitrary rotation criteria in factor analysis.
  *Educational and Psychological Measurement, 65*(5), 676–696.
- Slowikowski, K. (2026). *ggrepel: Automatically Position Non-Overlapping Text
  Labels with 'ggplot2'* [R package].
- Wickham, H. (2016). *ggplot2: Elegant Graphics for Data Analysis*. Springer.
