# Multiple Correspondence Analysis

## Overview

Describes the associations between several categorical variables. Each
category becomes a point on a map: categories chosen by similar observations
are close. The observations can be drawn too: those with similar answers are
close.

It extends [Correspondence Analysis](corresp.md) from two variables to many.
The **inertia** is shared out among **dimensions**, the first one capturing as
much of it as possible.

## When to use it

Use an MCA to explore a questionnaire or any set of categorical variables: to
see which answers go together, to find the main oppositions among the
observations, or to build continuous scores from categorical data.

- For two variables, or a contingency table, use
  [Correspondence Analysis](corresp.md).
- For continuous variables, use [Principal Component Analysis](principal.md).

## Options

### Variables

- **Variables** — the active categorical variables, which define the
  dimensions. At least two are required.
- **Supplementary Variables** — categorical variables projected onto the map
  afterwards, without taking part in the computation: use them to see how other
  characteristics (age group, sex...) relate to the dimensions. They are marked
  with `*`.
- **Label** — a variable naming each observation, for the observation plot,
  the biplot and the observations table.
- **Variable descriptions as names** — uses the description of each variable,
  set in the data tab, instead of its name.

Observations with a missing value in one of the active or supplementary
variables are left out: adding a supplementary variable can change the sample.
Rare categories (a few percent of the observations) can dominate a dimension:
check their **Contributions** in the categories table.

### Solution

- **Number of dimensions** — the number of dimensions shown in the tables and
  saved (2 to 10).
- **X-Axis** and **Y-Axis** — the two dimensions shown on the plots.

### Method

- **Indicator matrix** — the CA of the table with one row per observation and
  one 0/1 column per category. The usual definition of MCA.
- **Burt matrix** — the CA of the table crossing all the categories two by two.
  Its inertias are the squares of those of the indicator matrix, so the
  percentages of the first dimensions are higher.

Both give the same standard coordinates, contributions and discriminations; the
principal coordinates, the inertias and the cos² differ. The percentages of
inertia of the indicator matrix are low, even when the first dimensions
describe the data well. Two corrections, available with the **Burt matrix**,
give more realistic ones:

- **Benzécri correction** — keeps the dimensions whose indicator inertia
  exceeds the average, 1/Q (Q active variables), and corrects their inertias.
  The percentages, relative to the sum of these corrected inertias, are
  optimistic.
- **Greenacre correction** — the same corrected inertias, as percentages of the
  average inertia of the tables crossing two different variables. They are
  more conservative, and do not add up to 100%.

The corrections only change the **Summary** table, not the coordinates.

### Normalization

How the coordinates are scaled. The *standard* coordinates have a weighted
variance of 1 on each dimension; the *principal* ones are scaled by the square
root of the inertia of the dimension, so their spread reflects its
importance.

- **Principal** — categories and observations in principal coordinates.
- **Category principal** — categories in principal coordinates, observations in
  standard ones. With the indicator matrix, each category lies at the average
  position of the observations that chose it.
- **Observation principal** — observations in principal coordinates,
  categories in standard ones. With the indicator matrix, each observation lies
  at the average position of its categories.
- **Standard** — both in standard coordinates.

### Tables

- **Summary** — the inertia of each dimension.
- **Variable discriminations** — how well each dimension separates the
  categories of each variable.
- **Categories** — the details of each category.
- **Observations** — the details of each observation, limited to the first 100
  observations.

### Plots

**Variable discriminations**, **Categories**, **Observations** and **Biplot**
(categories and observations together). The categories of a supplementary
variable are drawn as triangles, with labels in italics.

### Plot Options

- **Palette** colors the variables, and **Observations** the observations.
- **Label** sets the size of the labels.
- **Connected ordinal categories** joins the categories of each ordinal
  variable in their order: a regular path (a "horseshoe") shows that the
  dimension follows the order.
- **Boldface categories** enlarges the points and labels of the categories.
- **Proportional point size** — observations with the same answers share the
  same point: its size then shows how many they are.
- **Non-overlapping labels** moves the labels of the observations so that none
  overlap. Otherwise, a label that would overlap another one is not drawn.

The legend, axis and plot titles are described in
[Colors and titles](topics/appearance.md).

### Save

**Save observation coordinates** adds to the data set one column per dimension
(`Dim 1`, `Dim 2`...), in principal coordinates with the **Principal** and
**Observation principal** normalizations, in standard ones otherwise. They can
be used as continuous scores in other analyses.

## Results

### Summary

The **Inertia** of each dimension and its percentage. With the indicator
matrix, the total inertia is (J − Q) / Q, where J is the number of active
categories: it only depends on the numbers of categories.

### Variable Discriminations

The discrimination of a variable on a dimension is its squared correlation
ratio (η²) with the coordinates of the observations, from 0 to 1. A dimension
is named after the variables with the highest discriminations. On the plot,
the farther a variable along an axis, the more it discriminates on that
dimension.

### Categories and Observations

- **Mass** — the weight of the category: its share of the observations, divided
  by Q. All the observations have the same mass.
- **Rel. Inertia** — its share of the total inertia. With the indicator matrix,
  the rarer the category, the larger it is.
- **QLT** — the quality of its representation on the dimensions shown in the
  table: the sum of its cos².
- **Coordinates** — its position, in the chosen normalization.
- **Contributions** — its share of the inertia of each dimension. The active
  contributions add up to 1 on each dimension.
- **Cos²** — the share of its inertia rendered by each dimension.

Supplementary categories have no mass, inertia or contribution.

With the **Burt matrix**, the observations, which are not part of the Burt
matrix, are placed as with the indicator matrix, then scaled like the
categories.

### Plots

Only interpret points well represented on the plot: check the sum of their
**Cos²** on the two axes. In principal coordinates, two categories close
together were chosen by observations with similar answers, but not necessarily
by the same ones: cross-tabulate the two variables to check. A category far
from the origin is distinctive, often because it is rare. Observations tend to
lie on the side of the categories they chose.

## Example

Using the `Cars` dataset, put `Origin`, `Size` and `Type` into **Variables**,
and `Marital` into **Supplementary Variables**. Tick **Variable
discriminations** in the tables.

The 337 complete observations give a total inertia of (9 − 3) / 3 = 2. The
first dimension captures 27.5% of it (0.55), the second 20.0% (0.40). The
first dimension is mostly defined by `Size` (discrimination 0.67) and `Origin`
(0.58), the second by `Type` (0.55) and `Size` (0.46).

On the category plot, the first dimension opposes large American family cars
(`Large` 1.73, `American` 0.97, `Family` 0.54) to small Japanese sporty cars
(`Small` -0.75, `Japanese` -0.63, `Sporty` -0.88). The second dimension sets
apart the work vehicles (`Work` 1.70, 39% of the dimension) from the medium
cars (`Medium` -0.78, 21%). `European` (-1.09) lies farther from zero on this
axis than `Medium`, but contributes less (13%) because it is rarer. It is also
poorly represented on the plot (QLT 0.21): do not interpret its position.

The supplementary variable is little related to the dimensions
(discrimination 0.09 on the first one): the married people with kids are
slightly on the side of the large family cars (0.40), the single people on the
side of the small ones (-0.33), but both are poorly represented (QLT 0.08 and
0.05).

Choose the **Burt matrix** and tick both corrections. The first dimension
captures 40.2% of the Burt inertia (0.30 = 0.55²), but 91.0% with the Benzécri
correction and 80.9% with the Greenacre correction: three dimensions are kept.

## References

- Benzécri, J.-P. (1979). Sur le calcul des taux d'inertie dans l'analyse d'un
  questionnaire. *Les Cahiers de l'Analyse des Données, 4*(3), 377–378.
- Greenacre, M. (2006). From simple to multiple correspondence analysis. In M.
  Greenacre & J. Blasius (Eds.), *Multiple Correspondence Analysis and Related
  Methods* (pp. 41–76). Chapman & Hall/CRC.
- Greenacre, M. (2017). *Correspondence Analysis in Practice* (3rd ed.).
  Chapman & Hall/CRC.
- Le Roux, B., & Rouanet, H. (2010). *Multiple Correspondence Analysis*. Sage.

The analysis is computed with the ca package. The plots are drawn with
ggplot2 and ggrepel.

- Nenadic, O., & Greenacre, M. (2007). Correspondence analysis in R, with two-
  and three-dimensional graphics: The ca package. *Journal of Statistical
  Software, 20*(3), 1–13.
- Slowikowski, K. (2026). *ggrepel: Automatically Position Non-Overlapping Text
  Labels with 'ggplot2'* [R package].
- Wickham, H. (2016). *ggplot2: Elegant Graphics for Data Analysis*. Springer.
