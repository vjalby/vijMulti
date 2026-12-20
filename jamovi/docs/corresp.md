# Correspondence Analysis

## Overview

Describes the association between two categorical variables, from their
contingency table. Each category of the rows and of the columns becomes a point
on a map: rows with similar profiles are close, and so are columns with
similar profiles.

The **inertia** measures how far the table is from independence. It is shared
out among **dimensions**, the first one capturing as much of it as possible.

## When to use it

Use a CA to see **which** categories are associated, when a χ² test has told
you **whether** two variables are associated, or with a table too large to be
read at a glance: brands × opinions, regions × products, words × authors...

- To test the association, use the **χ² Test** table, or jamovi's
  **Contingency Tables** under **Frequencies**.
- For three or more categorical variables, use
  [Multiple Correspondence Analysis](multcorresp.md).
- For continuous variables, use [Principal Component Analysis](principal.md).

## Options

### Data

**Observation Table** — the raw data, one row per observation:

- **Rows** and **Columns** — the two categorical variables. Required.
- **Counts (optional)** — use it when the data are already summarised, with one
  row per combination and a column giving the number of observations. Without
  it, each row counts for one, or for its weight if the data set is weighted in
  jamovi.
- **Variable descriptions as names** — uses the description of each variable,
  set in the data tab, instead of its name.

**Contingency Table** — the table itself, typed in the data tab:

- **Columns** — the numeric variables holding the counts, one per column of the
  table (at least three).
- **Row Labels** — the variable naming the rows. Its values must be unique.
- **Column title** — the name given to the columns in the tables and plots.

Counts cannot be missing or negative, and every row and column needs a
non-zero total.

### Solution

- **Number of dimensions** — the number of dimensions shown in the tables (2 to
  10). It cannot exceed the smaller number of active rows or columns, minus
  one: at least three active rows and three active columns are required.
- **X-Axis** and **Y-Axis** — the two dimensions shown on the plots.

### Supplementary Points

**Supplementary rows** and **Supplementary columns** — the numbers of rows or
columns, in the order of the table, separated by commas: `1,3,6`. A
supplementary point does not take part in the computation of the dimensions:
it is projected afterwards onto the map. Use it for a total or a reference row
(a national average), or for categories of another variable, to see where they
fall. Supplementary points are marked with `*` in the tables and drawn in
gray by default.

### Normalization

How the coordinates of the rows and columns are scaled. The *standard*
coordinates have a weighted variance of 1 on each dimension; the *principal*
ones are scaled by the singular value of the dimension, so their spread
reflects its importance.

- **Principal** — rows and columns in principal coordinates: the usual map. The
  distances between rows, and between columns, are meaningful, but not the
  distance between a row and a column.
- **Row principal** — rows in principal coordinates, columns in standard ones.
  Each row lies at the weighted average of the columns, by its profile: it is
  drawn towards the columns where it has most of its counts. Use it to read
  the rows against the columns.
- **Column principal** — the reverse.
- **Symmetric** — both scaled by the square root of the singular values: a
  compromise between the two maps above, where neither set is shrunk towards
  the origin.
- **Standard** — rows and columns in standard coordinates.

The normalization changes the coordinates and the plots, not the inertia, the
contributions or the cos².

### Tables

- **Contingency table** — the counts, with the active margins.
- **Row and column profiles** — the counts as proportions of each row, and of
  each column.
- **χ² Test** — the test of independence of the rows and the columns.
- **Inertia summary** — the inertia of each dimension.
- **Row and column summaries** — the details of each point.

### Plots

**Row plot**, **Column plot** and **Biplot** (rows and columns together). The
rows are drawn as circles, the columns as triangles.

### Text Size & Colors, Axis Titles, Plot Titles

**Label** sets the size of the labels, **Row**, **Column** and
**Supplementary** the colors of the points. The other settings are described in
[Colors and titles](topics/appearance.md).

## Results

### Contingency Table and Profiles

The **Active Margin** gives the totals over the active rows and columns. In the
row profiles, the **Mass** row is the average profile: the share of each column
in the whole table. A row whose profile is close to the average is drawn near
the origin.

### χ² Test

The test of independence between the active rows and columns. A note warns
when some expected counts are below 5: the p-value is then less reliable. The
total inertia is the χ² divided by the total count.

### Summary

For each dimension, its **Singular Value**, its **Inertia** (the square of the
singular value) and its percentage of the total inertia. The first two
dimensions often capture most of it: the map then shows most of the
association.

### Row and Column Summaries

- **Mass** — the share of the row (column) in the total count.
- **Rel. Inertia** — its share of the total inertia: how much it departs from
  independence.
- **QLT** — the quality of its representation on the dimensions shown in the
  table: the sum of its cos².
- **Coordinates** — its position, in the chosen normalization.
- **Contributions** — its share of the inertia of each dimension. The active
  contributions add up to 1 on each dimension: name a dimension after the points
  that contribute most.
- **Cos²** — the share of its inertia rendered by each dimension.

Supplementary points have no mass, inertia or contribution, but they have
coordinates and cos².

### Plots

Only interpret points well represented on the plot: check the sum of their
**Cos²** on the two axes. In principal coordinates, two rows (or two columns)
close together have similar profiles, and a point far from the origin departs
strongly from the average profile.

To read a row against a column, use **Row principal**, **Column principal** or
**Symmetric**: in the same direction from the origin, their combination tends
to be more frequent than expected; in opposite directions, less frequent.

## Example

Using the `Smoking (contingency table)` dataset, choose **Contingency Table**,
put `None`, `Light`, `Medium`, `Heavy`, `No Alcohol` and `Alcohol` into
**Columns** and `Staff group` into **Row Labels**. Type `6` in
**Supplementary rows** (the national average) and `5,6` in **Supplementary
columns** (alcohol). Tick **χ² Test** and **Row and column summaries**.

The χ² test is not significant (χ² = 16.44, df = 12, p = 0.172): with 193
people, the map describes the sample, it does not prove an association. The
total inertia is 16.44 / 193 = 0.085. The first dimension captures 87.8% of it,
the second 11.8%: the map shows 99.5% of the association.

The first dimension opposes non-smokers (`None`, coordinate 0.39, 65% of the
dimension) to smokers (`Medium` -0.20, `Heavy` -0.29). The senior employees
(0.38) are on the side of the non-smokers, the junior employees (-0.23) and
junior managers (-0.26) on the side of the smokers. The second dimension
separates heavy smokers (0.20) from light ones (-0.14): the junior managers
smoke more heavily (0.24).

The national average (0.26) is on the side of the non-smokers: the staff of
the company smoke more. The alcohol columns are poorly represented (QLT 0.44):
the map shows less than half of their departure from the average profile, so
their position should be read with caution.

The `Smoking (observation table)` dataset holds the same data, one row per
combination: put `STAFF` into **Rows**, `SMOKE` into **Columns** and `COUNT`
into **Counts (optional)**. Use the same supplementary row (`6`) and columns
(`5,6`) as above.

## References

- Benzécri, J.-P. (1973). *L'analyse des données: Tome 2. L'analyse des
  correspondances*. Dunod.
- Greenacre, M. (1984). *Theory and Applications of Correspondence Analysis*.
  Academic Press.
- Greenacre, M. (2017). *Correspondence Analysis in Practice* (3rd ed.).
  Chapman & Hall/CRC.

The analysis is computed with the ca package. The plots are drawn with
ggplot2 and ggrepel.

- Nenadic, O., & Greenacre, M. (2007). Correspondence analysis in R, with two-
  and three-dimensional graphics: The ca package. *Journal of Statistical
  Software, 20*(3), 1–13.
- Slowikowski, K. (2026). *ggrepel: Automatically Position Non-Overlapping Text
  Labels with 'ggplot2'* [R package].
- Wickham, H. (2016). *ggplot2: Elegant Graphics for Data Analysis*. Springer.
