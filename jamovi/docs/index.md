# vijMulti

vijMulti provides the classic multivariate data analyses, in the **Analyses**
tab of jamovi, under **vijMulti**. Each one summarises a table with many
columns in a few dimensions, and draws maps of the variables, the categories or
the observations.

## Which analysis to choose?

- [Principal Component Analysis](principal.md) — for several **continuous**
  variables (measurements, scores, ratings). It shows how the variables are
  correlated and how the observations differ.
- [Correspondence Analysis](corresp.md) — for **two categorical** variables, or
  a contingency table. It shows which rows and columns are associated.
- [Multiple Correspondence Analysis](multcorresp.md) — for **three or more
  categorical** variables, such as the answers to a questionnaire. It shows
  which categories go together and how the observations differ.
- [Canonical Discriminant Analysis](discrim.md) — for several **continuous**
  variables and **known groups** of observations. It shows which variables
  separate the groups, and predicts the group of each observation.

## Good to know

- The first three analyses describe the data: they have no model to test, and
  no p-value apart from the tests of the PCA and the CA. They are useful before
  a model, to see the structure of the data. The discriminant analysis is
  different: it is a model of the groups, with tests and predictions.
- The **dimensions** (components) are sorted by importance: the first one
  summarises the largest share of the variance (PCA) or of the inertia (CA,
  MCA), or separates the groups best (discriminant functions). The plots show
  two of them, chosen with **X-Axis** and **Y-Axis**.
- In the PCA, CA and MCA, a point is only well represented on a plot if its
  quality (**Extraction**, **QLT** or **Cos²** in the tables) is high: check it
  before interpreting the position of a point. With more than two dimensions,
  **Extraction** and **QLT** cover all of them, not only the two shown.
- The direction of a dimension is arbitrary: another program may reverse it,
  changing the sign of all the coordinates on it. The interpretation is the
  same.
- Observations with a missing value in one of the analysed variables are left
  out.
- The settings of the plots (colors, legend, axis and plot titles) are
  described in [Colors and titles](topics/appearance.md).

## Example data

The examples use the datasets provided with the module: open **Data Library**,
then **vijMulti**.

- `Iris` — four measurements of 150 iris flowers of three species, for the
  Principal Component Analysis. Collected by E. Anderson (1935) and published
  by R. A. Fisher (1936).
- `Smoking (observation table)` and `Smoking (contingency table)` — the smoking
  habits of the staff groups of a fictional company, with one row per
  combination or as a contingency table, for the Correspondence Analysis. The
  data come from M. Greenacre, *Theory and Applications of Correspondence
  Analysis* (1984, Table 3.5).
- `Cars` — the car and the household of 339 people, for the Multiple
  Correspondence Analysis. From the documentation of SAS/STAT (*The CORRESP
  Procedure*, first example).
- `Penguins` — four body measurements of 344 penguins of three species, for the
  Canonical Discriminant Analysis. Collected by K. Gorman at Palmer Station,
  Antarctica (Gorman, Williams & Fraser, 2014, *PLoS ONE, 9*(3), e90081), and
  provided by the palmerpenguins R package (Horst, Hill & Gorman, 2020).
