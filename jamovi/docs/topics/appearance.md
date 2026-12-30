# Colors and titles

The settings below work in the same way in all the vijMulti analyses. An
analysis only shows those that make sense for its plots.

## Palette

The palette colors the groups of observations (PCA, discriminant analysis) or
the variables (MCA).

- **jmv Default** follows the palette chosen in jamovi's settings.
- **Set**, **Pastel**, **Accent**, **Paired**, **Dark 2** are made for
  categories without an order.
- **Blues**, **Greens**, **Blue to Purple**... go from light to dark: use them
  for ordered categories.
- **Red and Blue**, **Brown and Green**... have two opposite colors around a
  light one: use them for a scale with a middle point.
- **Viridis**, **Tidy**, **Ggsci**... are other families of palettes; the
  Viridis ones (except Turbo) remain readable in gray and for color-blind
  readers.

The light colors of a sequential palette are hard to see on a white
background: avoid them when the plot has text labels. Colors cannot always be
told apart in print or by color-blind readers: do not rely on red and green
alone.

## Legend & Axis Titles

- **Legend** — the title of the legend, its **Size** and its **Position**
  around the plot.
- **X-Axis** and **Y-Axis** — the title of each axis, its **Size** and its
  **Position** along the axis.

An empty field gives the default title: the name of the grouping variable (PCA,
discriminant analysis) or "Variables" (MCA) for the legend, the dimension and
its percentage for the axes, such as "Dimension 1 (87.8 %)". Type a space to
have no title.

The axis titles are common to all the plots of an analysis: a title typed here
replaces the default one on each of them. The PCA's scree plot and the
histograms and densities of the discriminant analysis keep their own titles.

## Plot Titles & Subtitles

Each plot has its own **Title Text**, **Subtitle Text** and **Caption Text**.
The field shows `default` when the analysis supplies a text: the name of the
plot for the title, the normalization or the rotation used for the subtitle, a
detail such as "Standard coordinates" for the caption.

- Keep `default` to have this text.
- Empty the field to have no text.
- Type your own text to replace it.

**Title Style**, **Subtitle Style** and **Caption Style** set the **Font
size**, the **Font face** (normal, bold, italic) and the alignment (**Align**)
of the texts, for all the plots at once. The caption is placed below the plot:
use it for the source of the data.

## Copying and saving

To copy a plot or save it as an image or a PDF file, right-click on it in the
results.
