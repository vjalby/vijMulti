# vijMulti 1.3.0 (unreleased)
* Canoncial Discriminant Analysis (CDA)

# vijMulti 1.2.2 (unreleased)
* Help pages for the three analyses, shown in the help panel of jamovi 29 (where the help text no longer appears in the results)
* Smoking (contingency table) dataset: fixed a count (Senior Managers, No Alcohol: 0, as in the observation table) and renamed "Nationwide" to "Nationwide Average"
* PCA: the percentages in the axis titles now follow jamovi's decimal symbol
* Plots: more space between the caption and the X-axis title

# vijMulti 1.2.1 (2026-11-25)
* Add jamovi menu icon (menuIcons) following jamovi's new module icon procedure
* Removed the "Theme" section (plot theme and font family) added in 1.2.0: plots follow jamovi's theme again

# vijMulti 1.2.0 (2026-11-22)
* New "Theme" section to choose the plot theme (jamovi's Default, Minimal, Hadley or SPSS, or ggplot2's Black and white, Light, Line draw or Dark) and the font family (sans serif, serif or monospace)
* CA: missing, negative or infinite counts are now always rejected; zero counts are treated as no observation
* PCA: a missing group is shown as "(Missing)" instead of "NA" (legend) or an empty cell (Observations table)
* CA/MCA: dimensions with null inertia (e.g. proportional rows, redundant variables) are still listed in the Summary table but can no longer be used as dimensions
* MCA: fixed an error with variable names containing spaces or special characters
* CA: fixed a column missing from the tables when a supplementary column, once marked with "*", had the same name as an active one
* CA: the χ² Test table now shows a note when some expected counts are below 5
* CA: decimal supplementary row/column numbers (e.g. 2.9) are now rejected instead of being truncated
* PCA: a variable measured in very small units is no longer wrongly rejected as constant
* PCA: dimensions with null variance (rank-deficient data) are still listed in the Summary table but can no longer be used as dimensions
* PCA: with unstandardized variables, the plots are now scaled to the data (observations were collapsed at the origin with variables in small units)
* PCA: KMO and Bartlett's test are left empty, with a note, when the correlation matrix is singular (instead of a meaningless KMO of 0.5)
* PCA: a singular correlation matrix is now reported as singular rather than nearly singular
* PCA: Bartlett's test is now computed with many variables (the statistic was infinite when the determinant underflowed to 0)
* MCA: variables with a single category are now rejected with a message naming them
* CA: a point at the centroid (e.g. a supplementary Total row) no longer shows a meaningless cos² and QLT
* Fixed French translations (broken link in the module description, rotation name in notes)


# vijMulti 1.1.1 (2026-10-16)
* MCA: Fixed total inertia for Greenacre correction
* small fixes and optimizations

# vijMulti 1.1.0 (2026-10-09)
* CA/MCA computations are now based on Greenacre's ca package
* CA: Improved handling of supplementary points in profile tables (SAS-like)
* MCA: Analysis now possible with only two variables
* Some ggsci color palettes added

# vijMulti 1.0.2 (2026-09-29)
* Code optimization and fixes

# vijMulti 1.0.1 (2026-09-27)
* Added χ² Test table to CA output
* Reordered/renamed CA summary columns
* Improved support for decimal weights (CA)
* Code optimization and fixes

# vijMulti 1.0.0 (2026-09-17)
* The three analyses PCA, CA and MCA have been moved from vijPlots to this new module
* MCA (Burt method): Fixed variable discrimination computation
* Two new color palettes based on the Carbon Design System (Carbon:Dark, Carbon:Light)
* Improved ggplot2 4.0 support
* Improved error handling
* Code optimization and fixes

