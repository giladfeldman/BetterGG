# BetterGG

An add-on for [ggstatsplot](https://github.com/IndrajeetPatil/ggstatsplot).
It loads on top of ggstatsplot and gives you the same plotting functions with
APA-style p-values. ggstatsplot itself stays untouched, so every update to it
reaches you as soon as you update it.

## Correction: some figures made with versions 0.2.0 to 0.2.6

Code written by a `recipe_*()` function with `stats = TRUE` could print wrong statistics in three cases:

- `recipe_barstats()` and two-way `recipe_piestats()`: the test of a bar or pie with **no cases in one
  category**. Counts of 10, 10 and 0 were labelled *p* > .999; the correct value is *p* = .007.
- `recipe_coefstats()` on a mixed model from 'lmerTest': the degrees of freedom were shown as *t*, and *t* as *p*.
- `recipe_factorialrain(means =, model =)` with a model fitted without an intercept: the test of the first factor.

If you have such a figure, install version 0.2.7 or later, create the code again with the recipe, and run it.
The last two cases now stop with a message instead of printing a number. `ggbarstats()`, `ggpiestats()` and
`ggcoefstats()` themselves printed the right values. Details: [NEWS.md](NEWS.md).

## What it changes

| ggstatsplot shows | BetterGG shows |
|---|---|
| *p* = 8.14e-09 | *p* < .001 |
| *p* = 0.05 (true value .0456) | *p* = .046 |
| *p*<sub>Holm-adj.</sub> = 1.10e-03 | *p*<sub>Holm-adj.</sub> = .001 |

Covered: the subtitle of every plot, the pairwise-comparison brackets, the
per-slice proportion tests in pie and bar charts, and the coefficient labels in
`ggcoefstats()`. Grouped plots (`grouped_*`) are handled panel by panel.

Each APA value is computed from the **exact** p-value ggstatsplot stored with
the plot, not from the rounded text on the plot. Before replacing a value,
BetterGG checks that the exact value rounds to what ggstatsplot displayed. If
it does not, that label is left as it was and you get a warning.

## Use

```r
library(ggstatsplot)
library(BetterGG)        # load after ggstatsplot

ggbetweenstats(mtcars, cyl, mpg)   # same arguments as always

apa_p(some_existing_plot)          # convert a plot you already made
options(BetterGG.apa = FALSE)      # back to the original ggstatsplot output
```

## Raincloud plots

```r
ggbetweenrain(mtcars, cyl, mpg)                       # same arguments as ggbetweenstats()
ggwithinrain(bugs_long, condition, desire, subject.id = subject)   # as ggwithinstats()
grouped_ggbetweenrain(mtcars, cyl, mpg, grouping.var = am)
ggbetweenrain(mtcars, cyl, mpg, orientation = "horizontal")
```

ggstatsplot builds the plot (subtitle, Bayesian caption, pairwise brackets,
means); BetterGG only replaces the violin, box and points with a half-density
cloud, a narrow box and the raw data as rain. Every number on the plot is the
one ggstatsplot reports for the same call. With two within-subject conditions
the first is mirrored so each subject's line joins the two inner rains.
Tune the parts with `cloud.args`, `box.args`, `rain.args`.

For a rating scale, give the scale as `y.limits = c(1, 7)` (the axis covers
it and the brackets sit above it; do not add `scale_y_continuous(limits = )`,
which removes the brackets). With many groups, `pairwise.display = "letters"`
shows every Holm-adjusted comparison as letters above the groups (groups
sharing a letter do not differ) instead of a stack of brackets:

```r
ggbetweenrain(df, condition, rating, y.limits = c(1, 7), pairwise.display = "letters")
```

## Publication style

Every BetterGG plot also gets, by default:

- **`theme_apa()`**: white background, no grid lines, thin black axes, plain
  axis titles, the statistical results centred over the plot, Trebuchet MS
  at 12.5 pt (falls back to the system sans-serif font if missing; change it
  with `options(BetterGG.font = "Arial")`). Pass `ggtheme =` to use your own
  theme, or `options(BetterGG.theme = FALSE)`.
- **NEJM colours** (New England Journal of Medicine palette), a black mean
  marker, softer points and thin outlines.
- **Greyscale for print**: `options(BetterGG.palette = "grey")` gives dark
  grey points and outlines over lighter grey fills, so groups stay distinct
  in black-and-white. Other palettes: `"okabe_ito"`, `"viridis"`; `NULL`
  keeps ggstatsplot's colours. Pass `palette =` to use your own.

The tests compare statistical results against ggstatsplot under matching seeds,
and check that the random-number stream after a `ggbetweenstats()`,
`grouped_ggbetweenstats()` or `ggwithinstats()` call, and the jittered point
positions, are the same as with plain ggstatsplot. Record exact dependencies when
reproducing an analysis.

Save at journal size with embedded fonts:

```r
save_figure(plot, "figure1.pdf", width = "double")              # 7.2 in, vector, fonts embedded
save_figure(plot, "figure1.png", width = "single", dpi = 600)   # 3.5 in raster
save_figure(plot, "figure1.tiff", width = "onehalf", family = "Arial")
```

## Code recipes

Each BetterGG plot has a recipe that writes the same figure as plain, readable
ggplot2 code, which runs without BetterGG. Recipes never look at your data: give
them the names of the data frame and its columns.

```r
code <- recipe_betweenrain("mtcars", "cyl", "mpg", name = "mpg_by_cyl")
cat(code)          # paste into a script or an R Markdown chunk
```

Recipes exist for `ggbetweenrain()`, `ggwithinrain()`, `ggfactorialrain()`,
`gghistostats()`, `ggscatterstats()`, `ggcorrmat()`, `ggbarstats()`,
`ggpiestats()`, `ggcoefstats()` and `ggreliability()`; `recipe_setup()` writes the
shared style (font, palette, APA theme). Statistics are off by default; with
`stats = TRUE` they are recomputed with 'statsExpressions' in the code. The
tests run every recipe on data and compare its layers, values, colours and labels
with the real BetterGG plot.

## Factorial designs and reliability

`ggfactorialrain()` shows two or three factors (x axis, colour, panels) and
covariates: every observation, its distribution, and the estimated marginal
means with confidence intervals of the full factorial model (sum-to-zero
contrasts; `stats = TRUE` adds the type III F tests). `ggreliability()` shows the
responses to each item and each item's correlation with the other items, with
Cronbach's alpha and jamovi's reverse scoring.

## Categories and 0/1 variables

`ggfreqbars()` draws one categorical variable as labelled bars instead of a pie:
horizontal bars sorted by count for many (more than 8) or long unordered
categories, vertical bars in scale order for ordered factors. `ggproportion()`
draws the proportion of 1s of a 0/1 variable, optionally by group, with Wilson
score confidence intervals (named in the caption); `recipe_freqbars()` and
`recipe_proportion()` write the same figures as editable code. In bar and pie charts,
segments below 5% get no percentage label (`min_label_percent`), long category
names wrap at 40 characters with the legend below the plot (`wrap_width`), and
ordered factors are coloured in scale order (diverging with a neutral middle for
an odd number of levels, sequential otherwise).

## Which figure for which analysis

| Design and analysis | Figure | Key arguments |
|---|---|---|
| One factor, between subjects (t test, ANOVA) | `ggbetweenrain()` (raincloud) or `ggbetweenstats()` (violin, box, jittered points) | `y.limits`, `pairwise.display = "letters"` |
| One factor, within subjects | `ggwithinrain()` / `ggwithinstats()` | `subject.id` |
| Two or three factors (factorial ANOVA) | `ggfactorialrain()` | `style = "rain"`, `"violin"` or `"means"`; `stats = TRUE` |
| Bounded or heaped scale (1-7 ratings, $0-100) | any of the above: points move sideways only, never up or down | `y.limits = c(1, 7)` |
| Correlation | `ggscatterstats()` | `marginal = FALSE` |
| Binary outcome by one or two factors | `ggproportion()` (Wilson intervals) | `group`, `colour`, `success = "Yes"`, `lines`, `stats` |
| Categorical by categorical (chi-squared) | `ggbarstats()` | |
| Mediation | `ggmediation()`, `mediation_table()` | `model`, `boot`, `standardized` |
| Moderation, conditional indirect effects | `ggmoderation()`, `ggcondindirect()` | `w.values`, `jn` |
| Several figures as one | `combine_figures()` | `ncol`, `labels`, `guides` |

**Effect-size intervals.** Every figure that prints an effect size prints its confidence interval.
For F tests (eta and omega squared, partial eta squared) the interval is two-sided 90% by default,
because the F test is one-sided: the 90% interval excludes 0 exactly when p < .05 (Lakens, 2014).
Cramer's V (a chi-squared test, also one-sided) gets the same 90% interval.
`es.conf.level = 0.95` gives 95%; `es.ci = FALSE` removes the intervals. Other effect sizes (d, g, r)
use `conf.level` (95%). Effect sizes print with two decimals (APA 7).

**Jitter.** Dots move sideways inside their lane and, where values are tied, a little up and down,
so tied values never form a line (`jitter.width`, `jitter.height`; `jitter.height = 0` for none).
Only the drawing moves, never past the axis's ends. A small note under the figure says so
(`jitter.note = FALSE` removes it). `bf.message = FALSE` removes the Bayes factor caption.

**Saving.** `save_figure(plot, "fig1.png", width = "single")` wraps titles that would be clipped and
warns about any text still clipped, overlapping or too small (`figure_lint()` runs the same check).

## Install

Requires R >= 4.5 and ggstatsplot >= 1.1.2.

```r
install.packages("remotes")
remotes::install_github("giladfeldman/BetterGG@v0.2.7", upgrade = "never")
```

To install a downloaded source checkout:

```r
install.packages(".", repos = NULL, type = "source")
```

## Included

1. APA p-values from exact computed values
2. Between- and within-subject raincloud plots
3. Publication colour palettes, fonts, and figure export
4. Code recipes for every plot
5. Factorial-design and reliability plots
6. Mediation, moderation and conditional indirect effect figures
7. Proportion and frequency-bar figures

## Reproducibility and validation

BetterGG delegates calculations to the installed ggstatsplot version. Record
`sessionInfo()` with your analysis and retain exact dependency versions. Future
ggstatsplot updates can change results or formatting; a BetterGG tag alone does
not freeze its dependencies. Bayesian/bootstrap comparisons require matching
random seeds.

The test suite checks exact-value APA formatting, statistical identity under
matching seeds, argument forwarding, raincloud geometry, palettes, fonts, and
exports. Run `Rscript tools/check.R` followed by `R CMD build .` and
`R CMD check --no-manual BetterGG_<version>.tar.gz` (the file `R CMD build` wrote) in native R. In WebR the
recipes and the plots work (they are used by the jmv2gg web app), except
ggstatsplot's parametric and nonparametric pairwise tests: their PMCMRplus
dependency needs Rmpfr, which WebR does not have.

## Known limitations

- Font rendering depends on installed fonts and the graphics device. Check
  journal-size exports after changing `family` or the default font option.

<!-- license-citation:start -->
## License and citation

Copyright (C) 2026 Gilad Feldman.

This software is licensed under the [GNU Affero General Public License v3.0](LICENSE) (AGPL-3.0-only). You may use, study, modify and share it, including for commercial purposes, provided that the complete source code of any modified version is published under the same licence - including when the modified version is offered as a hosted online service.

**Commercial licences** without these conditions are available from the author: Gilad Feldman (https://orcid.org/0000-0003-2812-6599).

Versions released before 2026-11-06 were licensed under MIT and remain available under those terms.

**How to cite.** If you use this software in research, please cite it. GitHub's *Cite this repository* button (from [CITATION.cff](CITATION.cff)) gives APA and BibTeX. In APA style:

> Feldman, G. (2026). *BetterGG: APA-Style Additions to 'ggstatsplot'* (Version 0.2.7) [Computer software]. https://github.com/giladfeldman/BetterGG

<!-- license-citation:end -->
