# BetterGG 0.2.7

**Corrects numbers printed by earlier versions. If your figure is one of these (statistics switched
on, code written by a `recipe_*()` function), create the code again with this version and run it;
saved code from an earlier version still prints the old number:**

| Figure | Versions | Printed before | Correct |
|---|---|---|---|
| `recipe_barstats()`, two-way `recipe_piestats()`: a bar or pie with no cases in one category | 0.2.0 to 0.2.6 | counts 10, 10, 0: *p* > .999 | *p* = .007 |
| `recipe_coefstats()` on a mixed model from 'lmerTest' | 0.2.0 to 0.2.6 | *t*(116) = 19.08, *p* > .999 | *t* = 3.73, *p* < .001 (now refused) |
| `recipe_factorialrain(means =, model =)`, model fitted without an intercept, first factor | 0.2.0 to 0.2.6 | *F*(3, 54) = 799.8 | *F*(2, 54) = 6.12 (now refused) |

`ggbarstats()`, `ggpiestats()` and `ggcoefstats()` themselves printed the right values, and so did
bars and pies with cases in every category.

Statistics and labels that change:

- **`recipe_barstats()` / `recipe_piestats()`, test under each bar**: the goodness-of-fit test of a
  bar now counts every category of the figure, so a category with no cases in that bar counts as 0
  (as `ggbarstats()` itself tests it). Before, such a category was left out of the test: a bar
  with 50, 50 and 0 cases was labelled *p* = 1.000 (chi-squared 0, 1 df) where the test over the
  three categories gives chi-squared 50, 2 df, *p* < .001. Bars that hold every category are
  unchanged.
- **`recipe_scatterstats(bf.message = TRUE)`** writes the Bayes factor caption; the option was
  ignored.
- **`ggmoderation()`, Johnson-Neyman**: when the interaction is exactly at the critical value the
  boundary equation is linear and has one root, which is now found (it was reported as "no
  boundary").
  Very close to that value the boundary no longer loses digits to rounding.
- **`ggfreqbars()` / `ggproportion()`**: a share above 0 that rounds to 0% is labelled "<1%"
  (0.5% was labelled "0%").

- **`recipe_factorialrain(means =, model =, stats = TRUE)`**: a supplied model without an intercept
  (`y ~ 0 + a * b`) is refused. Its test of the first factor also tested the overall mean.
- **`recipe_coefstats()`**: a model whose summary has another layout than `lm` and `glm` is refused;
  give its table with `table =`. For a mixed model with a degrees-of-freedom column the figure
  showed the degrees of freedom as t and t as the p-value. Tests are labelled z or t(df) as in the
  model's own summary (a quasi-Poisson or quasi-binomial t was labelled z).

Text passed into recipes:

- Labels and titles with braces ("Study {pilot}") are kept as text in every recipe. Before, such a
  title stopped the recipe, and a label equal to another argument's placeholder was replaced by
  that argument's code. The same holds for column names and for `success =` in
  `recipe_proportion()`.

Checks of supplied values (an error instead of a figure that looks complete):

- `pairwise_letters()`: p-values and `alpha` outside 0-1, a group compared with itself and a pair
  given twice are errors; pairs with no comparison give a warning.
- `ggmediation(estimates = )`: the b paths must be numbered like the a paths; estimates and
  interval limits must be finite and in order; p-values between 0 and 1; a `standardized` column
  of `NA` reads "Coefficients", as without the column.
- `mediation_table()` and `ggmediation()` refuse more than nine mediators (the path names number
  each mediator with one digit; the help page said "any number").
- `ggfactorialrain(means = )`: at most one row per cell, finite means, interval limits in order.
- `apa_p_value()`: a value outside 0-1 and `digits` below 1 are errors.

# BetterGG 0.2.6

Fixes to how 0.2.5 figures look, found by reading rendered publication figures. No statistic
changed.

- **`ggproportion()` point style**: each interval is a black capped error bar drawn under a filled
  marker with a black outline (as in `ggfactorialrain(style = "means")`), so the Wilson interval
  is no longer hidden behind an open symbol. One marker shape for every group; colour alone tells
  the groups apart.
- **`bettergg_stats(ggproportion(...))`** now works: it returns the cell proportions with their
  Wilson intervals, the chi-squared test and Cramer's V with the interval the subtitle prints
  (and no other).
- **`combine_figures()`**: every panel letter is black and bold, set in the margin so it never
  touches a panel title; a caption under every panel (the same note) is printed once under the
  whole figure (one shared by only some panels stays with them); a panel whose legend was off (as `ggbetweenstats()` draws it) stays without one; a legend that
  repeats an earlier panel's (same title, labels, colours and every other key, e.g.
  `ggproportion()` beside `ggfactorialrain()`) is shown once. A scatter with marginal histograms keeps them inside a
  combined figure.
- **`ggmediation()`**: the a, b and d path estimates sit beside their arrow, on the side away from
  the boxes, instead of across it. With `estimates =`, a box name passed as a variable
  (`x = xname`, where `xname` holds the text) now shows that text, not the word "xname"; a box
  name with an explicit line break (`"\n"`) is kept as written.
- **Crowded axis numbers**: in a short panel (also each panel of `combine_figures()`, measured as
  drawn) a numeric y axis with many breaks (a 1-10 scale) now
  shows every third value or round numbers, always with both ends (1, 4, 7, 10; 0, 50, 100), with a message (only evenly spaced
  breaks of a plain y axis, never a scale with labels of its own, and each kept value keeps its
  label; the raincloud layout's empty second axis does not stop it; `save_figure(fit = FALSE)` keeps
  them all), and `figure_lint()` reports any axis
  whose labels still overlap (numbers like 1,000 included; numbers drawn inside the panel are not
  axis labels). Breaks that are readable (0-100 by 20) are left alone. Axis labels never print on top of each other (`check.overlap`).
- A long statistics title is never wrapped inside a confidence interval (`[a, b]` stays on one line).

# BetterGG 0.2.5

Publication figures: confidence intervals on every effect size, rain that never forms lines,
figures that fit their saved size, and new figure types (grouped proportions, mediation and
moderation, multi-panel figures). Every drawn statistic is still 'ggstatsplot''s, 'effectsize''s
or the model's own.

- **Effect-size intervals you control.** New `es.ci = TRUE` and `es.conf.level = 0.90` in every
  'ggstatsplot' wrapper, the rainclouds and `ggfactorialrain()`. The F test is one-sided, so
  'effectsize' gives eta and omega squared a one-sided interval ending at 1.00; BetterGG draws the
  two-sided 90% interval instead (Lakens, 2014: its lower bound is the same number and it excludes 0
  exactly when p < .05), from the F test 'ggstatsplot' stored, and only after checking that the
  recomputed estimate equals the printed one (a repeated-measures omega squared keeps its one-sided
  interval). Cramer's V of a chi-squared test (also one-sided) gets the same two-sided 90%
  interval, recomputed from the table. `es.conf.level = 0.95` gives 95%. Other effect sizes
  (d, g, r) keep 'ggstatsplot''s `conf.level` (95%). `es.ci = FALSE` removes every interval from the subtitle and
  the Bayes caption. (The Bayes caption itself: `bf.message = FALSE`, as in 'ggstatsplot'.)
- **`ggfactorialrain()` subtitle**: each term's F test now carries partial eta squared with its
  interval (`effectsize::F_to_eta2()`, two-sided, `es.conf.level`), two decimals as APA 7 and
  every other effect size (more only where two would show a nonzero value as .00); terms are named by the axis and legend titles ("Dose x Supplement"), one line each. New
  `style = "rain"` (default), `"violin"` (violin, box and jittered points) or `"means"` (means with
  95% CIs only; `points = TRUE` adds faint raw points); `y.limits` sets the response scale with
  whole-number breaks. New `bettergg_stats(plot)` returns the tests, intervals and cell means drawn.
- **Dots never form lines.** The rain is now jittered points (`geom_point`, fixed seed 1123, no
  random-number use in the session) inside a lane left of the box, and where values are tied (a
  rating scale, round amounts) also a little up and down: at most 0.2 of the step of a scale with up
  to 15 values (a dot never reaches the next value), else 1.5% of the range. New `jitter.width` and
  `jitter.height` set either amount (`jitter.height = 0`: every dot at its exact value). Same rule in
  every raincloud, `ggfactorialrain()`, the points of `ggbetweenstats()` (which 'ggstatsplot' jitters
  sideways only), `ggscatterstats()` (both axes) and every recipe. A dot is never drawn past the
  scale's ends (`y.limits`, else the lowest and highest value): tied values at an end spread inward.
  A very small note under the figure says the points were jittered (`jitter.note = FALSE` leaves it
  out; grouped figures print it once). Only the drawing moves: every statistic uses the exact values. Old dot-layout `rain.args` (binwidth,
  layout, ...) warn and are ignored. The 'beeswarm' dependency is gone.
- **Figures fit their saved size.** `save_figure(fit = TRUE)` wraps a title or caption that is wider
  than the figure and puts a statistics subtitle on two lines (never splitting an interval), panel by
  panel in a combined figure. New `figure_lint(plot, width, height)` lists text clipped at the edge,
  overlapping text and text below the minimum size; `save_figure(lint = "warn")` runs it on every
  saved figure (`"error"` stops, `"off"` skips). The pairwise-test note beside the panel is fitted
  the same way; when a short panel (single-column size) leaves it no room even on two lines, it
  moves under the figure into the caption. The check measures with Cairo for fonts whose
  subscripts break 'ragg' (Calibri).
- **Fixes from the cross-model review (Sonnet 5.5, Sol 6.2).** The factorial recipe refuses a
  supplied model without sum-to-zero contrasts (its F tests would be simple effects); a data column
  named like a drawing column (`rain_x`, `cell`, ...) is refused instead of overwritten;
  `ggproportion()` tests the cells it draws even when two conditions' joined names coincide;
  `ggcondindirect()` never overwrites a covariate with a product term; `ggmediation(estimates =)`
  keeps the table's interval level and refuses mixed standardized rows; `figure_lint()` reads
  flipped (horizontal) plots correctly; the means-only factorial axis is ticked across the intervals
  drawn; 'lavaan' >= 0.7 is required for mediation.
- **New `combine_figures()`**: several figures in one, with bold panel letters (A, B, ...), a legend
  shared by panels drawn once, an optional overall title and one text size.
- **`ggproportion()` for factorial designs**: new `colour` (second factor), `success` (the category
  counted, e.g. "Yes"), `style = "point"` (point and Wilson interval per condition, the default with
  `colour`), `lines` and `stats` (one omnibus chi-squared test by condition with Cramer's V and its
  interval, from `statsExpressions::contingency_table()` as in `ggbarstats()`; no per-condition
  tests).
- **Mediation and moderation figures**: new `ggmediation()` (path diagram with a, b, c, c' and the
  bootstrap indirect effect, each with its interval), `mediation_table()`, `ggmoderation()` (simple
  slopes, optional Johnson-Neyman region) and `ggcondindirect()` (conditional indirect effect).
- **Stacked bars with many groups** (`ggbarstats()`, `recipe_barstats()`): bar labels wrap to the
  room each bar has (also after ":", "/" or "_", and then every label breaks the same way); group
  sizes and per-bar tests get smaller with many bars, so 9 bars no longer overlap.
- **Scatter** (`ggscatterstats()`): 'ggstatsplot''s colours and fit line with smaller dots (size 2);
  tied values (round amounts, a rating scale) are jittered a little both ways by the same rule as
  the rain, so they no longer stack in rows; data without ties (aggregated points) are drawn
  exactly. `point.width.jitter` / `point.height.jitter` you set are kept. A `position` inside
  `point.args` is refused with a message (it broke deep inside 'ggstatsplot').
- `CITATION.cff`: the title's closing quote.

# BetterGG 0.2.4

Raincloud consistency (`ggbetweenrain()`, `ggwithinrain()`, their `grouped_*` versions and
`recipe_betweenrain()`/`recipe_withinrain()`); the bracket, letter and number fixes also reach
`ggbetweenstats()`/`ggwithinstats()` and the other wrappers' subtitles.

- Rain dots are one fixed size (1.6 mm) in every group and panel. Before, ggdist shrank the dots
  until the tallest stack fitted, so tied values (a 1-7 or 1-9 rating scale, means of a few items,
  n = 200 per group) turned into slivers that looked like flat lines, and each panel of a figure
  had its own dot size. A long stack of ties now overlaps its dots (`overflow = "compress"`), so
  its length still shows the count. Within-subjects points are spread a little sideways (at most
  0.08, by their place in the condition, no random numbers) so tied values show as a row of
  points; the values never move.
- Pairwise brackets no longer overwrite each other: 'ggstatsplot' steps each bracket up by a
  fixed share of the data range, so with many brackets (5 groups, 10 pairs) each step became
  smaller than its label. Brackets now sit in rows spaced for their labels (in millimetres of a
  9 cm panel), above all the data; brackets that share no group share a row. Also in
  `ggbetweenstats()`/`ggwithinstats()`.
- The y axis covers the data (whole numbers for a short rating scale), not the rows of brackets.
  New `y.limits = c(1, 7)` gives the response scale: the axis covers it and the brackets sit above
  it. (`+ scale_y_continuous(limits = c(1, 7))` removed every bracket above 7.)
  A named `y = ` (the 'ggstatsplot' argument) is not taken for an abbreviation of `y.limits`: the
  check for abbreviated BetterGG arguments skips every argument name of the wrapped 'ggstatsplot'
  function (raincloud, bar and pie figures).
- The labels of the group centres ("mean = x.xx", ggstatsplot's own text) sit in one row under the
  data, centred on each group, instead of being pushed by ggrepel onto the box, the cloud or each
  other; in narrow panels every second label goes one row lower; left of the data when horizontal.
- New `pairwise.display = "letters"`: all pairwise comparisons as a compact letter display above
  the groups (groups sharing a letter do not differ at `pairwise.alpha`), computed from
  'ggstatsplot''s own adjusted p-values for every pair. New `pairwise_letters()` (insert-absorb
  algorithm).
- Games-Howell + Holm: with `type = "parametric"`, 'ggstatsplot' runs Games-Howell, whose
  p-values are already adjusted for all pairs, and then applies `p.adjust.method` ("holm") to
  them again, labelled "Holm-adj.". BetterGG keeps the numbers but the pairwise note now reads
  "Games-Howell (already family-wise), then Holm"; `p.adjust.method = "none"` gives Games-Howell
  adjusted once. Documented in `?ggbetweenrain`.
- Subtitles and captions: a number 'ggstatsplot' prints in scientific notation (e.g.
  `omega_p^2 = 4.71e-03`) is shown with fixed decimals from its exact value (`0.005`; three
  decimals when two would show 0.00), and a confidence interval that ends at exactly 1 (the
  one-sided intervals of omega/eta squared and Cramer's V) is labelled `CI95%, one-sided`. The
  recipes' `figure_apa_p()` does the same. Only the effect sizes that 'effectsize' estimates
  one-sided count: a correlation of 1 keeps its two-sided `[1.00, 1.00]`.
- APA leading zeros: effect sizes that cannot exceed 1 (correlations, R-squared, eta/omega/epsilon
  squared, Cramer's V, phi, Pearson's C, Kendall's W) are written without the zero before the
  decimal point, in the estimate and its confidence interval (`r = -.87, CI [-.93, -.74]`), as
  p-values already were; `ggcorrmat()` cells too (`-.87`, `.10`). Cohen's d, Hedges' g, xi, t, F,
  BF and n keep it. The recipes write the same text, and their Bayes captions now go through
  `figure_apa_p()` as the plots' captions do. `options(BetterGG.apa = FALSE)` switches it off.
  Also the uncorrected (jamovi) Cramer's V subtitle of the bar and pie recipes. A value shown
  as zero has no sign (`.00`, never `-.00`) in subtitles, captions, correlation cells and the
  reliability figure's item-rest r and alpha. A confidence interval ending at 1 is called
  one-sided only for eta/omega/epsilon squared, Cramer's V, phi, Tschuprow, Fei, Pearson's C
  and Kendall's W (not Cohen's f or w, whose one-sided intervals end above 1).
  The axis of item-rest correlations (`ggreliability()`) and the colour legend of `ggcorrmat()`
  read `0, .5, 1` and `-1, -.5, 0, .5, 1`, and the `ggcorrmat()` note reads
  "non-significant at p < .05" (figures and recipes; `p < .0001`, never `1e-04`). The note of the
  letter display reads "Same letter: p >= .05".
- A nonzero value is never shown as zero: F and partial eta squared (factorial figures), Cronbach's
  alpha, the uncorrected Cramer's V, the group means labelled on between-group, raincloud and
  histogram figures, and the regression estimates, test statistics and per-bar chi-squared values
  of the coefficient and bar recipes get three decimals (or two significant digits) where two
  would print 0.00, as subtitles already did. Figure labels that 'ggstatsplot' writes in
  scientific notation (a coefficient of `2.45e-03`, a mean of `1.00e-03`) now get fixed decimals
  (`0.002`, `0.001`), as their recipes write them. An effect size or bound a hand-made label
  rounds to `0.00` is widened from its exact value; an exact zero has no sign. A share below
  0.5% in `ggfreqbars()`/`ggproportion()` (and their recipes) reads `<1%`, not `0%`, and a
  weighted n below .005 is shown with two significant digits, not as 0.
  Correlation-matrix cells and item-rest r labels keep two decimals, as in an APA table.
- Grouped `ggbetweenstats()`/`ggwithinstats()`: the last panel now gets its letters
  (`pairwise.display = "letters"`) and the Games-Howell note too (before, only the other panels).
- The fixed-decimal rewrite leaves p-values to `apa_p()` (one it could not verify stays as shown),
  and when two stored results both fit a number shown in scientific notation but print
  differently, it writes the shown value instead of picking one.
- Weighted figures: `ggfreqbars()`/`recipe_freqbars()`, `recipe_barstats()`, `recipe_piestats()`
  and `recipe_histostats()` stop with an error for a negative weight or count (before, it was
  added in silently), as `recipe_proportion()` does; a count column that expands rows must hold
  whole numbers (2.7 used to become 2). The help pages of `ggproportion()`/`recipe_proportion()`
  name their weight errors.

# BetterGG 0.2.3

- `ggfactorialrain()`/`recipe_factorialrain()`: when the outcome has few distinct values (2 to 15,
  e.g. a 1-7 rating scale) the rain points are also jittered vertically, by at most 0.15 of the
  smallest gap between two values (never towards a neighbouring value), and spread a little wider
  sideways, instead of forming flat lines. Continuous outcomes are unchanged. The jitter keeps its
  fixed seed. (`ggbetweenrain()` draws a beeswarm at the exact values and `ggwithinrain()` joins
  each subject's points by lines; neither is jittered, so neither changes.)
- `ggbarstats()`, `ggpiestats()` (and their `grouped_*` versions), `recipe_barstats()` and
  `recipe_piestats()` have two new arguments:
  - `min_label_percent = 5`: segments below 5% get no percentage label (thin segments' labels
    overlapped); the legend still names them. `0` labels every non-empty segment.
  - `wrap_width = 40`: legend labels, and the bar labels of the x axis, wrap at 40 characters;
    a category name longer than that puts the legend below the plot, one entry per row. Up to six
    bars share about 70 characters of x axis (at least 10 each); with more bars the labels are
    angled as before. The rule "angle when the names total more than 60 characters" is replaced by
    this wrapping.
- An ordered factor shown by the fill colours of a bar or pie chart is coloured in scale order: a
  diverging red-grey-blue palette (`hcl.colors("Blue-Red 2")`, first level red) for an odd number
  of levels, whose middle level is a neutral grey, and a sequential blue palette
  (`hcl.colors("Blues 3")`, light to dark) for an even number; a grey ramp with
  `options(BetterGG.palette = "grey")`. Unordered factors and a palette you choose are unchanged.
  Only an ordered factor with at most 11 levels counts as a rating scale; a longer one (e.g. a
  list of regions stored as ordinal) is drawn as unordered (`ggfreqbars()`: horizontal bars sorted
  by count).
- `ggbarstats()`/`ggpiestats()` with more unordered categories than the palette has colours (more
  than 8 under the default NEJM palette) stopped with an error; they now use
  `hcl.colors(n, "Dark 3")`, as `recipe_barstats()`/`recipe_piestats()` already did.
- New `ggfreqbars()` and `recipe_freqbars()`: one categorical variable as bars labelled with their
  percentages, an alternative to a pie. With `orientation = "auto"`, an unordered variable with
  more than 8 categories or a name longer than `wrap_width` gets horizontal bars sorted by count;
  otherwise vertical bars in level (scale) order. Counts and case weights are supported.
- New `ggproportion()` and `recipe_proportion()`: the proportion of 1s of a 0/1 (or FALSE/TRUE)
  variable as a bar with its Wilson score confidence interval (the interval of `prop.test()`
  without continuity correction; named in the caption), one bar per level of an optional `group`.
  Weights count as frequency weights; negative weights, or a group whose weights sum to 0, are an
  error. Any value other than 0/1 is an error. Use it instead of a
  histogram of a 0/1 variable.
  The groups also sit in a column named after the group variable, and the tick labels
  ("group (n = 40)") are matched by position, so code that renames a variable's categories on
  the finished figure renames its ticks.
- `ggfreqbars()` and `ggproportion()` draw their figure by running the code their recipe writes.
- `ggpiestats()` draws no empty axis lines, ticks or tick labels (`recipe_piestats()` has not since
  0.2.2; the function still drew them with `theme_apa()`).

# BetterGG 0.2.2

- `ggreliability()`/`recipe_reliability()`: the item-rest panel no longer cuts off labels near its
  edges (a negative item-rest r, or "not estimable", which now starts at 0 and runs right).
- The wrappers warn when 'ggstatsplot' silently draws a figure without the statistics subtitle
  that was asked for (it catches errors in its statistics; with `type = "bayes"` a grouping
  column named `g` is one cause).
- `grouped_ggbetweenstats()` and the other `grouped_*` wrappers recognise an abbreviated
  `pal =` or `ggth =` (as R does when the call reaches the ggstatsplot function). Before, the
  user's palette or theme was drawn over by the BetterGG palette and `theme_apa()`.
- Bayesian rainclouds (`recipe_betweenrain()`/`recipe_withinrain()`, `type = "bayes"`) with three
  or more groups draw a bar for every pair labelled with its Bayes factor, as `ggbetweenstats()`
  does (0.2.1 drew none). A grouping column named `g` or `g_...` no longer stops the figure:
  `performance::r2_bayes()` inside statsExpressions drops such parameters as g-priors and fails,
  so the generated code runs the tests on a copy with the column renamed (statistics identical).
- `ggreliability()` and `recipe_reliability()`: an item with the same value in every row (or
  whose other items sum to a constant) gets an item-rest correlation labelled "not estimable"
  and a warning naming it, instead of "NA"; a constant total score gives "Cronbach's alpha = not
  estimable" instead of NaN.
- `figure_statistics()` also catches typed missing values (`NA_real_`, `NA_integer_`,
  `NA_character_`) in a statistics label.
- Greyscale (`options(BetterGG.palette = "grey")`): the 'ggstatsplot' wrappers now draw points
  and outlines in the darker outline greys. A closure over a loop variable gave the colour scale
  the light fill greys, so outlines were as pale as fills. Raincloud rain dots are filled with
  their outline colour, so the lightest group's dots are no longer faint (identical colours for
  the other palettes, whose fill and outline colours are the same).
  The dots draw no fill legend key of their own, so a raincloud with its own x title draws
  without an "Unable to apply staged modifications" warning.
- Correlation matrices (`ggcorrmat()` and `recipe_corrmat()`): the crosses over non-significant
  cells are grey and drawn under the coefficients, which stay readable.
- `recipe_piestats()` draws no empty axis lines or tick labels, and has one legend guide (title
  and borderless keys).
- Scatter plots (`ggscatterstats()` and `recipe_scatterstats()`): the marginal histograms no
  longer label their counts; on the ~1 cm margins those tick labels collided.
- Faceted `recipe_histostats()`: each panel's mean label sits in headroom above the bars, beside
  its line on the side with more room, instead of over the tallest bar or clipped at the edge;
  its count axis shows whole numbers only.
- `recipe_barstats()` and `recipe_factorialrain()`: with more than six categories, or names
  longer than 60 characters in total, the x labels are angled (bar charts also get room on the
  left for the first label), instead of overlapping. Group-size labels shrink only with many bars
  (from 4 at six bars or fewer to 2.5 at ten or more), not because the names are long.
- `ggbetweenstats()`/`grouped_ggbetweenstats()` leave the random-number stream, and the jittered
  point positions, exactly as plain ggstatsplot does. BetterGG's softer points are now set on
  ggstatsplot's own point layer after the call instead of being passed as `point.args` (whose
  default draws a seed for the jitter); before, the stream after a call was one draw behind.
- `ggbetweenstats()`, `grouped_ggbetweenstats()` and the between-subjects rainclouds warn when
  given `var.equal = TRUE` with a parametric test: 'ggstatsplot' ignores it and draws Welch's test
  (and Games-Howell pairwise comparisons). `recipe_betweenrain(var.equal = TRUE)` honours it.
- `save_figure()` no longer fails on PNG/TIFF/JPEG with fonts whose subscripts 'ragg'
  mis-measures (Calibri at some sizes measured ~15 million inches high, "Viewport has zero
  dimension(s)"). It measures the font at the requested resolution and, if needed, draws that
  file with R's Cairo device instead, with a warning.

# BetterGG 0.2.1

- Recipe figures with `stats = TRUE` never print a statistic as NA. When a test cannot be computed
  from the data (an empty cell of the design, a term confounded with another, a variable with no
  variation), its line reads "not estimable from these data" and a warning names the terms; a
  statsExpressions label that contains NA is replaced by "Statistics not shown: the test could not
  be computed from these data." Inf is kept, since a one-sided confidence interval ends at Inf. The
  check is `figure_statistics()`, written by `recipe_setup(stats = TRUE)`; every recipe's subtitle
  goes through it, and `recipe_factorialrain()` now writes the statistics helpers in its setup too.
- The per-bar goodness-of-fit labels of `recipe_barstats()` and `recipe_piestats()` read "not
  estimable" for a bar with a single category, instead of "p = NA".
- `recipe_barstats()` and `recipe_piestats()` take `cramers_v = "uncorrected"` to print Cramer's V
  as jamovi and SPSS report it, `sqrt(chi^2 / (n * (k - 1)))` from the same test and without an
  interval. The default, `"bias-corrected"`, is unchanged and matches `ggbarstats()`, which prints
  the bias-corrected V (statsExpressions uses `effectsize::cramers_v(adjust = TRUE)`); on small
  tables the two differ noticeably (for example .00 corrected against .16 uncorrected).
- Bayesian rainclouds (`type = "bayes"`) no longer warn "Unknown or uninitialised column:
  `p.value`" (a Bayesian test has no p-value). With three or more groups the pairwise note says
  no bars are drawn for Bayes factors, instead of naming a significance level.

# BetterGG 0.2.0

- Code recipes: `recipe_betweenrain()`, `recipe_withinrain()`, `recipe_factorialrain()`,
  `recipe_histostats()`, `recipe_scatterstats()`, `recipe_corrmat()`, `recipe_barstats()`,
  `recipe_piestats()`, `recipe_coefstats()`, `recipe_reliability()` and `recipe_setup()` write
  readable, self-contained ggplot2 code that draws the same figure as the BetterGG plot. The code
  runs without BetterGG. Statistics on recipe figures are off by default; with `stats = TRUE` they are
  recomputed with 'statsExpressions' and printed with APA p-values. Round-trip tests compare each
  recipe's built layers, values, colours and labels with the real plot (with ggstatsplot 1.1.3; with
  1.1.2 the within-subject clouds and the bar charts are built slightly differently).
- New plots: `ggfactorialrain()` for factorial designs and covariates (model-based means and
  confidence intervals; exact type III F tests via `drop1()`, not `emmeans::joint_tests()`, which
  stores F rounded to three decimals) and `ggreliability()` (item responses, item-rest correlations,
  Cronbach's alpha, jamovi's reverse scoring).
- Long facet titles in faceted recipes and `ggfactorialrain()` wrap at 30 characters instead of
  being clipped at the panel edge.
- `apa_p()` no longer warns about the significance threshold in `ggcorrmat()` captions.
- The BetterGG font is registered for the Windows screen and `png()` devices (knitr's default on
  Windows), which removes "font family not found" warnings in knitted reports.
- The NEJM colours are written out (identical to the ggsci palette, tested), so recipes need no
  palette package.
- Requires ggstatsplot >= 1.1.2 (was 1.1.3) so BetterGG installs in WebR; its own tests pass with
  1.1.2.

# BetterGG 0.1.0

- Format p-values from exact ggstatsplot results with explicit mismatch warnings.
- Add between- and within-subject raincloud plots and grouped variants.
- Provide APA presentation defaults, palette controls, and publication exports.
- Avoid extra random draws when constructing styling defaults; test statistical
  results against ggstatsplot under matching seeds.
- Document grouped argument abbreviations, Windows font rendering, and random
  stream limitations.

- Make font export tests use installed font identities across operating systems.
  Test missing-default fallback explicitly, with no skipped font assertions.

Prepared release candidate; publication and remote installation checks are pending.
