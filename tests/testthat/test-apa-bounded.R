# APA leading zeros for bounded effect sizes, the one-sided CI label, and the
# fixed-decimal rewrite (0.2.4 review fixes). Each member of the class "a number
# on a figure that does not match what ggstatsplot computed, or is written in
# the wrong style" gets its own check, with controls that must stay unchanged.

lab_text <- function(x) paste(deparse(x, width.cutoff = 500L), collapse = "")
recipe_plot <- function(code, ...) {
  env <- new.env(parent = globalenv())
  extra <- list(...)
  for (nm in names(extra)) assign(nm, extra[[nm]], envir = env)
  eval(parse(text = code, keep.source = FALSE), envir = env)
  env$r_plot
}

test_that("bounded effect sizes lose the leading zero in estimate and CI; unbounded ones keep it", {
  # omega squared: two-sided 90% interval (0.2.5), no leading zero
  s <- lab_text(suppressWarnings(ggbetweenstats(mtcars, cyl, mpg))$labels$subtitle)
  expect_match(s, "widehat(omega[\"p\"]^2) == \".74\"", fixed = TRUE)
  expect_match(s, "CI[\"90%\"] ~ \"[\" * \".53\", \".84\" * \"]\"", fixed = TRUE)
  # Pearson r and its CI, negative values
  s <- lab_text(ggscatterstats(mtcars, wt, mpg, marginal = FALSE)$labels$subtitle)
  expect_match(s, "== \"-.87\"", fixed = TRUE)
  expect_match(s, "\"[\" * \"-.93\", \"-.74\" * \"]\"", fixed = TRUE)
  # Cramer's V (CI starting at .00), Pearson's C
  s <- lab_text(suppressWarnings(ggbarstats(mtcars, am, cyl))$labels$subtitle)
  expect_match(s, "== \".46\"", fixed = TRUE)
  expect_match(s, "CI[\"90%\"] ~ \"[\" * \".00\", \".76\" * \"]\"", fixed = TRUE) # two-sided 90% (0.2.5)
  expect_match(lab_text(suppressWarnings(ggpiestats(mtcars, cyl))$labels$subtitle), "== \".26\"", fixed = TRUE)
  # rank-biserial r, epsilon squared (rank), Kendall's W
  s <- lab_text(suppressWarnings(ggbetweenstats(mtcars, am, mpg, type = "nonparametric"))$labels$subtitle)
  expect_match(s, "== \"-.66\"", fixed = TRUE)
  expect_match(lab_text(suppressWarnings(ggbetweenstats(mtcars, cyl, mpg, type = "nonparametric"))$labels$subtitle),
    "== \".83\"", fixed = TRUE)
  expect_match(lab_text(suppressWarnings(ggwithinstats(ggstatsplot::bugs_long, condition, desire,
    type = "nonparametric"))$labels$subtitle), "== \".21\"", fixed = TRUE)
  # Bayesian Cramer's V (statsExpressions names it "Cramers_v") and Cohen's g (McNemar, at most .5)
  s <- lab_text(suppressWarnings(ggbarstats(mtcars, am, cyl))$labels$caption)
  expect_match(s, "^\"posterior\" == \".", fixed = TRUE)
  expect_false(grepl("\"0.", s, fixed = TRUE))
  mc <- data.frame(id = rep(1:40, 2), time = rep(c("t1", "t2"), each = 40),
    yes = c(rep(c("y", "n"), c(25, 15)), rep(c("y", "n"), c(12, 28))))
  s <- lab_text(suppressWarnings(ggbarstats(mc, yes, time, paired = TRUE))$labels$subtitle)
  expect_match(s, "[\"Cohen\"] == \".", fixed = TRUE)
  # Bayesian caption: posterior R2 loses it; the JZS prior width keeps it
  s <- lab_text(suppressWarnings(ggbetweenstats(mtcars, cyl, mpg))$labels$caption)
  expect_match(s, "^\"posterior\" == \".71\"", fixed = TRUE)
  expect_match(s, "italic(\"r\")[\"Cauchy\"]^\"JZS\" == \"0.71\"", fixed = TRUE)
  # controls: Hedges' g, robust xi and their CIs keep the zero
  s <- lab_text(suppressWarnings(ggbetweenstats(mtcars, am, mpg))$labels$subtitle)
  expect_match(s, "== \"-1.35\"", fixed = TRUE)
  expect_match(s, "\"-0.51\" * \"]\"", fixed = TRUE)
  s <- lab_text(suppressWarnings(gghistostats(mtcars, mpg, test.value = 20))$labels$subtitle)
  expect_match(s, "widehat(italic(\"g\"))[\"Hedges\"] == \"0.01\"", fixed = TRUE)
  set.seed(1)
  s <- lab_text(suppressWarnings(ggbetweenstats(mtcars, cyl, mpg, type = "robust"))$labels$subtitle)
  expect_match(s, "\"[\" * \"0.", fixed = TRUE)
  # the option switches it off with the p-values
  old <- options(BetterGG.apa = FALSE)
  on.exit(options(old))
  expect_match(lab_text(ggscatterstats(mtcars, wt, mpg, marginal = FALSE)$labels$subtitle), "== \"-0.87\"", fixed = TRUE)
})

test_that("correlation matrix cells: two decimals, no leading zero, in the plot and its recipe", {
  real <- ggplot2::ggplot_build(ggcorrmat(mtcars[, c("mpg", "wt", "hp", "qsec")]))$data
  real <- unlist(lapply(real, function(x) if ("label" %in% names(x)) x$label))
  expect_identical(head(real, 6), c("-.87", "-.78", ".66", ".42", "-.17", "-.71"))
  rec <- ggplot2::ggplot_build(recipe_plot(recipe_corrmat("mtcars", c("mpg", "wt", "hp", "qsec"), name = "r")))$data
  rec <- unlist(lapply(rec, function(x) if ("label" %in% names(x)) x$label))
  expect_identical(rec[rec != ""], real[real != ""])
  # a value rounding to 0 has no sign; ggcorrmat's own digits are kept (digits = 1: -.9, not -.90)
  one <- ggplot2::ggplot_build(ggcorrmat(mtcars[, c("mpg", "wt", "hp", "qsec")], digits = 1))$data
  one <- unlist(lapply(one, function(x) if ("label" %in% names(x)) x$label))
  expect_identical(head(one, 3), c("-.9", "-.8", ".7"))
  expect_identical(BetterGG:::.corr_cells_apa(ggplot2::ggplot() + ggplot2::geom_tile() +
    ggplot2::geom_text(label = c(round(-0.001, 2), 0.1)))$layers[[2]]$aes_params$label, c(".00", ".10"))
  # a value rounding to one decimal keeps two (.10, not .1)
  expect_identical(BetterGG:::.corr_cells_apa(ggplot2::ggplot() + ggplot2::geom_tile() +
    ggplot2::geom_text(label = c(0.1, -0.5, NA)))$layers[[2]]$aes_params$label, c(".10", "-.50", ""))
})

test_that("recipe subtitles and Bayes captions match the real plot", {
  expect_identical(lab_text(recipe_plot(recipe_scatterstats("mtcars", "wt", "mpg", name = "r", stats = TRUE))$labels$subtitle),
    lab_text(ggscatterstats(mtcars, wt, mpg, marginal = FALSE)$labels$subtitle))
  expect_identical(lab_text(recipe_plot(recipe_betweenrain("mtcars", "cyl", "mpg", name = "r", stats = TRUE))$labels$subtitle),
    lab_text(suppressWarnings(ggbetweenrain(mtcars, cyl, mpg))$labels$subtitle))
  cap <- recipe_plot(recipe_betweenrain("mtcars", "cyl", "mpg", name = "r", stats = TRUE, bf.message = TRUE))$labels$caption
  expect_identical(lab_text(cap), lab_text(suppressWarnings(ggbetweenrain(mtcars, cyl, mpg))$labels$caption))
})

test_that("a correlation of 1 has a two-sided interval [1, 1], not 'one-sided'", {
  perfect <- data.frame(x = 1:20, y = 2 * (1:20))
  s <- lab_text(suppressWarnings(ggscatterstats(perfect, x, y, marginal = FALSE))$labels$subtitle)
  expect_false(grepl("one-sided", s, fixed = TRUE))
  rs <- lab_text(recipe_plot(recipe_scatterstats("perfect", "x", "y", name = "r", stats = TRUE), perfect = perfect)$labels$subtitle)
  expect_false(grepl("one-sided", rs, fixed = TRUE))
  # omega squared's interval is now two-sided 90% (0.2.5), the same in the plot and the recipe
  real <- lab_text(suppressWarnings(ggbetweenstats(mtcars, cyl, mpg))$labels$subtitle)
  rec <- lab_text(recipe_plot(recipe_betweenrain("mtcars", "cyl", "mpg", name = "r", stats = TRUE))$labels$subtitle)
  expect_match(real, "CI[\"90%\"]", fixed = TRUE)
  expect_match(rec, "CI[\"90%\"] ~ \"[\" * \".53\", \".84\" * \"]\"", fixed = TRUE)
  expect_false(grepl("one-sided", rec, fixed = TRUE))
})

test_that("the fixed-decimal rewrite never touches a p-value and never guesses between two results", {
  lab <- quote(list(italic("F")(2, 29) == "5.00", italic(p) == "6.82e-03", widehat(omega["p"]^2) == "9.84e-03"))
  src <- data.frame(statistic = 5, p.value = 0.006823375, estimate = 0.00984, effectsize = "Omega2")
  out <- lab_text(BetterGG:::.fixed_numbers(lab, src))
  expect_match(out, "italic(p) == \"6.82e-03\"", fixed = TRUE)
  expect_match(out, "== \"0.01\"", fixed = TRUE)
  # two stored values fit "1.23e+05" but print differently: the shown value is used
  lab <- quote(list(italic("t") == "1.23e+05", widehat(italic("g")) == "1.23e+05"))
  src <- data.frame(estimate = 123400, statistic = 123000, effectsize = "Hedges' g")
  expect_identical(lab_text(BetterGG:::.fixed_numbers(lab, src)),
    "list(italic(\"t\") == \"123000.00\", widehat(italic(\"g\")) == \"123000.00\")")
  # a value that is still 0 at three decimals gets two significant digits, never ".000"
  src <- data.frame(conf.low = 0.000233, effectsize = "Eta2")
  expect_match(lab_text(BetterGG:::.fixed_numbers(quote(list(CI["95%"] ~ "[" * "2.33e-04")), src)), "\"0.00023\"", fixed = TRUE)
  # control: one fitting value gives its exact digits
  src <- data.frame(estimate = 0.000751, effectsize = "Omega2")
  expect_match(lab_text(BetterGG:::.fixed_numbers(quote(list(widehat(omega) == "7.50e-04")), src)), "\"0.001\"", fixed = TRUE)
})

test_that("grouped ggbetweenstats: every panel gets letters and the Games-Howell note", {
  g <- suppressWarnings(grouped_ggbetweenstats(mtcars, cyl, mpg, grouping.var = am, pairwise.display = "letters"))
  panels <- c(g$patches$plots, list(g))
  for (p in panels) {
    geoms <- vapply(p$layers, function(l) class(l$geom)[1], "")
    expect_false("GeomSignif" %in% geoms)
    letters_layer <- p$layers[[which(geoms == "GeomText")[1]]]
    expect_true(all(nzchar(letters_layer$data$letters)))
  }
  # am = 1 (the top panel): all three pairs differ, so three different letters
  top <- g$layers[[which(vapply(g$layers, function(l) class(l$geom)[1], "") == "GeomText")[1]]]$data$letters
  mpc <- BetterGG:::.pairwise_of(g)
  expect_identical(top, pairwise_letters(levels(factor(mtcars$cyl)), mpc$group1, mpc$group2, mpc$p.value))
  g2 <- suppressWarnings(grouped_ggbetweenstats(mtcars, cyl, mpg, grouping.var = am))
  for (p in c(g2$patches$plots, list(g2))) {
    expect_match(lab_text(p$scales$get_scales("y")$secondary.axis$name), "already family-wise", fixed = TRUE)
  }
})

test_that("a bounded value shown as zero has no sign, in subtitles and recipes alike (-0.00 -> .00)", {
  lab <- quote(list(widehat(italic(r))["Pearson"] == "-0.00", CI["95%"] ~ "[" * "-0.00", "0.35" * "]"))
  src <- data.frame(estimate = -0.001, conf.low = -0.002, conf.high = 0.35, effectsize = "Pearson correlation")
  want <- quote(list(widehat(italic(r))["Pearson"] == ".00", CI["95%"] ~ "[" * ".00", ".35" * "]"))
  expect_identical(BetterGG:::.bounded_no_zero(lab, src), want)
  e <- new.env(); eval(parse(text = BetterGG:::.apa_p_helper_code()), e)
  # the recipe also widens (exact values known); without them it strips the sign
  expect_identical(e$figure_apa_p(lab, NULL, src),
    quote(list(widehat(italic(r))["Pearson"] == "-.001", CI["95%"] ~ "[" * "-.002", ".35" * "]")))
  expect_identical(e$figure_apa_p(lab, NULL, data.frame(effectsize = "Pearson correlation")), want)
  # a real negative keeps its sign
  expect_identical(BetterGG:::.no_leading_zero("-0.04"), "-.04")
})

test_that("the recipe names a one-sided interval once, also for a factor effectsize column", {
  lab <- quote(list(widehat(omega["p"]^2) == "0.05", CI["95%"] ~ "[" * "0.01", "1.00" * "]"))
  src <- data.frame(estimate = 0.05, conf.low = 0.01, conf.high = 1, effectsize = factor("Omega2 (partial)"))
  e <- new.env(); eval(parse(text = BetterGG:::.apa_p_helper_code()), e)
  once <- e$figure_apa_p(lab, NULL, src)
  expect_identical(e$figure_apa_p(once, NULL, src), once)
  expect_identical(once, quote(list(widehat(omega["p"]^2) == ".05", CI["95%, one-sided"] ~ "[" * ".01", "1.00" * "]")))
})

test_that("Cohen's w and f are never called one-sided (their one-sided intervals end above 1)", {
  for (es in c("Cohen's w", "Cohen's f")) {
    expect_false(BetterGG:::.one_sided_ci(data.frame(conf.high = 1, effectsize = es)))
  }
  expect_true(BetterGG:::.one_sided_ci(data.frame(conf.high = 1, effectsize = "Cramers_v")))
})

test_that("reliability item-rest r never shows -.00 (figure and recipe)", {
  set.seed(97)
  d <- data.frame(a = sample(1:5, 30, TRUE), b = sample(1:5, 30, TRUE), c = sample(1:5, 30, TRUE))
  rest_b <- stats::cor(d$b, d$a + d$c)
  expect_true(rest_b < 0 && rest_b > -0.005) # the data really give a tiny negative r
  labels_of <- function(p) {
    plots <- c(list(p), if (inherits(p, "patchwork")) p$patches$plots)
    unlist(lapply(plots, function(q) c(as.character(q$data$label),
      unlist(lapply(q$layers, function(l) if (is.data.frame(l$data)) as.character(l$data$label))))))
  }
  real <- suppressWarnings(ggreliability(d, c("a", "b", "c"), stats = TRUE))
  shown <- labels_of(real)
  expect_true(".00" %in% shown)
  expect_false(any(grepl("^-[.]?0*[.]?0+$", shown)))
  e <- new.env(); assign("d", d, e)
  suppressWarnings(eval(parse(text = recipe_reliability("d", c("a", "b", "c"), stats = TRUE, name = "r")), e))
  expect_identical(sort(as.character(e$r_correlations$label)), sort(c(".03", ".00", ".11")))
})

test_that("a nonzero effect size or bound rounded to 0.00 gets more decimals (subtitle and recipe)", {
  lab <- quote(list(widehat(italic(r))["Pearson"] == "0.00", CI["95%"] ~ "[" * "-0.06", "0.00" * "]"))
  src <- data.frame(estimate = 0.0031, conf.low = -0.06, conf.high = -0.0004, effectsize = "Pearson correlation")
  want <- quote(list(widehat(italic(r))["Pearson"] == ".003", CI["95%"] ~ "[" * "-.06", "-.0004" * "]"))
  expect_identical(BetterGG:::.bounded_no_zero(BetterGG:::.widen_zero(lab, src), src), want)
  e <- new.env(); eval(parse(text = BetterGG:::.apa_p_helper_code()), e)
  expect_identical(e$figure_apa_p(lab, NULL, src), want)
  # an unbounded effect size keeps its zero but also gets the decimals
  lab_d <- quote(list(widehat(italic(d))["Cohen"] == "0.00", CI["95%"] ~ "[" * "-0.30", "0.31" * "]"))
  src_d <- data.frame(estimate = 0.004, conf.low = -0.3, conf.high = 0.31, effectsize = "Cohen's d")
  want_d <- quote(list(widehat(italic(d))["Cohen"] == "0.004", CI["95%"] ~ "[" * "-0.30", "0.31" * "]"))
  expect_identical(BetterGG:::.widen_zero(lab_d, src_d), want_d)
  expect_identical(e$figure_apa_p(lab_d, NULL, src_d), want_d)
  # an exact zero, and a "0.00" that does not belong to the value, stay as shown
  src0 <- data.frame(estimate = 0, conf.low = -0.06, conf.high = 0.02, effectsize = "Pearson correlation")
  expect_identical(BetterGG:::.widen_zero(lab, src0)[[2]], lab[[2]])
  src_far <- data.frame(estimate = 0.2, conf.low = -0.06, conf.high = 0.3, effectsize = "Pearson correlation")
  expect_identical(BetterGG:::.widen_zero(lab, src_far), lab)
})

test_that("a real scatter plot with a tiny correlation shows it, and its recipe agrees", {
  set.seed(11)
  x <- rnorm(2000)
  e0 <- stats::resid(stats::lm(rnorm(2000) ~ x))
  d <- data.frame(x = x, y = e0 + 0.003 * x)
  r <- stats::cor(d$x, d$y)
  expect_true(r > 0 && r < 0.005)
  real <- apa_p(ggstatsplot::ggscatterstats(d, x, y, marginal = FALSE))
  shown <- paste(deparse(real$labels$subtitle), collapse = "")
  expect_match(shown, paste0("\"", sub("^0", "", formatC(r, format = "f", digits = 3)), "\""), fixed = TRUE)
  expect_false(grepl("== \".00\"", shown, fixed = TRUE))
  env <- new.env(); assign("d", d, env)
  eval(parse(text = recipe_scatterstats("d", "x", "y", stats = TRUE, name = "r")), env)
  expect_identical(env$r_subtitle, real$labels$subtitle)
})

test_that("BetterGG's own numbers (eta_p2, alpha, uncorrected V) never show a nonzero value as zero", {
  x <- c(0.0031, -0.0004, 0.00002, 0, 0.004999, 0.0049, 0.46, -0.87, 1, NA, Inf)
  expect_identical(BetterGG:::.apa_decimals(x, bounded = TRUE),
    c(".003", "-.0004", ".00002", ".00", ".005", ".005", ".46", "-.87", "1.00", "NA", "Inf"))
  # the recipe's copy gives the same text for every value
  e <- new.env(); eval(parse(text = BetterGG:::.apa_decimals_code("figure_decimals")), e)
  expect_identical(e$figure_decimals(x), BetterGG:::.apa_decimals(x, bounded = TRUE))
  # partial eta squared of a term with a tiny F
  tests <- data.frame(`model term` = "a", df1 = 1, df2 = 500, F.ratio = 0.4, p.value = 0.53, check.names = FALSE)
  f_text <- function(t) paste(deparse(BetterGG:::.factorial_env$figure_f_tests(t)), collapse = " ")
  expect_match(f_text(tests), "eta[p]^2 ~ \"= .001,\"", fixed = TRUE)
  # each recipe that prints one of these defines the function it calls
  for (code in c(recipe_reliability("d", c("a", "b"), stats = TRUE, setup = FALSE),
    recipe_barstats("d", "x", "y", stats = TRUE, cramers_v = "uncorrected", setup = FALSE))) {
    expect_match(code, "figure_decimals <- function(x)", fixed = TRUE)
  }
})

test_that("a tiny coefficient is shown in fixed decimals, never 2.45e-03 or 0.00, and the recipe agrees", {
  set.seed(11)
  x <- rnorm(2000); z <- rnorm(2000)
  d <- data.frame(x = x, z = z, y = 0.003 * x + 0.5 * z + rnorm(2000))
  m <- stats::lm(y ~ x + z, d)
  b <- unname(stats::coef(m)["x"])
  expect_true(b > 0 && b < 0.005) # the data really give a tiny coefficient
  real <- ggcoefstats(m)
  geoms <- vapply(real$layers, function(l) class(l$geom)[1], "")
  shown <- vapply(real$layers[[which(geoms == "GeomLabelRepel")]]$data$expression,
    function(e) paste(deparse(e), collapse = ""), "")
  want <- formatC(b, format = "f", digits = 3)
  expect_true(any(grepl(paste0("\"", want, "\""), shown, fixed = TRUE)))
  expect_false(any(grepl("e-0", shown, fixed = TRUE)))
  env <- new.env(); assign("m", m, env)
  eval(parse(text = recipe_coefstats("m", stats = TRUE, name = "r")), env)
  expect_true(any(grepl(paste0("'", want, "'|\"", want, "\""), env$r_table$label)))
  expect_false(any(grepl("[\"']0[.]00[\"']", env$r_table$label)))
})

test_that("a bar's goodness-of-fit chi-squared below .005 is not shown as 0.00 (recipe)", {
  d <- data.frame(a = factor(c(rep("p", 501), rep("q", 499), rep("p", 30), rep("q", 70))),
    b = factor(c(rep("u", 1000), rep("v", 100))))
  e <- new.env(); assign("d", d, e)
  eval(parse(text = recipe_barstats("d", "a", "b", stats = TRUE)), e)
  chi <- unname(stats::chisq.test(table(d$a[d$b == "u"]))$statistic)
  expect_true(chi > 0 && chi < 0.005)
  expect_match(e$plot_bar_tests$test_label[e$plot_bar_tests$b == "u"], formatC(chi, format = "f", digits = 3), fixed = TRUE)
})

test_that("a meta-analytic summary estimate keeps its leading zero (not a bounded statistic)", {
  skip_if_not_installed("metafor")
  d <- data.frame(term = paste("study", 1:8), estimate = c(0.12, 0.25, 0.08, 0.31, 0.15, 0.2, 0.05, 0.18),
    std.error = c(0.05, 0.08, 0.06, 0.1, 0.04, 0.07, 0.05, 0.06))
  p <- ggcoefstats(d, meta.analytic.effect = TRUE, bf.message = FALSE)
  src <- ggstatsplot::extract_stats(p)$subtitle_data
  expect_false(BetterGG:::.bounded_effect(src)) # "meta-analytic summary estimate"
  shown <- paste(deparse(p$labels$subtitle, width.cutoff = 500L), collapse = "")
  expect_match(shown, paste0("== \"", formatC(src$estimate, format = "f", digits = 2), "\""), fixed = TRUE)
  expect_match(shown, "italic(p) <", fixed = TRUE)
})

test_that("correlation axes and legends drop the leading zero (reliability, corrmat; figure and recipe)", {
  set.seed(97)
  d <- data.frame(a = sample(1:5, 30, TRUE), b = sample(1:5, 30, TRUE), c = sample(1:5, 30, TRUE))
  real <- suppressWarnings(ggreliability(d, c("a", "b", "c")))
  rest <- real # the right-hand panel (item-rest r) is the last plot of the patchwork
  axis_labels <- function(p) ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x$get_labels()
  expect_identical(axis_labels(rest), c("0", ".5", "1"))
  e <- new.env(); assign("d", d, e)
  suppressWarnings(eval(parse(text = recipe_reliability("d", c("a", "b", "c"), name = "r")), e))
  expect_identical(axis_labels(e$r_rest_plot), c("0", ".5", "1"))
  legend_labels <- function(p) {
    b <- ggplot2::ggplot_build(p)
    b$plot$scales$get_scales("fill")$get_labels()
  }
  cm <- ggcorrmat(mtcars[c("mpg", "wt", "hp")])
  expect_identical(legend_labels(cm), c("-1", "-.5", "0", ".5", "1"))
  e2 <- new.env(); assign("cars", mtcars[c("mpg", "wt", "hp")], e2)
  eval(parse(text = recipe_corrmat("cars", c("mpg", "wt", "hp"), name = "r")), e2)
  expect_identical(legend_labels(e2$r_plot), c("-1", "-.5", "0", ".5", "1"))
  # the original ggstatsplot plot is not changed through shared scales
  plain <- ggstatsplot::ggcorrmat(mtcars[c("mpg", "wt", "hp")])
  expect_false(identical(legend_labels(plain), c("-1", "-.5", "0", ".5", "1")))
})

test_that("the correlation-matrix note gives the significance level without a leading zero (figure and recipe)", {
  cars <- mtcars[c("mpg", "wt", "hp")]
  for (sig in c(0.05, 0.01)) {
    real <- lab_text(ggcorrmat(cars, sig.level = sig)$labels$caption)
    want <- paste0("\"< \" ~ \"", sub("^0", "", format(sig)), "\"")
    expect_match(real, want, fixed = TRUE)
    e <- new.env(); assign("cars", cars, e)
    eval(parse(text = recipe_corrmat("cars", c("mpg", "wt", "hp"), sig.level = sig, name = "r")), e)
    expect_identical(lab_text(e$r_plot$labels$caption), real)
  }
})

test_that("a tiny F, an exact signed zero and a small significance level follow the display rule", {
  tests <- data.frame(`model term` = "a", df1 = 1, df2 = 500, F.ratio = 0.0004, p.value = 0.98, check.names = FALSE)
  expect_match(paste(deparse(BetterGG:::.factorial_env$figure_f_tests(tests)), collapse = " "), "= 0.0004,", fixed = TRUE)
  e <- new.env(); eval(parse(text = BetterGG:::.apa_decimals_code("figure_number", bounded = FALSE)), e)
  expect_identical(e$figure_number(c(0.0004, 12.345, -0.001)), BetterGG:::.apa_decimals(c(0.0004, 12.345, -0.001)))
  expect_identical(e$figure_number(c(0.0004, 12.345, -0.001)), c("0.0004", "12.35", "-0.001"))
  # an exact zero shown as "-0.00" loses the sign, for d as for r (figure and recipe)
  lab <- quote(list(widehat(italic(d))["Cohen"] == "-0.00", CI["95%"] ~ "[" * "-0.30", "0.31" * "]"))
  src <- data.frame(estimate = 0, conf.low = -0.3, conf.high = 0.31, effectsize = "Cohen's d")
  want <- quote(list(widehat(italic(d))["Cohen"] == "0.00", CI["95%"] ~ "[" * "-0.30", "0.31" * "]"))
  expect_identical(BetterGG:::.widen_zero(lab, src), want)
  h <- new.env(); eval(parse(text = BetterGG:::.apa_p_helper_code()), h)
  expect_identical(h$figure_apa_p(lab, NULL, src), want)
  # p < .0001, never p < 1e-04
  cars <- mtcars[c("mpg", "wt", "hp")]
  real <- lab_text(ggcorrmat(cars, sig.level = 0.0001)$labels$caption)
  expect_match(real, "\"< \" ~ \".0001\"", fixed = TRUE)
  r <- new.env(); assign("cars", cars, r)
  eval(parse(text = recipe_corrmat("cars", c("mpg", "wt", "hp"), sig.level = 0.0001, name = "r")), r)
  expect_identical(lab_text(r$r_plot$labels$caption), real)
})

test_that("a group mean near zero is shown in fixed decimals on the figure and in its recipe", {
  set.seed(2)
  d <- data.frame(g = factor(rep(c("a", "b"), each = 20)), y = c(rnorm(20), rnorm(20, 3)))
  d$y[d$g == "a"] <- d$y[d$g == "a"] - mean(d$y[d$g == "a"]) + 0.001
  centre_labels <- function(p) unlist(lapply(p$layers, function(l)
    if (is.data.frame(l$data) && "expression" %in% names(l$data)) vapply(l$data$expression, lab_text, ""))) 
  shown <- centre_labels(ggbetweenstats(d, g, y))
  expect_true(any(grepl("== \"0.001\"", shown, fixed = TRUE)))
  expect_false(any(grepl("e-0", shown, fixed = TRUE)))
  # histogram: the centre label on the top axis
  one <- data.frame(y = d$y[d$g == "a"])
  hist <- gghistostats(one, y)
  sec <- hist$scales$get_scales("x")$secondary.axis$labels
  expect_identical(lab_text(sec), "expression(list(widehat(mu)[mean] == \"0.001\"))")
  e <- new.env(); assign("one", one, e)
  eval(parse(text = recipe_histostats("one", "y", name = "r")), e)
  expect_match(e$r_centre_label, "=='0.001'", fixed = TRUE)
  # raincloud recipe labels its means the same way
  e2 <- new.env(); assign("d", d, e2)
  eval(parse(text = recipe_betweenrain("d", "g", "y", name = "r")), e2)
  expect_true(any(grepl("=='0.001'", e2$r_summary$label, fixed = TRUE)))
  expect_false(any(grepl("0[.]00'", e2$r_summary$label)))
})

test_that("tiny shares, weighted n and chi-squared are never shown as zero; plain text labels stay", {
  d <- data.frame(x = factor(c("a", rep("b", 999))))
  e <- new.env(); assign("d", d, e)
  eval(parse(text = recipe_freqbars("d", "x", name = "r")), e)
  expect_identical(as.character(e$r_cells$label[e$r_cells$x == "a"]), "<1%")
  real <- ggfreqbars(d, x)
  expect_identical(as.character(real$data$label[real$data$x == "a"]), "<1%")
  w <- data.frame(x = factor(c("a", "b")), w = c(0.001, 0.002))
  ew <- new.env(); assign("w", w, ew)
  eval(parse(text = recipe_freqbars("w", "x", weights = "w", name = "r")), ew)
  expect_identical(ew$r_n, "0.003")
  # a text label that only looks like scientific notation is left alone
  p <- ggplot2::ggplot() + ggplot2::geom_text(ggplot2::aes(x = 1, y = 1, label = label), data = data.frame(label = "1e3"))
  expect_identical(BetterGG:::.fixed_layer_labels(p$layers[[1]])$data$label, "1e3")
  # the uncorrected Cramer's V recipe defines every helper it calls
  code <- recipe_barstats("d", "x", "y", stats = TRUE, cramers_v = "uncorrected", setup = FALSE)
  expect_match(code, "figure_number <- function(x)", fixed = TRUE)
  expect_match(code, "chi2 = figure_number(", fixed = TRUE)
})
