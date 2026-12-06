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
  # omega squared (one-sided CI to 1.00, which keeps its 1)
  s <- lab_text(suppressWarnings(ggbetweenstats(mtcars, cyl, mpg))$labels$subtitle)
  expect_match(s, "widehat(omega[\"p\"]^2) == \".74\"", fixed = TRUE)
  expect_match(s, "\"[\" * \".53\", \"1.00\" * \"]\"", fixed = TRUE)
  # Pearson r and its CI, negative values
  s <- lab_text(ggscatterstats(mtcars, wt, mpg, marginal = FALSE)$labels$subtitle)
  expect_match(s, "== \"-.87\"", fixed = TRUE)
  expect_match(s, "\"[\" * \"-.93\", \"-.74\" * \"]\"", fixed = TRUE)
  # Cramer's V (CI starting at .00), Pearson's C
  s <- lab_text(suppressWarnings(ggbarstats(mtcars, am, cyl))$labels$subtitle)
  expect_match(s, "== \".46\"", fixed = TRUE)
  expect_match(s, "\"[\" * \".00\", \".82\" * \"]\"", fixed = TRUE)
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
  # control: omega squared's interval to 1 is one-sided, in the plot and the recipe
  expect_match(lab_text(suppressWarnings(ggbetweenstats(mtcars, cyl, mpg))$labels$subtitle), "one-sided", fixed = TRUE)
  expect_match(lab_text(recipe_plot(recipe_betweenrain("mtcars", "cyl", "mpg", name = "r", stats = TRUE))$labels$subtitle),
    "one-sided", fixed = TRUE)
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
  expect_identical(e$figure_apa_p(lab, NULL, src), want)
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
