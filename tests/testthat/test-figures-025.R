# BetterGG 0.2.5: effect-size intervals, factorial styles, lint and fit,
# multi-panel figures, grouped proportions, bar labels, scatter.

rplot <- function(code, ...) run_recipe(code, ...)$r_plot
sub_text <- function(p) paste(deparse(p$labels$subtitle), collapse = " ")
cap_text <- function(p) paste(deparse(p$labels$caption), collapse = " ")

test_that("ANOVA eta/omega squared interval: two-sided 90% by default, from the printed F test", {
  p <- suppressWarnings(ggbetweenstats(mtcars, cyl, mpg))
  s <- sub_text(p)
  expect_match(s, "CI[\"90%\"]", fixed = TRUE)
  src <- ggstatsplot::extract_stats(p)$subtitle_data
  es <- effectsize::F_to_omega2(src$statistic, src$df, src$df.error, ci = 0.90, alternative = "two.sided")
  expect_match(s, BetterGG:::.apa_decimals(es$CI_high, bounded = TRUE), fixed = TRUE)
  expect_false(grepl("\"1.00\"", s, fixed = TRUE)) # not the one-sided upper bound
  # the estimate itself is ggstatsplot's
  expect_equal(es$Omega2_partial %||% es[[1]], src$estimate)
  st <- bettergg_stats(p)$effect_size_ci
  expect_equal(st$conf.level, 0.90)
  expect_identical(st$alternative, "two.sided")
  # 95% on request
  p95 <- suppressWarnings(ggbetweenstats(mtcars, cyl, mpg, es.conf.level = 0.95))
  expect_match(sub_text(p95), "CI[\"95%\"]", fixed = TRUE)
})

test_that("es.ci = FALSE removes every interval from subtitle and Bayes caption; TRUE keeps them", {
  on <- suppressWarnings(ggbetweenstats(mtcars, am, mpg))
  off <- suppressWarnings(ggbetweenstats(mtcars, am, mpg, es.ci = FALSE))
  expect_match(sub_text(on), "CI[", fixed = TRUE)
  expect_false(grepl("CI[", sub_text(off), fixed = TRUE))
  expect_match(cap_text(on), "CI[", fixed = TRUE)
  expect_false(grepl("CI[", cap_text(off), fixed = TRUE))
  # the rest of the subtitle is unchanged
  expect_match(sub_text(off), "italic(\"n\")[\"obs\"]", fixed = TRUE)
  expect_error(ggbetweenstats(mtcars, am, mpg, es.ci = "no"), "es.ci")
})

test_that("Cramer's V gets the two-sided 90% interval from the same table; g keeps 95%", {
  t_on <- sub_text(suppressWarnings(ggbetweenstats(mtcars, am, mpg)))
  expect_match(t_on, "CI[\"95%\"]", fixed = TRUE)
  b <- sub_text(suppressWarnings(ggbarstats(mtcars, am, cyl)))
  ref <- effectsize::cramers_v(table(mtcars$am, mtcars$cyl), adjust = TRUE, ci = 0.90, alternative = "two.sided")
  expect_match(b, "CI[\"90%\"]", fixed = TRUE)
  expect_match(b, paste0("\"", BetterGG:::.apa_decimals(ref$CI_high, bounded = TRUE), "\" * \"]\""), fixed = TRUE)
  # the recipe prints the same interval
  rec <- sub_text(run_recipe(recipe_barstats("mtcars", "am", "cyl", stats = TRUE, name = "r"), mtcars = mtcars)$r_plot)
  expect_match(rec, paste0("\"", BetterGG:::.apa_decimals(ref$CI_high, bounded = TRUE), "\" * \"]\""), fixed = TRUE)
  b95 <- sub_text(suppressWarnings(ggbarstats(mtcars, am, cyl, es.conf.level = 0.95)))
  expect_match(b95, "CI[\"95%\"]", fixed = TRUE)
})

test_that("jitter: tied values move a little up and down (never to the next value); jitter.height = 0 keeps exact values", {
  rule <- BetterGG:::.rain_layout_env$figure_rain_jitter
  expect_equal(rule(rep(1:7, 10), 0.11)$height, 0.2)        # a 1-7 scale: 0.2 of a step
  expect_equal(rule(c(0, 0, 50, seq(1, 100, 1)), 0.11)$height, 0.015 * 100) # many values with ties
  expect_equal(rule(c(1.1, 2.3, 3.7), 0.11)$height, 0)      # no ties: not moved
  expect_equal(rule(rep(1:7, 10), 0.11, width = 0.05, height = 0)$width, 0.05)
  lk <- data.frame(g = factor(rep(c("a", "b"), each = 60)), y = rep(1:6, 20))
  p <- suppressWarnings(ggbetweenrain(lk, g, y, results.subtitle = FALSE, bf.message = FALSE))
  d <- ggplot2::ggplot_build(p)$data[[2]]
  off <- d$y - round(d$y)
  expect_gt(stats::sd(off), 0.05)
  expect_lte(max(abs(off)), 0.2 + 1e-12)
  p0 <- suppressWarnings(ggbetweenrain(lk, g, y, results.subtitle = FALSE, bf.message = FALSE, jitter.height = 0))
  expect_equal(sort(ggplot2::ggplot_build(p0)$data[[2]]$y), sort(lk$y))
  expect_error(ggbetweenrain(lk, g, y, jitter.height = -1), "jitter.height")
  # ggbetweenstats points too, keeping ggstatsplot's seed
  b <- suppressWarnings(ggbetweenstats(lk, g, y, results.subtitle = FALSE, bf.message = FALSE))
  pos <- Filter(function(l) inherits(l$position, "PositionJitterdodge"), b$layers)[[1]]$position
  expect_equal(pos$jitter.height, 0.2)
  # within subjects: each line joins its own moved points
  w <- data.frame(id = rep(1:40, 2), cond = factor(rep(c("pre", "post"), each = 40), c("pre", "post")), y = rep(1:5, 16))
  wp <- suppressWarnings(ggwithinrain(w, cond, y, subject.id = id, results.subtitle = FALSE, bf.message = FALSE))
  expect_gt(stats::sd(wp$data$.bgg_rain_y - wp$data$y), 0.05)
  expect_lte(max(abs(wp$data$.bgg_rain_y - wp$data$y)), 0.2 + 1e-12)
  # recipes draw the same
  rec <- run_recipe(recipe_betweenrain("lk", "g", "y", name = "r"), lk = lk)$r_plot
  expect_equal(sort(ggplot2::ggplot_build(rec)$data[[2]]$y), sort(d$y))
})

tooth <- transform(ToothGrowth, dose = factor(dose))

test_that("factorial subtitle: eta_p^2 with a two-sided 90% interval, 3 decimals, terms named by the labels", {
  p <- ggfactorialrain(tooth, dose, len, colour = supp, stats = TRUE, xlab = "Dose", legend.title = "Supplement")
  s <- sub_text(p)
  expect_match(s, "\"Dose:\"", fixed = TRUE)
  expect_match(s, "Dose \u00d7 Supplement:", fixed = TRUE)
  expect_match(s, "= .77,", fixed = TRUE) # two decimals (APA 7)
  expect_false(grepl("= .773,", s, fixed = TRUE))
  expect_match(s, "CI[\"90%\"]", fixed = TRUE)
  st <- bettergg_stats(p)$tests
  es <- effectsize::F_to_eta2(st$F, st$df1, st$df2, ci = 0.90, alternative = "two.sided")
  expect_equal(st$eta2_p, es$Eta2_partial)
  expect_equal(st$conf.low, es$CI_low)
  expect_equal(st$conf.high, es$CI_high)
  # no interval, or 95%
  expect_false(grepl("CI[", sub_text(ggfactorialrain(tooth, dose, len, colour = supp, stats = TRUE, es.ci = FALSE)), fixed = TRUE))
  expect_match(sub_text(ggfactorialrain(tooth, dose, len, colour = supp, stats = TRUE, es.conf.level = 0.95)),
    "CI[\"95%\"]", fixed = TRUE)
})

test_that("factorial styles: rain, violin and means draw what they say, and the recipe draws the same", {
  for (st in c("rain", "violin", "means")) {
    real <- ggfactorialrain(tooth, dose, len, colour = supp, style = st)
    rec <- rplot(recipe_factorialrain("tooth", "dose", "len", colour = "supp", name = "r", style = st), tooth = tooth)
    expect_recipe_matches(real, rec)
    g <- vapply(real$layers, function(l) class(l$geom)[1], "")
    expect_identical(any(grepl("Slab", g)), st == "rain", label = st)
    expect_identical("GeomViolin" %in% g, st == "violin", label = st)
    expect_identical("GeomPoint" %in% g[vapply(real$layers, function(l) inherits(l$position, "PositionJitter"), NA)],
      st != "means", label = st)
  }
  # raw points on the means plot on request
  m <- ggfactorialrain(tooth, dose, len, colour = supp, style = "means", points = TRUE)
  expect_true(any(vapply(m$layers, function(l) inherits(l$position, "PositionJitter"), NA)))
  # y limits are kept and labelled
  y <- ggfactorialrain(tooth, dose, len, colour = supp, y.limits = c(0, 40))
  range <- ggplot2::ggplot_build(y)$layout$panel_params[[1]]$y.range
  expect_lte(range[1], 0)
  expect_gte(range[2], 40)
})

test_that("figure_lint finds clipped and overlapping text, and a clean figure passes", {
  clean <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point() + theme_apa()
  expect_identical(nrow(figure_lint(clean, 6, 4)), 0L)
  long <- clean + ggplot2::labs(title = strrep("A very long title that cannot fit ", 4))
  out <- figure_lint(long, 3.5, 3)
  expect_true(any(out$check == "clipped"))
  over <- clean + ggplot2::annotate("text", x = 3, y = 25, label = "XXXXXXXX") +
    ggplot2::annotate("text", x = 3.05, y = 25, label = "XXXXXXXX")
  expect_true(any(figure_lint(over, 6, 4)$check == "overlap"))
})

test_that("save_figure wraps a long title and splits a wide statistics subtitle, so the lint is clean", {
  tmp <- withr::local_tempdir()
  long <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point() + theme_apa() +
    ggplot2::labs(title = strrep("A long title for a narrow figure ", 3))
  f <- save_figure(long, file.path(tmp, "a.png"), width = 3.5, height = 3, lint = "off", fit = FALSE)
  expect_gt(nrow(figure_lint(long, 3.5, 3)), 0L)
  f <- save_figure(long, file.path(tmp, "b.png"), width = 3.5, height = 3, lint = "error")
  expect_identical(nrow(attr(f, "lint")), 0L)
  # a plotmath statistics line on two lines, the interval kept whole
  lab <- quote(list(chi["Pearson"]^2 * "(" * 8 * ")" == "12.60", italic(p) == ".126",
    widehat(italic("V"))["Cramer"] == ".10", CI["95%"] ~ "[" * ".00", ".17" * "]", italic("n")["obs"] == "450"))
  two <- BetterGG:::.split_plotmath(lab, function(l) nchar(paste(deparse(l), collapse = "")))
  expect_identical(as.character(two[[1]]), "displaystyle")
  halves <- c(paste(deparse(two[[2]][[2]]), collapse = ""), paste(deparse(two[[2]][[3]]), collapse = ""))
  expect_identical(sum(grepl("\".00\"", halves, fixed = TRUE) & grepl("\".17\"", halves, fixed = TRUE)), 1L)
})

test_that("combine_figures: panel letters, one legend, each panel's statistics", {
  a <- ggfactorialrain(tooth, dose, len, colour = supp, stats = TRUE, style = "means")
  b <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  p <- combine_figures(a, b, ncol = 2)
  expect_s3_class(p, "patchwork")
  expect_identical(names(bettergg_stats(p)), "A")
  q <- combine_figures(list(b, a), labels = c("Left", "Right"))
  expect_identical(names(bettergg_stats(q)), "Right")
  expect_error(combine_figures(a, "x"), "ggplot")
  expect_error(combine_figures(a, b, labels = c("only one")), "one label per figure")
  tmp <- withr::local_tempdir()
  f <- save_figure(p, file.path(tmp, "c.png"), width = "double", height = 4.5, lint = "off")
  expect_true(file.exists(f))
})

test_that("ggproportion: Wilson intervals as prop.test, a named success level, conditions by two factors", {
  d <- expand.grid(A = c("a1", "a2"), B = c("b1", "b2"), rep = 1:30)
  set.seed(3)
  d$out <- ifelse(runif(nrow(d)) < 0.3 + 0.2 * (d$A == "a2") + 0.15 * (d$B == "b2"), "Yes", "No")
  p <- ggproportion(d, out, group = A, colour = B, success = "Yes", stats = TRUE)
  s <- p$data
  for (i in seq_len(nrow(s))) {
    k <- sum(d$out == "Yes" & d$A == s$level[i] & d$B == s$colour_level[i])
    n <- sum(d$A == s$level[i] & d$B == s$colour_level[i])
    pt <- stats::prop.test(k, n, correct = FALSE)
    expect_equal(c(s$lower[i], s$upper[i]), as.numeric(pt$conf.int), tolerance = 1e-10)
  }
  expect_identical(nrow(s), 4L)
  # one omnibus test, the same one ggbarstats prints for the four conditions
  d$cond <- interaction(d$A, d$B, sep = " / ")
  d$yes <- factor(d$out == "Yes", c(TRUE, FALSE))
  ref <- ggstatsplot::extract_stats(ggstatsplot::ggbarstats(d, yes, cond))$subtitle_data
  expect_match(sub_text(p), sprintf("\"%.2f\"", ref$statistic), fixed = TRUE)
  v90 <- effectsize::cramers_v(table(d$yes, d$cond), adjust = TRUE, ci = 0.90, alternative = "two.sided")
  expect_equal(v90$Cramers_v_adjusted, ref$estimate)
  expect_match(sub_text(p), paste0("\"", BetterGG:::.apa_decimals(v90$CI_high, bounded = TRUE), "\" * \"]\""), fixed = TRUE)
  expect_match(sub_text(p), "CI[\"90%\"]", fixed = TRUE)
  # point style by default with colour; no per-condition tests
  g <- vapply(p$layers, function(l) class(l$geom)[1], "")
  expect_true(all(c("GeomErrorbar", "GeomPoint") %in% g))
  # 0.2.6: capped black intervals drawn under a filled point of the means' size,
  # so the interval shows beyond the marker (it was hidden behind an open circle)
  expect_lt(which(g == "GeomErrorbar"), which(g == "GeomPoint"))
  pt <- p$layers[[which(g == "GeomPoint")]]
  expect_identical(pt$aes_params$shape, 21)
  expect_identical(pt$aes_params$colour, "black")
  expect_false("shape" %in% names(pt$mapping)) # one glyph, as ggfactorialrain(): their legends can merge
  expect_false("GeomText" %in% g)
  # es.ci = FALSE drops the interval of V only
  off <- ggproportion(d, out, group = A, colour = B, success = "Yes", stats = TRUE, es.ci = FALSE)
  expect_false(grepl("CI[", sub_text(off), fixed = TRUE))
  # the function draws the recipe's figure
  rec <- rplot(recipe_proportion("d", "out", group = "A", colour = "B", success = "Yes", name = "r", lines = TRUE), d = d)
  expect_recipe_matches(ggproportion(d, out, group = A, colour = B, success = "Yes", lines = TRUE), rec)
  # guards
  expect_error(ggproportion(d, out, group = A, success = "Maybe"), "no value")
  expect_error(ggproportion(d, out, group = A), "only 0 and 1")
  expect_error(ggproportion(d, out, success = "Yes", stats = TRUE), "need a 'group'")
})

test_that("bar labels: when one category label wraps, every label breaks at its separator", {
  wrap <- BetterGG:::.eval_code(BetterGG:::.wrap_code(7))
  expect_identical(wrap(c("Run:War", "Run:Child")), c("Run:\nWar", "Run:\nChild"))
  expect_identical(wrap(c("Run:War", "Fast:War")), c("Run:\nWar", "Fast:\nWar"))
  expect_identical(wrap(c("a:b", "c:d")), c("a:b", "c:d")) # nothing wraps: unchanged
  expect_identical(BetterGG:::.axis_wrap_width(9, 40), 7)
  sizes <- BetterGG:::.bar_label_sizes(9)
  expect_lt(sizes[["n"]], 4)
  expect_lte(sizes[["p"]], sizes[["n"]])
})

test_that("scatter: tied values jittered both ways (owner, 0.2.5); untied data exact; user's jitter kept", {
  expect_error(ggscatterstats(mtcars, wt, mpg, point.args = list(position = ggplot2::position_jitter())), "position")
  pts <- function(p) ggplot2::layer_data(p, which(vapply(p$layers, function(l) inherits(l$geom, "GeomPoint"), NA))[1])
  # aggregated data, no ties: every point at its exact value
  agg <- data.frame(x = c(1.1, 2.3, 3.2, 4.8, 5.5), y = c(2.2, 3.1, 4.5, 4.9, 6.1))
  d <- pts(ggscatterstats(agg, x, y, marginal = FALSE))
  expect_equal(sort(d$x), sort(agg$x))
  expect_equal(sort(d$y), sort(agg$y))
  # round amounts: jittered within 1.5% of the range, never moved further
  set.seed(1)
  don <- data.frame(x = sample(1:20, 200, TRUE), y = sample(c(0, 5, 10, 20, 25, 50, 100, 1:30), 200, TRUE))
  d <- pts(ggscatterstats(don, x, y, marginal = FALSE))
  expect_false(isTRUE(all.equal(sort(d$y), sort(don$y)))) # moved
  expect_lte(max(abs(sort(d$y) - sort(don$y))), 0.015 * 100 + 1e-9)
  expect_lte(max(abs(sort(d$x) - sort(don$x))), 0.015 * 19 + 1e-9) # 20 values (> 15): 1.5% of the range 19
  # the user's own jitter wins
  p0 <- ggscatterstats(don, x, y, marginal = FALSE, point.height.jitter = 0, point.width.jitter = 0)
  expect_equal(sort(pts(p0)$y), sort(don$y))
  # the look: ggstatsplot's colours and line, smaller dots
  l <- ggscatterstats(don, x, y, marginal = FALSE)$layers[[1]]
  expect_equal(l$aes_params$size, 2)
})

test_that("means style without points: the y axis is ticked across the intervals drawn, not the raw data", {
  set.seed(7)
  d <- data.frame(a = factor(rep(c("p", "q", "r"), each = 200)), b = factor(rep(c("u", "v"), 300)),
    y = round(pmin(100, stats::rexp(600, 1 / 20))))
  d$y[1:3] <- c(0, 100, 100) # raw data spans 0-100, the means sit near 20
  inside <- function(p) {
    pp <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y
    br <- pp$get_breaks()
    br[!is.na(br) & br >= pp$continuous_range[1] & br <= pp$continuous_range[2]]
  }
  real <- suppressWarnings(ggfactorialrain(d, a, y, colour = b, style = "means"))
  expect_gte(length(inside(real)), 3L)
  code <- recipe_factorialrain("d", "a", "y", colour = "b", style = "means", name = "r")
  env <- new.env(parent = globalenv()); env$d <- d
  eval(parse(text = code, keep.source = FALSE), envir = env)
  expect_identical(inside(env$r_plot), inside(real))
  # with points the axis still follows the raw data
  with_pts <- suppressWarnings(ggfactorialrain(d, a, y, colour = b, style = "means", points = TRUE))
  expect_gte(max(inside(with_pts)), 80)
})

# ---- review round 1, 2026-12-17 ----------------------------------------------------

test_that("factorial recipe refuses a supplied model without sum-to-zero contrasts (Sonnet 1)", {
  tg <- ToothGrowth
  tg$dose <- factor(tg$dose)
  run <- function(m) {
    env <- new.env(parent = globalenv())
    env$tg <- tg
    env$m <- m
    env$mm <- as.data.frame(emmeans::emmeans(m, ~ dose * supp))
    code <- recipe_factorialrain("tg", "dose", "len", colour = "supp", means = "mm", model = "m",
      stats = TRUE, name = "r")
    eval(parse(text = code, keep.source = FALSE), envir = env)
    env$r_tests
  }
  expect_error(run(lm(len ~ dose * supp, tg)), "sum-to-zero")
  ok <- run(lm(len ~ dose * supp, tg, contrasts = list(dose = "contr.sum", supp = "contr.sum")))
  t2 <- tg
  stats::contrasts(t2$dose) <- stats::contr.sum(3)
  stats::contrasts(t2$supp) <- stats::contr.sum(2)
  expect_equal(run(lm(len ~ dose * supp, t2))$F.ratio, ok$F.ratio)
})

test_that("a data column named like a drawing column is refused, not overwritten (Sol 2)", {
  d <- data.frame(g = rep(c("A", "B"), each = 3), rain_x = 10:15)
  expect_error(recipe_betweenrain("d", "g", "rain_x"), "used for drawing")
  expect_error(recipe_withinrain("d", "g", "rain_y", "id"), "used for drawing")
  expect_error(recipe_factorialrain("d", "cell", "y"), "used for drawing")
  e <- data.frame(a = factor(rep(1:2, 10)), .bgg_x = stats::rnorm(20))
  expect_error(ggfactorialrain(e, a, .bgg_x), "used for drawing")
})

test_that("ggcondindirect: a covariate's name never changes the estimates (Sol 3)", {
  skip_if_not_installed("lavaan")
  set.seed(1)
  d <- as.data.frame(matrix(stats::rnorm(400), 80, 5))
  names(d) <- c("x", "m", "y", "w", "XW_bgg")
  a <- suppressWarnings(ggcondindirect(d, x, m, y, w, covariates = "XW_bgg", path = "b", boot = 0))
  names(d)[5] <- "z"
  b <- suppressWarnings(ggcondindirect(d, x, m, y, w, covariates = "z", path = "b", boot = 0))
  expect_equal(bettergg_stats(a)$est, bettergg_stats(b)$est)
})

test_that("ggmediation(estimates =) keeps the table's interval level and scale (Sol 6)", {
  e <- data.frame(path = c("a1", "b1", "cp", "ind1"), est = .2, ci.low = .1, ci.high = .3, conf.level = .90)
  expect_warning(p <- ggmediation(estimates = e), "90%")
  expect_equal(unique(bettergg_stats(p)$conf.level), 0.90)
  expect_match(p$labels$caption, "90% CIs")
  e$standardized <- c(TRUE, TRUE, FALSE, TRUE)
  expect_error(suppressWarnings(ggmediation(estimates = e)), "mixes")
})

test_that("figure_lint compares points with the panel in a flipped plot (Sol 8)", {
  d <- data.frame(x = 1:3, y = 101:103)
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y)) + ggplot2::geom_point() + ggplot2::coord_flip()
  expect_equal(nrow(figure_lint(p)), 0L)
  # control: a point truly outside is still reported
  q <- p + ggplot2::scale_y_continuous(limits = c(101, 102), oob = scales::oob_keep)
  expect_true("points_outside" %in% figure_lint(q)$check)
  h <- suppressWarnings(ggbetweenrain(mtcars, cyl, mpg, orientation = "horizontal"))
  expect_false("points_outside" %in% figure_lint(h)$check)
})

test_that("rain and violin without points: the y axis still covers the raw data (Sol 5)", {
  d <- data.frame(g = rep(c("A", "B"), each = 100), y = rep(c(rep(0:8, 11), 100), 2))
  for (st in c("rain", "violin")) {
    p <- suppressWarnings(ggfactorialrain(d, g, y, style = st, points = FALSE))
    br <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$get_breaks()
    expect_gte(max(br, na.rm = TRUE), 100)
  }
})

test_that("ggproportion tests the cells it draws, even when joined names coincide (Sol 1)", {
  d <- data.frame(g = rep(c("A", "A / B", "A"), each = 20), h = rep(c("B / C", "C", "C"), each = 20),
    y = sequence(rep(20, 3)) <= rep(c(16, 4, 10), each = 20))
  sub <- paste(deparse(ggproportion(d, y, g, h, stats = TRUE)$labels$subtitle), collapse = "")
  expect_match(sub, "2 * \")\" == \"14.40\"", fixed = TRUE)
})

test_that("save_figure fits the pairwise-test note, and leaves the caller's plot alone", {
  for (o in c("vertical", "horizontal")) {
    p <- suppressWarnings(ggbetweenrain(mtcars, cyl, mpg, orientation = o))
    before <- p$scales$get_scales("y")$secondary.axis$name
    f <- withr::local_tempfile(fileext = ".png")
    expect_no_warning(save_figure(p, f, dpi = 96))
    expect_identical(p$scales$get_scales("y")$secondary.axis$name, before)
    # control: the unfitted figure does clip the note
    expect_true("clipped" %in% figure_lint(p)$check)
  }
})

test_that("a one-way Cramer's V keeps ggstatsplot's interval (documented)", {
  a <- paste(deparse(suppressWarnings(ggpiestats(mtcars, cyl, es.conf.level = 0.80))$labels$subtitle), collapse = "")
  expect_false(grepl("80%", a, fixed = TRUE))
})

# ---- owner's decisions 2026-12-17: jitter stays inside the scale; a small jitter note ----

drawn_points <- function(p, cls = NULL) {
  b <- ggplot2::ggplot_build(p)
  k <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomPoint") && !is.data.frame(l$data) &&
    (is.null(cls) || inherits(l$position, cls)), logical(1)))[1]
  b$data[[k]]
}

test_that("jitter never draws a point past the scale's ends, in every figure that jitters", {
  d <- data.frame(g = factor(rep(c("a", "b"), each = 40)), y = rep(c(1, 1, 1, 7, 7, 4, 5, 2), 10),
    id = rep(1:40, 2))
  inside <- function(v, lo, hi) all(v >= lo - 1e-9 & v <= hi + 1e-9)
  expect_true(inside(drawn_points(suppressWarnings(ggbetweenrain(d, g, y, y.limits = c(1, 7))))$y, 1, 7))
  expect_true(inside(drawn_points(suppressWarnings(ggwithinrain(d, g, y, subject.id = id)))$y, 1, 7))
  expect_true(inside(drawn_points(ggfactorialrain(d, g, y))$y, 1, 7))
  expect_true(inside(drawn_points(suppressWarnings(ggbetweenstats(d, g, y)), "PositionJitterdodge")$y, 1, 7))
  s <- drawn_points(suppressWarnings(ggscatterstats(mtcars, cyl, gear, marginal = FALSE)), "PositionJitter")
  expect_true(inside(s$x, 4, 8) && inside(s$y, 3, 5))
  # the ends still get points spread (inward), not piled at the end value
  b <- drawn_points(suppressWarnings(ggbetweenrain(d, g, y)))$y
  expect_gt(stats::sd(b[b < 1.5]), 0)
  # control: without the bound the same jitter does cross the end
  raw <- ggplot2::ggplot(d, ggplot2::aes(g, y)) +
    ggplot2::geom_point(position = ggplot2::position_jitter(0.1, 0.2 * 1, seed = 1123))
  expect_false(inside(drawn_points(raw)$y, 1, 7))
})

test_that("recipes draw the same bounded points as the package functions", {
  d <- data.frame(g = factor(rep(c("a", "b"), each = 40)), y = rep(c(1, 1, 1, 7, 7, 4, 5, 2), 10))
  run <- function(code) {
    env <- new.env(parent = globalenv())
    env$d <- d
    eval(parse(text = code, keep.source = FALSE), envir = env)
    env$r_plot
  }
  xy <- function(p) {
    q <- drawn_points(p)[c("x", "y")]
    q[order(q$x, q$y), ]
  }
  expect_equal(xy(run(recipe_betweenrain("d", "g", "y", name = "r", y.limits = c(1, 7)))),
    xy(suppressWarnings(ggbetweenrain(d, g, y, y.limits = c(1, 7), results.subtitle = FALSE))), ignore_attr = TRUE)
  expect_equal(xy(run(recipe_factorialrain("d", "g", "y", name = "r", y.limits = c(1, 7)))),
    xy(ggfactorialrain(d, g, y, y.limits = c(1, 7))), ignore_attr = TRUE)
})

test_that("jitter note: shown when points moved up or down, off with jitter.note = FALSE, once in grouped figures", {
  note <- "Points jittered where values are tied; statistics use the raw values."
  expect_identical(suppressWarnings(ggbetweenrain(mtcars, cyl, mpg))$labels$tag, note)
  expect_null(suppressWarnings(ggbetweenrain(mtcars, cyl, mpg, jitter.note = FALSE))$labels$tag)
  expect_null(suppressWarnings(ggbetweenrain(mtcars, cyl, mpg, jitter.height = 0))$labels$tag)
  expect_identical(suppressWarnings(ggbetweenstats(mtcars, cyl, mpg))$labels$tag, note)
  expect_identical(ggfactorialrain(mtcars, cyl, mpg)$labels$tag, note)
  expect_null(ggfactorialrain(mtcars, cyl, mpg, style = "means")$labels$tag) # no points drawn
  set.seed(2)
  untied <- data.frame(x = stats::rnorm(30), y = stats::rnorm(30))
  expect_null(suppressWarnings(ggscatterstats(untied, x, y))$labels$tag)
  expect_identical(suppressWarnings(ggscatterstats(mtcars, cyl, gear))$labels$tag, note)
  g <- suppressWarnings(grouped_ggbetweenrain(mtcars, cyl, mpg, grouping.var = am))
  expect_identical(g$patches$annotation$caption, note)
  expect_true(all(vapply(g$patches$plots, function(p) is.null(p$labels$tag), logical(1))))
  g2 <- suppressWarnings(grouped_ggbetweenstats(mtcars, cyl, mpg, grouping.var = am,
    annotation.args = list(caption = "Mine")))
  expect_identical(g2$patches$annotation$caption, paste0("Mine\n", note))
  expect_error(ggbetweenrain(mtcars, cyl, mpg, jitter.note = "yes"), "jitter.note")
  # recipes: the same note, and none when switched off
  env <- new.env(parent = globalenv())
  eval(parse(text = recipe_betweenrain("mtcars", "cyl", "mpg", name = "r")), envir = env)
  expect_identical(env$r_plot$labels$tag, note)
  eval(parse(text = recipe_betweenrain("mtcars", "cyl", "mpg", name = "r", jitter.note = FALSE)), envir = env)
  expect_null(env$r_plot$labels$tag)
})

test_that("review round 2: bounds work in the axis's units, never move an out-of-scale value, never escape", {
  inside <- BetterGG:::.rain_layout_env$figure_inside
  expect_equal(inside(c(-20, -.01, 3.7), 0, 1, raw = c(0.5, 0, 1)), c(0, 0.01, 0.3))
  expect_equal(inside(c(7.4, 8.2), 1, 7, raw = c(7, 8)), c(6.6, 8.2)) # 8 lies outside 1-7: left alone
  d <- data.frame(g = rep(c("a", "b"), each = 6), y = rep(10:21, 2))
  p <- ggfactorialrain(d, g, y, jitter.height = 0) + ggplot2::scale_y_log10()
  expect_equal(sort(drawn_points(p)$y), sort(log10(d$y)))
  d2 <- data.frame(g = rep(c("a", "b"), each = 5), y = c(1, 2, 3, 4, 8, 1, 2, 3, 4, 5))
  expect_error(eval(parse(text = recipe_factorialrain("d2", "g", "y", name = "r", y.limits = c(1, 7)))),
    "outside the response scale")
})

test_that("review round 2: combine_figures prints a panel's jitter note once, not as a panel letter", {
  note <- "Points jittered where values are tied; statistics use the raw values."
  a <- suppressWarnings(ggbetweenrain(mtcars, cyl, mpg))
  cmb <- combine_figures(a, suppressWarnings(ggscatterstats(mtcars, wt, mpg, marginal = FALSE)))
  expect_identical(cmb$patches$annotation$caption, note)
  expect_true(all(vapply(cmb$patches$plots, function(q) is.null(q$labels$tag), logical(1))))
  # with a caption of the caller's and a caption shared by both panels: one caption, each part once
  two <- combine_figures(a, a, caption = "Mine")
  txt <- paste(deparse(two$patches$annotation$caption), collapse = "")
  panel_cap <- paste(deparse(a$labels$caption), collapse = "")
  expect_true(grepl("Mine", txt, fixed = TRUE) && grepl(note, txt, fixed = TRUE))
  expect_true(all(vapply(two$patches$plots, function(q) is.null(q$labels$caption), logical(1))))
  expect_identical(combine_figures(ggplot2::ggplot(), ggplot2::ggplot(), caption = "Mine")$patches$annotation$caption, "Mine")
})

test_that("0.2.6: combine_figures letters, shared captions and hidden legends", {
  a <- suppressWarnings(ggbetweenstats(mtcars, am, mpg, results.subtitle = FALSE))
  b <- suppressWarnings(ggbetweenstats(mtcars, vs, mpg, results.subtitle = FALSE))
  cmb <- combine_figures(a, b, ncol = 1)
  # every letter black: a panel's grey jitter-note tag style never carries over
  for (q in cmb$patches$plots) {
    el <- ggplot2::calc_element("plot.tag", ggplot2::complete_theme(q$theme))
    expect_identical(el$colour, "black")
  }
  # ggbetweenstats hides its x-colour legend; combining does not switch it on
  for (q in cmb$patches$plots) {
    expect_identical(ggplot2::calc_element("legend.position", ggplot2::complete_theme(q$theme)), "none")
  }
  # the same caption under every panel prints once, under the figure
  m <- ggplot2::ggplot() + ggplot2::labs(caption = "Same note")
  cm <- combine_figures(m, m, m, ncol = 1)
  expect_identical(cm$patches$annotation$caption, "Same note")
  expect_true(all(vapply(seq_along(cm), function(i) is.null(cm[[i]]$labels$caption), logical(1))))
  # consult 2026-12-19 (Sonnet 4, Sol 2): shared by only some panels, it stays with them;
  # under the figure it would read as covering the third panel too
  cm <- combine_figures(m, m, ggplot2::ggplot() + ggplot2::labs(caption = "Own note"), ncol = 1)
  expect_null(cm$patches$annotation$caption)
  caps <- vapply(seq_along(cm), function(i) cm[[i]]$labels$caption %||% "", "")
  expect_identical(caps, c("Same note", "Same note", "Own note"))
  # a caption a panel hides is not lifted (Sol 3)
  hid <- m + ggplot2::theme(plot.caption = ggplot2::element_blank())
  expect_null(combine_figures(m, hid)$patches$annotation$caption)
})

test_that("0.2.6: save_figure thins crowded whole-number breaks of a short panel; lint flags crowding", {
  d <- data.frame(g = rep(c("a", "b"), each = 30), y = rep(1:10, 6))
  p <- ggplot2::ggplot(d, ggplot2::aes(g, y)) + ggplot2::geom_point() +
    ggplot2::scale_y_continuous(breaks = 1:10)
  # control: unfitted in a 1.8-inch-high figure the ten labels crowd
  expect_true("overlap" %in% figure_lint(p, width = 7.2, height = 1.8)$check)
  f <- BetterGG:::.fit_titles(p, 7.2, 1.8)
  br <- f$scales$get_scales("y")$breaks
  expect_equal(br, c(1, 4, 7, 10)) # every third, both ends kept
  expect_false("overlap" %in% figure_lint(f, width = 7.2, height = 1.8)$check)
  # a tall figure keeps every whole number
  expect_equal(sort(BetterGG:::.fit_titles(p, 7.2, 6)$scales$get_scales("y")$breaks), 1:10)
  # readable breaks are left alone: 0-100 by 20 in the same short panel keeps its top label
  q <- ggplot2::ggplot(data.frame(g = c("a", "b"), y = c(0, 100)), ggplot2::aes(g, y)) +
    ggplot2::geom_point() + ggplot2::scale_y_continuous(breaks = seq(0, 100, 20))
  expect_false("overlap" %in% figure_lint(q, width = 7.2, height = 1.8)$check)
  expect_equal(BetterGG:::.fit_titles(q, 7.2, 1.8)$scales$get_scales("y")$breaks, seq(0, 100, 20))
})

test_that("0.2.6: a wrapped text subtitle never splits an interval", {
  s <- ggplot2::ggplot() + ggplot2::labs(subtitle = paste("Indirect effect (a1xb1) = 0.24, 95% CI [0.14, 0.40];",
    "Indirect effect (a2xb2) = 0.12, 95% CI [0.05, 0.19]"))
  f <- BetterGG:::.fit_titles(s, 2.5, 3)
  lines <- strsplit(f$labels$subtitle, "\n", fixed = TRUE)[[1]]
  expect_gt(length(lines), 1L)
  expect_false(any(grepl("\\[[^]]*$", lines))) # no line ends inside an open bracket
  # every width from 1.6 to 5 inches (0.2.5 split an interval at 9 of these 18)
  txt <- paste("a = 0.24, 95% CI [0.14, 0.40]; b = 0.12, 95% CI [0.05, 0.19];",
    "c = -0.31, 95% CI [-0.52, -0.11]; d = 0.02, 95% CI [-0.04, 0.08]")
  split_at <- Filter(function(w) {
    l <- strsplit(BetterGG:::.fit_titles(ggplot2::ggplot() + ggplot2::labs(subtitle = txt), w, 3)$labels$subtitle,
      "\n", fixed = TRUE)[[1]]
    any(grepl("\\[[^]]*$", l))
  }, seq(1.6, 5, by = 0.2))
  expect_length(split_at, 0L)
})

test_that("release QA: a pairwise note too long for a short panel moves into the caption", {
  set.seed(1)
  p <- suppressWarnings(ggbetweenstats(mtcars, cyl, mpg, results.subtitle = FALSE))
  before <- p$scales$get_scales("y")$secondary.axis$name
  # control: unfitted at single-column size, the note is clipped
  expect_true("clipped" %in% figure_lint(p, width = 3.5, height = 2.625)$check)
  f <- BetterGG:::.fit_titles(p, 3.5, 2.625)
  expect_null(f$scales$get_scales("y")$secondary.axis$name)
  expect_match(paste(deparse(f$labels$caption), collapse = ""), "already family-wise", fixed = TRUE)
  expect_false("clipped" %in% figure_lint(f, width = 3.5, height = 2.625)$check)
  expect_identical(p$scales$get_scales("y")$secondary.axis$name, before) # the caller's plot is untouched
  # at double-column size the note stays beside the panel
  g <- BetterGG:::.fit_titles(p, 7.2, 5.4)
  expect_false(is.null(g$scales$get_scales("y")$secondary.axis$name))
})

test_that("join_caption keeps an existing caption above the moved note", {
  expect_identical(BetterGG:::.join_caption(NULL, "b"), "b")
  expect_identical(BetterGG:::.join_caption("a", "b"), "a\nb")
  j <- BetterGG:::.join_caption(quote(italic(a)), quote(bold(b)))
  expect_identical(j, as.expression(quote(atop(italic(a), bold(b)))))
})

test_that("review round 2: a short secondary axis title is not shrunk", {
  s <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point() +
    ggplot2::scale_y_continuous(sec.axis = ggplot2::dup_axis(name = "OK"))
  f <- BetterGG:::.fit_titles(s, 7.2, 5.4)
  expect_identical(f$theme$axis.title.y.right, s$theme$axis.title.y.right)
})

test_that("scatter: jitter amounts the user sets are kept but bounded at the data's ends", {
  p <- suppressWarnings(ggscatterstats(mtcars, cyl, gear, marginal = FALSE,
    point.width.jitter = 0.3, point.height.jitter = 0.3))
  s <- drawn_points(p, "PositionJitter")
  expect_true(all(s$x >= 4 & s$x <= 8 & s$y >= 3 & s$y <= 5))
  expect_gt(diff(range(s$y[mtcars$gear == 4])), 0.05) # the user's amount is used
  expect_false(is.null(p$labels$tag))
})

test_that("0.2.6: ggproportion returns the statistics it draws (cells, test, V interval)", {
  set.seed(3)
  d <- data.frame(A = rep(c("a1", "a2", "a3"), each = 40), B = rep(c("b1", "b2"), 60))
  d$out <- ifelse(runif(120) < ifelse(d$A == "a3", 0.3, 0.6), "Yes", "No")
  p <- ggproportion(d, out, group = A, colour = B, success = "Yes", stats = TRUE)
  st <- bettergg_stats(p)
  expect_true(all(c("cells", "test", "es_interval") %in% names(st)))
  # every cell's Wilson interval equals prop.test's (no continuity correction)
  for (i in seq_len(nrow(st$cells))) {
    r <- st$cells[i, ]
    k <- sum(d$out == "Yes" & d$A == r$A & d$B == r$B); n <- sum(d$A == r$A & d$B == r$B)
    expect_equal(c(r$lower, r$upper), as.numeric(stats::prop.test(k, n, correct = FALSE)$conf.int), tolerance = 1e-10)
  }
  # the printed V interval is the one stored
  sub <- paste(deparse(p$labels$subtitle), collapse = "")
  expect_match(sub, paste0("\"", BetterGG:::.apa_decimals(st$es_interval$conf.high, bounded = TRUE), "\" * \"]\""), fixed = TRUE)
  expect_equal(st$es_interval$conf.level, 0.90)
  expect_null(bettergg_stats(ggproportion(d, out, group = A, success = "Yes"))$test)
})

test_that("0.2.6: a scatter with marginal histograms keeps them inside combine_figures and saves", {
  skip_if_not_installed("ggside")
  set.seed(1)
  a <- ggscatterstats(mtcars, wt, mpg, bf.message = FALSE)
  expect_true(inherits(a, "ggside::ggside") || inherits(a, "ggside"))
  cm <- combine_figures(a, ggbetweenstats(mtcars, cyl, mpg, bf.message = FALSE), ncol = 1)
  expect_true(inherits(cm[[1]], "ggside::ggside") || inherits(cm[[1]], "ggside"))
  f <- file.path(tempdir(), "bgg-marginal-combine.png")
  on.exit(unlink(f), add = TRUE)
  expect_no_error(save_figure(cm, f, width = "double", height = 8))
  expect_gt(file.size(f), 0)
})

test_that("0.2.6: combine_figures shows a legend repeated across panels once", {
  set.seed(1)
  d <- data.frame(f = factor(rep(c("Run", "Picnic", "Fast"), each = 60)),
    cause = factor(rep(c("War", "Child", "Park"), 60), levels = c("War", "Child", "Park")),
    y = sample(1:10, 180, TRUE), yes = rbinom(180, 1, .6))
  a <- ggproportion(d, yes, f, colour = cause, style = "point")
  b <- ggfactorialrain(d, f, y, cause, style = "means")
  expect_length(BetterGG:::.legend_keys(a), 1L)
  expect_length(BetterGG:::.legend_keys(b), 1L)
  expect_identical(BetterGG:::.legend_keys(a)[[1]]$sig, BetterGG:::.legend_keys(b)[[1]]$sig)
  cm <- combine_figures(a, b, ncol = 1)
  expect_length(BetterGG:::.legend_keys(cm[[1]]), 1L) # the first keeps its legend
  expect_length(BetterGG:::.legend_keys(cm[[2]]), 0L) # the repeat is dropped
  # control: a legend with other labels is kept
  d2 <- d
  d2$cause <- factor(d2$cause, labels = c("A", "B", "C"))
  cm2 <- combine_figures(a, ggfactorialrain(d2, f, y, cause, style = "means"), ncol = 1)
  expect_length(BetterGG:::.legend_keys(cm2[[2]]), 1L)
  # consult 2026-12-19 (Sonnet 2, Sol 1): same colours but another encoding (linetype) is kept
  e <- data.frame(x = 1:4, y = 1:4, g = rep(c("Control", "Treatment"), each = 2))
  pal <- c(Control = "red", Treatment = "blue")
  pa <- ggplot2::ggplot(e, ggplot2::aes(x, y, colour = g)) + ggplot2::geom_point() + ggplot2::scale_colour_manual(values = pal)
  pb <- ggplot2::ggplot(e, ggplot2::aes(x, y, colour = g, linetype = g)) + ggplot2::geom_line() +
    ggplot2::scale_colour_manual(values = pal) + ggplot2::scale_linetype_manual(values = c("solid", "dashed"))
  expect_length(BetterGG:::.legend_keys(combine_figures(pa, pb)[[2]]), 1L)
  # guides = "keep" leaves every legend alone
  expect_length(BetterGG:::.legend_keys(combine_figures(a, b, ncol = 1, guides = "keep")[[2]]), 1L)
})

test_that("0.2.6: combined figures thin crowded breaks by each panel's drawn height", {
  set.seed(1)
  d <- data.frame(f = factor(rep(c("Run", "Picnic", "Fast"), each = 60)),
    cause = factor(rep(c("War", "Child", "Park"), 60), levels = c("War", "Child", "Park")),
    y = sample(1:10, 180, TRUE))
  mk <- function() ggfactorialrain(d, f, y, cause, style = "means", y.limits = c(1, 10))
  cm <- combine_figures(mk(), mk(), mk(), ncol = 1, caption = "A caption under the figure.")
  # control: as built, the ten labels of each panel crowd at 7.2 x 8 in
  expect_true("overlap" %in% figure_lint(cm, width = 7.2, height = 8)$check)
  ph <- BetterGG:::.patch_panel_heights(cm, 7.2, 8)
  expect_true(all(is.finite(ph)) && all(ph < 8 / 3)) # the legend and caption take room first
  f <- BetterGG:::.fit_titles(cm, 7.2, 8)
  for (i in 1:3) expect_lt(length(f[[i]]$scales$get_scales("y")$breaks), 10L)
  # an equal share of the page (8 / 3 in each) left this figure crowded; measured heights do not
  expect_false("overlap" %in% figure_lint(f, width = 7.2, height = 8)$check)
})

test_that("consult 2026-12-19: thinning leaves scales it cannot read safely, and says when it thins", {
  d <- data.frame(g = rep(c("a", "b"), each = 30), y = rep(1:10, 6))
  base <- ggplot2::ggplot(d, ggplot2::aes(g, y)) + ggplot2::geom_point()
  thin <- function(p) suppressMessages(BetterGG:::.fit_titles(p, 7.2, 1.8))$scales$get_scales("y")$breaks
  # control: plain breaks are thinned, with a message
  plain <- base + ggplot2::scale_y_continuous(breaks = 1:10)
  expect_message(BetterGG:::.fit_titles(plain, 7.2, 1.8), "thinned to 1, 4, 7, 10")
  # labels of the caller's own (Sonnet 1, Sol 5): every break and label kept, the plot still draws
  lab <- base + ggplot2::scale_y_continuous(breaks = 1:10, labels = paste("R", 1:10))
  expect_equal(thin(lab), 1:10)
  f <- tempfile(fileext = ".png")
  on.exit(unlink(f), add = TRUE)
  expect_no_error(suppressWarnings(save_figure(lab, f, width = 7.2, height = 1.8)))
  # reversed, logged, zoomed, facetted, secondary axis, uneven breaks (Sol 6, 7, 8; Sonnet 7)
  expect_equal(sort(thin(base + ggplot2::scale_y_reverse(breaks = 1:10))), 1:10)
  dl <- data.frame(g = rep(c("a", "b"), each = 4), y = 10^(0:3))
  expect_equal(thin(ggplot2::ggplot(dl, ggplot2::aes(g, y)) + ggplot2::geom_point() +
    ggplot2::scale_y_log10(breaks = 10^(seq(0, 3, by = 0.25)))), 10^(seq(0, 3, by = 0.25)))
  expect_equal(thin(plain + ggplot2::coord_cartesian(ylim = c(1, 10))), 1:10)
  expect_equal(thin(plain + ggplot2::facet_wrap(~g)), 1:10)
  expect_equal(thin(base + ggplot2::scale_y_continuous(breaks = 1:10, sec.axis = ggplot2::dup_axis())), 1:10)
  uneven <- c(1, 1.5, 2, 3, 4, 5, 6, 7, 8, 9, 10)
  expect_equal(thin(base + ggplot2::scale_y_continuous(breaks = uneven)), uneven)
})

test_that("consult 2026-12-19 (Sol 10, 18): lint ignores annotations; intervals with extra spaces stay whole", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point() +
    ggplot2::annotate("text", x = 3, y = c(20, 20.2, 20.4), label = c("A", "B", "C"))
  l <- figure_lint(p, width = 7.2, height = 4)
  # (A, B and C do touch: that box overlap is reported; they are not called axis labels)
  expect_false(any(grepl("axis labels", l$detail[l$check == "overlap"], fixed = TRUE)))
  s <- ggplot2::ggplot() + ggplot2::labs(subtitle = "Indirect effect = 0.25, 95% CI [0.123,   0.456] and more words here")
  l <- strsplit(BetterGG:::.fit_titles(s, 1.5, 3)$labels$subtitle, "\n", fixed = TRUE)[[1]]
  expect_false(any(grepl("\\[[^]]*$", l)))
})

test_that("consult 2026-12-19 (Sol 11, 12): ggproportion's stats hold one V interval, the printed one", {
  p <- ggproportion(mtcars, am, group = cyl, stats = TRUE, es.conf.level = 0.90)
  s <- bettergg_stats(p)
  expect_false(any(c("conf.low", "conf.high") %in% names(s$test))) # no second, unprinted interval
  expect_false(is.null(s$es_interval))
  q <- ggproportion(mtcars, am, group = cyl, stats = TRUE, es.ci = FALSE)
  expect_null(bettergg_stats(q)$es_interval) # not printed, not returned
  expect_false(any(c("conf.low", "conf.high") %in% names(bettergg_stats(q)$test)))
})

test_that("0.2.6 (parent report 2026-12-19): a thinned axis always labels both ends (0, 50, 100, not 0, 40, 80)", {
  thin_at <- function(br, ph) {
    p <- ggplot2::ggplot(data.frame(g = c("a", "b"), y = range(br)), ggplot2::aes(g, y)) + ggplot2::geom_point() +
      ggplot2::scale_y_continuous(breaks = br)
    grDevices::pdf(NULL, width = 7.2, height = 4)
    on.exit(grDevices::dev.off())
    th <- ggplot2::complete_theme(p$theme)
    q <- suppressMessages(BetterGG:::.thin_y_breaks(p, ggplot2::ggplotGrob(p), th, 4, panel_h = ph))
    q$scales$get_scales("y")$breaks
  }
  b <- thin_at(seq(0, 100, 20), 0.5)
  expect_equal(range(b), c(0, 100))
  expect_gt(length(b), 2L)
  expect_equal(b, c(0, 50, 100))
  expect_equal(range(thin_at(seq(0, 1, 0.2), 0.5)), c(0, 1)) # proportions: 0% and 100% labelled
  # labels made by a function (ggproportion's percentages) are thinned too, ends kept
  pp <- ggplot2::ggplot(data.frame(g = c("a", "b"), y = c(0, 1)), ggplot2::aes(g, y)) + ggplot2::geom_point() +
    ggplot2::scale_y_continuous(breaks = seq(0, 1, 0.2), labels = function(p) paste0(round(100 * p), "%"))
  grDevices::pdf(NULL, width = 7.2, height = 4)
  qq <- suppressMessages(BetterGG:::.thin_y_breaks(pp, ggplot2::ggplotGrob(pp),
    ggplot2::complete_theme(pp$theme), 4, panel_h = 0.5))
  grDevices::dev.off()
  expect_equal(range(qq$scales$get_scales("y")$breaks), c(0, 1))
  expect_lt(length(qq$scales$get_scales("y")$breaks), 6L)
  expect_equal(thin_at(1:10, 0.9), c(1, 4, 7, 10))
  expect_equal(thin_at(seq(0, 100, 20), 3), seq(0, 100, 20)) # room enough: unchanged
})

test_that("0.2.6: thinning measures the axis numbers at the size they are drawn", {
  p <- ggplot2::ggplot(data.frame(g = c("a", "b"), y = c(0, 1)), ggplot2::aes(g, y)) + ggplot2::geom_point() +
    ggplot2::theme(axis.text.y = ggplot2::element_text(size = 14))
  grDevices::pdf(NULL, width = 4, height = 3)
  on.exit(grDevices::dev.off())
  expect_equal(BetterGG:::.axis_text_size(ggplot2::ggplotGrob(p)), 14)
})

test_that("consult round 2 (Sol 2, 3, 4): thinning keeps each label, drawn breaks only, rain's blank second axis", {
  d <- data.frame(g = rep(c("a", "b"), each = 30), y = rep(1:10, 6))
  base <- ggplot2::ggplot(d, ggplot2::aes(g, y)) + ggplot2::geom_point()
  thin <- function(p) suppressMessages(BetterGG:::.fit_titles(p, 7.2, 1.8))$scales$get_scales("y")$breaks
  # a label function that numbers by position would relabel the kept breaks: left alone
  expect_equal(thin(base + ggplot2::scale_y_continuous(breaks = 1:10,
    labels = function(b) paste0("L", seq_along(b)))), 1:10)
  # an element-wise label function is thinned (control)
  expect_equal(thin(base + ggplot2::scale_y_continuous(breaks = 1:10, labels = function(b) paste0(b, "x"))),
    c(1, 4, 7, 10))
  # breaks beyond the limits are not drawn: the ends kept are the drawn ends
  expect_equal(thin(base + ggplot2::scale_y_continuous(breaks = 0:12, limits = c(1, 10))), c(1, 4, 7, 10))
  # the raincloud layout's empty second axis (it carries the pairwise note) does not block thinning
  expect_equal(thin(base + ggplot2::scale_y_continuous(breaks = 1:10,
    sec.axis = ggplot2::dup_axis(breaks = NULL, labels = NULL))), c(1, 4, 7, 10))
})

test_that("consult round 2 (Sonnet 1, 2): a fitted figure never leaves crowded axis numbers, wrapped titles or not", {
  d <- data.frame(g = rep(c("a", "b"), each = 30), y = rep(1:10, 6))
  p <- ggplot2::ggplot(d, ggplot2::aes(g, y)) + ggplot2::geom_point() + ggplot2::scale_y_continuous(breaks = 1:10) +
    ggplot2::labs(title = "A title long enough to wrap onto more lines in a narrow figure",
      subtitle = "A subtitle that is long enough to wrap onto several lines when the figure is narrow, taking height")
  crowded <- function(f, w, h) any(grepl("axis labels", figure_lint(f, width = w, height = h)$detail, fixed = TRUE))
  bad <- character()
  for (h in seq(2, 4.4, by = 0.2)) {
    f <- suppressMessages(BetterGG:::.fit_titles(p, 3, h))
    if (crowded(f, 3, h)) bad <- c(bad, format(h))
  }
  expect_identical(bad, character())
})

test_that("consult round 2 (Sol 1): colour and fill swapped is another legend, not a repeat", {
  e <- data.frame(x = 1:4, y = 1:4, g = rep(c("Control", "Treatment"), each = 2))
  mk <- function(col, fil) ggplot2::ggplot(e, ggplot2::aes(x, y, colour = g, fill = g)) +
    ggplot2::geom_point(shape = 21, size = 4, stroke = 2) +
    ggplot2::scale_colour_manual(values = col) + ggplot2::scale_fill_manual(values = fil)
  a <- mk(c("red", "blue"), c("blue", "red"))
  b <- mk(c("blue", "red"), c("red", "blue"))
  expect_false(identical(BetterGG:::.legend_keys(a)[[1]]$sig, BetterGG:::.legend_keys(b)[[1]]$sig))
  expect_length(BetterGG:::.legend_keys(suppressMessages(combine_figures(a, b))[[2]]), 1L)
  # control: the same panel twice is a repeat
  expect_length(BetterGG:::.legend_keys(suppressMessages(combine_figures(a, a))[[2]]), 0L)
})

test_that("consult round 2 (Sol 6, 7, 8; Sonnet 4): panel order, panel numbers, invisible captions, 1,000", {
  d <- data.frame(g = c("a", "b"), y = c(1, 10))
  p1 <- ggplot2::ggplot(d, ggplot2::aes(g, y)) + ggplot2::geom_point()
  # a layout filled by column: panels are not matched to plots by reading order
  pc <- p1 + p1 + p1 + patchwork::plot_layout(ncol = 2, byrow = FALSE)
  expect_true(all(is.na(BetterGG:::.patch_panel_heights(pc, 7.2, 6))))
  expect_true(all(is.finite(BetterGG:::.patch_panel_heights(p1 + p1 + p1 + patchwork::plot_layout(ncol = 2), 7.2, 6))))
  # numbers drawn inside the panel are not axis labels
  q <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point() +
    ggplot2::annotate("text", x = 3, y = c(20, 20.2, 20.4), label = c("10", "20", "30"))
  l <- figure_lint(q, width = 7.2, height = 4)
  expect_false(any(grepl("axis labels", l$detail, fixed = TRUE)))
  # crowded axis numbers with thousands separators are reported
  big <- ggplot2::ggplot(data.frame(g = c("a", "b"), y = c(1000, 10000)), ggplot2::aes(g, y)) + ggplot2::geom_point() +
    ggplot2::scale_y_continuous(breaks = seq(1000, 10000, 1000), labels = function(b) format(b, big.mark = ",", trim = TRUE))
  expect_true(any(grepl("axis labels", figure_lint(big, width = 7.2, height = 1.6)$detail, fixed = TRUE)))
  # a caption drawn transparent is not lifted under the combined figure
  cp <- ggplot2::ggplot() + ggplot2::labs(caption = "Adjusted estimates")
  ct <- cp + ggplot2::theme(plot.caption = ggplot2::element_text(colour = "transparent"))
  expect_null(combine_figures(cp, ct)$patches$annotation$caption)
  expect_false(is.null(combine_figures(cp, cp)$patches$annotation$caption)) # control
})

test_that("consult round 2 (Sol 5, Sonnet 5): the V interval is returned only when the interval term prints it", {
  p <- ggproportion(mtcars, am, group = cyl, stats = TRUE, es.conf.level = 0.90)
  e <- p$plot_env
  expect_true(exists("bgg_summary", envir = e, inherits = FALSE))
  copy <- function() list2env(as.list(e, all.names = TRUE), parent = parent.env(e))
  expect_false(is.null(BetterGG:::.proportion_stats(copy(), TRUE, 0.90)$es_interval)) # control
  # the interval term prints other numbers; the true bounds appear elsewhere in the line
  e2 <- copy()
  sub <- e2$bgg_plot$labels$subtitle
  lab <- if (is.expression(sub)) sub[[1]] else sub
  ci <- BetterGG:::.ci_position(lab)
  expect_false(is.na(ci))
  parts <- as.list(lab)
  moved <- parts[c(ci, ci + 1L)]
  parts[[ci]] <- quote(CI["90%"] ~ "[" * "9.99")
  parts[[ci + 1L]] <- quote("9.99" * "]")
  lab2 <- as.call(c(parts, moved))
  e2$bgg_plot$labels$subtitle <- if (is.expression(sub)) as.expression(lab2) else lab2
  expect_null(BetterGG:::.proportion_stats(e2, TRUE, 0.90)$es_interval)
})

test_that("consult round 3 (Sol 13): fitting a figure it cannot thin builds it no more often", {
  calls <- 0L
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(factor(cyl), mpg)) +
    ggplot2::stat_summary(fun = function(x) {
      calls <<- calls + 1L
      mean(x)
    }, geom = "point")
  BetterGG:::.fit_titles(p, 7, 4, thin = FALSE)
  without <- calls
  calls <- 0L
  BetterGG:::.fit_titles(p, 7, 4)
  expect_identical(calls, without)
})

test_that("consult round 3 (Sol 1): a label function is thinned only on breaks given in order and all drawn", {
  d <- data.frame(g = rep(c("a", "b"), each = 30), y = rep(1:10, 6))
  base <- ggplot2::ggplot(d, ggplot2::aes(g, y)) + ggplot2::geom_point()
  thin <- function(p) suppressMessages(BetterGG:::.fit_titles(p, 7.2, 1.8))$scales$get_scales("y")$breaks
  lf <- function(b) paste0(b, "x")
  expect_equal(thin(base + ggplot2::scale_y_continuous(breaks = 10:1, labels = lf)), 10:1)
  expect_equal(thin(base + ggplot2::scale_y_continuous(breaks = 0:12, labels = lf, limits = c(1, 10))), 0:12)
  expect_equal(thin(base + ggplot2::scale_y_continuous(breaks = 1:10, labels = lf)), c(1, 4, 7, 10)) # control
})

test_that("consult round 3 (Sonnet): fitting changes breaks and text only, never the drawn data", {
  d <- data.frame(g = rep(c("a", "b"), each = 30), y = rep(1:10, 6))
  p <- ggplot2::ggplot(d, ggplot2::aes(g, y)) + ggplot2::geom_point() + ggplot2::scale_y_continuous(breaks = 1:10) +
    ggplot2::labs(subtitle = "A subtitle long enough to wrap onto more than one line in this narrow figure")
  f <- suppressMessages(BetterGG:::.fit_titles(p, 3, 2))
  expect_equal(f$scales$get_scales("y")$breaks, c(1, 4, 7, 10)) # it did thin
  strip <- function(x) lapply(ggplot2::ggplot_build(x)$data, as.data.frame)
  expect_identical(strip(f), strip(p))
})
