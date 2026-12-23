# Regressions from the December 2026 review: statistics and labels on the
# figures, text passed into recipe code, and checks of supplied values.
recipe_env <- function(code, ...) {
  e <- new.env(parent = globalenv())
  extra <- list(...)
  for (nm in names(extra)) assign(nm, extra[[nm]], envir = e)
  suppressWarnings(eval(parse(text = code, keep.source = FALSE), envir = e))
  e
}
built_labels <- function(p) {
  plots <- if (inherits(p, "patchwork")) c(list(p), p$patches$plots) else list(p)
  unlist(lapply(plots, function(q) {
    b <- tryCatch(suppressWarnings(ggplot2::ggplot_build(q)), error = function(e) NULL)
    if (is.null(b)) return(NULL)
    unlist(lapply(b$data, function(z) if ("label" %in% names(z)) as.character(z$label)))
  }))
}

test_that("R4-1: the per-bar test counts a category with no cases in that bar (as ggbarstats does)", {
  skip_if_not_installed("statsExpressions")
  d <- data.frame(
    cat = factor(c(rep("A", 50), rep("B", 50), rep(c("A", "B", "C"), c(20, 30, 40))), levels = c("A", "B", "C")),
    bar = rep(c("b1", "b2"), c(100, 90))
  )
  e <- recipe_env(recipe_barstats("d", "cat", "bar", stats = TRUE), d = d)
  tests <- e$plot_bar_tests
  full <- suppressWarnings(stats::chisq.test(c(50, 50, 0)))
  b1 <- tests[tests$bar == "b1", ]
  expect_equal(b1$df, 2)
  expect_equal(b1$statistic, unname(full$statistic))
  expect_equal(b1$p, full$p.value)
  # a bar with every category is unchanged
  expect_equal(tests$p[tests$bar == "b2"], stats::chisq.test(c(20, 30, 40))$p.value)
  # the same numbers as the figure the recipe writes out
  real <- as.data.frame(ggstatsplot::extract_stats(suppressWarnings(ggstatsplot::ggbarstats(d, cat, bar)))$one_sample_data)
  for (level in c("b1", "b2")) {
    expect_equal(tests$p[tests$bar == level], real$p.value[real$bar == level])
    expect_equal(tests$df[tests$bar == level], real$df[real$bar == level])
  }
  # the pie chart uses the same test
  e2 <- recipe_env(recipe_piestats("d", "cat", "bar", stats = TRUE), d = d)
  expect_equal(e2$plot_bar_tests$p[e2$plot_bar_tests$bar == "b1"], full$p.value)
  # a bar holding one of several categories has a test too, and no label reads NA
  d2 <- data.frame(a = factor(rep(c("p", "q", "r"), each = 10)),
    b = factor(c(rep("u", 10), rep("v", 5), rep("w", 5), rep("u", 5), rep("v", 5))))
  e3 <- recipe_env(recipe_barstats("d2", "a", "b", stats = TRUE), d2 = d2)
  expect_equal(e3$plot_bar_tests$p[e3$plot_bar_tests$b == "w"], suppressWarnings(stats::chisq.test(c(0, 5, 0)))$p.value)
  expect_false(any(grepl("NA", c(e3$plot_bar_tests$p_label, e3$plot_bar_tests$test_label), fixed = TRUE)))
})

test_that("R4-2: recipe_scatterstats(bf.message = TRUE) writes the Bayes factor caption", {
  with_bf <- recipe_scatterstats("d", "x", "y", stats = TRUE, bf.message = TRUE, setup = FALSE)
  without <- recipe_scatterstats("d", "x", "y", stats = TRUE, bf.message = FALSE, setup = FALSE)
  expect_false(identical(with_bf, without))
  expect_match(with_bf, "type = \"bayes\"", fixed = TRUE)
  expect_match(with_bf, "plot_caption <- figure_apa_p(plot_bayes$expression[[1]], NULL, plot_bayes)", fixed = TRUE)
  expect_match(without, "plot_caption <- NULL", fixed = TRUE)
  # only the parametric test has one, as in ggscatterstats
  np <- recipe_scatterstats("d", "x", "y", stats = TRUE, bf.message = TRUE, type = "nonparametric", setup = FALSE)
  expect_false(grepl("type = \"bayes\"", np, fixed = TRUE))
})

test_that("R4-3: label text with braces stays text in every recipe", {
  odd <- c("{ylab}", "Study {pilot} results", "{name}_data", "+stop('x')+ {title}")
  recipes <- list(
    function(t) recipe_betweenrain("d", "g", "y", xlab = t, ylab = "OUTCOME", title = t, setup = FALSE),
    function(t) recipe_withinrain("d", "g", "y", "id", xlab = t, ylab = "OUTCOME", title = t, setup = FALSE),
    function(t) recipe_histostats("d", "y", title = t, setup = FALSE),
    function(t) recipe_scatterstats("d", "x", "y", xlab = t, ylab = "OUTCOME", title = t, setup = FALSE),
    function(t) recipe_corrmat("d", c("x", "y"), title = t, setup = FALSE),
    function(t) recipe_barstats("d", "g", "h", xlab = t, legend.title = t, title = t, setup = FALSE),
    function(t) recipe_piestats("d", "g", "h", legend.title = t, title = t, setup = FALSE),
    function(t) recipe_coefstats("fit", xlab = t, ylab = t, title = t, setup = FALSE),
    function(t) recipe_factorialrain("d", "g", "y", colour = "h", xlab = t, ylab = "OUTCOME", title = t, legend.title = t, setup = FALSE),
    function(t) recipe_reliability("d", c("x", "y"), title = t, setup = FALSE),
    function(t) recipe_freqbars("d", "g", xlab = t, ylab = t, title = t, setup = FALSE),
    function(t) recipe_proportion("d", "ok", group = "g", xlab = t, ylab = t, title = t, setup = FALSE)
  )
  for (i in seq_along(recipes)) for (text in odd) {
    code <- recipes[[i]](text)
    expect_true(is.character(code) && length(code) == 1L, info = paste(i, text))
    # the code still parses, and the label is in it as the same quoted text
    expect_silent(parse(text = code, keep.source = FALSE))
    expect_true(grepl(encodeString(text, quote = "\""), code, fixed = TRUE), info = paste(i, text))
  }
})

test_that("R4-4: Johnson-Neyman finds the one boundary when the equation is linear", {
  level <- 2 * stats::pt(2, 100) - 1
  tcrit <- stats::qt(1 - (1 - level) / 2, 100)
  fake <- function(b3) structure(list(b3 = b3), class = "bgg_fake_fit")
  registerS3method("coef", "bgg_fake_fit", function(object, ...) c(x = 1, w = 0, "x:w" = object$b3))
  registerS3method("vcov", "bgg_fake_fit", function(object, ...) {
    V <- diag(c(0.01, 0.01, 1)); dimnames(V) <- list(c("x", "w", "x:w"), c("x", "w", "x:w")); V
  })
  registerS3method("df.residual", "bgg_fake_fit", function(object, ...) 100L)
  jn <- BetterGG:::.mod_jn(fake(tcrit), "x", "w", level, c(-1, 1))
  root <- -(1 - tcrit^2 * 0.01) / (2 * tcrit)
  expect_equal(jn$roots, root)
  expect_equal(jn$bounds, root)
  expect_identical(jn$regions$significant, c(FALSE, TRUE))
  # the usual quadratic case is as before: two roots, the slope not significant between them
  jn2 <- BetterGG:::.mod_jn(fake(3), "x", "w", level, c(-1, 1))
  expect_length(jn2$roots, 2L)
  sig <- function(v) (1 + 3 * v)^2 - tcrit^2 * (0.01 + v^2) > 0
  expect_false(sig(mean(jn2$roots)))
  expect_true(sig(jn2$roots[2] + 0.01))
})

test_that("R4-5: a share above 0 is never labelled 0%", {
  d <- data.frame(x = factor(c("rare", rep("common", 199))))
  real <- ggfreqbars(d, x)
  expect_identical(as.character(real$data$label[real$data$x == "rare"]), "<1%")
  e <- recipe_env(recipe_freqbars("d", "x", name = "r"), d = d)
  expect_identical(as.character(e$r_cells$label[e$r_cells$x == "rare"]), "<1%")
  # 1.5% is still a whole percentage
  d2 <- data.frame(x = factor(c(rep("rare", 3), rep("common", 197))))
  real2 <- ggfreqbars(d2, x)
  expect_identical(as.character(real2$data$label[real2$data$x == "rare"]), "2%")
  d3 <- data.frame(ok = c(1, rep(0, 199), rep(c(0, 1), 100)), g = rep(c("u", "v"), each = 200))
  e3 <- recipe_env(recipe_proportion("d3", "ok", group = "g", name = "r"), d3 = d3)
  expect_identical(as.character(e3$r_summary$label[e3$r_summary$level == "u"]), "<1%")
  expect_identical(as.character(e3$r_summary$label[e3$r_summary$level == "v"]), "50%")
})

test_that("R4-7: pairwise_letters() checks its input", {
  expect_identical(pairwise_letters(c("A", "B", "C"), c("A", "A", "B"), c("B", "C", "C"), c(0.20, 0.01, 0.03)),
    BetterGG:::.letters_from_pairs(c("A", "B", "C"), c("A", "A", "B"), c("B", "C", "C"), c(0.20, 0.01, 0.03)))
  expect_warning(pairwise_letters(c("A", "B", "C"), "A", "B", 0.01), "2 of the 3 pairs")
  expect_error(pairwise_letters(c("A", "B"), c("A", "A"), c("B", "B"), c(0.01, 0.90)), "compared twice")
  expect_error(pairwise_letters(c("A", "B"), c("A", "B"), c("B", "A"), c(0.01, 0.90)), "compared twice")
  expect_error(pairwise_letters(c("A", "B"), "A", "A", 0.01), "with itself")
  expect_error(pairwise_letters(c("A", "B"), "A", "B", -0.1), "between 0 and 1")
  expect_error(pairwise_letters(c("A", "B"), "A", "B", 1.5), "between 0 and 1")
  expect_error(pairwise_letters(c("A", "B"), "A", "B", 0.9, alpha = 2), "alpha")
})

test_that("R4-8: supplied mediation estimates are checked", {
  ok <- data.frame(path = c("a1", "b1", "cp"), est = c(.3, .5, .1), ci.low = c(.1, .3, -.1), ci.high = c(.5, .7, .3))
  expect_s3_class(ggmediation(estimates = ok, x = "X", m = "M", y = "Y"), "ggplot")
  two <- data.frame(path = c("a1", "a2", "b1", "b3", "cp"), est = .3, ci.low = .1, ci.high = .5)
  expect_error(ggmediation(estimates = two, x = "X", m = c("M1", "M2"), y = "Y"), "number the mediators")
  expect_error(ggmediation(estimates = transform(ok, est = c(Inf, .5, .1)), x = "X", m = "M", y = "Y"), "finite")
  expect_error(ggmediation(estimates = transform(ok, ci.low = ci.high, ci.high = ci.low), x = "X", m = "M", y = "Y"), "lower limit")
  expect_error(ggmediation(estimates = transform(ok, p = c(1.5, .2, .5)), x = "X", m = "M", y = "Y"), "between 0 and 1")
  expect_error(ggmediation(estimates = transform(ok, se = c("x", "y", "z")), x = "X", m = "M", y = "Y"), "must be numbers")
  # a `standardized` column that says nothing is "Coefficients", as without the column
  unknown <- paste(plot_text(ggmediation(estimates = transform(ok, standardized = NA), x = "X", m = "M", y = "Y")), collapse = " ")
  expect_match(unknown, "Coefficients; estimates", fixed = TRUE)
  expect_false(grepl("Unstandardized", unknown, fixed = TRUE))
})

test_that("R4-9: more than nine mediators are refused with the reason", {
  skip_if_not_installed("lavaan")
  set.seed(3)
  d <- data.frame(x = stats::rnorm(60))
  for (j in 1:10) d[[paste0("m", j)]] <- 0.3 * d$x + stats::rnorm(60)
  d$y <- stats::rnorm(60)
  expect_error(mediation_table(d, "x", paste0("m", 1:10), "y", boot = 0), "at most nine mediators")
})

test_that("R4-10: apa_p_value() refuses values that are not p-values", {
  expect_identical(apa_p_value(0.0312)[[1]], list(op = "==", value = ".031"))
  expect_identical(apa_p_value(c(0, 1, NA))[[3]]$value, "NA")
  expect_error(apa_p_value(-0.1), "between 0 and 1")
  expect_error(apa_p_value(1.5), "between 0 and 1")
  expect_error(apa_p_value(Inf), "between 0 and 1")
  expect_error(apa_p_value(0.5, digits = 0), "digits")
})

test_that("R4-11: supplied cell means are finite, in order and at most one row per cell", {
  set.seed(5)
  d <- expand.grid(g = c("a", "b"), h = c("u", "v"), rep = 1:15)
  d$y <- stats::rnorm(60)
  m <- data.frame(g = c("a", "a", "b", "b"), h = c("u", "v", "u", "v"), emmean = c(0, .1, .2, .3),
    lower.CL = c(-.2, -.1, 0, .1), upper.CL = c(.2, .3, .4, .5))
  expect_s3_class(ggfactorialrain(d, g, y, colour = h, means = m), "ggplot")
  expect_error(ggfactorialrain(d, g, y, colour = h, means = rbind(m, m[1, ])), "more than one row")
  # a subset of the cells is allowed (an existing test of the package says so)
  expect_s3_class(ggfactorialrain(d, g, y, colour = h, means = m[-4, ]), "ggplot")
  expect_error(ggfactorialrain(d, g, y, colour = h, means = transform(m, emmean = c(NA, .1, .2, .3))), "finite")
  expect_error(ggfactorialrain(d, g, y, colour = h, means = transform(m, lower.CL = upper.CL, upper.CL = lower.CL)), "lower limit")
  # means the function computes itself are not affected
  expect_s3_class(ggfactorialrain(d, g, y, colour = h), "ggplot")
})

test_that("R4-12: column names and category values with braces stay text in every recipe", {
  # the code for an odd name is the code for a plain name with that name put in its place
  recipes <- list(
    betweenrain = function(n) recipe_betweenrain("d", n, "y", stats = TRUE, setup = FALSE),
    withinrain = function(n) recipe_withinrain("d", n, "y", "id", stats = TRUE, setup = FALSE),
    histostats = function(n) recipe_histostats("d", n, stats = TRUE, setup = FALSE),
    scatterstats = function(n) recipe_scatterstats("d", n, "y", stats = TRUE, setup = FALSE),
    corrmat = function(n) recipe_corrmat("d", c(n, "y"), setup = FALSE),
    barstats = function(n) recipe_barstats("d", n, "h", stats = TRUE, setup = FALSE),
    barstats_y = function(n) recipe_barstats("d", "h", n, stats = TRUE, setup = FALSE),
    piestats = function(n) recipe_piestats("d", n, "h", stats = TRUE, setup = FALSE),
    factorialrain = function(n) recipe_factorialrain("d", n, "y", colour = "h", stats = TRUE, setup = FALSE),
    reliability = function(n) recipe_reliability("d", c(n, "y"), reverse = n, setup = FALSE),
    freqbars = function(n) recipe_freqbars("d", n, setup = FALSE),
    freqbars_weights = function(n) recipe_freqbars("d", "g", weights = n, setup = FALSE),
    freqbars_counts = function(n) recipe_freqbars("d", "g", counts = n, setup = FALSE),
    proportion = function(n) recipe_proportion("d", "ok", group = n, setup = FALSE),
    proportion_colour = function(n) recipe_proportion("d", "ok", group = "g", colour = n, setup = FALSE),
    proportion_weights = function(n) recipe_proportion("d", "ok", weights = n, setup = FALSE),
    proportion_success = function(n) recipe_proportion("d", "ok", success = n, setup = FALSE)
  )
  for (r in names(recipes)) for (odd in c("{name}", "{data}", "a {pilot} b", "{xs}")) {
    code <- recipes[[r]](odd)
    expect_identical(gsub(odd, "plain name", code, fixed = TRUE), recipes[[r]]("plain name"), info = paste(r, odd))
  }
  # the category that is counted is the one named
  d <- data.frame(ok = rep(c("{name}", "plot"), c(30, 10)))
  e <- recipe_env(recipe_proportion("d", "ok", success = "{name}"), d = d)
  expect_equal(e$plot_summary$proportion, 0.75)
})

test_that("R4-13: Johnson-Neyman keeps the boundary when the interaction is almost at the critical value", {
  level <- 2 * stats::pt(2, 100) - 1
  tcrit <- stats::qt(1 - (1 - level) / 2, 100)
  registerS3method("coef", "bgg_fake_fit2", function(object, ...) c(x = 1, w = 0, "x:w" = object$b3))
  registerS3method("vcov", "bgg_fake_fit2", function(object, ...) {
    V <- diag(c(0.01, 0.01, 1)); dimnames(V) <- list(c("x", "w", "x:w"), c("x", "w", "x:w")); V
  })
  registerS3method("df.residual", "bgg_fake_fit2", function(object, ...) 100L)
  root <- -(1 - tcrit^2 * 0.01) / (2 * tcrit)
  for (step in c(-1e-10, -1e-14, -1e-15, 1e-15, 3e-15, 1e-14, 1e-10)) {
    jn <- BetterGG:::.mod_jn(structure(list(b3 = tcrit * (1 + step)), class = "bgg_fake_fit2"), "x", "w", level, c(-1, 1))
    expect_equal(jn$bounds, root, tolerance = 1e-8, info = format(step))
    expect_identical(jn$regions$significant, c(FALSE, TRUE), info = format(step))
  }
})

test_that("R4-14: the factorial recipe refuses a supplied model without an intercept", {
  set.seed(4)
  d <- data.frame(g = factor(rep(c("a", "b", "c"), 20)), h = factor(rep(c("u", "v"), each = 30)))
  d$y <- stats::rnorm(60) + 5 + (d$g == "b")
  sums <- list(g = "contr.sum", h = "contr.sum")
  run <- function(m) {
    env <- new.env(parent = globalenv())
    env$d <- d
    env$m <- m
    env$mm <- as.data.frame(stats::confint(emmeans::emmeans(m, ~ g * h)))
    eval(parse(text = recipe_factorialrain("d", "g", "y", colour = "h", means = "mm", model = "m",
      stats = TRUE, name = "r"), keep.source = FALSE), envir = env)
    env$r_tests
  }
  expect_error(run(stats::lm(y ~ 0 + g * h, d, contrasts = sums)), "with an intercept", fixed = TRUE)
  ok <- run(stats::lm(y ~ g * h, d, contrasts = sums))
  oracle <- stats::anova(stats::lm(y ~ g * h, d)) # balanced: the same tests as type III
  expect_equal(ok$F.ratio, oracle$`F value`[1:3])
  expect_equal(ok$df1, c(2, 1, 2))
})

test_that("R4-15: the coefficient recipe reads the test and p-value of the model's summary, or refuses", {
  columns <- function(...) list(coefficients = matrix(c(0.75, -0.48, 0.20, 0.12, ...), 2,
    dimnames = list(c("(Intercept)", "x"), NULL)))
  run <- function(m, summary_columns = NULL) {
    env <- new.env(parent = globalenv())
    env$m <- m
    if (!is.null(summary_columns)) { # a stand-in for a model class of another package
      env$summary.other_model <- function(object, ...) summary_columns
      env$confint.other_model <- function(object, parm, level = 0.95, ...) matrix(c(0.35, -0.71, 1.16, -0.24), 2,
        dimnames = list(c("(Intercept)", "x"), NULL))
      env$df.residual.other_model <- function(object, ...) 116
    }
    eval(parse(text = recipe_coefstats("m", name = "r", ci = "profile"), keep.source = FALSE), envir = env)
    env$r_table
  }
  other <- structure(list(), class = "other_model")
  # a mixed model with a degrees-of-freedom column before t
  mixed <- columns(19.1, 106.5, 3.73, -3.97, 0.0003, 0.0001)
  colnames(mixed$coefficients) <- c("Estimate", "Std. Error", "df", "t value", "Pr(>|t|)")
  expect_error(run(other, mixed), "t or z, and p", fixed = TRUE)
  # a survival model: exp(coef) before the standard error
  survival <- columns(0.1, 0.2, 3.73, -3.97, 0.0003, 0.0001)
  colnames(survival$coefficients) <- c("coef", "exp(coef)", "se(coef)", "z", "Pr(>|z|)")
  expect_error(run(other, survival), "t or z, and p", fixed = TRUE)
  # z tests of a class that is not a glm are z tests
  logistic <- columns(3.73, -3.97, 0.0002, 0.0001)
  colnames(logistic$coefficients) <- c("Estimate", "Std. Error", "z value", "Pr(>|z|)")
  z <- run(other, logistic)
  expect_identical(z$df.error, c(NA_real_, NA_real_))
  expect_equal(z$statistic, c(3.73, -3.97))
  expect_equal(z$p.value, c(0.0002, 0.0001))
  # base models: z without, t with residual degrees of freedom
  expect_equal(run(stats::lm(mpg ~ wt, mtcars))$df.error, c(30, 30))
  expect_true(all(is.na(run(stats::glm(am ~ wt, binomial, mtcars))$df.error)))
  expect_equal(run(stats::glm(carb ~ wt, quasipoisson, mtcars))$df.error, c(30, 30))
  expect_equal(run(stats::glm(mpg ~ wt, gaussian, mtcars))$df.error, c(30, 30))
})
