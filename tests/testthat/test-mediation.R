skip_if_not_installed("lavaan")

d <- med_data()

simple_model <- "
m1 ~ a1*x
y ~ cp*x + b1*m1
ind1 := a1*b1
total_ind := ind1
total := cp + total_ind
"

test_that("simple mediation: every number is lavaan's, and seed = NULL uses the session stream", {
  set.seed(7)
  p <- suppressWarnings(ggmediation(d, x, m1, y, boot = 100))
  after_plot <- runif(1)
  set.seed(7)
  fit <- suppressWarnings(lavaan::sem(simple_model, data = d, se = "bootstrap", bootstrap = 100))
  after_lavaan <- runif(1)
  st <- attr(p, "bettergg_stats")
  expect_same_as_lavaan(st, fit)
  expect_setequal(st$path, c("a1", "b1", "cp", "ind1", "total_ind", "total"))
  # the session stream moves exactly as lavaan moves it
  expect_identical(after_plot, after_lavaan)
  # two-sided control: total effect c equals the OLS slope of y on x (ML = OLS here)
  expect_equal(st$est[st$path == "total"], unname(coef(lm(y ~ x, d))["x"]), tolerance = 1e-6)
  expect_equal(st$est[st$path == "ind1"], st$est[st$path == "a1"] * st$est[st$path == "b1"])
  expect_true(all(st$standardized == FALSE))
  expect_true(all(st$n == nrow(d)))
  expect_match(st$method[1], "bootstrap percentile (100 resamples)", fixed = TRUE)
})

test_that("seed = k is reproducible, equals with_seed(k, lavaan), and leaves the session stream alone", {
  set.seed(99)
  before <- .Random.seed
  p <- suppressWarnings(ggmediation(d, x, m1, y, boot = 100, seed = 3, ci.type = "bca.simple"))
  expect_identical(.Random.seed, before)
  fit <- withr::with_seed(3, suppressWarnings(lavaan::sem(simple_model, data = d, se = "bootstrap", bootstrap = 100)))
  expect_same_as_lavaan(attr(p, "bettergg_stats"), fit, type = "bca.simple")
  expect_match(attr(p, "bettergg_stats")$method[1], "bias-corrected", fixed = TRUE)
  expect_match(plot_text(p)[length(plot_text(p))], "seed 3", fixed = TRUE)
})

test_that("parallel mediation (2 mediators, covariate): identical to lavaan, residuals covary", {
  model <- "
m1 ~ a1*x + cv
m2 ~ a2*x + cv
y ~ cp*x + b1*m1 + b2*m2 + cv
m1 ~~ m2
ind1 := a1*b1
ind2 := a2*b2
total_ind := ind1 + ind2
total := cp + total_ind
"
  p <- ggmediation(d, x, c(m1, m2), y, covariates = "cv", boot = 0)
  fit <- lavaan::sem(model, data = d)
  expect_same_as_lavaan(attr(p, "bettergg_stats"), fit)
  pe <- lavaan::parameterEstimates(attr(p, "bettergg_model"))
  expect_true(any(pe$lhs == "m1" & pe$op == "~~" & pe$rhs == "m2"))
  expect_match(plot_text(p)[length(plot_text(p))], "delta method", fixed = TRUE)
  # quoted character vector gives the same model
  q <- ggmediation(d, "x", c("m1", "m2"), "y", covariates = "cv", boot = 0)
  expect_identical(attr(q, "bettergg_stats"), attr(p, "bettergg_stats"))
})

test_that("serial mediation (2 mediators): identical to lavaan, chain a1*d21*b2", {
  model <- "
m1 ~ a1*x
m2 ~ a2*x + d21*m1
y ~ cp*x + b1*m1 + b2*m2
ind1 := a1*b1
ind2 := a2*b2
ind12 := a1*d21*b2
total_ind := ind1 + ind2 + ind12
total := cp + total_ind
"
  p <- ggmediation(d, x, c("m1", "m2"), y, model = "serial", boot = 0)
  st <- attr(p, "bettergg_stats")
  expect_same_as_lavaan(st, lavaan::sem(model, data = d))
  expect_equal(st$est[st$path == "ind12"],
    prod(st$est[match(c("a1", "d21", "b2"), st$path)]))
  expect_equal(st$est[st$path == "total"], unname(coef(lm(y ~ x, d))["x"]), tolerance = 1e-6)
})

test_that("standardized = TRUE: lavaan's std.all with bootstrap CIs; points equal a z-scored fit", {
  p <- suppressWarnings(ggmediation(d, x, m1, y, standardized = TRUE, boot = 100, seed = 5))
  fit <- withr::with_seed(5, suppressWarnings(lavaan::sem(simple_model, data = d, se = "bootstrap", bootstrap = 100)))
  st <- attr(p, "bettergg_stats")
  expect_same_as_lavaan(st, fit, std = TRUE)
  expect_true(all(st$standardized))
  # two-sided control: completely standardized points equal the estimates on z-scored data
  z <- as.data.frame(scale(d[c("x", "m1", "y")]))
  zf <- lavaan::sem(simple_model, data = z)
  zpe <- lavaan::parameterEstimates(zf)
  zpe <- zpe[nzchar(zpe$label), ]
  expect_equal(st$est[match(zpe$label, st$path)], zpe$est, tolerance = 1e-6)
  # the standardized intervals are bootstrap intervals, not the unstandardized ones
  un <- lav_labelled(fit)
  expect_false(isTRUE(all.equal(st$ci.low[match(un$label, st$path)], un$ci.lower)))
})

test_that("drawn labels carry the estimate and its CI; ci = FALSE drops the CIs only", {
  p <- ggmediation(d, x, m1, y, boot = 0)
  st <- attr(p, "bettergg_stats")
  txt <- paste(plot_text(p), collapse = " ")
  a <- st[st$path == "a1", ]
  expect_match(txt, paste0("= ", .apa_decimals(a$est)), fixed = TRUE)
  expect_match(txt, paste0("[", .apa_decimals(a$ci.low), ", ", .apa_decimals(a$ci.high), "]"), fixed = TRUE)
  ind <- st[st$path == "ind1", ]
  expect_match(txt, paste0("Indirect effect (a\u00d7b) = ", .apa_decimals(ind$est), ", 95% CI [",
    .apa_decimals(ind$ci.low), ", ", .apa_decimals(ind$ci.high), "]"), fixed = TRUE)
  expect_match(txt, "italic(c)*minute", fixed = TRUE)

  q <- ggmediation(d, x, m1, y, boot = 0, ci = FALSE)
  qtxt <- paste(plot_text(q)[-length(plot_text(q))], collapse = " ")
  expect_false(grepl("[", gsub("italic\\(.\\)\\[[0-9]+\\]", "", qtxt), fixed = TRUE))
  expect_false(grepl("CI", plot_text(q)[length(plot_text(q)) - 1L], fixed = TRUE))
  expect_identical(attr(q, "bettergg_stats"), st)
})

test_that("conf.level = 0.90 changes the drawn intervals and their label", {
  p95 <- ggmediation(d, x, m1, y, boot = 0)
  p90 <- ggmediation(d, x, m1, y, boot = 0, conf.level = 0.90)
  s95 <- attr(p95, "bettergg_stats")
  s90 <- attr(p90, "bettergg_stats")
  expect_equal(s90$est, s95$est)
  expect_true(all(s90$ci.high - s90$ci.low < s95$ci.high - s95$ci.low))
  expect_same_as_lavaan(s90, attr(p90, "bettergg_model"), level = 0.90)
  t90 <- paste(plot_text(p90), collapse = " ")
  expect_match(t90, "90% CI", fixed = TRUE)
  a <- s90[s90$path == "a1", ]
  expect_match(t90, paste0("[", .apa_decimals(a$ci.low), ", ", .apa_decimals(a$ci.high), "]"), fixed = TRUE)
})

test_that("supplied estimates are drawn as given; a nonzero value never prints as 0.00", {
  est <- data.frame(path = c("a1", "b1", "cp", "c", "ind1"), est = c(0.45, 0.30, 0.004, 0.139, 0.135),
    ci.low = c(0.30, 0.10, -0.0021, 0.01, 0.05), ci.high = c(0.60, 0.50, 0.0062, 0.27, 0.22),
    p = c(0.001, 0.01, 0.8, 0.03, 0.002))
  p <- ggmediation(x = "Threat", m = "Anxiety", y = "Health", estimates = est)
  st <- attr(p, "bettergg_stats")
  expect_null(attr(p, "bettergg_model"))
  expect_equal(st$est[match(est$path[est$path != "c"], st$path)], est$est[est$path != "c"])
  expect_equal(st$est[st$path == "total"], 0.139)
  txt <- paste(plot_text(p), collapse = " ")
  expect_match(txt, "= 0.004", fixed = TRUE)
  # .apa_decimals(): two decimals, more only where two would print a nonzero value as zero
  expect_match(txt, "[-0.002, 0.01]", fixed = TRUE)
  expect_false(grepl("0.00[],]", txt))
  expect_match(txt, "as supplied", fixed = TRUE)
  # not told whether they are standardized: the caption does not claim either
  expect_match(txt, "\"Coefficients; estimates", fixed = TRUE)
  ps <- ggmediation(x = "Threat", m = "Anxiety", y = "Health", estimates = transform(est, standardized = TRUE))
  expect_match(paste(plot_text(ps), collapse = " "), "Standardized coefficients", fixed = TRUE)
  expect_identical(mediation_table(p), st)
  expect_error(ggmediation(estimates = data.frame(path = "a1", est = 1)), "needs the columns")
  expect_error(ggmediation(estimates = transform(est, path = c("a1", "b1", "cp", "zz", "ind1"))), "unknown path")
})

test_that("mediation_table: same numbers from the plot or from the arguments", {
  p <- ggmediation(d, x, c("m1", "m2"), y, boot = 0)
  t1 <- mediation_table(p)
  t2 <- mediation_table(d, x, c("m1", "m2"), y, boot = 0)
  expect_identical(t1, t2)
  expect_named(t1, c("path", "effect", "est", "se", "ci.low", "ci.high", "p", "standardized", "method",
    "conf.level", "n"))
  expect_identical(t1$effect[t1$path == "a2"], "x -> m2")
  expect_error(mediation_table(d, x, m1, y, bogus = 1), "unknown argument")
  expect_error(mediation_table(ggplot2::ggplot()), "not made by ggmediation")
})

test_that("input errors are plain-language", {
  expect_error(ggmediation(d, x, nope, y, boot = 0), "not found: nope")
  bad <- transform(d, y = as.character(y))
  expect_error(ggmediation(bad, x, m1, y, boot = 0), "'y' must be numeric")
  expect_error(ggmediation(d, x, g, y, boot = 0), "'g' must be numeric")
  expect_error(ggmediation(d[1:6, ], x, m1, y, boot = 0), "complete rows")
  expect_error(ggmediation(d, x, m1, y, boot = 20), "at least 100")
  expect_error(ggmediation(d, x, m1, y, boot = 0, conf.level = 95), "between 0 and 1")
  expect_error(ggmediation(d, x, m1, y, boot = 0, ci = NA), "TRUE or FALSE")
  expect_error(ggmediation(d, x, x, y, boot = 0), "used twice")
  expect_error(ggmediation(transform(d, m1 = 1), x, m1, y, boot = 0), "no variance")
})

test_that("three mediators: the table fits them, the diagram refuses in plain language", {
  e <- transform(d, m3 = m1 + withr::with_seed(3, rnorm(nrow(d))))
  tb <- mediation_table(e, x, c("m1", "m2", "m3"), y, model = "serial", boot = 0)
  expect_true(all(c("ind123", "d32", "d31") %in% tb$path))
  fit <- lavaan::sem(paste(
    "m1 ~ a1*x", "m2 ~ a2*x + d21*m1", "m3 ~ a3*x + d31*m1 + d32*m2", "y ~ cp*x + b1*m1 + b2*m2 + b3*m3",
    "ind1 := a1*b1", "ind2 := a2*b2", "ind3 := a3*b3", "ind12 := a1*d21*b2", "ind13 := a1*d31*b3",
    "ind23 := a2*d32*b3", "ind123 := a1*d21*d32*b3",
    "total_ind := ind1 + ind2 + ind3 + ind12 + ind13 + ind23 + ind123", "total := cp + total_ind",
    sep = "\n"), data = e)
  expect_same_as_lavaan(tb, fit)
  expect_error(ggmediation(e, x, c("m1", "m2", "m3"), y, boot = 0), "one or two mediators")
})

test_that("non-syntactic column names and missing values are handled", {
  e <- d[c("x", "m1", "y")]
  names(e) <- c("threat score", "anx-iety", "y")
  e$y[1:3] <- NA
  p <- ggmediation(e, `threat score`, `anx-iety`, y, boot = 0)
  st <- attr(p, "bettergg_stats")
  expect_true(all(st$n == nrow(d) - 3))
  expect_identical(st$effect[st$path == "a1"], "threat score -> anx-iety")
  f <- lavaan::sem(gsub("m1", "anx.iety", gsub("x", "threat.score", simple_model)),
    data = setNames(e[stats::complete.cases(e), ], c("threat.score", "anx.iety", "y")))
  expect_same_as_lavaan(st, f)
})

test_that("diagrams render at 7.2 x 4.5, 6.5 x 4 and 5.5 x 4 in, and inside patchwork", {
  lab <- c(x = "Perceived threat", m1 = "Anxiety", m2 = "Avoidance intentions", y = "Well-being")
  p1 <- ggmediation(d, x, m1, y, boot = 0, labels = lab, title = "Simple")
  p2 <- ggmediation(d, x, c("m1", "m2"), y, boot = 0, labels = lab)
  p3 <- ggmediation(d, x, c("m1", "m2"), y, model = "serial", boot = 0, labels = lab)
  for (p in list(p1, p2, p3)) {
    expect_true(render_ok(p, 7.2, 4.5))
    expect_true(render_ok(p, 6.5, 4))
    expect_true(render_ok(p, 5.5, 4))
  }
  expect_true(render_ok(patchwork::wrap_plots(p1, p3, ncol = 1), 7.2, 8))
  expect_s3_class(p1, "ggplot")
  # boxes and labels stay inside the drawing limits
  lims <- p3$coordinates$limits
  rects <- p3$layers[[3]]$data
  expect_true(all(rects$cx - rects$w / 2 >= lims$x[1] & rects$cx + rects$w / 2 <= lims$x[2]))
  expect_true(all(rects$cy - rects$h / 2 >= lims$y[1] & rects$cy + rects$h / 2 <= lims$y[2]))
})

test_that("0.2.6: with supplied estimates, a label held in a variable is used, with its own line breaks", {
  est <- data.frame(path = c("a1", "b1", "cp", "c", "ind1"), est = c(0.45, 0.30, 0.004, 0.139, 0.135),
    ci.low = c(0.30, 0.10, -0.0021, 0.01, 0.05), ci.high = c(0.60, 0.50, 0.0062, 0.27, 0.22))
  xname <- "Fundraiser\n(run = 1, picnic = 2)"
  txt <- plot_text(ggmediation(estimates = est, x = xname, m = "Meaningfulness", y = "Donation"))
  expect_true("Fundraiser\n(run = 1, picnic = 2)" %in% txt) # the caller's break, not re-wrapped
  expect_false("xname" %in% txt)
  f <- function(lbl) ggmediation(estimates = est, x = lbl, m = "M", y = "Y")
  expect_true("Threat" %in% plot_text(f("Threat")))
  # a bare name that holds no text is still the label itself
  expect_true("Anxiety" %in% plot_text(ggmediation(estimates = est, x = Threat, m = Anxiety, y = Health)))
  # control: a long label without breaks is still wrapped to the box
  expect_true(any(grepl("\n", plot_text(ggmediation(estimates = est,
    x = "A rather long predictor label here", m = "M", y = "Y")), fixed = TRUE)))
})

test_that("0.2.6: path estimates sit beside their arrow, on its outer side, never across it", {
  est <- data.frame(path = c("a1", "b1", "cp", "c", "ind1"), est = c(0.45, 0.30, 0.004, 0.139, 0.135),
    ci.low = c(0.30, 0.10, -0.0021, 0.01, 0.05), ci.high = c(0.60, 0.50, 0.0062, 0.27, 0.22))
  p <- ggmediation(estimates = est, x = "X", m = "M", y = "Y")
  lay <- Filter(function(l) inherits(l$geom, c("GeomLabel", "GeomText")) && is.data.frame(l$data) &&
    all(c("path", "lx", "ly", "x", "y", "xend", "yend") %in% names(l$data)), p$layers)
  expect_gt(length(lay), 0L)
  for (l in lay) {
    d <- l$data[l$data$path %in% c("a1", "b1"), , drop = FALSE]
    expect_equal(nrow(d), 2L)
    hj <- ggplot2::layer_data(p, which(vapply(p$layers, identical, logical(1), l)))$hjust
    expect_true(all(hj %in% c(0, 1))) # the text runs away from the arrow, not centred on it
    line_y <- d$y + (d$lx - d$x) * (d$yend - d$y) / (d$xend - d$x)
    expect_true(all(d$ly > line_y)) # the anchor is above the arrow (outer side of a and b)
    # a rises to the mediator: its text extends left; b falls to Y: its text extends right
    expect_equal(hj[d$path == "a1"], 1)
    expect_equal(hj[d$path == "b1"], 0)
  }
})

test_that("consult 2026-12-19 (Sol 17): a label name is evaluated once", {
  est <- data.frame(path = c("a1", "b1", "cp", "c", "ind1"), est = c(0.45, 0.30, 0.004, 0.139, 0.135),
    ci.low = c(0.30, 0.10, -0.0021, 0.01, 0.05), ci.high = c(0.60, 0.50, 0.0062, 0.27, 0.22))
  env <- new.env()
  env$n <- 0L
  makeActiveBinding("lbl", function() {
    env$n <- env$n + 1L
    if (env$n == 1L) "First text" else "Second text"
  }, env)
  p <- eval(quote(ggmediation(estimates = est, x = lbl, m = "M", y = "Y")), list(est = est), env)
  txt <- plot_text(p)
  expect_true("First text" %in% txt)
  expect_false("Second text" %in% txt)
  expect_identical(env$n, 1L)
})
