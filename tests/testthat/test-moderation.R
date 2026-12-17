d <- med_data(n = 120, seed = 202)

# ---- ggmoderation --------------------------------------------------------------

test_that("moderation (numeric w): interaction, simple slopes and predictions are lm/emmeans output", {
  p <- ggmoderation(d, x, w, ymod, covariates = "cv")
  fit <- lm(ymod ~ x * w + cv, data = d)
  st <- attr(p, "bettergg_stats")
  expect_s3_class(p, "patchwork")
  expect_equal(coef(attr(p, "bettergg_model")), coef(fit))

  it <- st[st$term == "x \u00d7 w", ]
  sm <- summary(fit)$coefficients["x:w", ]
  expect_equal(it$est, unname(sm["Estimate"]))
  expect_equal(it$se, unname(sm["Std. Error"]))
  expect_equal(it$statistic, unname(sm["t value"]))
  expect_equal(it$p, unname(sm["Pr(>|t|)"]))
  expect_equal(c(it$ci.low, it$ci.high), unname(confint(fit)["x:w", ]))
  expect_equal(it$df, fit$df.residual)

  wv <- mean(d$w) + c(-1, 0, 1) * sd(d$w)
  tr <- as.data.frame(summary(emmeans::emtrends(fit, ~w, var = "x", at = list(w = wv)), infer = TRUE))
  sl <- st[grepl("^simple slope", st$term), ]
  expect_equal(sl$w, wv)
  expect_equal(sl$est, tr$x.trend)
  expect_equal(sl$se, tr$SE)
  expect_equal(sl$ci.low, tr$lower.CL)
  expect_equal(sl$ci.high, tr$upper.CL)
  expect_equal(sl$p, tr$p.value)
  # two-sided control: slope = b_x + b_xw * w and its SE from vcov
  b <- coef(fit)
  V <- vcov(fit)
  expect_equal(sl$est, unname(b["x"] + b["x:w"] * wv), tolerance = 1e-6)
  expect_equal(sl$se, sqrt(V["x", "x"] + 2 * wv * V["x", "x:w"] + wv^2 * V["x:w", "x:w"]), tolerance = 1e-6)

  # predictions: emmeans at the covariate mean = predict(interval = "confidence")
  pr <- attr(p, "bettergg_predictions")
  nd <- data.frame(x = pr$x, w = pr$w, cv = mean(d$cv))
  pc <- predict(fit, newdata = nd, interval = "confidence")
  expect_equal(pr$est, unname(pc[, "fit"]))
  expect_equal(pr$ci.low, unname(pc[, "lwr"]))
  expect_equal(pr$ci.high, unname(pc[, "upr"]))
  expect_equal(range(pr$x), range(d$x))

  # the conditional-effect band is emtrends on the w grid
  cd <- attr(p, "bettergg_conditional")
  tg <- as.data.frame(summary(emmeans::emtrends(fit, ~w, var = "x", at = list(w = cd$w)), infer = TRUE))
  expect_equal(cd$est, tg$x.trend)
  expect_equal(cd$ci.low, tg$lower.CL)
  expect_equal(range(cd$w), range(d$w))
})

test_that("Johnson-Neyman boundaries: equal interactions::johnson_neyman and a brute-force grid", {
  p <- ggmoderation(d, x, w, ymod)
  fit <- lm(ymod ~ x * w, data = d)
  jn <- attr(p, "bettergg_jn")
  expect_length(jn$roots, 2L)
  # brute force: where does the slope's CI start/stop excluding 0?
  lo <- min(jn$roots) - 2
  hi <- max(jn$roots) + 2
  g <- seq(lo, hi, length.out = 8001)
  tg <- as.data.frame(summary(emmeans::emtrends(fit, ~w, var = "x", at = list(w = g)), infer = TRUE))
  sig <- tg$lower.CL > 0 | tg$upper.CL < 0
  flips <- which(diff(sig) != 0)
  expect_length(flips, 2L)
  expect_true(all(abs(sort(g[flips] + diff(g)[1] / 2) - jn$roots) <= diff(g)[1]))
  # the stats rows are the boundaries inside the observed range
  st <- attr(p, "bettergg_stats")
  inside <- jn$roots[jn$roots > min(d$w) & jn$roots < max(d$w)]
  expect_equal(st$est[grepl("Johnson", st$term)], inside)
  skip_if_not_installed("interactions")
  ref <- interactions::johnson_neyman(fit, pred = "x", modx = "w", alpha = 0.05, plot = FALSE)
  expect_equal(sort(unname(ref$bounds)), jn$roots, tolerance = 1e-8)
  # and at another level
  p90 <- ggmoderation(d, x, w, ymod, conf.level = 0.90)
  ref90 <- interactions::johnson_neyman(fit, pred = "x", modx = "w", alpha = 0.10, plot = FALSE)
  expect_equal(sort(unname(ref90$bounds)), attr(p90, "bettergg_jn")$roots, tolerance = 1e-8)
})

test_that("no boundary in the observed range is said in panel B's caption", {
  e <- d
  e$ystrong <- 2 * e$x + 0.01 * e$x * e$w + withr::with_seed(1, rnorm(nrow(e)))
  p <- ggmoderation(e, x, w, ystrong)
  cap <- gsub("\\s+", " ", p[[2]]$labels$caption)
  expect_match(cap, "no boundary within the observed range", fixed = TRUE)
  expect_match(cap, "across the whole observed range", fixed = TRUE)
})

test_that("factor moderator: one line per level, emtrends slopes, no J-N panel; 3 levels use the F test", {
  p <- ggmoderation(d, x, g2, ymod)
  expect_s3_class(p, "ggplot")
  expect_false(inherits(p, "patchwork"))
  fit <- lm(ymod ~ x * g2, data = d)
  tr <- as.data.frame(summary(emmeans::emtrends(fit, ~g2, var = "x"), infer = TRUE))
  st <- attr(p, "bettergg_stats")
  sl <- st[grepl("^simple slope", st$term), ]
  expect_equal(sl$est, tr$x.trend)
  expect_equal(sl$ci.low, tr$lower.CL)
  expect_equal(sl$p, tr$p.value)
  expect_identical(sl$term, paste0("simple slope: ", levels(d$g2)))
  expect_equal(st$est[1], unname(coef(fit)["x:g2treat"]))
  expect_null(attr(p, "bettergg_conditional"))

  p3 <- ggmoderation(d, x, g, ymod)
  f3 <- lm(ymod ~ x * g, data = d)
  av <- anova(lm(ymod ~ x + g, data = d), f3)
  s3 <- attr(p3, "bettergg_stats")
  expect_equal(s3$statistic[1], av$F[2])
  expect_equal(s3$p[1], av$`Pr(>F)`[2])
  expect_equal(nrow(s3), 4L)
  # character moderator works like a factor
  pc <- ggmoderation(transform(d, g2 = as.character(g2)), x, g2, ymod)
  expect_equal(attr(pc, "bettergg_stats")$est, st$est)
})

test_that("ci = FALSE prints no intervals; conf.level = 0.90 changes the drawn bands and labels", {
  p <- ggmoderation(d, x, w, ymod, jn = FALSE)
  q <- ggmoderation(d, x, w, ymod, jn = FALSE, ci = FALSE)
  expect_false(grepl("[", q$labels$caption, fixed = TRUE))
  expect_false(grepl("CI", paste(deparse(q$labels$subtitle), collapse = "")))
  expect_match(p$labels$caption, "b [95% CI]:", fixed = TRUE)
  expect_identical(attr(q, "bettergg_stats"), attr(p, "bettergg_stats"))

  p90 <- ggmoderation(d, x, w, ymod, jn = FALSE, conf.level = 0.90)
  pr95 <- attr(p, "bettergg_predictions")
  pr90 <- attr(p90, "bettergg_predictions")
  expect_true(all(pr90$ci.high - pr90$ci.low < pr95$ci.high - pr95$ci.low))
  expect_match(p90$labels$caption, "b [90% CI]:", fixed = TRUE)
  sl90 <- s90 <- attr(p90, "bettergg_stats")
  sl90 <- sl90[grepl("^simple", sl90$term), ]
  expect_match(p90$labels$caption, paste0("[", .apa_decimals(sl90$ci.low[1]), ", ", .apa_decimals(sl90$ci.high[1]), "]"),
    fixed = TRUE)
  expect_match(paste(deparse(p90$labels$subtitle), collapse = ""), "90% CI", fixed = TRUE)
  s90 <- attr(p90, "bettergg_stats")
  fit <- lm(ymod ~ x * w, data = d)
  expect_equal(c(s90$ci.low[1], s90$ci.high[1]), unname(confint(fit, level = 0.90)["x:w", ]))
  # the ribbon drawn is the 90% band
  rib <- Filter(function(l) inherits(l$geom, "GeomRibbon"), p90$layers)[[1]]
  b <- ggplot2::ggplot_build(p90)
  expect_equal(sort(b$data[[which(vapply(p90$layers, function(l) inherits(l$geom, "GeomRibbon"), TRUE))]]$ymax),
    sort(pr90$ci.high))
})

test_that("w.values override and are validated", {
  p <- ggmoderation(d, x, w, ymod, w.values = c(2, 4), jn = FALSE)
  st <- attr(p, "bettergg_stats")
  expect_equal(st$w[grepl("^simple", st$term)], c(2, 4))
  expect_error(ggmoderation(d, x, w, ymod, w.values = "a"), "finite numbers")
  expect_error(ggmoderation(d, x, g, ymod, w.values = 1), "numeric moderator")
})

test_that("moderation input errors and RNG neutrality", {
  expect_error(ggmoderation(d, x, nope, ymod), "not found: nope")
  expect_error(ggmoderation(transform(d, ymod = as.character(ymod)), x, w, ymod), "'ymod' must be numeric")
  expect_error(ggmoderation(transform(d, g = factor("a")), x, g, ymod), "at least two observed levels")
  expect_error(ggmoderation(d[1:7, ], x, w, ymod), "complete rows")
  expect_error(ggmoderation(d, x, w, ymod, jn = "yes"), "TRUE or FALSE")
  set.seed(4)
  before <- .Random.seed
  ggmoderation(d, x, w, ymod)
  expect_identical(.Random.seed, before)
})

test_that("moderation plots render at 7.2 x 4.5 and 5.5 x 4 in and nest in patchwork", {
  lab <- c(x = "Workload", w = "Autonomy", ymod = "Engagement", g2 = "Condition")
  p <- ggmoderation(d, x, w, ymod, labels = lab, title = "Moderation")
  f <- ggmoderation(d, x, g2, ymod, labels = lab)
  expect_true(render_ok(p, 7.2, 4.5))
  expect_true(render_ok(p, 5.5, 4))
  expect_true(render_ok(f, 6.5, 4))
  expect_true(render_ok(patchwork::wrap_plots(p, f, ncol = 1), 7.2, 9))
  expect_s3_class(attr(p, "bettergg_model"), "lm")
  expect_named(attr(p, "bettergg_stats"), c("term", "w", "est", "se", "df", "statistic", "ci.low", "ci.high",
    "p", "standardized", "method", "conf.level", "n"))
})

# ---- ggcondindirect ------------------------------------------------------------

skip_if_not_installed("lavaan")

cond_model <- function(path, wv, grid) {
  num <- function(v) sprintf("%.17g", v)
  first <- path %in% c("a", "both")
  second <- path %in% c("b", "both")
  eff <- function(v) paste0(if (first) paste0("(a1 + a3*", num(v), ")") else "a1", "*",
    if (second) paste0("(b1 + b3*", num(v), ")") else "b1")
  paste(c(
    paste("mw ~ a1*x", if (first) "+ a2*w + a3*XW_bgg"),
    paste("yw ~ cp*x + b1*mw", if (second) "+ b2*w + b3*MW_bgg"),
    paste0("cond", seq_along(wv), " := ", vapply(wv, eff, "")),
    paste0(sprintf("grid%02d", seq_along(grid)), " := ", vapply(grid, eff, "")),
    if (path == "a") "index := a3*b1", if (path == "b") "index := a1*b3"
  ), collapse = "\n")
}
cd <- transform(d, XW_bgg = x * w, MW_bgg = mw * w)
wv <- mean(d$w) + c(-1, 0, 1) * sd(d$w)
grid <- seq(min(d$w), max(d$w), length.out = 41)

test_that("model 7: every number (points, band, index) is lavaan's; seed = NULL uses the session stream", {
  set.seed(12)
  p <- suppressWarnings(ggcondindirect(d, x, mw, yw, w, path = "a", boot = 100))
  r1 <- runif(1)
  set.seed(12)
  fit <- suppressWarnings(lavaan::sem(cond_model("a", wv, grid), data = cd, se = "bootstrap", bootstrap = 100))
  r2 <- runif(1)
  expect_identical(r1, r2)
  st <- attr(p, "bettergg_stats")
  expect_same_as_lavaan(st, fit)
  expect_equal(st$w[st$path %in% c("cond1", "cond2", "cond3")], wv)
  # two-sided control: (a1 + a3 w) b1 from two OLS fits
  am <- coef(lm(mw ~ x * w, d))
  bm <- coef(lm(yw ~ x + mw, d))
  expect_equal(st$est[match(c("cond1", "cond2", "cond3"), st$path)],
    unname((am["x"] + am["x:w"] * wv) * bm["mw"]), tolerance = 1e-6)
  expect_equal(st$est[st$path == "index"], unname(am["x:w"] * bm["mw"]), tolerance = 1e-6)
  expect_match(paste(p$labels$subtitle), "Index of moderated mediation (a3\u00d7b1) = ", fixed = TRUE)
})

test_that("models 14 and 58 match lavaan; 58 says there is no single index", {
  p14 <- ggcondindirect(d, x, mw, yw, w, path = "b", boot = 0)
  expect_same_as_lavaan(attr(p14, "bettergg_stats"), lavaan::sem(cond_model("b", wv, grid), data = cd))
  p58 <- ggcondindirect(d, x, mw, yw, w, path = "both", boot = 0)
  s58 <- attr(p58, "bettergg_stats")
  expect_same_as_lavaan(s58, lavaan::sem(cond_model("both", wv, grid), data = cd))
  expect_false("index" %in% s58$path)
  expect_match(p58$labels$subtitle, "no single index", fixed = TRUE)
})

test_that("condindirect: seed = k leaves the stream alone; ci and conf.level; errors; render", {
  set.seed(8)
  before <- .Random.seed
  p <- suppressWarnings(ggcondindirect(d, x, mw, yw, w, boot = 100, seed = 2))
  expect_identical(.Random.seed, before)
  fit <- withr::with_seed(2, suppressWarnings(lavaan::sem(cond_model("a", wv, grid), data = cd,
    se = "bootstrap", bootstrap = 100)))
  expect_same_as_lavaan(attr(p, "bettergg_stats"), fit)
  expect_true(render_ok(p, 7.2, 4.5))
  expect_true(render_ok(p, 5.5, 4))

  q <- ggcondindirect(d, x, mw, yw, w, boot = 0, ci = FALSE)
  lab <- Filter(function(l) inherits(l$geom, "GeomLabel"), q$layers)[[1]]
  expect_false(any(grepl("[", ggplot2::ggplot_build(q)$data[[which(vapply(q$layers, function(l)
    inherits(l$geom, "GeomLabel"), TRUE))]]$label, fixed = TRUE)))
  q90 <- ggcondindirect(d, x, mw, yw, w, boot = 0, conf.level = 0.90)
  q95 <- ggcondindirect(d, x, mw, yw, w, boot = 0)
  s90 <- attr(q90, "bettergg_stats")
  s95 <- attr(q95, "bettergg_stats")
  expect_true(all(s90$ci.high - s90$ci.low < s95$ci.high - s95$ci.low))
  expect_match(q90$labels$subtitle, "90% CI", fixed = TRUE)

  expect_error(ggcondindirect(d, x, mw, yw, nope, boot = 0), "not found: nope")
  expect_error(ggcondindirect(d, x, mw, yw, g, boot = 0), "'g' must be numeric")
  expect_error(ggcondindirect(d[1:10, ], x, mw, yw, w, boot = 0), "complete rows")
  expect_error(ggcondindirect(d, x, mw, yw, w, boot = 50), "at least 100")
  expect_error(ggcondindirect(d, x, mw, yw, w, path = "c", boot = 0))
})
