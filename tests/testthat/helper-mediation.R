# Small simulated data for the mediation / moderation tests (fixed seed, so the
# tests never touch the session's random stream beyond this file's own use).
med_data <- function(n = 80, seed = 101) {
  withr::with_seed(seed, {
    d <- data.frame(x = rnorm(n), cv = rnorm(n), w = rnorm(n, 3, 1))
    d$m1 <- 0.5 * d$x + rnorm(n)
    d$m2 <- 0.3 * d$x + 0.4 * d$m1 + rnorm(n)
    d$y <- 0.4 * d$m1 + 0.3 * d$m2 + 0.1 * d$x + 0.2 * d$cv + rnorm(n)
    d$mw <- 0.4 * d$x + 0.3 * d$x * (d$w - 3) + 0.2 * d$w + rnorm(n)
    d$yw <- 0.5 * d$mw + 0.2 * d$x + 0.2 * d$w + 0.2 * d$mw * d$w + rnorm(n)
    d$g <- factor(sample(c("ctrl", "treat", "other"), n, TRUE))
    d$g2 <- factor(ifelse(d$g == "ctrl", "ctrl", "treat"))
    d$ymod <- 0.3 * d$x + 0.2 * d$w + 0.3 * d$x * d$w + 0.5 * (d$g2 == "treat") * d$x + rnorm(n)
    d
  })
}

# Labelled rows of lavaan's own parameter table, by label.
lav_labelled <- function(fit, level = 0.95, type = "perc", std = FALSE) {
  # lavaan warns about extreme order statistics with the small test bootstraps
  pe <- suppressWarnings(if (std) {
    lavaan::standardizedSolution(fit, type = "std.all", level = level, boot_ci_type = type)
  } else {
    lavaan::parameterEstimates(fit, level = level, boot_ci_type = type)
  })
  pe <- pe[nzchar(pe$label), ]
  if (std) pe$est <- pe$est.std
  pe[order(pe$label), c("label", "est", "se", "ci.lower", "ci.upper", "pvalue")]
}

stats_by_path <- function(stats) {
  s <- stats[order(stats$path), ]
  s[c("path", "est", "se", "ci.low", "ci.high", "p")]
}

expect_same_as_lavaan <- function(stats, fit, ...) {
  a <- stats_by_path(stats)
  b <- lav_labelled(fit, ...)
  b <- b[b$label %in% a$path, ]
  testthat::expect_identical(a$path, b$label)
  testthat::expect_equal(a$est, b$est, tolerance = 1e-10)
  testthat::expect_equal(a$se, b$se, tolerance = 1e-10)
  testthat::expect_equal(a$ci.low, b$ci.lower, tolerance = 1e-10)
  testthat::expect_equal(a$ci.high, b$ci.upper, tolerance = 1e-10)
  testthat::expect_equal(a$p, b$pvalue, tolerance = 1e-10)
}

# Text drawn on a plot: every label in every layer, plus subtitle and caption.
plot_text <- function(p) {
  layers <- unlist(lapply(p$layers, function(l) {
    out <- character()
    # only the column the layer draws as its label
    if (is.data.frame(l$data) && !is.null(l$mapping$label)) {
      col <- sub("^\\.data\\$", "", rlang::as_label(l$mapping$label))
      if (col %in% names(l$data)) out <- c(out, as.character(l$data[[col]]))
    }
    if (!is.null(l$aes_params$label)) out <- c(out, as.character(l$aes_params$label))
    out
  }))
  c(layers, paste(deparse(p$labels$subtitle), collapse = ""), paste(deparse(p$labels$caption), collapse = ""))
}

render_ok <- function(p, width = 7.2, height = 4.5) {
  f <- tempfile(fileext = ".png")
  on.exit(unlink(f), add = TRUE)
  ragg::agg_png(f, width = width, height = height, units = "in", res = 100)
  ok <- tryCatch({
    print(p)
    TRUE
  }, finally = grDevices::dev.off())
  ok && file.exists(f) && file.size(f) > 1000
}
