#' Raincloud of a factorial design with model-based means
#'
#' For designs a single [ggbetweenrain()] cannot show: two or three factors
#' and/or covariates. The first factor is on the x axis, the second is shown
#' by colour (side by side within each x level), and the third by panels.
#' Each cell shows the raw observations ("rain") and their distribution
#' ("cloud"). Black-outlined points with error bars are the estimated marginal
#' means of the full factorial linear model and their confidence intervals;
#' lines join the means of each colour group across the x levels.
#'
#' The model is `y ~ x * colour * facet + covariates` (sum-to-zero contrasts,
#' complete cases), and the means come from 'emmeans' with covariates held
#' at their mean and equal weights for the cells. Pass `means` to draw means
#' from another model instead (for example one with case weights or fewer
#' terms); the plot then draws them as given.
#'
#' The rain is jittered sideways inside a lane of fixed width left of each
#' cell's mean (the same share of the cell in every figure), and up or down a
#' little where values are tied, so tied values do not stack into a line (set
#' `jitter.height = 0` to keep every point at its exact value). Only the drawn
#' points move: means, intervals, densities and tests use the raw values. The
#' jitter uses a fixed seed, so it is reproducible and leaves the session's
#' random numbers untouched.
#'
#' @param data A data frame.
#' @param x,y Column names (bare or quoted): the first factor and the outcome.
#' @param colour,facet Optional second and third factor.
#' @param covariates Optional character vector of numeric covariates.
#' @param means Optional data frame of means with the factor columns plus
#'   `emmean`, `lower.CL` and `upper.CL`.
#' @param conf.level Confidence level of the intervals.
#' @param stats Show the model's type III F tests (each term dropped from
#'   the sum-to-zero model, [stats::drop1()]) as the subtitle (default
#'   `FALSE`): one line per term with \emph{F}, \emph{p}, partial eta squared
#'   and its two-sided confidence interval ([effectsize::F_to_eta2()]).
#'   APA 7: two decimals without a zero before the point; more decimals only
#'   where two would show a nonzero value as .00.
#' @param es.ci Print the confidence interval of each partial eta squared
#'   (default `TRUE`; `FALSE` prints the estimate alone).
#' @param es.conf.level Level of that interval. Default `0.90`: the F test is
#'   one-sided, so a two-sided 90% interval excludes 0 exactly when
#'   \emph{p} < .05 (Lakens, 2014; Steiger, 2004). Use `0.95` if your report
#'   uses 95% intervals throughout. `conf.level` (default `0.95`) is the level
#'   of the intervals around the means.
#' @param y.limits Optional response scale, e.g. `c(1, 10)`: the y axis covers
#'   it, with a tick at every whole number of a short scale (as
#'   [ggbetweenrain()]). An error if the data run outside it.
#' @param xlab,ylab,title,legend.title Labels. The subtitle names each
#'   factor by its axis or legend title.
#' @param style `"rain"` (default: half cloud and jittered points beside each
#'   mean), `"violin"` (violin, narrow box and jittered points centred on the
#'   cell: the look of [ggbetweenstats()]) or `"means"` (means with their
#'   confidence intervals only: the clearest picture of an interaction in a
#'   3 x 3 design or larger). See the section on choosing a figure in the
#'   README.
#' @param points Draw the raw observations (jittered). Default
#'   `TRUE` for `"rain"` and `"violin"`, `FALSE` for `"means"` (`TRUE` draws
#'   them faintly behind the means).
#' @param jitter.width Half-width of the points' sideways jitter, as a share of
#'   one cell's slot (default `NULL`: 0.12 for `"rain"`, 0.2 otherwise).
#' @param jitter.height Half-height of the vertical jitter, in units of the
#'   outcome (default `NULL`: automatic, only where values are tied: 0.2 of the
#'   step of a scale with at most 15 values, else 1.5% of the range; `0` draws
#'   every point at its exact value). A point is never drawn past the scale's
#'   ends (`y.limits`, else the lowest and highest value). Only the drawing
#'   moves; the statistics use the exact values.
#' @param jitter.note Print a very small note under the figure when points
#'   were moved up or down ("Points jittered where values are tied; statistics
#'   use the raw values."; default `TRUE`). Grouped figures print it once,
#'   under the whole figure.
#' @return A `ggplot` object. The drawn statistics are attached as data:
#'   [bettergg_stats()] returns the F tests (with partial eta squared and its
#'   interval, unrounded) and the means with their intervals.
#' @examples
#' tooth <- transform(ToothGrowth, dose = factor(dose))
#' ggfactorialrain(tooth, dose, len, colour = supp)
#' @export
ggfactorialrain <- function(data, x, y, colour = NULL, facet = NULL, covariates = NULL,
                            means = NULL, conf.level = 0.95, stats = FALSE, xlab = NULL,
                            ylab = NULL, title = NULL, legend.title = NULL, y.limits = NULL,
                            es.ci = TRUE, es.conf.level = 0.90, style = c("rain", "violin", "means"),
                            points = NULL, jitter.width = NULL, jitter.height = NULL, jitter.note = TRUE) {
  style <- match.arg(style)
  .check_jitter(jitter.width, jitter.height, jitter.note)
  points <- points %||% (style != "means")
  if (!isTRUE(points) && !isFALSE(points)) stop("BetterGG: 'points' must be TRUE or FALSE.", call. = FALSE)
  x <- .column_name(rlang::enquo(x))
  y <- .column_name(rlang::enquo(y))
  colour <- .column_name(rlang::enquo(colour), optional = TRUE)
  facet <- .column_name(rlang::enquo(facet), optional = TRUE)
  .check_conf(conf.level)
  .check_conf(es.conf.level)
  if (!isTRUE(es.ci) && !isFALSE(es.ci)) stop("BetterGG: 'es.ci' must be TRUE or FALSE.", call. = FALSE)
  factors <- c(x, colour, facet)
  used <- c(y, factors, covariates)
  .check_reserved(c(".bgg_x", ".bgg_rain_x", ".bgg_cell"), used)
  missing <- setdiff(used, names(data))
  if (length(missing)) stop("BetterGG: column(s) not found: ", paste(missing, collapse = ", "), call. = FALSE)
  if (anyDuplicated(used)) stop("BetterGG: a column is used twice.", call. = FALSE)
  if (!is.numeric(data[[y]])) stop("BetterGG: the outcome must be numeric.", call. = FALSE)
  .check_y_limits(y.limits, data[[y]])
  for (cv in covariates) if (!is.numeric(data[[cv]])) stop("BetterGG: covariate '", cv, "' must be numeric.", call. = FALSE)

  d <- as.data.frame(data)[stats::complete.cases(as.data.frame(data)[used]), used, drop = FALSE]
  for (f in factors) {
    d[[f]] <- droplevels(as.factor(d[[f]]))
    if (nlevels(d[[f]]) < 2L) stop("BetterGG: factor '", f, "' needs at least two observed levels.", call. = FALSE)
  }
  model <- NULL
  supplied_means <- !is.null(means)
  if (is.null(means)) {
    model_data <- d
    for (f in factors) stats::contrasts(model_data[[f]]) <- stats::contr.sum(nlevels(model_data[[f]]))
    rhs <- paste(c(paste(.sym(factors), collapse = " * "), .sym(covariates)), collapse = " + ")
    model <- stats::lm(stats::as.formula(paste(.sym(y), "~", rhs)), data = model_data)
    means <- as.data.frame(stats::confint(
      emmeans::emmeans(model, specs = factors, weights = "equal"),
      level = conf.level
    ))
  }
  means <- as.data.frame(means)
  need <- c(factors, "emmean", "lower.CL", "upper.CL")
  if (!all(need %in% names(means))) {
    stop("BetterGG: 'means' needs the columns ", paste(need, collapse = ", "), ".", call. = FALSE)
  }
  for (f in factors) means[[f]] <- factor(as.character(means[[f]]), levels = levels(d[[f]]))
  if (anyNA(means[factors])) stop("BetterGG: 'means' has levels not in the data.", call. = FALSE)
  # with stats = TRUE the function stops below (no model when 'means' is given)
  if (supplied_means && !isTRUE(stats)) .check_cell_means(means, factors)

  # the subtitle names each term by its axis or legend title, as the reader sees it
  term_labels <- stats::setNames(c(xlab %||% x, if (!is.null(colour)) legend.title %||% colour, facet), factors)
  group <- colour %||% x
  k <- if (is.null(colour)) 1L else nlevels(d[[colour]])
  slot <- 0.8 / k
  place <- function(df) {
    offset <- if (is.null(colour)) 0 else (as.integer(df[[colour]]) - (k + 1) / 2) * slot
    as.integer(df[[x]]) + offset
  }
  d$.bgg_x <- place(d)
  # rain: a lane left of the cell's mean; violin and means: centred on it
  d$.bgg_rain_x <- d$.bgg_x - if (style == "rain") 0.25 * slot else 0
  d$.bgg_cell <- interaction(d[factors], drop = TRUE, lex.order = TRUE)
  means$.bgg_x <- place(means)

  colours <- bgg_palette(getOption("BetterGG.palette", "nejm") %||% "nejm", nlevels(d[[group]]), "colour")
  fills <- bgg_palette(getOption("BetterGG.palette", "nejm") %||% "nejm", nlevels(d[[group]]), "fill")
  intervals_only <- style == "means" && !points
  y_drawn <- if (intervals_only) c(means$lower.CL, means$upper.CL) else d[[y]]
  y_breaks <- .rain_layout_env$figure_axis_breaks(y_drawn, y.limits)
  plot <- ggplot2::ggplot(d, ggplot2::aes(x = .data$.bgg_x, y = .data[[y]])) +
    .factorial_raw_layers(style, points, slot, group, d[[y]], jitter.width, jitter.height, y.limits)
  if (!is.null(colour)) {
    # lines join the means of each colour group across the x levels
    plot <- plot + ggplot2::geom_line(
      data = means,
      ggplot2::aes(x = .data$.bgg_x, y = .data$emmean, colour = .data[[group]], group = .data[[group]]),
      inherit.aes = FALSE, linewidth = 0.6
    )
  }
  plot <- plot +
    ggplot2::geom_errorbar(
      data = means,
      ggplot2::aes(x = .data$.bgg_x, ymin = .data$lower.CL, ymax = .data$upper.CL),
      inherit.aes = FALSE, width = 0.12 * slot, linewidth = 0.6
    ) +
    ggplot2::geom_point(
      data = means,
      ggplot2::aes(x = .data$.bgg_x, y = .data$emmean, fill = .data[[group]]),
      inherit.aes = FALSE, shape = 21, size = 3, colour = "black", stroke = 0.6
    ) +
    ggplot2::scale_x_continuous(breaks = seq_len(nlevels(d[[x]])), labels = levels(d[[x]])) +
    # the y axis covers what is drawn (the data, or only the intervals in the
    # means style without points) or y.limits: whole numbers of a short scale, else round numbers
    ggplot2::scale_y_continuous(breaks = y_breaks, guide = ggplot2::guide_axis(cap = "both", check.overlap = TRUE)) +
    (if (!is.null(y.limits) || intervals_only) ggplot2::expand_limits(y = y.limits %||% range(y_breaks))) +
    ggplot2::scale_colour_manual(values = colours) +
    ggplot2::scale_fill_manual(values = fills) +
    ggplot2::labs(
      x = xlab %||% x, y = ylab %||% y, title = title,
      colour = legend.title %||% group, fill = legend.title %||% group,
      subtitle = if (isTRUE(stats)) .factorial_subtitle(model, es.conf.level, es.ci, term_labels) else NULL
    ) +
    theme_apa() +
    ggplot2::theme(
      legend.position = if (is.null(colour)) "none" else "bottom",
      panel.grid.major.x = ggplot2::element_blank()
    )
  if (!is.null(facet)) plot <- plot + ggplot2::facet_wrap(ggplot2::vars(.data[[facet]]), labeller = ggplot2::label_wrap_gen(width = 30))
  if (!identical(bgg_font(), "")) plot <- .set_family(plot, bgg_font())
  plot <- .jitter_note(plot, points && .factorial_jitter(style, slot, d[[y]], jitter.width, jitter.height)$height > 0,
    jitter.note)
  .with_stats(plot, list(
    tests = if (!is.null(model)) .factorial_stats(model, es.conf.level) else NULL,
    means = means[setdiff(names(means), ".bgg_x")]
  ))
}

# F tests of every model term, one line each.
.factorial_subtitle <- function(model, conf.level = 0.90, ci = TRUE, labels = NULL) {
  if (is.null(model)) {
    stop("BetterGG: stats = TRUE needs the model; it is not available when 'means' is given.", call. = FALSE)
  }
  tests <- .type3_tests(model)
  tests[["model term"]] <- .factorial_env$figure_term_labels(tests[["model term"]], labels)
  .factorial_env$figure_f_tests(tests, conf.level, ci)
}

.factorial_jitter <- function(style, slot, values, jitter.width, jitter.height) {
  .rain_layout_env$figure_rain_jitter(values, (if (style == "rain") 0.12 else 0.2) * slot,
    if (is.null(jitter.width)) NULL else jitter.width * slot, jitter.height)
}

# The layers of the raw data, by style: "rain" (half cloud right of the mean,
# jittered points in a lane left of it), "violin" (violin, narrow box and
# jittered points centred on the cell, the 'ggstatsplot' look) or "means"
# (optionally faint jittered points behind the means). Points are jittered
# inside their lane and, where values are tied, a little up and down, with a fixed seed.
.factorial_raw_layers <- function(style, points, slot, group, values, jitter.width = NULL, jitter.height = NULL,
                                  y.limits = NULL) {
  jitter <- .factorial_jitter(style, slot, values, jitter.width, jitter.height)
  pts <- if (points) ggplot2::geom_point(
    ggplot2::aes(x = .data$.bgg_rain_x, colour = .data[[group]]),
    position = .rain_layout_env$figure_jitter(jitter$width, jitter$height,
      y.ends = .rain_layout_env$figure_ends(values, y.limits)),
    size = if (style == "means") 1.2 else 1.6, alpha = if (style == "means") 0.25 else 0.5, stroke = 0
  )
  switch(style,
    rain = list(
      ggdist::stat_slab(
        ggplot2::aes(fill = .data[[group]], group = .data$.bgg_cell),
        # the cloud starts just right of the cell's mean marker (0.1 of the slot)
        orientation = "vertical", side = "right", justification = -0.1, width = slot, scale = 0.45,
        colour = NA, alpha = 0.5, normalize = "groups"
      ),
      pts
    ),
    violin = list(
      ggplot2::geom_violin(ggplot2::aes(fill = .data[[group]], group = .data$.bgg_cell),
        width = 0.85 * slot, alpha = 0.2, colour = "grey40", linewidth = 0.3, na.rm = TRUE),
      pts,
      ggplot2::geom_boxplot(ggplot2::aes(group = .data$.bgg_cell), width = 0.2 * slot, alpha = 0,
        linewidth = 0.35, outlier.shape = NA, na.rm = TRUE)
    ),
    means = list(pts)
  )
}

# Type III F tests: each term dropped from the full model in turn. With
# sum-to-zero contrasts these are the tests jamovi's ANOVA reports. (Not
# emmeans::joint_tests(): it stores F rounded to three decimals.)
.type3_tests <- function(model) {
  dropped <- stats::drop1(model, scope = ~., test = "F")
  data.frame(
    `model term` = rownames(dropped)[-1], df1 = dropped$Df[-1], df2 = stats::df.residual(model),
    F.ratio = dropped$`F value`[-1], p.value = dropped$`Pr(>F)`[-1], check.names = FALSE
  )
}

# The drawn tests as data: every F test with partial eta squared and its
# interval (the numbers on the subtitle, unrounded).
.factorial_stats <- function(model, conf.level) {
  tests <- .type3_tests(model)
  es <- .factorial_env$figure_eta_ci(tests, conf.level)
  data.frame(term = tests[["model term"]], df1 = tests$df1, df2 = tests$df2, F = tests$F.ratio,
    p = tests$p.value, eta2_p = es$estimate, conf.low = es$conf.low, conf.high = es$conf.high,
    conf.level = conf.level, stringsAsFactors = FALSE)
}

# The subtitle rule as code text, evaluated by the package and written into the
# recipe, so both print the same subtitle: one line per term with italic F and
# p, partial eta squared and its two-sided confidence interval
# (effectsize::F_to_eta2(), the noncentral-F interval), two decimals (APA 7) without
# a zero before the point; a nonzero value below .0005 reads "< .001".
.factorial_subtitle_code <- function() {
  paste(c(
    .apa_decimals_code("figure_eta_decimals"),
    "# Partial eta squared of each F test with its two-sided confidence interval (effectsize).",
    "figure_eta_ci <- function(tests, conf.level = 0.90) {",
    "  ok <- is.finite(tests$F.ratio)",
    "  out <- data.frame(estimate = rep(NA_real_, nrow(tests)), conf.low = NA_real_, conf.high = NA_real_)",
    "  if (any(ok)) {",
    "    es <- effectsize::F_to_eta2(tests$F.ratio[ok], tests$df1[ok], tests$df2[ok], ci = conf.level,",
    "      alternative = \"two.sided\")",
    "    out$estimate[ok] <- es$Eta2_partial",
    "    out$conf.low[ok] <- es$CI_low",
    "    out$conf.high[ok] <- es$CI_high",
    "  }",
    "  out",
    "}",
    "",
    "# Model terms named as the reader sees them: each factor by its axis or legend title.",
    "figure_term_labels <- function(terms, labels) {",
    "  if (!length(labels)) return(terms)",
    "  vapply(strsplit(terms, \":\", fixed = TRUE), function(parts) {",
    "    hit <- match(parts, names(labels))",
    "    parts[!is.na(hit)] <- labels[hit[!is.na(hit)]]",
    "    paste(parts, collapse = \":\")",
    "  }, character(1))",
    "}",
    "",
    "# Type III F tests as an APA subtitle: one line per term. The interval of partial eta",
    "# squared is 90% by default: the F test is one-sided, so a two-sided 90% interval",
    "# excludes 0 exactly when p < .05 (Lakens, 2014). ci = FALSE leaves it out.",
    "figure_f_tests <- function(tests, conf.level = 0.90, ci = TRUE) {",
    "  es <- figure_eta_ci(tests, conf.level)",
    "  # APA 7: two decimals and no zero before the point, as every other effect size;",
    "  # more decimals only where two would show a nonzero value as .00",
    "  two <- figure_eta_decimals",
    "  p <- ifelse(tests$p.value < 0.001, \"< .001\", ifelse(tests$p.value > 0.999, \"> .999\",",
    "    paste(\"=\", sub(\"^0[.]\", \".\", formatC(tests$p.value, format = \"f\", digits = 3)))))",
    "  # F: two decimals, more where two would show a nonzero F as 0.00",
    "  fval <- trimws(formatC(tests$F.ratio, format = \"f\", digits = 2))",
    "  tiny_f <- is.finite(tests$F.ratio) & tests$F.ratio != 0 & fval == \"0.00\"",
    "  fval[tiny_f] <- formatC(tests$F.ratio[tiny_f], format = \"f\", digits = 3)",
    "  tiny_f <- tiny_f & fval == \"0.000\"",
    "  fval[tiny_f] <- formatC(tests$F.ratio[tiny_f], format = \"fg\", digits = 2)",
    "  df2 <- ifelse(abs(tests$df2 - round(tests$df2)) < 1e-8, format(round(tests$df2)),",
    "    formatC(tests$df2, format = \"f\", digits = 2))",
    "  term <- encodeString(paste0(gsub(\":\", \" \\u00d7 \", tests[[\"model term\"]], fixed = TRUE), \":\"), quote = \"\\\"\")",
    "  level <- encodeString(paste0(format(100 * conf.level), \"%\"), quote = \"\\\"\")",
    "  eta <- paste(\"=\", two(es$estimate))",
    "  lines <- paste0(term, \"~italic(F)*\\\"(\", tests$df1, \", \", df2, \") = \", fval, \",\\\"~italic(p)~\\\"\", p,",
    "    \",\\\"~eta[p]^2~\\\"\", eta, if (ci) paste0(\",\\\"~CI[\", level, \"]~\\\"[\", two(es$conf.low), \", \",",
    "      two(es$conf.high), \"]\\\"\") else \"\\\"\")",
    "  bad <- !is.finite(tests$F.ratio) | !is.finite(tests$p.value)",
    "  if (any(bad)) {",
    "    warning(\"BetterGG: not estimable from these data (an empty cell, a confounded term or no variation): \",",
    "      paste(tests[[\"model term\"]][bad], collapse = \"; \"), call. = FALSE)",
    "    lines[bad] <- paste0(term[bad], \"~\\\"not estimable from these data\\\"\")",
    "  }",
    "  # lines stacked with atop(), each kept at full size (displaystyle)",
    "  out <- paste0(\"displaystyle(\", lines[1], \")\")",
    "  for (line in lines[-1]) out <- paste0(\"displaystyle(atop(\", out, \", displaystyle(\", line, \")))\")",
    "  str2lang(out)",
    "}"
  ), collapse = "\n")
}

# built on first use: its code uses helpers defined in files collated later
delayedAssign(".factorial_env", local({
  env <- new.env(parent = baseenv())
  eval(parse(text = .factorial_subtitle_code(), keep.source = FALSE), env)
  env
}))

# A column given bare (len) or quoted ("len").
.column_name <- function(quo, optional = FALSE) {
  if (rlang::quo_is_null(quo)) {
    if (optional) return(NULL)
    stop("BetterGG: a required column is missing.", call. = FALSE)
  }
  expr <- rlang::quo_get_expr(quo)
  if (is.character(expr) && length(expr) == 1L) return(expr)
  if (is.symbol(expr)) return(as.character(expr))
  value <- rlang::eval_tidy(quo)
  if (is.null(value) && optional) return(NULL)
  if (is.character(value) && length(value) == 1L) return(value)
  stop("BetterGG: give a column name.", call. = FALSE)
}

# Attach the drawn statistics to a figure (read them with bettergg_stats()).
.with_stats <- function(plot, stats) {
  attr(plot, "bettergg_stats") <- stats
  plot
}

#' The statistics drawn on a BetterGG figure, as data
#'
#' BetterGG's own figures ([ggfactorialrain()], [ggproportion()] and the mediation and
#' moderation plots) keep every statistic they print, unrounded, with the
#' figure. Use it to check a figure against the analysis of record, or to
#' report the numbers in a table. For the 'ggstatsplot' functions use
#' [ggstatsplot::extract_stats()].
#'
#' @param plot A figure made by a BetterGG function.
#' @return A data frame, or a list of data frames (e.g. `tests` and `means`
#'   for [ggfactorialrain()]); `NULL` when the figure carries none.
#' @examples
#' tooth <- transform(ToothGrowth, dose = factor(dose))
#' bettergg_stats(ggfactorialrain(tooth, dose, len, colour = supp, stats = TRUE))$tests
#' @export
bettergg_stats <- function(plot) attr(plot, "bettergg_stats", exact = TRUE)

# Supplied cell means: at most one row per cell (a subset of the cells is allowed),
# each with a finite mean and an interval whose limits are in order.
.check_cell_means <- function(means, factors) {
  given <- do.call(paste, c(lapply(factors, function(f) as.character(means[[f]])), sep = "\r"))
  if (anyDuplicated(given)) stop("BetterGG: 'means' has more than one row for a cell.", call. = FALSE)
  for (v in c("emmean", "lower.CL", "upper.CL")) {
    if (!is.numeric(means[[v]]) || any(!is.finite(means[[v]]))) {
      stop("BetterGG: 'means$", v, "' must be finite numbers.", call. = FALSE)
    }
  }
  if (any(means$lower.CL > means$upper.CL)) {
    stop("BetterGG: 'means' has an interval whose lower limit is above its upper limit.", call. = FALSE)
  }
  invisible(TRUE)
}
