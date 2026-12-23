#' Moderation plot: simple slopes and Johnson-Neyman interval
#'
#' Fits `lm(y ~ x * w + covariates)` (complete cases; covariates enter
#' additively) and draws:
#'
#' * **Panel A** - the predicted outcome across the observed range of `x` at
#'   chosen values of the moderator `w`, with confidence bands, and the raw
#'   observations (`points = TRUE`). For a numeric `w` the lines are at the
#'   mean - 1 SD, the mean and the mean + 1 SD of `w` (or `w.values`); for a
#'   factor `w` one line per level. Predictions and their intervals are
#'   [emmeans::emmeans()] estimates (covariates at their mean), identical to
#'   `predict(interval = "confidence")` at those covariate values. The
#'   subtitle gives the interaction test (coefficient, CI, t, p from
#'   [summary.lm()] and [confint()]; for a factor `w` with three or more
#'   levels the F test of the interaction terms from [stats::anova()]); the caption
#'   gives each simple slope with its CI and p-value from
#'   [emmeans::emtrends()].
#' * **Panel B** (`jn = TRUE`, numeric `w`) - the conditional effect (slope)
#'   of `x` across the observed range of `w` with its confidence band (from
#'   [emmeans::emtrends()] on a grid of 101 values), a line at 0, and the
#'   Johnson-Neyman boundaries: the values of `w` where the interval of the
#'   slope just touches 0. They are the roots of the quadratic
#'   \eqn{(b_x + b_{xw} w)^2 = t^2 \, \mathrm{Var}(b_x + b_{xw} w)}{(bx + bxw w)^2 = t^2 Var(bx + bxw w)}
#'   built from the model's coefficients and covariance matrix with the
#'   critical t of the residual degrees of freedom (the one closed-form
#'   computation here). Boundaries inside the observed range are drawn as
#'   dashed lines; the region where the slope is significant is shaded. The
#'   caption states the boundaries, or that none falls inside the observed
#'   range.
#'
#' Panels A and B are combined with 'patchwork' (A left, B right).
#'
#' @param data A data frame.
#' @param x,y Predictor and outcome columns (numeric; bare or quoted).
#' @param w Moderator column: numeric, or a factor / character with at least
#'   two levels.
#' @param covariates Optional character vector of covariate columns.
#' @param w.values Values of a numeric `w` at which to draw lines (default
#'   mean - 1 SD, mean, mean + 1 SD).
#' @param jn Add panel B with the Johnson-Neyman interval (numeric `w` only).
#' @param conf.level Confidence level (default 0.95).
#' @param labels Named character vector of display names (names = columns).
#' @param title Plot title.
#' @param points Show the raw observations in panel A.
#' @param ci Print the confidence intervals of the interaction and the simple
#'   slopes (default `TRUE`). Bands are drawn either way (the caption names
#'   their level); the intervals stay in the `bettergg_stats` attribute.
#' @return A `ggplot` (panel A) or, with panel B, a `patchwork` object, with
#'   attributes `bettergg_stats` (a data frame: the interaction term, every
#'   simple slope and the Johnson-Neyman boundaries, with `term`, `w`, `est`,
#'   `se`, `df`, `statistic`, `ci.low`, `ci.high`, `p`, `standardized`,
#'   `method`, `conf.level`, `n`), `bettergg_model` (the `lm` fit),
#'   `bettergg_predictions` (the lines and bands of panel A) and
#'   `bettergg_conditional` (the slope band of panel B, or `NULL`).
#' @examples
#' set.seed(1)
#' d <- data.frame(x = rnorm(150), w = rnorm(150))
#' d$y <- 0.3 * d$x + 0.2 * d$w + 0.25 * d$x * d$w + rnorm(150)
#' ggmoderation(d, x, w, y)
#' @export
ggmoderation <- function(data, x, w, y, covariates = NULL, w.values = NULL, jn = TRUE,
                         conf.level = 0.95, labels = NULL, title = NULL, points = TRUE, ci = TRUE) {
  x <- .column_name(rlang::enquo(x))
  w <- .column_name(rlang::enquo(w))
  y <- .column_name(rlang::enquo(y))
  .check_conf(conf.level)
  .med_check_flag(jn, "jn")
  .med_check_flag(points, "points")
  .med_check_flag(ci, "ci")
  if (!is.null(covariates) && (!is.character(covariates) || anyNA(covariates))) {
    stop("BetterGG: 'covariates' must be column names as text.", call. = FALSE)
  }
  if (!is.data.frame(data)) stop("BetterGG: 'data' must be a data frame.", call. = FALSE)
  cols <- c(x, w, y, covariates)
  miss <- setdiff(cols, names(data))
  if (length(miss)) stop("BetterGG: column(s) not found: ", paste(miss, collapse = ", "), call. = FALSE)
  if (anyDuplicated(cols)) stop("BetterGG: a column is used twice.", call. = FALSE)
  d <- as.data.frame(data)[cols]
  d <- d[stats::complete.cases(d), , drop = FALSE]
  for (v in c(x, y)) {
    if (!is.numeric(d[[v]])) stop("BetterGG: column '", v, "' must be numeric.", call. = FALSE)
  }
  w_num <- is.numeric(d[[w]])
  if (!w_num) {
    if (!is.factor(d[[w]]) && !is.character(d[[w]]) && !is.logical(d[[w]])) {
      stop("BetterGG: the moderator '", w, "' must be numeric or a factor.", call. = FALSE)
    }
    d[[w]] <- droplevels(as.factor(d[[w]]))
    if (nlevels(d[[w]]) < 2L) stop("BetterGG: factor '", w, "' needs at least two observed levels.", call. = FALSE)
    if (!is.null(w.values)) stop("BetterGG: 'w.values' is for a numeric moderator.", call. = FALSE)
  }
  n_par <- 4L + length(covariates) + if (w_num) 0L else 2L * (nlevels(d[[w]]) - 2L)
  if (nrow(d) < n_par + 5L) {
    stop("BetterGG: only ", nrow(d), " complete rows; at least ", n_par + 5L, " are needed.", call. = FALSE)
  }
  for (v in c(x, y, if (w_num) w)) {
    if (stats::var(d[[v]]) == 0) stop("BetterGG: column '", v, "' has no variance.", call. = FALSE)
  }
  lab <- function(v) if (!is.null(labels) && v %in% names(labels)) labels[[v]] else v

  safe <- .med_safe_names(cols)
  names(d) <- unname(safe[cols])
  sx <- safe[[x]]
  sw <- safe[[w]]
  sy <- safe[[y]]
  rhs <- paste(c(paste(sx, "*", sw), unname(safe[covariates])), collapse = " + ")
  fit <- stats::lm(stats::as.formula(paste(sy, "~", rhs)), data = d)
  if (anyNA(stats::coef(fit))) stop("BetterGG: the model cannot be estimated (collinear terms).", call. = FALSE)
  n <- nrow(d)
  df_res <- stats::df.residual(fit)
  lvl <- .med_level(conf.level)

  # values of w: mean -/+ 1 SD (or w.values), or the factor levels
  if (w_num) {
    if (is.null(w.values)) {
      mu <- mean(d[[sw]])
      s <- stats::sd(d[[sw]])
      w.values <- c(mu - s, mu, mu + s)
      w_names <- paste0(c("\u22121 SD", "Mean", "+1 SD"), " (", .apa_decimals(w.values), ")")
    } else {
      if (!is.numeric(w.values) || !length(w.values) || length(w.values) > 6L || any(!is.finite(w.values))) {
        stop("BetterGG: 'w.values' must be 1 to 6 finite numbers.", call. = FALSE)
      }
      if (anyDuplicated(w.values)) stop("BetterGG: 'w.values' has a repeated value.", call. = FALSE)
      w_names <- paste0(lab(w), " = ", .apa_decimals(w.values))
    }
    at_w <- stats::setNames(list(w.values), sw)
  } else {
    w_names <- levels(d[[sw]])
    at_w <- list()
  }

  # simple slopes (emmeans), the numbers printed and the lines' slopes
  tr <- emmeans::emtrends(fit, specs = sw, var = sx, at = at_w)
  tr <- as.data.frame(summary(tr, infer = c(TRUE, TRUE), level = conf.level))
  slope_col <- paste0(sx, ".trend")
  # rows matched to the w values by value (never by position)
  tr <- tr[if (w_num) match(w.values, tr[[sw]]) else match(w_names, as.character(tr[[sw]])), , drop = FALSE]
  if (anyNA(tr[[slope_col]])) stop("BetterGG: internal error matching simple slopes to w values.", call. = FALSE)
  slopes <- data.frame(term = paste0("simple slope: ", w_names), w = if (w_num) w.values else NA_real_,
    est = tr[[slope_col]], se = tr$SE, df = tr$df, statistic = tr$t.ratio, ci.low = tr$lower.CL,
    ci.high = tr$upper.CL, p = tr$p.value, method = "emmeans::emtrends", stringsAsFactors = FALSE)

  # the interaction test
  inter_terms <- grep(":", names(stats::coef(fit)), fixed = TRUE, value = TRUE)
  sm <- summary(fit)$coefficients
  cis <- stats::confint(fit, level = conf.level)
  if (length(inter_terms) == 1L) {
    it <- inter_terms
    inter <- data.frame(term = paste0(x, " \u00d7 ", w), w = NA_real_, est = sm[it, 1], se = sm[it, 2],
      df = df_res, statistic = sm[it, 3], ci.low = cis[it, 1], ci.high = cis[it, 2], p = sm[it, 4],
      method = "lm (t test)", stringsAsFactors = FALSE)
    sub <- .mod_inter_label(inter, x, w, lab, ci, lvl)
  } else {
    reduced <- stats::update(fit, stats::as.formula(paste(". ~ . -", paste0(sx, ":", sw))))
    av <- stats::anova(reduced, fit)
    inter <- data.frame(term = paste0(x, " \u00d7 ", w), w = NA_real_, est = NA_real_, se = NA_real_,
      df = av$Df[2], statistic = av$F[2], ci.low = NA_real_, ci.high = NA_real_, p = av$`Pr(>F)`[2],
      method = paste0("anova F test (df2 = ", av$Res.Df[2], ")"), stringsAsFactors = FALSE)
    pf <- apa_p_value(inter$p)[[1]]
    sub <- paste0(.pm(paste0(lab(x), " \u00d7 ", lab(w), ": ")), "*italic(F)*", .pm(paste0("(", av$Df[2], ", ",
      av$Res.Df[2], ") = ", .apa_decimals(av$F[2]), ", ")), "*italic(p)~", .pm(paste(if (pf$op == "==") "=" else
      pf$op, pf$value)))
    sub <- parse(text = sub)[[1]]
  }

  # panel A: predicted lines with confidence bands (emmeans)
  xr <- range(d[[sx]])
  grid <- seq(xr[1], xr[2], length.out = 60)
  at_a <- c(stats::setNames(list(grid), sx), at_w)
  em <- emmeans::emmeans(fit, specs = c(sx, sw), at = at_a)
  pred <- as.data.frame(summary(em, level = conf.level))
  pred <- data.frame(x = pred[[sx]], w = if (w_num) pred[[sw]] else as.character(pred[[sw]]),
    group = if (w_num) w_names[match(pred[[sw]], w.values)] else as.character(pred[[sw]]),
    est = pred$emmean, ci.low = pred$lower.CL, ci.high = pred$upper.CL, stringsAsFactors = FALSE)
  pred$group <- factor(pred$group, levels = w_names)
  pal <- getOption("BetterGG.palette", "nejm") %||% "nejm"
  k <- length(w_names)
  colours <- stats::setNames(bgg_palette(pal, k, "colour"), w_names)
  fills <- stats::setNames(bgg_palette(pal, k, "fill"), w_names)
  ltys <- stats::setNames(c("solid", "42", "12", "4212", "22", "1343")[seq_len(k)], w_names)

  slope_text <- vapply(seq_len(nrow(slopes)), function(i) {
    r <- slopes[i, ]
    pf <- apa_p_value(r$p)[[1]]
    paste0(w_names[i], ": b = ", .apa_decimals(r$est),
      if (ci) paste0(" ", .med_ci_text(r$ci.low, r$ci.high, 2)) else "",
      ", p ", if (pf$op == "==") "=" else pf$op, " ", pf$value)
  }, character(1))
  cap_a <- paste(c(.mod_wrap(paste0("Simple slopes of ", lab(x), if (ci) paste0(", b [", lvl, " CI]"), ":"), 46),
    slope_text, .mod_wrap(paste0("Bands: ", lvl, " CIs (emmeans)", if (length(covariates))
      "; covariates at their mean", "; n = ", n, "."), 46)), collapse = "\n")

  pa <- ggplot2::ggplot(pred, ggplot2::aes(x = .data$x, y = .data$est))
  if (points) {
    pts <- data.frame(x = d[[sx]], y = d[[sy]])
    if (!w_num) pts$group <- factor(as.character(d[[sw]]), levels = w_names)
    pa <- pa + if (w_num) {
      ggplot2::geom_point(data = pts, ggplot2::aes(x = .data$x, y = .data$y), inherit.aes = FALSE,
        colour = "grey55", alpha = 0.35, size = 1.1, stroke = 0)
    } else {
      ggplot2::geom_point(data = pts, ggplot2::aes(x = .data$x, y = .data$y, colour = .data$group),
        inherit.aes = FALSE, alpha = 0.35, size = 1.1, stroke = 0, show.legend = FALSE)
    }
  }
  pa <- pa +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$ci.low, ymax = .data$ci.high, fill = .data$group),
      alpha = 0.25, colour = NA) +
    ggplot2::geom_line(ggplot2::aes(colour = .data$group, linetype = .data$group), linewidth = 0.8) +
    ggplot2::scale_colour_manual(values = colours, name = lab(w)) +
    ggplot2::scale_fill_manual(values = fills, name = lab(w)) +
    ggplot2::scale_linetype_manual(values = ltys, name = lab(w)) +
    ggplot2::labs(x = lab(x), y = lab(y), subtitle = sub, caption = cap_a) +
    theme_apa() +
    ggplot2::theme(legend.position = "bottom", legend.direction = if (k > 3L) "vertical" else "horizontal",
      plot.caption = ggplot2::element_text(hjust = 0, size = ggplot2::rel(0.7)),
      plot.subtitle = ggplot2::element_text(size = ggplot2::rel(0.85), hjust = 0.5),
      legend.text = ggplot2::element_text(size = ggplot2::rel(0.8)),
      legend.title = ggplot2::element_text(size = ggplot2::rel(0.85)),
      legend.key.width = grid::unit(1.6, "lines"))

  stats <- rbind(inter, slopes)
  cond <- NULL
  plot <- pa
  if (jn && w_num) {
    jnres <- .mod_jn(fit, sx, sw, conf.level, range(d[[sw]]))
    wgrid <- sort(unique(c(seq(min(d[[sw]]), max(d[[sw]]), length.out = 101))))
    ct <- emmeans::emtrends(fit, specs = sw, var = sx, at = stats::setNames(list(wgrid), sw))
    ct <- as.data.frame(summary(ct, infer = c(TRUE, TRUE), level = conf.level))
    cond <- data.frame(w = ct[[sw]], est = ct[[slope_col]], se = ct$SE, ci.low = ct$lower.CL,
      ci.high = ct$upper.CL, p = ct$p.value)
    if (length(jnres$bounds)) {
      stats <- rbind(stats, data.frame(term = paste0("Johnson-Neyman boundary ", seq_along(jnres$bounds)),
        w = jnres$bounds, est = jnres$bounds, se = NA_real_, df = df_res, statistic = NA_real_,
        ci.low = NA_real_, ci.high = NA_real_, p = 1 - conf.level, method = "Johnson-Neyman (closed form)",
        stringsAsFactors = FALSE))
    }
    pb <- .mod_panel_b(cond, jnres, lab(x), lab(w), lvl)
    plot <- patchwork::wrap_plots(pa, pb, nrow = 1) +
      patchwork::plot_layout(guides = "collect") +
      patchwork::plot_annotation(title = title, theme = theme_apa()) &
      ggplot2::theme(legend.position = "bottom")
    attr(plot, "bettergg_jn") <- jnres
  } else if (!is.null(title)) {
    plot <- plot + ggplot2::labs(title = title)
  }
  if (!identical(bgg_font(), "")) plot <- .set_family(plot, bgg_font())
  stats$standardized <- FALSE
  stats$conf.level <- conf.level
  stats$n <- n
  stats <- stats[c("term", "w", "est", "se", "df", "statistic", "ci.low", "ci.high", "p", "standardized",
    "method", "conf.level", "n")]
  rownames(stats) <- NULL
  attr(plot, "bettergg_stats") <- stats
  attr(plot, "bettergg_model") <- fit
  attr(plot, "bettergg_predictions") <- pred
  attr(plot, "bettergg_conditional") <- cond
  plot
}

.mod_wrap <- function(s, width = 34) paste(strwrap(s, width = width), collapse = "\n")

# The interaction test as a two-line plotmath subtitle.
.mod_inter_label <- function(r, x, w, lab, ci, lvl) {
  pf <- apa_p_value(r$p)[[1]]
  # the heading shortens with long names, so it stays within panel A
  head <- paste0(lab(x), " \u00d7 ", lab(w), " interaction")
  if (nchar(head) > 30L) head <- paste0(lab(x), " \u00d7 ", lab(w))
  if (nchar(head) > 30L) head <- "Interaction"
  l1 <- .pm(head)
  l2 <- paste0("italic(b)~", .pm(paste0("= ", .apa_decimals(r$est),
    if (ci) paste0(", ", lvl, " CI ", .med_ci_text(r$ci.low, r$ci.high, 2)))))
  l3 <- paste0("italic(t)*", .pm(paste0("(", r$df, ") = ", .apa_decimals(r$statistic), ", ")), "*italic(p)~",
    .pm(paste(if (pf$op == "==") "=" else pf$op, pf$value)))
  parse(text = paste0("atop(textstyle(", l1, "), atop(textstyle(", l2, "), textstyle(", l3, ")))"))[[1]]
}

# Johnson-Neyman boundaries: the roots of
# (b1 + b3 w)^2 - t^2 (V11 + 2 w V13 + w^2 V33) = 0,
# from the lm coefficients and their covariance matrix, with the critical t of
# the residual degrees of freedom. `significant` describes each region.
.mod_jn <- function(fit, sx, sw, conf.level, wrange) {
  b <- stats::coef(fit)
  V <- stats::vcov(fit)
  it <- paste0(sx, ":", sw)
  if (!it %in% names(b)) it <- paste0(sw, ":", sx)
  b1 <- b[[sx]]
  b3 <- b[[it]]
  tcrit <- stats::qt(1 - (1 - conf.level) / 2, stats::df.residual(fit))
  qa <- b3^2 - tcrit^2 * V[it, it]
  qb <- 2 * (b1 * b3 - tcrit^2 * V[sx, it])
  qc <- b1^2 - tcrit^2 * V[sx, sx]
  disc <- qb^2 - 4 * qa * qc
  # qa == 0 (the interaction exactly at the critical value): the boundary equation is
  # linear, qb * w + qc = 0, with one root
  roots <- if (qa == 0) {
    if (qb == 0) numeric() else -qc / qb
  } else if (disc < 0) numeric() else {
    # without subtracting nearly equal numbers: -qb + sqrt(disc) loses the root near 0
    # when the interaction is close to the critical value (qa close to 0)
    half <- -(qb + (if (qb < 0) -1 else 1) * sqrt(disc)) / 2
    if (half == 0) c(0, 0) else sort(c(half / qa, qc / half))
  }
  sig_at <- function(v) (b1 + b3 * v)^2 - tcrit^2 * (V[sx, sx] + 2 * v * V[sx, it] + v^2 * V[it, it]) > 0
  inside <- roots[roots > wrange[1] & roots < wrange[2]]
  cuts <- c(wrange[1], inside, wrange[2])
  regions <- data.frame(from = cuts[-length(cuts)], to = cuts[-1])
  regions$significant <- vapply((regions$from + regions$to) / 2, sig_at, logical(1))
  list(roots = roots, bounds = inside, regions = regions, tcrit = tcrit, conf.level = conf.level,
    range = wrange)
}

.mod_panel_b <- function(cond, jnres, xlab, wlab, lvl) {
  reg <- jnres$regions
  sig_reg <- reg[reg$significant, , drop = FALSE]
  yr <- range(c(cond$ci.low, cond$ci.high, 0))
  b <- jnres$bounds
  bound_txt <- paste(.apa_decimals(b), collapse = " and ")
  describe <- function(r) {
    if (r$from == jnres$range[1] && r$to == jnres$range[2]) return("across the whole observed range")
    if (r$from == jnres$range[1]) return(paste0("when ", wlab, " < ", .apa_decimals(r$to)))
    if (r$to == jnres$range[2]) return(paste0("when ", wlab, " > ", .apa_decimals(r$from)))
    paste0("when ", .apa_decimals(r$from), " < ", wlab, " < ", .apa_decimals(r$to))
  }
  sig_txt <- if (nrow(sig_reg)) paste(vapply(seq_len(nrow(sig_reg)), function(i) describe(sig_reg[i, ]),
    character(1)), collapse = " and ") else "nowhere in the observed range"
  cap <- paste(c(
    .mod_wrap(paste0("Johnson-Neyman: ", if (length(b)) {
      paste0("boundar", if (length(b) > 1L) "ies at " else "y at ", wlab, " = ", bound_txt, ".")
    } else {
      paste0("no boundary within the observed range of ", wlab, " (", .apa_decimals(jnres$range[1]), " to ",
        .apa_decimals(jnres$range[2]), ").")
    })),
    .mod_wrap(paste0("The slope's ", lvl, " CI excludes 0 ", sig_txt, ".")),
    if (nrow(sig_reg)) "Shaded: region of significance.",
    .mod_wrap(paste0("Band: ", lvl, " CI (emmeans)."))), collapse = "\n")
  p <- ggplot2::ggplot(cond, ggplot2::aes(x = .data$w, y = .data$est))
  if (nrow(sig_reg)) {
    p <- p + ggplot2::geom_rect(data = sig_reg, ggplot2::aes(xmin = .data$from, xmax = .data$to),
      ymin = -Inf, ymax = Inf, inherit.aes = FALSE, fill = "grey92", colour = NA)
  }
  p <- p +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.4, colour = "grey30") +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$ci.low, ymax = .data$ci.high), fill = "grey60", alpha = 0.35) +
    ggplot2::geom_line(linewidth = 0.8)
  if (length(b)) {
    p <- p + ggplot2::geom_vline(xintercept = b, linetype = "dashed", linewidth = 0.4) +
      ggplot2::geom_label(data = data.frame(x = b, y = yr[2] + 0.06 * diff(yr), label = .apa_decimals(b)),
        ggplot2::aes(x = .data$x, y = .data$y, label = .data$label), inherit.aes = FALSE, size = 3, hjust = -0.08,
        border.colour = NA, fill = "white", label.padding = grid::unit(0.1, "lines"))
  }
  p + ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.04, 0.12))) +
    ggplot2::labs(x = wlab, y = paste0("Slope of ", xlab), caption = cap,
      subtitle = "Johnson-Neyman interval") +
    theme_apa() +
    ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0, size = ggplot2::rel(0.7)),
      plot.subtitle = ggplot2::element_text(size = ggplot2::rel(0.85), hjust = 0.5))
}

#' Conditional indirect effects (moderated mediation)
#'
#' Fits a first-stage, second-stage or two-stage moderated mediation model
#' with 'lavaan' and plots the conditional indirect effect of `x` on `y`
#' through `m` at chosen values of the moderator `w`, with bootstrap
#' confidence intervals.
#'
#' * `path = "a"` (PROCESS model 7): `w` moderates x -> m.
#'   `m ~ a1*x + a2*w + a3*x:w`, `y ~ cp*x + b1*m`; conditional indirect
#'   effect (a1 + a3 w) b1; index of moderated mediation a3 b1.
#' * `path = "b"` (model 14): `w` moderates m -> y.
#'   `m ~ a1*x`, `y ~ cp*x + b1*m + b2*w + b3*m:w`; effect a1 (b1 + b3 w);
#'   index a1 b3.
#' * `path = "both"` (model 58): both. Effect (a1 + a3 w)(b1 + b3 w). The
#'   effect is quadratic in w, so there is no single index of moderated
#'   mediation; only the conditional effects are reported (the subtitle says
#'   so).
#'
#' Product terms are made from the data as they are (nothing is centred;
#' centre `x`, `m` or `w` yourself first if you want centred products - the
#' conditional indirect effects do not change, the lower-order paths do).
#' `covariates` predict `m` and `y`. Complete cases on the used columns.
#' Each conditional indirect effect and the index are defined parameters of
#' the 'lavaan' model, so their estimates, standard errors and bootstrap
#' intervals are 'lavaan''s own ([lavaan::parameterEstimates()]). The grey
#' band across the observed range of `w` is made the same way: 41 more
#' defined parameters on an even grid of `w`, so band and points come from the
#' same bootstrap draws and the same interval method. Random numbers as in
#' [ggmediation()] (`seed = NULL` uses the session stream; `seed = k` runs in
#' `withr::with_seed(k)`).
#'
#' @inheritParams ggmediation
#' @param x,m,y Predictor, mediator and outcome columns (numeric).
#' @param w Moderator column (numeric; code a two-level moderator 0/1).
#' @param path Which path `w` moderates: `"a"`, `"b"` or `"both"`.
#' @param w.values Values of `w` (default mean - 1 SD, mean, mean + 1 SD).
#' @param ci Print the confidence intervals (default `TRUE`); error bars
#'   and the band are drawn either way.
#' @return A `ggplot` with attributes `bettergg_stats` (every drawn estimate:
#'   the conditional indirect effects, the index when there is one, the
#'   paths, and the band rows `grid01`..`grid41`; columns `path`, `w`, `est`,
#'   `se`, `ci.low`, `ci.high`, `p`, `standardized`, `method`, `conf.level`,
#'   `n`) and `bettergg_model` (the `lavaan` fit).
#' @examples
#' \donttest{
#' set.seed(1)
#' d <- data.frame(x = rnorm(150), w = rnorm(150))
#' d$m <- 0.4 * d$x + 0.3 * d$x * d$w + rnorm(150)
#' d$y <- 0.5 * d$m + rnorm(150)
#' ggcondindirect(d, x, m, y, w, path = "a", boot = 500, seed = 1)
#' }
#' @export
ggcondindirect <- function(data, x, m, y, w, path = c("a", "b", "both"), covariates = NULL,
                           w.values = NULL, boot = 5000, ci.type = c("perc", "bca.simple"),
                           conf.level = 0.95, seed = NULL, labels = NULL, title = NULL, ci = TRUE) {
  x <- .column_name(rlang::enquo(x))
  m <- .column_name(rlang::enquo(m))
  y <- .column_name(rlang::enquo(y))
  w <- .column_name(rlang::enquo(w))
  path <- match.arg(path)
  ci.type <- match.arg(ci.type)
  .check_conf(conf.level)
  .med_check_flag(ci, "ci")
  .med_check_boot(boot)
  .med_require_lavaan()
  if (!is.null(covariates) && (!is.character(covariates) || anyNA(covariates))) {
    stop("BetterGG: 'covariates' must be column names as text.", call. = FALSE)
  }
  cols <- c(x, m, y, w, covariates)
  d <- .med_data(data, cols, min_n = max(15L, length(cols) + 8L))
  safe <- .med_safe_names(c(cols, "XW", "MW"))
  names(d) <- unname(safe[cols])
  sx <- safe[[x]]
  sm <- safe[[m]]
  sy <- safe[[y]]
  sw <- safe[[w]]
  # product columns get names no model column has, so a covariate is never overwritten
  fresh <- function(base, taken) {
    nm <- paste0(base, "_bgg")
    while (nm %in% taken) nm <- paste0(nm, "_")
    nm
  }
  sxw <- fresh(safe[["XW"]], names(d))
  smw <- fresh(safe[["MW"]], c(names(d), sxw))
  d[[sxw]] <- d[[sx]] * d[[sw]]
  d[[smw]] <- d[[sm]] * d[[sw]]
  covs <- unname(safe[covariates])

  if (is.null(w.values)) {
    mu <- mean(d[[sw]])
    s <- stats::sd(d[[sw]])
    w.values <- c(mu - s, mu, mu + s)
    w_names <- c("\u22121 SD", "Mean", "+1 SD")
  } else {
    if (!is.numeric(w.values) || !length(w.values) || length(w.values) > 6L || any(!is.finite(w.values))) {
      stop("BetterGG: 'w.values' must be 1 to 6 finite numbers.", call. = FALSE)
    }
    if (anyDuplicated(w.values)) stop("BetterGG: 'w.values' has a repeated value.", call. = FALSE)
    w_names <- rep("", length(w.values))
  }
  wgrid <- seq(min(d[[sw]]), max(d[[sw]]), length.out = 41)
  num <- function(v) sprintf("%.17g", v)
  first <- path %in% c("a", "both")
  second <- path %in% c("b", "both")
  m_rhs <- c(paste0("a1*", sx), if (first) c(paste0("a2*", sw), paste0("a3*", sxw)), covs)
  y_rhs <- c(paste0("cp*", sx), paste0("b1*", sm), if (second) c(paste0("b2*", sw), paste0("b3*", smw)), covs)
  effect <- function(v) {
    a <- if (first) paste0("(a1 + a3*", num(v), ")") else "a1"
    bb <- if (second) paste0("(b1 + b3*", num(v), ")") else "b1"
    paste0(a, "*", bb)
  }
  cond_lab <- paste0("cond", seq_along(w.values))
  grid_lab <- sprintf("grid%02d", seq_along(wgrid))
  syntax <- c(paste(sm, "~", paste(m_rhs, collapse = " + ")), paste(sy, "~", paste(y_rhs, collapse = " + ")),
    paste(cond_lab, ":=", vapply(w.values, effect, character(1))),
    paste(grid_lab, ":=", vapply(wgrid, effect, character(1))),
    if (path == "a") "index := a3*b1", if (path == "b") "index := a1*b3")
  syntax <- paste(syntax, collapse = "\n")
  fit <- .med_with_seed(seed, if (boot > 0) {
    lavaan::sem(syntax, data = d, se = "bootstrap", bootstrap = boot)
  } else {
    lavaan::sem(syntax, data = d)
  })
  pe <- lavaan::parameterEstimates(fit, level = conf.level, boot_ci_type = ci.type)
  pe <- pe[nzchar(pe$label), , drop = FALSE]
  method <- if (boot > 0) {
    paste0("bootstrap ", if (ci.type == "perc") "percentile" else "bias-corrected", " (", boot, " resamples)")
  } else {
    "delta method (normal theory)"
  }
  wv <- c(stats::setNames(w.values, cond_lab), stats::setNames(wgrid, grid_lab))
  stats <- data.frame(path = pe$label, w = unname(wv[pe$label]), est = pe$est, se = pe$se,
    ci.low = pe$ci.lower, ci.high = pe$ci.upper, p = pe$pvalue, standardized = FALSE, method = method,
    conf.level = conf.level, n = nrow(d), stringsAsFactors = FALSE)
  ord <- c(cond_lab, "index", "a1", "a2", "a3", "b1", "b2", "b3", "cp", grid_lab)
  stats <- stats[order(match(stats$path, ord)), , drop = FALSE]
  rownames(stats) <- NULL

  lab <- function(v) if (!is.null(labels) && v %in% names(labels)) labels[[v]] else v
  lvl <- .med_level(conf.level)
  pts <- stats[stats$path %in% cond_lab, , drop = FALSE]
  pts$name <- ifelse(nzchar(w_names), paste0(w_names, "\n"), "")
  pts$label <- paste0(.apa_decimals(pts$est), if (ci) paste0("\n", .med_ci_text(pts$ci.low, pts$ci.high, 2)) else "")
  band <- stats[stats$path %in% grid_lab, , drop = FALSE]
  idx <- stats[stats$path == "index", , drop = FALSE]
  sub <- if (nrow(idx)) {
    paste0("Index of moderated mediation (", if (path == "a") "a3\u00d7b1" else "a1\u00d7b3", ") = ",
      .apa_decimals(idx$est), if (ci) paste0(", ", lvl, " CI ", .med_ci_text(idx$ci.low, idx$ci.high, 2)) else "")
  } else {
    "Both paths moderated (model 58): no single index of moderated mediation;\nconditional indirect effects shown"
  }
  model_no <- c(a = "7", b = "14", both = "58")[[path]]
  ci_how <- if (boot > 0) {
    paste0("bootstrap ", if (ci.type == "perc") "percentile" else "bias-corrected", ", ",
      formatC(boot, format = "d", big.mark = ","), " resamples", if (!is.null(seed)) paste0(" (seed ", seed, ")"))
  } else {
    "delta method (no bootstrap)"
  }
  cap <- paste(strwrap(paste0("Conditional indirect effect of ", lab(x), " on ", lab(y), " through ", lab(m),
    " (PROCESS model ", model_no, "; unstandardized); points and error bars at ",
    if (all(nzchar(w_names))) paste0(lab(w), " = mean \u2212 1 SD, mean, mean + 1 SD") else
      paste0("the chosen values of ", lab(w)),
    "; band: pointwise ", lvl, " CIs across the observed range; ", lvl, " CIs: ", ci_how,
    "; n = ", nrow(d), if (length(covariates)) paste0("; covariates: ", paste(covariates, collapse = ", ")), "."),
    width = 80), collapse = "\n")
  yr <- range(c(band$ci.low, band$ci.high, pts$ci.low, pts$ci.high, 0))
  pts$ly <- pts$ci.high + 0.04 * diff(yr)
  plot <- ggplot2::ggplot(band, ggplot2::aes(x = .data$w, y = .data$est)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$ci.low, ymax = .data$ci.high), fill = "grey85") +
    ggplot2::geom_line(colour = "grey40", linewidth = 0.5) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.4) +
    ggplot2::geom_errorbar(data = pts, ggplot2::aes(ymin = .data$ci.low, ymax = .data$ci.high),
      width = 0.025 * diff(range(wgrid)), linewidth = 0.6) +
    ggplot2::geom_point(data = pts, size = 2.6) +
    ggplot2::geom_label(data = pts, ggplot2::aes(y = .data$ly, label = paste0(.data$name, .data$label)),
      vjust = 0, size = 3, fill = "white", border.colour = NA, lineheight = 0.95,
      label.padding = grid::unit(0.1, "lines")) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.3))) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = lab(w), y = paste0("Indirect effect of ", lab(x), "\non ", lab(y), " via ", lab(m)),
      title = title, subtitle = sub, caption = cap) +
    theme_apa() +
    ggplot2::theme(plot.subtitle = ggplot2::element_text(size = ggplot2::rel(0.85), hjust = 0.5),
      plot.caption = ggplot2::element_text(size = ggplot2::rel(0.72), hjust = 0.5))
  if (!identical(bgg_font(), "")) plot <- .set_family(plot, bgg_font())
  attr(plot, "bettergg_stats") <- stats
  attr(plot, "bettergg_model") <- fit
  plot
}
