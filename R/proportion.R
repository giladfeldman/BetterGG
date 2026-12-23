#' Proportion of 1s with a Wilson confidence interval
#'
#' For a 0/1 (or FALSE/TRUE, or two-category) variable: the proportion of 1s
#' with its Wilson score confidence interval, one estimate per level of
#' `group` (and of `colour`, for a factorial design). The caption names the
#' interval. Use it instead of a histogram, which shows a 0/1 variable as two
#' spikes, and instead of a stacked bar chart when the design has two factors.
#'
#' `style = "bar"` draws bars with error bars; `style = "point"` (the default
#' with a `colour` factor) draws a point and its interval, the levels of
#' `colour` side by side in each group, with `lines = TRUE` joining the levels
#' of `colour` across groups (an interaction plot of percentages).
#'
#' The Wilson score interval for `k` ones out of `n` (with
#' `z = qnorm(1 - (1 - conf.level) / 2)`) is centred at
#' `(p + z^2 / (2n)) / (1 + z^2 / n)` with half-width
#' `z / (1 + z^2 / n) * sqrt(p (1 - p) / n + z^2 / (4 n^2))`, `p = k / n`;
#' it is the interval of [stats::prop.test()] without continuity correction.
#' Weights count as frequency weights: `k` and `n` are sums of weights (as
#' when each row is repeated by its weight).
#'
#' With `stats = TRUE` the subtitle gives one omnibus test: the
#' chi-squared test of the outcome by condition (every combination of `group`
#' and `colour` is one condition), with Cramer's V and its confidence interval,
#' from `statsExpressions::contingency_table()`, the function [ggbarstats()]
#' uses; there are no tests per condition.
#'
#' The figure is drawn by running the code [recipe_proportion()] writes, so
#' the function and the recipe always draw the same figure.
#'
#' @param data A data frame.
#' @param x The outcome column (bare or quoted): 0/1 or FALSE/TRUE, or any
#'   two-category column with `success` naming the category counted. Any other
#'   value is an error.
#' @param group Optional grouping column (bare or quoted): one estimate per level,
#'   on the x axis.
#' @param colour Optional second grouping column (bare or quoted): its levels sit
#'   side by side in each group, in different colours (filled points, as the means of [ggfactorialrain()]).
#' @param success The value of `x` counted as a 1 (for example `"Yes"`); `NULL`
#'   (default) when `x` is 0/1 or FALSE/TRUE.
#' @param style `"bar"` or `"point"`; default `"point"` with a `colour`
#'   factor, else `"bar"`.
#' @param lines With `style = "point"` and a `colour` factor, join each
#'   level of `colour` across the groups (default `FALSE`).
#' @param stats Print the omnibus chi-squared test and Cramer's V in the
#'   subtitle (default `FALSE`).
#' @param es.ci Show the confidence interval of Cramer's V (default `TRUE`).
#' @param es.conf.level Level of Cramer's V's two-sided interval (default
#'   `0.90`: the chi-squared test is one-sided, so the 90% interval excludes 0
#'   exactly when p < .05; Lakens, 2014).
#' @param weights Optional column of frequency weights. An error if a weight
#'   is negative, or if a group's weights sum to 0 (no weighted cases). No
#'   statistics with weights.
#' @param conf.level Confidence level of the Wilson intervals (default 0.95).
#' @param xlab,ylab,title Axis titles and plot title; `ylab` defaults to
#'   `paste0("% with ", x, " = 1")` (`paste0("% ", success)` with `success`).
#' @param legend.title Title of the `colour` legend (default: its name).
#' @param wrap_width Wrap group labels at this many characters.
#' @return A `ggplot` object; [bettergg_stats()] returns the drawn statistics
#'   (`cells`: proportions with Wilson intervals; with `stats = TRUE`, `test`,
#'   the chi-squared test without an interval, and `es_interval`, the interval
#'   of Cramer's V, only when the subtitle prints it).
#' @examples
#' ggproportion(mtcars, am, group = cyl)
#' ggproportion(mtcars, am, group = cyl, colour = vs, lines = TRUE, stats = TRUE)
#' @export
ggproportion <- function(data, x, group = NULL, colour = NULL, success = NULL, style = NULL, lines = FALSE,
                         stats = FALSE, es.ci = TRUE, es.conf.level = 0.90, weights = NULL, conf.level = 0.95,
                         xlab = NULL, ylab = NULL, title = NULL, legend.title = NULL, wrap_width = 40) {
  x <- .column_name(rlang::enquo(x))
  group <- .column_name(rlang::enquo(group), optional = TRUE)
  colour <- .column_name(rlang::enquo(colour), optional = TRUE)
  weights <- .column_name(rlang::enquo(weights), optional = TRUE)
  .check_columns(data, c(x, group, colour, weights))
  code <- recipe_proportion("source_data", x, group = group, colour = colour, success = success,
    style = style, lines = lines, stats = stats, es.ci = es.ci, es.conf.level = es.conf.level, name = "bgg", weights = weights,
    conf.level = conf.level, xlab = xlab %||% group, ylab = ylab, title = title, legend.title = legend.title,
    wrap_width = wrap_width, setup = TRUE)
  env <- new.env(parent = globalenv()) # as when the recipe code runs in a session
  assign("source_data", as.data.frame(data), envir = env)
  eval(parse(text = code, keep.source = FALSE), envir = env)
  .with_stats(env$bgg_plot, .proportion_stats(env, isTRUE(stats) && isTRUE(es.ci), es.conf.level))
}

# The statistics a ggproportion() figure draws, unrounded: each cell's
# proportion with its Wilson interval and, with stats = TRUE, the omnibus test
# (statsExpressions' row, as in ggbarstats(), without its own interval columns:
# the figure prints a recomputed one or none) and the interval of Cramer's V
# (two-sided, es.conf.level), recomputed as the subtitle's figure_es_ci() does
# and returned only when the subtitle drawn prints exactly those bounds.
.proportion_stats <- function(env, es_ci, es.conf.level) {
  cells <- as.data.frame(env$bgg_summary)
  test <- if (is.data.frame(env$bgg_test)) as.data.frame(env$bgg_test) else NULL
  if (!is.null(test)) test <- test[, setdiff(names(test), c("expression", "conf.level", "conf.low", "conf.high",
    "conf.method", "conf.distribution")), drop = FALSE]
  out <- list(cells = cells, test = test)
  if (!is.null(test) && es_ci && "estimate" %in% names(test)) {
    es <- tolower(as.character(test$effectsize[1]))
    v <- tryCatch({
      tab <- table(env$bgg_test_data$outcome, env$bgg_test_data$condition)
      effectsize::cramers_v(tab, adjust = grepl("adj", es), ci = es.conf.level, alternative = "two.sided")
    }, error = function(e) NULL)
    dec <- env$figure_ci_decimals %||% .es_ci_env()$figure_ci_decimals
    # the interval term of the subtitle drawn: CI[level] ~ "[" lower, then upper "]"
    sub <- env$bgg_plot$labels$subtitle
    lab <- if (is.expression(sub)) sub[[1]] else sub
    ci <- .ci_position(lab)
    seg <- function(j) paste(deparse(lab[[j]]), collapse = "")
    printed <- function(x, j) grepl(paste0("\"", dec(x), "\""), seg(j), fixed = TRUE)
    if (!is.null(v) && !is.na(ci) && isTRUE(abs(v[[1]][1] - test$estimate[1]) < 1e-8 * max(1, abs(test$estimate[1]))) &&
      grepl(paste0("\"", format(100 * es.conf.level), "%\""), seg(ci), fixed = TRUE) &&
      printed(v$CI_low, ci) && printed(v$CI_high, ci + 1L)) {
      out$es_interval <- data.frame(effectsize = test$effectsize[1], estimate = v[[1]][1],
        conf.level = es.conf.level, conf.low = v$CI_low, conf.high = v$CI_high)
    }
  }
  out
}

#' Recipe: proportion of 1s with a Wilson confidence interval ([ggproportion()])
#'
#' Returns 'ggplot2' code that draws the [ggproportion()] figure.
#'
#' @inheritParams recipe_barstats
#' @inheritParams ggproportion
#' @param x Name of the outcome column.
#' @param group Optional name of a grouping column.
#' @param colour Optional name of a second grouping column.
#' @param weights Optional name of a column of frequency weights. The code
#'   stops if a weight is negative, or if a group's weights sum to 0.
#' @param xlab,ylab,title Axis titles and plot title; `ylab` defaults to
#'   `paste0("% with ", x, " = 1")`.
#' @return R code as one character string.
#' @examples
#' cat(recipe_proportion("mtcars", "am", group = "cyl"))
#' @export
recipe_proportion <- function(data, x, group = NULL, name = "plot", weights = NULL, conf.level = 0.95,
                              xlab = group, ylab = NULL, title = NULL, wrap_width = 40, es.ci = TRUE, es.conf.level = 0.90, setup = TRUE,
                              colour = NULL, success = NULL, style = NULL, lines = FALSE, stats = FALSE,
                              legend.title = colour) {
  .check_name1(data = data, x = x, group = group, weights = weights, colour = colour)
  .check_prefix(name)
  .check_conf(conf.level)
  .check_label_args(0, wrap_width)
  style <- match.arg(style %||% if (is.null(colour)) "bar" else "point", c("bar", "point"))
  if (!isTRUE(lines) && !isFALSE(lines)) stop("BetterGG: 'lines' must be TRUE or FALSE.", call. = FALSE)
  if (!isTRUE(stats) && !isFALSE(stats)) stop("BetterGG: 'stats' must be TRUE or FALSE.", call. = FALSE)
  if (isTRUE(stats) && !is.null(weights)) stop("BetterGG: statistics are not available with weights.", call. = FALSE)
  if (isTRUE(stats) && is.null(group) && is.null(colour)) stop("BetterGG: statistics need a 'group' or 'colour'.", call. = FALSE)
  if (!is.null(success) && (length(success) != 1L || is.na(success))) stop("BetterGG: 'success' must be one value.", call. = FALSE)
  if (!is.null(colour) && identical(colour, group)) stop("BetterGG: 'colour' must differ from 'group'.", call. = FALSE)
  cols <- c(x, group, colour, weights)
  # A group variable named like a summary column keeps the groups in `level` only.
  reserved <- c("level", "colour_level", "n", "proportion", "lower", "upper", "label")
  group_column <- if ((group %||% x) %in% reserved) "level" else group %||% x
  colour_column <- if (is.null(colour)) NULL else if (colour %in% c(reserved, group_column)) "colour_level" else colour
  pct <- .num(100 * conf.level)
  shape <- if (style == "bar") "Bars" else "Points"
  caption <- paste0(shape, ": proportion of ", if (is.null(success)) "1s" else paste0("\"", success, "\""),
    "; error bars: ", pct, "% Wilson score confidence intervals",
    if (is.null(weights)) "." else " (weights as frequencies).")
  v <- list(name = name, data = data, cols = .vec(cols), xs = .lit(x), gs = .lit(group_column), conf = .num(conf.level),
    ww = .num(wrap_width), wrap = .wrap_code(wrap_width))
  # names and values of the caller go in as values of the template, never as template text
  lit <- function(value) if (is.null(value)) "" else .lit(value)
  own <- list(success = lit(success), weights = lit(weights), group = lit(group), colour = lit(colour),
    colour_column = lit(colour_column))
  outcome <- if (is.null(success)) c(
    "# 1. Data: complete cases; {xs} must hold only 0 and 1 (FALSE/TRUE count as 0/1).",
    "{name}_data <- {data}[stats::complete.cases({data}[, {cols}, drop = FALSE]), {cols}, drop = FALSE]",
    "{name}_y <- if (is.numeric({name}_data[[{xs}]]) || is.logical({name}_data[[{xs}]])) as.numeric({name}_data[[{xs}]]) else NA",
    "if (!all({name}_y %in% c(0, 1))) stop(\"BetterGG: \", {xs}, \" must contain only 0 and 1 (or FALSE/TRUE); for categories, name the one counted with success =.\")") else c(
    "# 1. Data: complete cases; {xs} has two categories and {success} counts as 1.",
    "{name}_data <- {data}[stats::complete.cases({data}[, {cols}, drop = FALSE]), {cols}, drop = FALSE]",
    "{name}_success <- {success}",
    "{name}_values <- unique(as.character({name}_data[[{xs}]]))",
    "if (!{name}_success %in% {name}_values) stop(\"BetterGG: \", {xs}, \" has no value \\\"\", {name}_success, \"\\\".\")",
    "if (length({name}_values) > 2L) stop(\"BetterGG: \", {xs}, \" must have two categories, not \", length({name}_values), \".\")",
    "{name}_y <- as.numeric(as.character({name}_data[[{xs}]]) == {name}_success)")
  prep <- do.call(.fill, c(list(paste(c(outcome,
    if (is.null(weights)) "{name}_weight <- rep(1, nrow({name}_data))" else
      c("{name}_weight <- {name}_data[[{weights}]] # frequency weights",
        "if (any({name}_weight < 0)) stop(\"BetterGG: weights must not be negative.\")"),
    if (is.null(group)) "{name}_group <- factor(rep({xs}, nrow({name}_data)), levels = {xs})" else
      "{name}_group <- droplevels(as.factor({name}_data[[{group}]]))",
    if (is.null(colour)) "{name}_colour <- factor(rep(\"\", nrow({name}_data)))" else
      "{name}_colour <- droplevels(as.factor({name}_data[[{colour}]]))",
    "",
    "# 2. Proportion of 1s in each condition and its Wilson score interval",
    "# (the interval of prop.test() without continuity correction).",
    "{name}_z <- stats::qnorm(1 - (1 - {conf}) / 2)",
    "{name}_cells <- expand.grid(level = levels({name}_group), colour_level = levels({name}_colour), stringsAsFactors = FALSE)",
    "{name}_summary <- do.call(rbind, lapply(seq_len(nrow({name}_cells)), function(i) {",
    "  keep <- {name}_group == {name}_cells$level[i] & {name}_colour == {name}_cells$colour_level[i]",
    "  if (!any(keep)) return(NULL) # a combination with no cases is left out",
    "  n <- sum({name}_weight[keep])",
    "  if (n <= 0) stop(\"BetterGG: group \\\"\", {name}_cells$level[i], \"\\\" has no weighted cases.\")",
    "  p <- sum({name}_weight[keep] * {name}_y[keep]) / n",
    "  z <- {name}_z",
    "  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)",
    "  half <- z / (1 + z^2 / n) * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))",
    "  data.frame(level = {name}_cells$level[i], colour_level = {name}_cells$colour_level[i], n = n, proportion = p,",
    "    lower = max(0, centre - half), upper = min(1, centre + half))",
    "}))",
    "{name}_summary$level <- factor({name}_summary$level, levels = levels({name}_group))",
    "{name}_summary$colour_level <- factor({name}_summary$colour_level, levels = levels({name}_colour))",
    "# a share above 0 that rounds to 0% is shown as <1%, never as 0%",
    "{name}_summary$label <- ifelse({name}_summary$proportion > 0 & round(100 * {name}_summary$proportion) == 0, \"<1%\",",
    "  paste0(round(100 * {name}_summary$proportion), \"%\"))",
    "# The groups also sit in a column named after their variable, so code that renames",
    "# a variable's categories on a finished figure finds them.",
    "{name}_summary[[{gs}]] <- {name}_summary$level",
    if (!is.null(colour)) "{name}_summary[[{colour_column}]] <- {name}_summary$colour_level",
    "# Group labels (wrapped at {ww} characters), in group order",
    "{name}_wrap <- {wrap}",
    "{name}_sizes <- tapply({name}_summary$n, {name}_summary$level, sum)",
    "{name}_n_text <- prettyNum(ifelse({name}_sizes > 0 & round({name}_sizes, 2) == 0, signif({name}_sizes, 2), round({name}_sizes, 2)), big.mark = \",\")"),
    collapse = "\n")), v, own))
  stats_code <- if (isTRUE(stats)) .fill(paste(c(
    "# Statistics (statsExpressions, as ggbarstats()): one chi-squared test of the outcome by",
    "# condition (every combination of the groups), Cramer's V with its interval; APA p-values.",
    "{name}_test_data <- data.frame(outcome = factor({name}_y, levels = c(1, 0)),",
    "  # cells by their level codes, so two conditions whose names join alike stay apart",
    "  condition = droplevels(interaction(as.integer({name}_group), as.integer({name}_colour), sep = \"_\")))",
    "{name}_test <- statsExpressions::contingency_table({name}_test_data, x = outcome, y = condition,",
    "  type = \"parametric\", conf.level = {conf}, digits = 2L)",
    "{name}_subtitle <- figure_apa_p({name}_test$expression[[1]], {name}_test$p.value[[1]], {name}_test)"),
    collapse = "\n"), name = name, conf = v$conf) else NULL
  if (isTRUE(stats)) stats_code <- .code(stats_code, .es_ci_lines(name, es.ci, es.conf.level, caption = FALSE,
    table = paste0("table(", name, "_test_data$outcome, ", name, "_test_data$condition)")))
  dodge <- if (is.null(colour)) "\"identity\"" else "ggplot2::position_dodge(width = 0.5)"
  geoms <- if (style == "bar") c(
    if (is.null(colour)) .fill("  ggplot2::geom_col(fill = figure_fills[1], colour = \"black\", alpha = 0.8, width = {width})",
      width = if (is.null(group)) "0.4" else "0.6") else
      "  ggplot2::geom_col(ggplot2::aes(fill = colour_level), colour = \"black\", alpha = 0.8, width = 0.5, position = ggplot2::position_dodge(width = 0.5))",
    .fill("  # {pct}% Wilson score confidence intervals", pct = pct),
    .fill("  ggplot2::geom_errorbar(ggplot2::aes(ymin = lower, ymax = upper{g}), width = 0.12, linewidth = 0.6, position = {dodge})",
      g = if (is.null(colour)) "" else ", group = colour_level", dodge = dodge),
    "  # percentage above each interval",
    .fill("  ggplot2::geom_text(ggplot2::aes(y = upper, label = label{g}), vjust = -0.7, size = 3.5, family = figure_font, position = {dodge})",
      g = if (is.null(colour)) "" else ", group = colour_level", dodge = dodge)
  ) else c(
    if (isTRUE(lines) && !is.null(colour)) "  ggplot2::geom_line(ggplot2::aes(colour = colour_level, group = colour_level), linewidth = 0.6, position = ggplot2::position_dodge(width = 0.5))",
    .fill("  # {pct}% Wilson score confidence intervals (black, capped: they show beyond the point)", pct = pct),
    .fill("  ggplot2::geom_errorbar(ggplot2::aes(ymin = lower, ymax = upper{a}), width = {w}, linewidth = 0.6, position = {dodge})",
      a = if (is.null(colour)) "" else ", group = colour_level", w = if (is.null(colour)) "0.08" else "0.15",
      dodge = dodge),
    "  # the proportion: a filled point, as the means of ggfactorialrain()",
    .fill("  ggplot2::geom_point(ggplot2::aes({a}), shape = 21, size = 3, colour = \"black\", stroke = 0.6{fixed}, position = {dodge})",
      a = if (is.null(colour)) "" else "fill = colour_level, group = colour_level",
      fixed = if (is.null(colour)) ", fill = figure_fills[1]" else "", dodge = dodge)
    # no percentage labels: beside side-by-side points they collide; the axis reads them
  )
  layers <- c(
    .fill("ggplot2::ggplot({name}_summary, ggplot2::aes(x = .data[[{gs}]], y = proportion))", name = name, gs = v$gs),
    geoms,
    .fill("  ggplot2::scale_x_discrete(labels = function(groups) paste0({name}_wrap(groups), \"\\n(n = \", {name}_n_text, \")\"))",
      name = name),
    if (style == "bar") paste0("  ggplot2::scale_y_continuous(limits = c(0, 1.1), breaks = seq(0, 1, by = 0.2),\n",
      "    labels = function(p) paste0(round(100 * p), \"%\"), expand = ggplot2::expansion(mult = c(0, 0)))") else
      paste0("  ggplot2::scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, by = 0.2),\n",
      "    labels = function(p) paste0(round(100 * p), \"%\"), expand = ggplot2::expansion(mult = c(0.02, 0.02)))"),
    if (!is.null(colour)) c(
      "  ggplot2::scale_colour_manual(values = figure_fills, name = NULL)",
      "  ggplot2::scale_fill_manual(values = figure_fills, name = NULL)",
      .fill("  ggplot2::guides(colour = ggplot2::guide_legend(title = {lt}), fill = ggplot2::guide_legend(title = {lt}))",
        lt = .lit(legend.title %||% colour))),
    .fill("  ggplot2::labs(x = {xlab}, y = {ylab}, title = {title}, subtitle = {sub}, caption = {caption})",
      xlab = if (is.null(xlab)) "NULL" else .lit(xlab),
      ylab = .lit(ylab %||% if (is.null(success)) paste0("% with ", x, " = 1") else paste0("% ", success)),
      title = if (is.null(title)) "NULL" else .lit(title), caption = .lit(caption),
      sub = if (isTRUE(stats)) paste0("figure_statistics(", name, "_subtitle)") else "NULL"),
    "  theme_figure()",
    "  ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())",
    if (!is.null(colour)) "  ggplot2::theme(legend.position = \"bottom\") # the panel keeps the figure's width"
  )
  code <- .code(prep, "", stats_code, if (!is.null(stats_code)) "", "# 3. The figure", .join_layers(paste0(name, "_plot"), layers))
  .with_setup(code, setup, stats)
}
