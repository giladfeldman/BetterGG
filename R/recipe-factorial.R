#' Recipe: factorial raincloud with model means ([ggfactorialrain()])
#'
#' Returns 'ggplot2' code that draws the [ggfactorialrain()] figure: raw
#' observations and their distribution in every cell, with estimated marginal
#' means and confidence intervals, the second factor by colour and the third
#' by panels. The rain is jittered as in [ggfactorialrain()]: sideways in a
#' lane of fixed width, and up or down a little where values are tied.
#'
#' @inheritParams recipe_betweenrain
#' @param x,y Names of the first factor and the outcome.
#' @param colour,facet Optional names of the second and third factor.
#' @param covariates Optional names of numeric covariates.
#' @param means Optional name of a data frame of model means (factor columns
#'   plus `emmean`, `lower.CL`, `upper.CL`). Without it the code fits the
#'   full factorial model with sum-to-zero contrasts and computes the means
#'   with 'emmeans'.
#' @param model With `means` and `stats = TRUE`: name of the fitted model
#'   whose F tests form the subtitle.
#' @param stats Show the type III F test of every model term ([stats::drop1()]
#'   on the sum-to-zero model) as the subtitle.
#' @param legend.title Title of the colour legend.
#' @param y.limits,es.ci,es.conf.level,style,points As in [ggfactorialrain()].
#' @return R code as one character string.
#' @examples
#' cat(recipe_factorialrain("tooth", "dose", "len", colour = "supp"))
#' @export
recipe_factorialrain <- function(data, x, y, colour = NULL, facet = NULL, covariates = NULL,
                                 name = "plot", means = NULL, model = NULL, stats = FALSE,
                                 conf.level = 0.95, xlab = x, ylab = y, title = NULL,
                                 legend.title = colour, y.limits = NULL, es.ci = TRUE, es.conf.level = 0.90,
                                 style = c("rain", "violin", "means"), points = NULL, setup = TRUE,
                                 jitter.width = NULL, jitter.height = NULL, jitter.note = TRUE) {
  style <- match.arg(style)
  .check_jitter(jitter.width, jitter.height, jitter.note)
  points <- points %||% (style != "means")
  intervals_only <- style == "means" && !points
  .check_name1(data = data, x = x, y = y, colour = colour, facet = facet, means = means, model = model)
  .check_names(covariates = covariates)
  .check_reserved(c("x_position", "rain_position", "cell"), list(x, y, colour, facet, covariates))
  .check_prefix(name)
  .check_conf(conf.level)
  .check_conf(es.conf.level)
  if (!is.null(y.limits) && (!is.numeric(y.limits) || length(y.limits) != 2L || anyNA(y.limits) ||
    y.limits[1] >= y.limits[2])) {
    stop("BetterGG recipe: 'y.limits' must be two increasing numbers, e.g. c(1, 7).", call. = FALSE)
  }
  lim <- if (is.null(y.limits)) "NULL" else paste0("c(", .num(y.limits[1]), ", ", .num(y.limits[2]), ")")
  factors <- c(list(x), if (!is.null(colour)) list(colour), if (!is.null(facet)) list(facet))
  cov_list <- if (is.null(covariates)) list() else if (.is_code(covariates)) list(covariates) else as.list(covariates)
  used <- c(list(y), factors, cov_list)
  plain <- unlist(Filter(function(u) !.is_code(u), used))
  if (anyDuplicated(plain)) stop("BetterGG recipe: a column is used twice.", call. = FALSE)
  runtime <- any(vapply(used, .is_code, logical(1)))
  if (runtime && is.null(means)) {
    stop("BetterGG recipe: columns given as code need 'means' from the analysis's own model.", call. = FALSE)
  }
  if (isTRUE(stats) && !is.null(means) && is.null(model)) {
    stop("BetterGG recipe: with 'means' and stats = TRUE, also give 'model'.", call. = FALSE)
  }
  group <- colour %||% x
  term_labels <- c(xlab, if (!is.null(colour)) legend.title %||% colour, if (!is.null(facet)) facet)
  v <- list(name = name, data = data, used = .vec(used), factors = .vec(factors), xs = .lit(x),
    ys = .lit(y), gs = .lit(group), conf = .num(conf.level))

  prep <- do.call(.fill, c(list(paste(
    "# 1. Data: complete cases of the outcome, factors and covariates.",
    "{name}_data <- {data}[stats::complete.cases({data}[, {used}, drop = FALSE]), {used}, drop = FALSE]",
    "for (factor_name in {factors}) {",
    "  {name}_data[[factor_name]] <- droplevels(as.factor({name}_data[[factor_name]]))",
    "  if (nlevels({name}_data[[factor_name]]) < 2L) stop(\"Factor \", factor_name, \" needs two observed levels.\")",
    "}",
    sep = "\n")), v))
  if (is.null(means)) {
    rhs <- paste(c(paste(.sym(unlist(factors)), collapse = " * "), .sym(covariates)), collapse = " + ")
    model_name <- paste0(name, "_model")
    prep <- .code(prep, "", do.call(.fill, c(list(paste(
      "# 2. Model: full factorial linear model with sum-to-zero contrasts{cov_note}.",
      "{name}_model_data <- {name}_data",
      "for (factor_name in {factors}) {",
      "  stats::contrasts({name}_model_data[[factor_name]]) <- stats::contr.sum(nlevels({name}_model_data[[factor_name]]))",
      "}",
      "{name}_model <- stats::lm({formula}, data = {name}_model_data)",
      "# Estimated marginal means of every cell (equal cell weights{cov_mean}).",
      "{name}_means <- as.data.frame(stats::confint(",
      "  emmeans::emmeans({name}_model, specs = {factors}, weights = \"equal\"),",
      "  level = {conf}",
      "))",
      sep = "\n"), formula = paste(.sym(y), "~", rhs),
      cov_note = if (length(covariates)) " and covariates" else "",
      cov_mean = if (length(covariates)) "; covariates at their mean" else ""), v)))
  } else {
    model_name <- model
    prep <- .code(prep, "", .fill(paste(
      "# 2. Model means supplied by the analysis (from its own model).",
      "{name}_means <- as.data.frame({means})",
      "for (factor_name in {factors}) {",
      "  {name}_means[[factor_name]] <- factor(as.character({name}_means[[factor_name]]),",
      "    levels = levels({name}_data[[factor_name]]))",
      "}",
      "if (anyNA({name}_means[{factors}])) stop(\"The model means have levels not in the data.\")",
      sep = "\n"), name = name, means = means, factors = v$factors))
  }
  place <- if (is.null(colour)) {
    .fill("{name}_place <- function(df) as.integer(df[[{xs}]])", name = name, xs = v$xs)
  } else {
    .fill(paste0("{name}_place <- function(df) {\n",
      "  as.integer(df[[{xs}]]) + (as.integer(df[[{cs}]]) - ({name}_k + 1) / 2) * {name}_slot\n}"),
      name = name, xs = v$xs, cs = .lit(colour))
  }
  prep <- .code(prep, "", .fill(paste(
    "# 3. Positions: x levels at 1, 2, ...{side_note}",
    "{name}_k <- {k}",
    "{name}_slot <- 0.8 / {name}_k",
    "{place}",
    "{name}_data$x_position <- {name}_place({name}_data)",
    "{name}_data$rain_position <- {name}_data$x_position{rain_off}",
    "{name}_data$cell <- interaction({name}_data[{factors}], drop = TRUE, lex.order = TRUE)",
    "{name}_means$x_position <- {name}_place({name}_means)",
    .rain_layout_code(),
    "{name}_jitter <- figure_rain_jitter({name}_data[[{ys}]], {lane} * {name}_slot, {jw}, {jh})",
    "{name}_jitter_width <- {name}_jitter$width",
    "{name}_jitter_height <- {name}_jitter$height",
    "{name}_ends <- figure_ends({name}_data[[{ys}]], {lim})",
    "if (!is.null({name}_ends) && (min({name}_data[[{ys}]]) < {name}_ends[1] || max({name}_data[[{ys}]]) > {name}_ends[2])) {",
    "  stop(\"The data run outside the response scale given as y.limits.\")",
    "}",
    sep = "\n"), lim = lim, rain_off = if (style == "rain") paste0(" - 0.25 * ", name, "_slot") else "", lane = if (style == "rain") "0.12" else "0.2", name = name,
    jw = if (is.null(jitter.width)) "NULL" else paste0(.num(jitter.width), " * ", name, "_slot"),
    jh = if (is.null(jitter.height)) "NULL" else .num(jitter.height), place = place, factors = v$factors, ys = v$ys,
    k = if (is.null(colour)) "1L" else .fill("nlevels({name}_data[[{cs}]])", name = name, cs = .lit(colour)),
    side_note = if (is.null(colour)) "" else "; colour groups side by side within each."))

  stats_code <- if (isTRUE(stats)) .fill(paste(
    "# Statistics: type III F test of every model term (each term dropped from the",
    "# full sum-to-zero model in turn), as in jamovi's ANOVA table. With other",
    "# contrasts (R's default treatment coding) these tests would be simple effects.",
    "{name}_sum_to_zero <- vapply(names({model}$contrasts), function(f) {",
    "  k <- {model}$contrasts[[f]]",
    "  if (is.character(k)) k <- get(k)({model}$xlevels[[f]])",
    "  all(abs(colSums(as.matrix(k))) < 1e-8)",
    "}, logical(1))",
    "if (!all({name}_sum_to_zero)) stop(\"Fit the model with sum-to-zero contrasts (contr.sum) for type III tests.\")",
    if (!is.null(means)) paste0("if (attr(stats::terms({model}), \"intercept\") != 1L) stop(\"Fit the model with an intercept: ",
      "without one the first factor's test also tests the overall mean.\")"),
    "{name}_dropped <- stats::drop1({model}, scope = ~., test = \"F\")",
    "{name}_tests <- data.frame(",
    "  `model term` = rownames({name}_dropped)[-1], df1 = {name}_dropped$Df[-1],",
    "  df2 = stats::df.residual({model}), F.ratio = {name}_dropped$`F value`[-1],",
    "  p.value = {name}_dropped$`Pr(>F)`[-1], check.names = FALSE",
    ")",
    "{name}_tests[[\"model term\"]] <- figure_term_labels({name}_tests[[\"model term\"]], {labels})",
    "{name}_subtitle <- figure_f_tests({name}_tests, {esconf}, {esci})",
    sep = "\n"), name = name, model = model_name, esconf = .num(es.conf.level), esci = .num(isTRUE(es.ci)),
    labels = paste0("c(", paste0(.lit(unlist(factors)), " = ", .lit(term_labels), collapse = ", "), ")")) else NULL
  if (!is.null(stats_code)) stats_code <- .code(.factorial_subtitle_code(), "", stats_code)

  G <-.fill(".data[[{gs}]]", gs = v$gs)
  layers <- c(
    .fill("ggplot2::ggplot({name}_data, ggplot2::aes(x = x_position, y = .data[[{ys}]]))", name = name, ys = v$ys),
    if (style == "rain") c("  # cloud: the distribution of each cell (half density)",
      .fill(paste0("  ggdist::stat_slab(ggplot2::aes(fill = {G}, group = cell), orientation = \"vertical\",\n",
        "    side = \"right\", justification = -0.1, width = {name}_slot, scale = 0.45, colour = NA, alpha = 0.5,\n",
        "    normalize = \"groups\")"), G = G, name = name)),
    if (style == "violin") c("  # violin: the distribution of each cell",
      .fill(paste0("  ggplot2::geom_violin(ggplot2::aes(fill = {G}, group = cell), width = 0.85 * {name}_slot,\n",
        "    alpha = 0.2, colour = \"grey40\", linewidth = 0.3, na.rm = TRUE)"), G = G, name = name)),
    if (points) c("  # every observation, jittered sideways, and up or down where values are tied (fixed seed: reproducible)",
      .fill(paste0("  ggplot2::geom_point(ggplot2::aes(x = rain_position, colour = {G}),\n",
        "    position = figure_jitter({name}_jitter_width, {name}_jitter_height, y.ends = {name}_ends),\n",
        "    size = {size}, alpha = {alpha}, stroke = 0)"), G = G, name = name,
        size = if (style == "means") "1.2" else "1.6", alpha = if (style == "means") "0.25" else "0.5")),
    if (style == "violin") c("  # box: median and quartiles",
      .fill(paste0("  ggplot2::geom_boxplot(ggplot2::aes(group = cell), width = 0.2 * {name}_slot, alpha = 0,\n",
        "    linewidth = 0.35, outlier.shape = NA, na.rm = TRUE)"), name = name)),
    if (!is.null(colour)) c(
      "  # model means of each colour group joined across the x levels",
      .fill(paste0("  ggplot2::geom_line(data = {name}_means,\n",
        "    ggplot2::aes(x = x_position, y = emmean, colour = {G}, group = {G}), inherit.aes = FALSE, linewidth = 0.6)"),
        G = G, name = name)
    ),
    .fill("  # estimated marginal means with {pct}% confidence intervals", pct = .num(100 * conf.level)),
    .fill(paste0("  ggplot2::geom_errorbar(data = {name}_means, ggplot2::aes(x = x_position, ymin = lower.CL, ymax = upper.CL),\n",
      "    inherit.aes = FALSE, width = 0.12 * {name}_slot, linewidth = 0.6)"), name = name),
    .fill(paste0("  ggplot2::geom_point(data = {name}_means, ggplot2::aes(x = x_position, y = emmean, fill = {G}),\n",
      "    inherit.aes = FALSE, shape = 21, size = 3, colour = \"black\", stroke = 0.6)"), G = G, name = name),
    .fill("  ggplot2::scale_x_continuous(breaks = seq_len(nlevels({name}_data[[{xs}]])), labels = levels({name}_data[[{xs}]]))",
      name = name, xs = v$xs),
    if (!intervals_only) "  # the y axis covers the data (or the response scale): whole numbers of a short scale"
    else "  # the y axis covers the intervals drawn (or the response scale): round numbers",
    .fill(paste0("  ggplot2::scale_y_continuous(breaks = figure_axis_breaks({drawn}, {lim}),\n",
      "    guide = ggplot2::guide_axis(cap = \"both\", check.overlap = TRUE))"), drawn = if (!intervals_only) .fill("{name}_data[[{ys}]]", name = name, ys = v$ys) else
      .fill("c({name}_means$lower.CL, {name}_means$upper.CL)", name = name), lim = lim),
    if (!is.null(y.limits)) .fill("  ggplot2::expand_limits(y = {lim})", lim = lim)
    else if (intervals_only) .fill("  ggplot2::expand_limits(y = range(figure_axis_breaks({drawn}, NULL)))", drawn = if (!intervals_only) .fill("{name}_data[[{ys}]]", name = name, ys = v$ys) else
      .fill("c({name}_means$lower.CL, {name}_means$upper.CL)", name = name)),
    "  ggplot2::scale_colour_manual(values = figure_colours)",
    "  ggplot2::scale_fill_manual(values = figure_fills)",
    .fill("  ggplot2::labs(x = {xlab}, y = {ylab}, title = {title}, colour = {lt}, fill = {lt}, subtitle = {sub})",
      xlab = .lit(xlab), ylab = .lit(ylab), title = if (is.null(title)) "NULL" else .lit(title),
      lt = .lit(legend.title %||% group), sub = if (isTRUE(stats)) paste0("figure_statistics(", name, "_subtitle)") else "NULL"),
    "  theme_figure()",
    .fill("  ggplot2::theme(legend.position = {pos}, panel.grid.major.x = ggplot2::element_blank())",
      pos = if (is.null(colour)) "\"none\"" else "\"bottom\""),
    "  # many or long level names are angled so they do not overlap",
    .fill(paste0("  (if (nlevels({name}_data[[{xs}]]) > 6L || sum(nchar(levels({name}_data[[{xs}]]))) > 60L)\n",
      "    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, vjust = 1)))"), name = name, xs = v$xs),
    if (!is.null(facet)) .fill("  ggplot2::facet_wrap(ggplot2::vars(.data[[{fs}]]), labeller = ggplot2::label_wrap_gen(width = 30))", fs = .lit(facet)),
    if (points) .note_layer(paste0(name, "_jitter_height"), jitter.note)
  )
  plot <- .join_layers(paste0(name, "_plot"), layers)
  code <- .code(prep, "", stats_code, if (!is.null(stats_code)) "", "# 4. The figure", plot)
  .with_setup(code, setup, stats)
}
