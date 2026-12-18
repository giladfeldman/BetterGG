# Pieces of the raincloud recipes that place the statistics: the row of centre
# labels, the bracket rows and the axis. The layout functions themselves are
# written from .rain_layout_code(), the text BetterGG evaluates, so the recipe
# and the function place everything identically.

# The labels of the group centres, in one row under the data (left of it when
# horizontal).
.rain_label_layer <- function(name, orientation) {
  just <- if (orientation == "horizontal") "vjust = 0.5, hjust = 1" else "vjust = 1, hjust = 0.5"
  .fill(paste0("  ggplot2::geom_text(data = {name}_summary, ggplot2::aes(x = level, y = label_at, label = label),\n",
    "    inherit.aes = FALSE, parse = TRUE, size = 3, {just}, family = figure_font)"), name = name, just = just)
}

# Brackets, the room kept for labels and brackets, and the axes.
.rain_scale_layers <- function(name, stats) {
  c(
    if (isTRUE(stats)) .fill("  {name}_brackets", name = name),
    "  # room for the labels and brackets (draws nothing)",
    .fill("  ggplot2::geom_blank(data = {name}_room, ggplot2::aes(x = level, y = value), inherit.aes = FALSE)", name = name),
    .fill("  ggplot2::scale_x_discrete(labels = {name}_summary$axis_label)", name = name),
    "  # the y axis covers the data (or the response scale) only",
    .fill(paste0("  ggplot2::scale_y_continuous(\n",
      "    breaks = {name}_breaks, guide = ggplot2::guide_axis(cap = \"both\", check.overlap = TRUE),\n",
      "    sec.axis = ggplot2::dup_axis(name = {sec}, breaks = NULL, labels = NULL)\n",
      "  )"), name = name, sec = if (isTRUE(stats)) paste0(name, "_pairwise_note") else "NULL"),
    "  ggplot2::scale_colour_manual(values = figure_colours)",
    "  ggplot2::scale_fill_manual(values = figure_fills)"
  )
}

# Layout code: axis breaks, the row of centre labels, the bracket rows and the
# brackets themselves.
.rain_layout_block <- function(name, x, y, levels, stats, orientation, y.limits, jitter = FALSE,
                               jitter.width = NULL, jitter.height = NULL) {
  if (!is.null(y.limits) && (!is.numeric(y.limits) || length(y.limits) != 2L || anyNA(y.limits) ||
    y.limits[1] >= y.limits[2])) {
    stop("BetterGG recipe: 'y.limits' must be two increasing numbers, e.g. c(1, 7).", call. = FALSE)
  }
  v <- list(
    name = name, ys = .lit(y), levels = levels,
    limits = if (is.null(y.limits)) "NULL" else paste0("c(", .num(y.limits[1]), ", ", .num(y.limits[2]), ")"),
    horizontal = .num(orientation == "horizontal"),
    rows = if (isTRUE(stats)) paste0("max(0L, ", name, "_rows)") else "0L"
  )
  fill <- function(...) do.call(.fill, c(list(paste(..., sep = "\n")), v))
  .code(
    "# 3. Layout: the y axis covers the data (or the response scale); the labels of the",
    "# group centres go in one row under the data, pairwise brackets in rows above it.",
    .rain_layout_code(),
    "",
    fill(
      "{name}_limits <- {limits}",
      "{name}_values <- {name}_data[[{ys}]]",
      "if (!is.null({name}_limits) && (min({name}_values) < {name}_limits[1] || max({name}_values) > {name}_limits[2])) {",
      "  stop(\"The data run outside the response scale given as y.limits.\")",
      "}",
      "{name}_breaks <- figure_axis_breaks({name}_values, {name}_limits)",
      "{name}_span <- range(c({name}_breaks, if (is.null({name}_limits)) range({name}_values) else {name}_limits))"
    ),
    if (jitter) c(paste0(name, "_jitter <- figure_rain_jitter(", name, "_values, 0.11, ",
      if (is.null(jitter.width)) "NULL" else .num(jitter.width), ", ",
      if (is.null(jitter.height)) "NULL" else .num(jitter.height), ")"),
      paste0(name, "_ends <- figure_ends(", name, "_values, ", name, "_limits)")),
    if (isTRUE(stats)) fill(
      "{name}_rows <- integer()",
      "if (!is.null({name}_shown) && nrow({name}_shown)) {",
      "  {name}_rows <- figure_bracket_rows(",
      "    match({name}_shown$group1, {levels}), match({name}_shown$group2, {levels})",
      "  )",
      "}"
    ),
    fill(
      "{name}_space <- figure_rain_space({name}_span[1], {name}_span[2],",
      "  rows = {rows}, groups = length({levels}), horizontal = {horizontal}",
      ")",
      "{name}_summary$label_at <- {name}_space$label_at",
      "{name}_room <- data.frame(level = factor({levels}[1], levels = {levels}), value = {name}_space$limits)"
    ),
    if (isTRUE(stats)) fill(
      "{name}_brackets <- NULL",
      "if (length({name}_rows)) {",
      "  {name}_brackets <- ggsignif::geom_signif(",
      "    comparisons = Map(c, {name}_shown$group1, {name}_shown$group2),",
      "    annotations = vapply(seq_len(nrow({name}_shown)), function(i) {",
      "      paste(deparse(figure_apa_p({name}_shown$expression[[i]], {name}_shown[[\"p.value\"]][i]),",
      "        width.cutoff = 500L), collapse = \"\")",
      "    }, character(1)),",
      "    y_position = {name}_space$first_row + ({name}_rows - 1L) * {name}_space$row_step,",
      "    margin_top = 0, step_increase = 0, map_signif_level = TRUE, test = NULL, parse = TRUE,",
      "    textsize = 3, tip_length = 0.01, na.rm = TRUE, family = figure_font",
      "  )",
      "}"
    )
  )
}

# The jitter note as a recipe layer: shown only when points were moved up or down.
.note_layer <- function(height, note = TRUE) {
  if (!isTRUE(note)) return(NULL)
  c("  # a very small note under the figure when points were moved up or down",
    paste0("  (if (", height, " > 0) list(ggplot2::labs(tag = figure_jitter_note), figure_note_theme()))"))
}
