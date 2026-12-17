#' BetterGG code recipes
#'
#' Recipes write readable, self-contained 'ggplot2' code that draws the same
#' figure as a BetterGG plot. They never look at data: give them the name of a
#' data frame and the names of its columns, and they return R code as text.
#' The code runs without BetterGG installed (it needs 'ggplot2', plus 'ggdist',
#' 'ggrepel', 'ggside' or 'patchwork' for some plots, and 'statsExpressions'
#' only when `stats = TRUE`).
#'
#' * [recipe_setup()]: the figure style (font, palette, theme) the other
#'   recipes use. Run it once before them; each recipe includes it when
#'   `setup = TRUE`.
#' * [recipe_betweenrain()], [recipe_withinrain()], [recipe_factorialrain()]:
#'   rainclouds for group comparisons.
#' * [recipe_histostats()], [recipe_scatterstats()], [recipe_corrmat()],
#'   [recipe_barstats()], [recipe_piestats()], [recipe_coefstats()],
#'   [recipe_reliability()], [recipe_freqbars()], [recipe_proportion()].
#'
#' Statistics on the figure are off by default (`stats = FALSE`). With
#' `stats = TRUE` the code recomputes them with 'statsExpressions', the
#' package 'ggstatsplot' uses, and prints p-values in APA style.
#'
#' Each recipe is tested against the matching BetterGG function: the code is
#' run on data and its layers, values, colours and labels are compared with
#' the real BetterGG plot.
#'
#' @name recipes
NULL

#' Figure style code for the recipes
#'
#' Writes the code that defines `figure_font`, `figure_colours`,
#' `figure_fills` and `theme_figure()`, the BetterGG look ([theme_apa()] and
#' [bgg_palette()]) written out in full. With `stats = TRUE` it also defines
#' `figure_apa_p()`, which rewrites the p-value in a 'statsExpressions' label
#' in APA style from the exact p-value.
#'
#' @param palette A [bgg_palette()] name; the colours are written into the
#'   code as hex values.
#' @param n_colours How many palette colours to write (default 8; viridis
#'   needs a number).
#' @param font Preferred font family; the code falls back to the device's
#'   sans-serif font when it is not installed.
#' @param base_size Base font size in points.
#' @param stats Also write the APA p-value helper.
#' @return R code as one character string.
#' @examples
#' cat(recipe_setup())
#' @export
recipe_setup <- function(palette = getOption("BetterGG.palette", "nejm"), n_colours = 8L,
                         font = getOption("BetterGG.font", "Trebuchet MS"),
                         base_size = 12.5, stats = FALSE) {
  palette <- palette %||% "nejm"
  if (!is.character(font) || length(font) != 1L) stop("BetterGG recipe: 'font' must be one name.", call. = FALSE)
  max_n <- switch(palette, nejm = 8L, grey = 6L, okabe_ito = 7L, n_colours)
  n <- min(n_colours, max_n)
  colours <- bgg_palette(palette, n, "colour")
  fills <- bgg_palette(palette, n, "fill")
  code <- .code(
    "# Figure style: the BetterGG look, written out so it runs without BetterGG.",
    paste0("figure_font <- ", .lit(font)),
    "if (!nzchar(figure_font) || !requireNamespace(\"systemfonts\", quietly = TRUE) ||",
    "    !figure_font %in% systemfonts::system_fonts()$family) {",
    "  figure_font <- \"\" # the device's sans-serif font",
    "}",
    "# R's base pdf() and postscript() devices cannot use system fonts: draw the",
    "# font as Helvetica there instead of failing.",
    "if (nzchar(figure_font) && !figure_font %in% names(grDevices::pdfFonts())) {",
    "  do.call(grDevices::pdfFonts, stats::setNames(list(grDevices::pdfFonts()$Helvetica), figure_font))",
    "}",
    "if (nzchar(figure_font) && !figure_font %in% names(grDevices::postscriptFonts())) {",
    "  do.call(grDevices::postscriptFonts, stats::setNames(list(grDevices::postscriptFonts()$Helvetica), figure_font))",
    "}",
    "# The Windows screen and png() devices (knitr's default there) need the font",
    "# registered by name.",
    "if (nzchar(figure_font) && .Platform$OS.type == \"windows\" && !figure_font %in% names(grDevices::windowsFonts())) {",
    "  do.call(grDevices::windowsFonts, stats::setNames(list(grDevices::windowsFont(figure_font)), figure_font))",
    "}",
    paste0("# Palette: ", palette, " (points, lines and outlines; then areas)."),
    paste0("figure_colours <- ", .vec(colours)),
    paste0("figure_fills <- ", .vec(fills)),
    "",
    "# APA-style theme: white background, no grid, thin black axes, plain axis",
    "# titles, statistics centred over the panel.",
    paste0("theme_figure <- function(base_size = ", .num(base_size), ") {"),
    "  ggplot2::theme_classic(base_size = base_size, base_family = figure_font) +",
    "    ggplot2::theme(",
    "      text = ggplot2::element_text(colour = \"black\"),",
    "      axis.text = ggplot2::element_text(colour = \"black\", size = ggplot2::rel(0.88)),",
    "      axis.title = ggplot2::element_text(face = \"plain\", size = ggplot2::rel(0.95)),",
    "      axis.title.y.right = ggplot2::element_text(size = ggplot2::rel(0.72), colour = \"grey35\"),",
    "      axis.line = ggplot2::element_line(colour = \"black\", linewidth = 0.35),",
    "      axis.ticks = ggplot2::element_line(colour = \"black\", linewidth = 0.35),",
    "      plot.title = ggplot2::element_text(face = \"bold\", size = ggplot2::rel(1.15), hjust = 0),",
    "      plot.subtitle = ggplot2::element_text(size = ggplot2::rel(0.92), colour = \"black\", hjust = 0.5),",
    "      plot.caption = ggplot2::element_text(size = ggplot2::rel(0.8), colour = \"black\", hjust = 0.5),",
    "      plot.title.position = \"panel\",",
    "      plot.caption.position = \"panel\",",
    "      legend.title = ggplot2::element_text(face = \"plain\"),",
    "      legend.key = ggplot2::element_blank(),",
    "      strip.background = ggplot2::element_blank(),",
    "      strip.text = ggplot2::element_text(face = \"bold\", hjust = 0)",
    "    )",
    "}"
  )
  if (isTRUE(stats)) code <- .code(code, "", .apa_p_helper_code(), "", .es_ci_code())
  code
}

.apa_p_helper_code <- function() {
  .code(
    "# APA p-values in a statsExpressions label: three decimals, no leading zero,",
    "# \"< .001\" below .001. `p` is the exact p-value of the same test. Given the",
    "# test's results (`stats`), other numbers shown in scientific notation get fixed",
    "# decimals (two, or three where two would show 0.00) from their exact values, and",
    "# a confidence interval ending at exactly 1 (one-sided) is marked so.",
    "figure_apa_p <- function(label, p, stats = NULL) {",
    "  if (is.character(label)) label <- str2lang(label)",
    "  has_p <- !is.null(p) && !is.na(p)",
    "  if (has_p) {",
    "    op <- if (p < 0.001) \"<\" else if (p > 0.999) \">\" else \"==\"",
    "    shown <- if (p < 0.001) \".001\" else if (p > 0.999) \".999\" else",
    "      sub(\"^0[.]\", \".\", formatC(p, format = \"f\", digits = 3))",
    "  }",
    "  values <- numeric()",
    "  if (is.data.frame(stats) && nrow(stats)) {",
    "    first <- c(\"estimate\", \"conf.low\", \"conf.high\", \"statistic\")",
    "    columns <- c(intersect(first, names(stats)), setdiff(names(stats), first))",
    "    columns <- columns[vapply(stats[columns], is.numeric, logical(1))]",
    "    values <- vapply(columns, function(column) stats[[column]][1], numeric(1))",
    "  }",
    "  # one-sided only for effect sizes estimated one-sided by default (a correlation of 1 has [1, 1])",
    "  one_sided <- is.data.frame(stats) && isTRUE(stats[[\"conf.high\"]][1] == 1) && !is.null(stats[[\"effectsize\"]]) &&",
    paste0("    grepl(\"", .one_sided_pattern, "\", tolower(as.character(stats[[\"effectsize\"]][1])))"),
    "  fixed <- function(text) {",
    "    parts <- strsplit(tolower(text), \"e\", fixed = TRUE)[[1]]",
    "    decimals <- nchar(sub(\"^[^.]*[.]?\", \"\", parts[1]))",
    "    tolerance <- 0.5 * 10^(as.numeric(parts[2]) - decimals) * (1 + 1e-8)",
    "    decimals2 <- function(value) {",
    "      out <- formatC(value, format = \"f\", digits = 2)",
    "      if (value != 0 && as.numeric(out) == 0) out <- formatC(value, format = \"f\", digits = 3)",
    "      if (value != 0 && as.numeric(out) == 0) out <- formatC(value, format = \"fg\", digits = 2)",
    "      out",
    "    }",
    "    exact <- values[!is.na(values) & abs(values - as.numeric(text)) <= tolerance]",
    "    out <- unique(vapply(exact, decimals2, \"\"))",
    "    # two results fit the shown digits but print differently: use the shown value",
    "    if (length(out) == 1L) out else decimals2(as.numeric(text))",
    "  }",
    "  is_p <- function(e) {",
    "    if (is.call(e) && identical(e[[1]], as.name(\"[\"))) e <- e[[2]]",
    "    identical(e, quote(italic(p)))",
    "  }",
    "  swap <- function(e) {",
    "    if (is.character(e) && length(e) == 1L && !is.null(stats) &&",
    "      grepl(\"^-?[0-9.]+e[-+]?[0-9]+$\", e, ignore.case = TRUE)) {",
    "      return(fixed(e))",
    "    }",
    "    if (!is.call(e)) return(e)",
    "    if (identical(e[[1]], as.name(\"==\")) && length(e) == 3L && is_p(e[[2]])) {",
    "      return(if (has_p) as.call(list(as.name(op), e[[2]], shown)) else e)",
    "    }",
    "    if (one_sided && identical(e[[1]], as.name(\"[\")) && length(e) == 3L &&",
    "      identical(e[[2]], as.name(\"CI\")) && is.character(e[[3]]) && !grepl(\"one-sided\", e[[3]], fixed = TRUE)) {",
    "      e[[3]] <- paste0(e[[3]], \", one-sided\")",
    "      return(e)",
    "    }",
    "    for (i in seq_along(e)[-1]) e[[i]] <- swap(e[[i]])",
    "    e",
    "  }",
    "  label <- swap(label)",
    "  if (!is.data.frame(stats) || !nrow(stats) || !is.call(label) || !identical(label[[1]], as.name(\"list\"))) return(label)",
    "  is_call <- function(e, f) is.call(e) && identical(e[[1]], as.name(f)) && length(e) == 3L",
    "  is_ci <- function(e) {",
    "    if (is_call(e, \"^\")) e <- e[[2]]",
    "    is_call(e, \"[\") && identical(e[[2]], as.name(\"CI\"))",
    "  }",
    "  # an effect size or bound rounded to 0.00 that is not zero gets more decimals (0.004)",
    "  value <- function(column) if (is.numeric(stats[[column]])) stats[[column]][1] else NA_real_",
    "  widen <- function(text, value) {",
    "    if (!is.character(text) || length(text) != 1L || !grepl(\"^-?0?[.]0+$\", text) || is.na(value)) return(text)",
    "    if (value == 0) return(sub(\"^-\", \"\", text)) # an exact zero has no sign",
    "    if (abs(value) >= 0.5 * 10^-nchar(sub(\"^[^.]*[.]\", \"\", text)) * (1 + 1e-8)) return(text)",
    "    out <- formatC(value, format = \"f\", digits = 2)",
    "    if (as.numeric(out) == 0) out <- formatC(value, format = \"f\", digits = 3)",
    "    if (as.numeric(out) == 0) out <- formatC(value, format = \"fg\", digits = 2)",
    "    out",
    "  }",
    "  for (k in seq_along(label)[-1]) {",
    "    e <- label[[k]]",
    "    if (is_call(e, \"==\") && any(all.names(e[[2]]) == \"widehat\")) label[[k]][[3]] <- widen(e[[3]], value(\"estimate\"))",
    "    if (is_call(e, \"~\") && is_ci(e[[2]]) && is_call(e[[3]], \"*\")) {",
    "      label[[k]][[3]][[3]] <- widen(e[[3]][[3]], value(\"conf.low\"))",
    "      if (k < length(label) && is_call(label[[k + 1L]], \"*\") && identical(label[[k + 1L]][[3]], \"]\")) {",
    "        label[[k + 1L]][[2]] <- widen(label[[k + 1L]][[2]], value(\"conf.high\"))",
    "      }",
    "    }",
    "  }",
    "  # APA: no zero before the decimal point of an effect size that cannot exceed 1",
    "  # (correlations, R2, eta2, omega2, epsilon2, Cramer's V, ...): its estimate and CI.",
    "  bounded <- !is.null(stats[[\"effectsize\"]]) &&",
    paste0("    grepl(\"", .bounded_pattern, "\", tolower(as.character(stats[[\"effectsize\"]][1])))"),
    "  if (!bounded) return(label)",
    "  # a value shown as zero has no sign (-0.00 -> .00)",
    "  no_zero <- function(x) if (is.character(x)) sub(\"^(-?)0[.]\", \"\\\\1.\", sub(\"^-(0[.]0*)$\", \"\\\\1\", x)) else x",
    "  for (k in seq_along(label)[-1]) {",
    "    e <- label[[k]]",
    "    if (is_call(e, \"==\") && any(all.names(e[[2]]) == \"widehat\")) label[[k]][[3]] <- no_zero(e[[3]])",
    "    if (is_call(e, \"~\") && is_ci(e[[2]]) && is_call(e[[3]], \"*\")) {",
    "      label[[k]][[3]][[3]] <- no_zero(e[[3]][[3]])",
    "      if (k < length(label) && is_call(label[[k + 1L]], \"*\") && identical(label[[k + 1L]][[3]], \"]\")) {",
    "        label[[k + 1L]][[2]] <- no_zero(label[[k + 1L]][[2]])",
    "      }",
    "    }",
    "  }",
    "  label",
    "}",
    "",
    "# A statistic that cannot be computed from these data (an empty cell of the design,",
    "# a term confounded with another, a variable with no variation) is never shown as",
    "# NA: its line says so, and a warning names it. Inf is kept: a one-sided test's",
    "# confidence interval ends at Inf, as in jamovi.",
    "figure_statistics <- function(label) {",
    "  missing_value <- \"(^|[^A-Za-z0-9_.])(NA_real_|NA_integer_|NA_character_|NA|NaN)([^A-Za-z0-9_.]|$)\"",
    "  if (is.language(label) || is.expression(label)) {",
    "    if (!grepl(missing_value, paste(deparse(label), collapse = \" \"))) return(label)",
    "    warning(\"BetterGG: the test on this figure could not be computed from these data, so it is not shown.\", call. = FALSE)",
    "    return(\"Statistics not shown: the test could not be computed from these data.\")",
    "  }",
    "  lines <- unlist(strsplit(as.character(label), \"\\n\", fixed = TRUE))",
    "  bad <- grepl(missing_value, lines)",
    "  if (!any(bad)) return(label)",
    "  terms <- ifelse(grepl(\":\", lines[bad], fixed = TRUE), sub(\":.*$\", \"\", lines[bad]), \"The test\")",
    "  warning(\"BetterGG: not estimable from these data (an empty cell, a confounded term or no variation): \",",
    "    paste(terms, collapse = \"; \"), call. = FALSE)",
    "  lines[bad] <- paste0(terms, \": not estimable from these data\")",
    "  paste(lines, collapse = \"\\n\")",
    "}"
  )
}

# Setup code prepended when a recipe is asked to be self-contained.
.with_setup <- function(code, setup, stats) {
  if (isTRUE(setup)) .code(recipe_setup(stats = stats), "", code) else code
}
