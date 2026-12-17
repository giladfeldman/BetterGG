#' Combine figures into one multi-panel figure
#'
#' Puts several figures (BetterGG, 'ggstatsplot' or any ggplot) into one
#' figure with bold panel letters (A, B, C, ...), legends that are the same in
#' every panel drawn once, and one text size throughout, so a manuscript's
#' related figures become one figure. Each panel keeps its own title,
#' statistics subtitle and caption. Save it with [save_figure()], which checks
#' the combined figure for clipped or overlapping text.
#'
#' @param ... Figures, or one list of figures.
#' @param ncol,nrow Grid of panels (default: as square as possible).
#' @param labels Panel letters: `"A"` (A, B, C), `"a"`, `"1"`, a character
#'   vector of your own labels, or `NULL` for none.
#' @param guides `"collect"` (default) draws a legend shared by several
#'   panels once, beside the figure (`legend.position` places it); `"keep"`
#'   keeps each panel's own legend.
#' @param legend.position Where a collected legend goes (default
#'   `"bottom"`).
#' @param title,caption Optional overall title and caption.
#' @param base_size Text size in points for every panel (default `NULL`:
#'   keep each panel's size; BetterGG figures all use 12.5).
#' @param widths,heights Relative widths of the columns and heights of the
#'   rows.
#' @return A 'patchwork' object. [bettergg_stats()] returns a list with the
#'   statistics of each panel that carries them, named by panel letter.
#' @examples
#' a <- ggbetweenstats(mtcars, am, mpg)
#' b <- ggscatterstats(mtcars, wt, mpg, marginal = FALSE)
#' combine_figures(a, b, ncol = 2)
#' @export
combine_figures <- function(..., ncol = NULL, nrow = NULL, labels = "A", guides = c("collect", "keep"),
                            legend.position = "bottom", title = NULL, caption = NULL, base_size = NULL,
                            widths = NULL, heights = NULL) {
  guides <- match.arg(guides)
  plots <- list(...)
  if (length(plots) == 1L && is.list(plots[[1]]) && !inherits(plots[[1]], c("ggplot", "patchwork"))) plots <- plots[[1]]
  if (!length(plots)) stop("BetterGG: give at least one figure.", call. = FALSE)
  ok <- vapply(plots, function(p) inherits(p, c("ggplot", "patchwork")), logical(1))
  if (!all(ok)) stop("BetterGG: every panel must be a ggplot or patchwork figure.", call. = FALSE)
  if (!is.null(base_size) && (!is.numeric(base_size) || length(base_size) != 1L || base_size <= 0)) {
    stop("BetterGG: 'base_size' must be one positive number.", call. = FALSE)
  }
  tags <- if (is.null(labels)) NULL else if (length(labels) == 1L && labels %in% c("A", "a", "1", "i", "I")) {
    labels
  } else {
    if (length(labels) != length(plots)) {
      stop("BetterGG: give one label per figure (", length(plots), "), or \"A\", \"a\" or \"1\".", call. = FALSE)
    }
    list(as.character(labels))
  }
  # a panel's jitter note (its tag) would become a panel letter: lift it off the
  # panels and print it once under the combined figure
  note <- .rain_layout_env$figure_jitter_note
  noted <- FALSE
  plots <- lapply(plots, function(p) {
    if (inherits(p, "ggplot") && identical(p$labels$tag, note)) {
      noted <<- TRUE
      p$labels$tag <- NULL
    }
    p
  })
  ann_theme <- ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", hjust = 0))
  if (noted) {
    if (is.null(caption)) {
      caption <- note
      ann_theme <- ann_theme + ggplot2::theme(plot.caption = ggplot2::element_text(size = ggplot2::rel(0.55),
        colour = "grey45", hjust = 0.5))
    } else if (is.character(caption)) {
      caption <- paste(c(caption, note), collapse = "\n")
    }
  }
  out <- patchwork::wrap_plots(plots, ncol = ncol, nrow = nrow, widths = widths, heights = heights,
    guides = guides) +
    patchwork::plot_annotation(title = title, caption = caption, tag_levels = tags, theme = ann_theme)
  style <- ggplot2::theme(plot.tag = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.3)),
    plot.tag.position = "topleft")
  if (guides == "collect") style <- style + ggplot2::theme(legend.position = legend.position)
  if (!is.null(base_size)) style <- style + ggplot2::theme(text = ggplot2::element_text(size = base_size))
  if (!identical(bgg_font(), "")) style <- style + ggplot2::theme(text = ggplot2::element_text(family = bgg_font()))
  out <- out & style
  # the statistics of every panel, named by its letter
  letters_used <- if (is.list(tags)) tags[[1]] else if (is.null(tags)) as.character(seq_along(plots)) else
    switch(tags, A = LETTERS, a = letters, `1` = as.character(seq_along(plots)), i = tolower(utils::as.roman(seq_along(plots))),
      I = as.character(utils::as.roman(seq_along(plots))))[seq_along(plots)]
  stats <- lapply(plots, bettergg_stats)
  names(stats) <- letters_used
  stats <- Filter(Negate(is.null), stats)
  if (length(stats)) attr(out, "bettergg_stats") <- stats
  out
}
