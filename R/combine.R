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
#'   panels once, beside the figure (`legend.position` places it), also when
#'   the panels draw its keys differently (same title, labels and colours); `"keep"`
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
  # a caption shown under every panel (the same note under each) is printed
  # once, under the combined figure; one shared by only some panels stays with
  # them (under the figure it would read as covering every panel)
  caps <- vapply(plots, function(p) {
    if (!inherits(p, "ggplot") || inherits(p, "patchwork") || is.null(p$labels$caption)) return(NA_character_)
    el <- tryCatch(ggplot2::calc_element("plot.caption", ggplot2::complete_theme(p$theme)), error = function(e) NULL)
    # a caption drawn invisibly (blank, transparent, size 0) is not lifted
    if (is.null(el) || inherits(el, "element_blank") || isTRUE(el$size <= 0) ||
      isTRUE(tryCatch(grDevices::col2rgb(el$colour %||% "black", alpha = TRUE)[4] == 0, error = function(e) FALSE))) {
      return(NA_character_)
    }
    paste(deparse(p$labels$caption, control = c("keepNA", "keepInteger", "niceNames", "showAttributes")), collapse = "")
  }, character(1))
  shared <- if (length(plots) > 1L && !anyNA(caps) && length(unique(caps)) == 1L) caps[1] else character()
  lifted <- list()
  for (key in shared) {
    first <- which(caps == key)[1]
    lifted[[length(lifted) + 1L]] <- plots[[first]]$labels$caption
    for (i in which(caps == key)) plots[[i]]$labels$caption <- NULL
  }
  # a panel keeps its own legend setting: one that hides its legend (as
  # ggbetweenstats() does for the x colours) is not switched back on
  plots <- lapply(plots, function(p) {
    if (guides == "collect" && inherits(p, "ggplot") &&
      !identical(ggplot2::calc_element("legend.position", ggplot2::complete_theme(p$theme)), "none")) {
      p <- p + ggplot2::theme(legend.position = legend.position)
    }
    p
  })
  # a legend that repeats one already shown (same title, labels and colours,
  # drawn with other key symbols, so patchwork would keep both) is dropped
  if (guides == "collect") plots <- .drop_repeated_legends(plots)
  ann_theme <- ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", hjust = 0))
  # the combined caption: the caller's, then the shared panel captions, then
  # the jitter note (text joins with line breaks; plotmath stacks with atop)
  parts <- c(if (!is.null(caption)) list(caption), lifted, if (noted) list(note))
  if (length(parts)) {
    caption <- if (all(vapply(parts, is.character, logical(1)))) paste(unlist(parts), collapse = "\n") else
      Reduce(function(a, b) .join_caption(a, b), parts)
    ann_theme <- ann_theme + if (noted && length(parts) == 1L) {
      ggplot2::theme(plot.caption = ggplot2::element_text(size = ggplot2::rel(0.55), colour = "grey45", hjust = 0.5))
    } else if (length(lifted)) {
      ggplot2::theme(plot.caption = ggplot2::element_text(size = ggplot2::rel(0.72), hjust = 0.5))
    }
  }
  out <- patchwork::wrap_plots(plots, ncol = ncol, nrow = nrow, widths = widths, heights = heights,
    guides = guides) +
    patchwork::plot_annotation(title = title, caption = caption, tag_levels = tags, theme = ann_theme)
  # one look for every letter (a panel's own tag style, e.g. the grey jitter
  # note, never carries over), set in the margin with room before the title
  style <- ggplot2::theme(plot.tag = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.3),
      colour = "black", hjust = 0, vjust = 1, margin = ggplot2::margin(r = 6, b = 4)),
    plot.tag.position = "topleft", plot.tag.location = "margin")
  if (guides == "collect") out <- out + patchwork::plot_annotation(theme = ann_theme +
    ggplot2::theme(legend.position = legend.position))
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

# The legends a panel draws, each as one text: its title, then every label with
# the colours and fills it shows ("War=#BC3C29"). A panel whose legend is off
# draws none.
.legend_keys <- function(p) {
  if (!inherits(p, "ggplot")) return(list())
  if (identical(ggplot2::calc_element("legend.position", ggplot2::complete_theme(p$theme)), "none")) return(list())
  b <- tryCatch(suppressWarnings(suppressMessages(ggplot2::ggplot_build(p))), error = function(e) NULL)
  params <- tryCatch(b$plot$guides$params, error = function(e) NULL)
  if (!length(params)) return(list())
  out <- list()
  for (g in params) {
    key <- g$key
    if (!is.data.frame(key) || !".label" %in% names(key)) next
    aes <- setdiff(names(key)[!startsWith(names(key), ".")], c("x", "y"))
    if (!length(aes) || !any(c("colour", "fill") %in% aes)) next
    # colour and fill may stand for one another (one panel fills its points,
    # another colours its lines); every other aesthetic must be the same
    other <- setdiff(aes, c("colour", "fill"))
    hue <- intersect(c("colour", "fill"), aes)
    # pooled only when a row draws one colour: a row whose colour and fill
    # differ keeps them apart (red lines on blue is not blue lines on red)
    hue_of <- function(r) {
      v <- vapply(hue, function(a) as.character(key[[a]][r]), character(1))
      u <- unique(v[!is.na(v)])
      if (length(u) <= 1L) u else stats::setNames(v, hue)
    }
    rows <- lapply(seq_len(nrow(key)), function(r) list(label = as.character(key$.label[r]),
      hue = hue_of(r),
      other = lapply(other, function(a) as.character(key[[a]][r]))))
    out[[length(out) + 1L]] <- list(aes = aes, sig = list(title = as.character(g$title), other = sort(other),
      rows = rows))
  }
  out
}

.drop_repeated_legends <- function(plots) {
  seen <- list()
  lapply(plots, function(p) {
    keys <- .legend_keys(p)
    drop <- character()
    for (k in keys) {
      if (any(vapply(seen, identical, logical(1), k$sig))) {
        drop <- c(drop, k$aes)
        message("BetterGG: the legend \"", paste(k$sig$title, collapse = " "),
          "\" repeats one in an earlier panel and is shown once (guides = \"keep\" shows each).")
      } else seen <<- c(seen, list(k$sig))
    }
    if (length(drop)) {
      off <- stats::setNames(rep(list("none"), length(unique(drop))), unique(drop))
      p <- p + do.call(ggplot2::guides, off)
    }
    p
  })
}
