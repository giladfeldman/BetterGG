# Layout of the statistics drawn on a raincloud (and on the pairwise brackets
# of ggbetweenstats()/ggwithinstats()): rows of pairwise brackets above the
# data, the labels of the group centres in one row below it, and an optional
# compact letter display. The two layout functions are written once, as code
# text: the package evaluates that text, and the recipes write the same text
# into the code they return, so a recipe places everything exactly where the
# BetterGG function does.

.rain_layout_code <- function() {
  paste(c(
    "# Axis breaks: inside the response scale when it is given, otherwise round numbers",
    "# just covering the data (every whole number of a short rating scale).",
    "figure_axis_breaks <- function(values, limits = NULL) {",
    "  if (!is.null(limits)) {",
    "    if (all(limits == round(limits)) && diff(limits) <= 12) return(seq(limits[1], limits[2]))",
    "    breaks <- pretty(limits)",
    "    return(breaks[breaks >= limits[1] - 1e-9 & breaks <= limits[2] + 1e-9])",
    "  }",
    "  span <- range(values, na.rm = TRUE)",
    "  if (all(values == round(values), na.rm = TRUE) && diff(span) <= 12) return(seq(span[1], span[2]))",
    "  breaks <- pretty(span)",
    "  low <- max(breaks[breaks <= span[1] + 1e-9])",
    "  high <- min(breaks[breaks >= span[2] - 1e-9])",
    "  breaks[breaks >= low & breaks <= high]",
    "}",
    "",
    "# Room for the statistics, in shares of a panel of reference size (90 mm tall,",
    "# 150 mm wide): rows of pairwise brackets above the data, the labels of the",
    "# group centres below it. Text does not shrink with the data, so the room it",
    "# needs is set in millimetres, not in data units. When the groups are closer",
    "# than a label is wide, every second label goes one row lower.",
    "figure_rain_space <- function(low, high, rows = 0L, labels = TRUE, horizontal = FALSE,",
    "                              groups = 1L, width = 150) {",
    "  panel <- if (horizontal) width else 90",
    "  row <- if (horizontal) 6.5 else 5.5",
    "  stagger <- labels && !horizontal && groups > 1L && width / groups < 26",
    "  label <- if (horizontal) 27 else if (stagger) 11 else 7",
    "  gap <- 2.5",
    "  top <- if (rows > 0L) (gap + rows * row) / panel else 0",
    "  bottom <- if (labels) label / panel else 0",
    "  # beyond 75% of the panel the rows are squeezed (draw the figure taller)",
    "  if (top + bottom > 0.75) top <- 0.75 - bottom",
    "  span <- high - low",
    "  if (!is.finite(span) || span <= 0) span <- max(1, abs(high))",
    "  total <- span / (1 - top - bottom)",
    "  lower <- stagger & seq_len(groups) %% 2L == 0L",
    "  list(",
    "    label_at = low - (2.5 + 4 * lower) * total / panel,",
    "    first_row = high + gap * total / panel,",
    "    row_step = if (rows > 0L) (top * total - gap * total / panel) / rows else 0,",
    "    limits = c(low - bottom * total, high + top * total)",
    "  )",
    "}",
    "",
    "# Row of each pairwise bracket (1 = lowest). Short brackets go first; a bracket",
    "# sits one row above every bracket it overlaps or touches, so brackets that",
    "# share no group can share a row and no label is drawn over another bracket.",
    "figure_bracket_rows <- function(from, to) {",
    "  left <- pmin(from, to)",
    "  right <- pmax(from, to)",
    "  rows <- integer(length(left))",
    "  for (i in order(right - left, left, right)) {",
    "    below <- which(rows > 0L & left <= right[i] & right >= left[i])",
    "    rows[i] <- if (length(below)) max(rows[below]) + 1L else 1L",
    "  }",
    "  rows",
    "}",
    "",
    .rain_jitter_code()
  ), collapse = "\n")
}

# The rain jitter rule, one text for the package and the recipes. Points move
# sideways inside a lane of fixed width and, where values are tied (a rating
# scale, round amounts), a little up and down too, so ties show as a small
# cloud and never as a line: on a scale of at most 15 values, up to 0.2 of the
# step between values (a point never reaches the next value); with more
# values, up to 1.5% of the range. A variable with no tied values at all is
# not moved vertically; once any values tie, every point of the layer is. jitter.width / jitter.height set either amount (0 = none). The
# seed of the jitter is fixed, so every run draws the same picture without
# touching the session's random numbers. Only the drawing moves: every
# statistic uses the exact values.
.rain_jitter_code <- function() {
  paste(c(
    "# Rain jitter, the same in every figure: sideways inside a lane of fixed width and,",
    "# where values are tied, a little up and down (at most 0.2 of the step of a short",
    "# scale, or 1.5% of the range), so tied values never line up. Drawing only.",
    "figure_rain_jitter <- function(values, lane, width = NULL, height = NULL) {",
    "  values <- values[is.finite(values)]",
    "  if (is.null(height)) {",
    "    levels <- sort(unique(values))",
    "    height <- if (length(levels) < 2L || !anyDuplicated(values)) 0 else",
    "      if (length(levels) <= 15L) 0.2 * min(diff(levels)) else 0.015 * diff(range(levels))",
    "  }",
    "  list(width = if (is.null(width)) lane else width, height = height)",
    "}",
    "# Within subjects: a fixed spread by each point's place in its condition (a",
    "# two-dimensional low-discrepancy sequence, no random numbers), so each subject's",
    "# line still joins its own points.",
    "figure_rain_spread <- function(index, width, height) list(",
    "  x = (((index * 0.7548776662) %% 1) - 0.5) * 2 * width,",
    "  y = (((index * 0.5698402910) %% 1) - 0.5) * 2 * height)",
    "# Jitter never draws a point past the scale: a point the jitter would move beyond",
    "# an end (the response scale given, else the lowest or highest value) is mirrored",
    "# back inside, so tied values at an end spread inward only. A value already outside",
    "# the given scale is left where the jitter puts it (never moved onto another value).",
    "figure_inside <- function(v, lower = -Inf, upper = Inf, raw = v) {",
    "  ok <- !is.na(v) & !is.na(raw) & raw >= lower & raw <= upper",
    "  for (i in 1:10) {",
    "    v <- ifelse(ok & v < lower, 2 * lower - v, v)",
    "    v <- ifelse(ok & v > upper, 2 * upper - v, v)",
    "  }",
    "  ifelse(ok, pmin(pmax(v, lower), upper), v)",
    "}",
    "figure_ends <- function(values, limits = NULL) limits",
    "# ends: NULL = the layer's own lowest and highest value; or the scale's ends in data",
    "# units (converted to the axis's units, e.g. a log axis); bound.x = FALSE leaves x alone.",
    "figure_jitter <- function(width = NULL, height = NULL, y.ends = NULL, x.ends = NULL,",
    "                          dodge.width = NULL, seed = 1123, bound.x = FALSE) {",
    "  base <- if (is.null(dodge.width)) {",
    "    ggplot2::position_jitter(width = width, height = height, seed = seed)",
    "  } else {",
    "    ggplot2::position_jitterdodge(jitter.width = width, jitter.height = height,",
    "      dodge.width = dodge.width, seed = seed)",
    "  }",
    "  to_axis <- function(ends, scale) {",
    "    tr <- tryCatch(scale$get_transformation(), error = function(e) NULL)",
    "    if (is.null(tr)) tr <- scale$trans",
    "    if (is.null(tr)) ends else sort(tr$transform(ends))",
    "  }",
    "  ggplot2::ggproto(NULL, base, compute_layer = function(self, data, params, layout) {",
    "    y0 <- data$y",
    "    x0 <- data$x",
    "    data <- ggplot2::ggproto_parent(base, self)$compute_layer(data, params, layout)",
    "    ye <- if (is.null(y.ends)) range(y0, na.rm = TRUE) else to_axis(y.ends, layout$panel_scales_y[[1]])",
    "    data$y <- figure_inside(data$y, ye[1], ye[2], y0)",
    "    if (isTRUE(bound.x)) {",
    "      xe <- if (is.null(x.ends)) range(x0, na.rm = TRUE) else to_axis(x.ends, layout$panel_scales_x[[1]])",
    "      data$x <- figure_inside(data$x, xe[1], xe[2], x0)",
    "    }",
    "    data",
    "  })",
    "}",
    "# A very small note under the figure when points were moved up or down.",
    "figure_jitter_note <- \"Points jittered where values are tied; statistics use the raw values.\"",
    "figure_note_theme <- function() ggplot2::theme(plot.tag.position = \"bottom\", plot.tag.location = \"margin\",",
    "  plot.tag = ggplot2::element_text(size = ggplot2::rel(0.55), colour = \"grey45\", face = \"plain\",",
    "    hjust = 0.5, margin = ggplot2::margin(t = 4)))"
  ), collapse = "\n")
}

.check_jitter <- function(jitter.width, jitter.height, jitter.note = TRUE) {
  for (nm in c("jitter.width", "jitter.height")) {
    v <- get(nm)
    if (!is.null(v) && (!is.numeric(v) || length(v) != 1L || !is.finite(v) || v < 0)) {
      stop("BetterGG: '", nm, "' must be NULL (automatic) or one number >= 0.", call. = FALSE)
    }
  }
  if (!isTRUE(jitter.note) && !isFALSE(jitter.note)) {
    stop("BetterGG: 'jitter.note' must be TRUE or FALSE.", call. = FALSE)
  }
  invisible(TRUE)
}

# The jitter note (owner's decision, 2026-12-17): a very small line under a
# figure whose points were moved up or down where values tie; jitter.note =
# FALSE leaves it out. In the plot's tag, so it sits in its own row below the
# caption.
.jitter_note <- function(plot, jittered, note = TRUE) {
  if (!isTRUE(note) || !isTRUE(jittered)) return(plot)
  if (inherits(plot, "patchwork")) {
    # grouped figures: once, under the whole figure (see .note_annotation())
    ann <- .note_annotation(list(caption = plot$patches$annotation$caption,
      theme = plot$patches$annotation$theme))
    return(plot + patchwork::plot_annotation(caption = ann$caption, theme = ann$theme))
  }
  plot + ggplot2::labs(tag = .rain_layout_env$figure_jitter_note) + .rain_layout_env$figure_note_theme()
}

# Whether BetterGG moved any point up or down (set by the jitter steps).
.any_jittered <- function(plot) {
  panels <- if (inherits(plot, "patchwork")) c(list(plot), plot$patches$plots) else list(plot)
  any(vapply(panels, function(p) isTRUE(attr(p, "bgg_jittered")), logical(1)))
}

# Grouped figures: the note once, under the combined figure (after the
# caller's own caption, if any), in the same small type.
.note_annotation <- function(annotation.args) {
  note <- .rain_layout_env$figure_jitter_note
  cap <- annotation.args$caption
  if (inherits(cap, "waiver")) cap <- NULL
  if (!inherits(annotation.args$theme, "theme")) annotation.args$theme <- NULL
  if (is.null(cap)) {
    annotation.args$caption <- note
    small <- ggplot2::theme(plot.caption = ggplot2::element_text(size = ggplot2::rel(0.55),
      colour = "grey45", hjust = 0.5))
    annotation.args$theme <- if (is.null(annotation.args$theme)) small else annotation.args$theme + small
  } else if (is.character(cap)) {
    annotation.args$caption <- paste(c(cap, note), collapse = "\n")
  }
  annotation.args
}

.rain_layout_env <- local({
  env <- new.env(parent = baseenv())
  eval(parse(text = .rain_layout_code(), keep.source = FALSE), env)
  env
})

.check_y_limits <- function(y.limits, values) {
  if (is.null(y.limits)) return(invisible(NULL))
  if (!is.numeric(y.limits) || length(y.limits) != 2L || anyNA(y.limits) || y.limits[1] >= y.limits[2]) {
    stop("BetterGG: 'y.limits' must be two increasing numbers, e.g. c(1, 7).", call. = FALSE)
  }
  r <- range(values, na.rm = TRUE)
  if (r[1] < y.limits[1] || r[2] > y.limits[2]) {
    stop("BetterGG: the data run from ", format(r[1]), " to ", format(r[2]),
      ", outside y.limits = c(", y.limits[1], ", ", y.limits[2], ").", call. = FALSE)
  }
  invisible(NULL)
}

# Place the pairwise brackets (or letters) and the centrality labels of one
# ggstatsplot between/within plot. `labels`: move the centrality labels into
# one row under the data (rainclouds); FALSE keeps ggstatsplot's.
.place_statistics <- function(plot, labels, horizontal, y.limits = NULL, letters = FALSE, alpha = 0.05,
                              width = 150) {
  if (!inherits(plot, "ggplot")) return(plot)
  geoms <- vapply(plot$layers, function(l) class(l$geom)[1], "")
  signif <- which(geoms == "GeomSignif")
  repel <- which(geoms == "GeomLabelRepel")
  if (!labels && !length(signif) && !isTRUE(letters) && is.null(y.limits)) return(plot)
  xname <- rlang::as_name(plot$mapping$x)
  yname <- rlang::as_name(plot$mapping$y)
  values <- plot$data[[yname]]
  .check_y_limits(y.limits, values)
  lv <- levels(droplevels(as.factor(plot$data[[xname]])))
  breaks <- .rain_layout_env$figure_axis_breaks(values, y.limits)
  range_y <- range(c(breaks, y.limits %||% range(values, na.rm = TRUE)))

  mpc <- .pairwise_of(plot)
  letter_layer <- NULL
  rows <- 0L
  if (isTRUE(letters)) {
    if (length(signif)) plot$layers <- plot$layers[-signif]
    geoms <- vapply(plot$layers, function(l) class(l$geom)[1], "")
    repel <- which(geoms == "GeomLabelRepel")
    signif <- integer()
    if (!is.null(mpc) && nrow(mpc)) {
      if (!"p.value" %in% names(mpc)) {
        stop("BetterGG: pairwise.display = \"letters\" needs p-values; Bayesian pairwise ",
          "comparisons have none.", call. = FALSE)
      }
      rows <- 1L
    }
  } else if (length(signif)) {
    cmp <- plot$layers[[signif[1]]]$stat_params$comparisons
    pos <- vapply(cmp, function(p) as.numeric(match(as.character(p), lv)), numeric(2))
    bracket_rows <- .rain_layout_env$figure_bracket_rows(pos[1, ], pos[2, ])
    rows <- max(bracket_rows)
  }
  space <- .rain_layout_env$figure_rain_space(range_y[1], range_y[2], rows = rows,
    labels = labels && length(repel) > 0L, horizontal = horizontal, groups = length(lv), width = width)

  if (length(signif)) {
    l <- plot$layers[[signif[1]]]
    new <- ggplot2::ggproto(NULL, l)
    params <- l$stat_params
    params$y_position <- space$first_row + (bracket_rows - 1L) * space$row_step
    params$margin_top <- 0
    params$step_increase <- 0
    new$stat_params <- params
    plot$layers[[signif[1]]] <- new
  }
  if (isTRUE(letters) && rows > 0L) {
    let <- .letters_from_pairs(lv, mpc$group1, mpc$group2, mpc$p.value, alpha)
    ld <- data.frame(level = factor(lv, levels = lv), y = space$first_row, letters = let)
    names(ld)[1] <- xname
    letter_layer <- ggplot2::geom_text(
      data = ld, mapping = ggplot2::aes(x = .data[[xname]], y = .data$y, label = .data$letters),
      inherit.aes = FALSE, size = 4, vjust = if (horizontal) 0.5 else 0, hjust = if (horizontal) 0 else 0.5,
      fontface = "bold", colour = "black"
    )
    plot <- .letters_note(plot, mpc, alpha)
  }

  if (labels && length(repel)) {
    old <- plot$layers[[repel[1]]]
    d <- old$data
    d[[yname]] <- space$label_at[match(as.character(d[[xname]]), lv)]
    keep <- old$aes_params[intersect(names(old$aes_params), c("size", "colour", "family", "fontface", "alpha"))]
    args <- utils::modifyList(list(size = 3), keep)
    plot$layers[[repel[1]]] <- do.call(ggplot2::geom_text, c(list(
      data = d, mapping = old$mapping, inherit.aes = FALSE, parse = TRUE,
      vjust = if (horizontal) 0.5 else 1, hjust = if (horizontal) 1 else 0.5
    ), args))
  }
  extra <- list(
    letter_layer,
    ggplot2::geom_blank(
      data = stats::setNames(data.frame(factor(lv[1], levels = lv), space$limits), c(xname, yname)),
      mapping = ggplot2::aes(x = .data[[xname]], y = .data[[yname]]), inherit.aes = FALSE
    )
  )
  plot$layers <- c(plot$layers, Filter(Negate(is.null), extra))
  # The axis covers the data (or y.limits) only, not the bracket and label rows.
  plot <- .cap_y_axis(plot, breaks)
  plot
}

# The pairwise table of one panel. The top panel of a grouped plot is the
# patchwork object itself, where extract_stats() maps over the other panels and
# finds nothing for it; read that panel's own statistics instead.
.pairwise_of <- function(plot) {
  if (inherits(plot, "patchwork")) return(.stats_of_single(plot)$pairwise_comparisons_data)
  tryCatch(ggstatsplot::extract_stats(plot)$pairwise_comparisons_data, error = function(e) NULL)
}

# The same for every panel of a grouped (patchwork) plot.
.place_all <- function(plot, ...) {
  if (inherits(plot, "patchwork")) plot$patches$plots <- lapply(plot$patches$plots, .place_statistics, ...)
  .place_statistics(plot, ...)
}

# The y axis covers the response scale (or the data) only: ticks inside it,
# line capped, keeping ggstatsplot's own y scale and its secondary-axis note.
.cap_y_axis <- function(plot, breaks) {
  sc <- plot$scales$get_scales("y")
  new <- if (is.null(sc)) ggplot2::scale_y_continuous() else sc$clone()
  new$breaks <- breaks
  new$guide <- ggplot2::guide_axis(cap = "both", check.overlap = TRUE)
  suppressMessages(plot + new)
}

#' Compact letter display of pairwise comparisons
#'
#' Groups that share a letter do not differ significantly (p at or above
#' `alpha`); groups with no letter in common do. Letters are assigned with the
#' insert-absorb algorithm (Piepho, 2004), starting with "a" at the first
#' group.
#'
#' @param groups Group names, in display order.
#' @param group1,group2,p.value One element per pairwise comparison.
#' @param alpha Significance level.
#' @return A character vector of letters, one per group.
#' @examples
#' pairwise_letters(c("A", "B", "C"), c("A", "A", "B"), c("B", "C", "C"),
#'   c(0.20, 0.01, 0.03))
#' @export
pairwise_letters <- function(groups, group1, group2, p.value, alpha = 0.05) {
  if (!is.numeric(alpha) || length(alpha) != 1L || is.na(alpha) || alpha <= 0 || alpha >= 1) {
    stop("BetterGG: 'alpha' must be one number between 0 and 1.", call. = FALSE)
  }
  if (!(is.numeric(p.value) || all(is.na(p.value))) || any(!is.na(p.value) & (p.value < 0 | p.value > 1))) {
    stop("BetterGG: every pairwise p-value must be a number between 0 and 1.", call. = FALSE)
  }
  groups <- as.character(groups)
  if (anyDuplicated(groups)) stop("BetterGG: a group is named twice in 'groups'.", call. = FALSE)
  if (length(group1) == length(group2)) {
    a <- as.character(group1)
    b <- as.character(group2)
    if (any(a == b, na.rm = TRUE)) stop("BetterGG: a pairwise comparison compares a group with itself.", call. = FALSE)
    pairs <- paste(pmin(a, b), pmax(a, b), sep = "\r")
    if (anyDuplicated(pairs)) stop("BetterGG: a pair of groups is compared twice.", call. = FALSE)
    wanted <- length(groups) * (length(groups) - 1L) / 2
    if (length(pairs) < wanted && all(c(a, b) %in% groups)) {
      warning("BetterGG: ", wanted - length(pairs), " of the ", wanted, " pairs of groups have no comparison; ",
        "they are treated as not significantly different.", call. = FALSE)
    }
  }
  .letters_from_pairs(groups, group1, group2, p.value, alpha)
}

.letters_from_pairs <- function(groups, group1, group2, p.value, alpha = 0.05) {
  groups <- as.character(groups)
  k <- length(groups)
  if (length(group1) != length(group2) || length(group1) != length(p.value)) {
    stop("BetterGG: group1, group2 and p.value must have the same length.", call. = FALSE)
  }
  if (anyNA(p.value)) stop("BetterGG: a pairwise p-value is missing.", call. = FALSE)
  differ <- matrix(FALSE, k, k)
  i <- match(as.character(group1), groups)
  j <- match(as.character(group2), groups)
  if (anyNA(i) || anyNA(j)) stop("BetterGG: a pairwise comparison names an unknown group.", call. = FALSE)
  sig <- p.value < alpha
  differ[cbind(i[sig], j[sig])] <- TRUE
  differ[cbind(j[sig], i[sig])] <- TRUE
  # columns: sets of groups sharing a letter (logical vectors)
  cols <- list(rep(TRUE, k))
  for (a in seq_len(k - 1L)) {
    for (b in seq(a + 1L, k)) {
      if (!differ[a, b]) next
      out <- list()
      for (cl in cols) {
        if (cl[a] && cl[b]) {
          c1 <- cl; c1[a] <- FALSE
          c2 <- cl; c2[b] <- FALSE
          out <- c(out, list(c1, c2))
        } else {
          out <- c(out, list(cl))
        }
      }
      # absorb: drop a column contained in another one (and duplicates)
      keep <- rep(TRUE, length(out))
      for (p in seq_along(out)) {
        for (q in seq_along(out)) {
          if (p == q || !keep[q]) next
          if (all(out[[p]] <= out[[q]]) && (any(out[[p]] < out[[q]]) || p > q)) {
            keep[p] <- FALSE
            break
          }
        }
      }
      cols <- out[keep]
    }
  }
  # letter order: by the first group each column contains, then the next
  key <- vapply(cols, function(cl) paste(sprintf("%04d", which(cl)), collapse = ""), "")
  cols <- cols[order(key)]
  if (length(cols) > 26L) stop("BetterGG: more than 26 letters needed.", call. = FALSE)
  vapply(seq_len(k), function(g) {
    paste(letters[which(vapply(cols, function(cl) cl[g], TRUE))], collapse = "")
  }, "")
}

# The secondary-axis note for letters: which test, the adjustment and alpha.
.letters_note <- function(plot, mpc, alpha) {
  sc <- plot$scales$get_scales("y")
  if (is.null(sc)) return(plot)
  test <- sub("'", "\\'", unique(as.character(mpc$test))[1], fixed = TRUE)
  adj <- unique(as.character(mpc$p.adjust.method %||% "None"))[1]
  sub <- if (identical(adj, "None")) "unadj." else paste0("'", adj, "'-adj.")
  new <- sc$clone()
  new$secondary.axis$name <- parse(text = paste0(
    "list('Pairwise test:'~bold('", test, "'), 'Same letter:'~italic(p)[", sub, "] >= ",
    "'", sub("^0[.]", ".", format(alpha, scientific = FALSE, trim = TRUE)), "')" # APA: p >= .05 (text: a number would print 0.05)
  ))
  suppressMessages(plot + new)
}

# Games-Howell p-values are already adjusted for all pairs (studentized range);
# statsExpressions then applies p.adjust.method to them a second time. Say so
# in the pairwise note, so a reader is not told "Holm" alone.
.note_double_adjustment <- function(plot) {
  one <- function(p) {
    if (!inherits(p, "ggplot")) return(p)
    sc <- p$scales$get_scales("y")
    mpc <- .pairwise_of(p)
    if (is.null(sc) || is.null(sc$secondary.axis) || !inherits(sc$secondary.axis, "AxisSecondary") ||
      is.null(mpc) || !nrow(mpc) || !"p.adjust.method" %in% names(mpc)) return(p)
    adj <- unique(as.character(mpc$p.adjust.method))[1]
    if (!identical(unique(as.character(mpc$test))[1], "Games-Howell") || identical(adj, "None")) return(p)
    nm <- sc$secondary.axis$name
    if (!is.expression(nm)) return(p)
    txt <- paste(deparse(nm[[1]], width.cutoff = 500L), collapse = "")
    txt <- sub("bold(\"Games-Howell\")",
      paste0("bold(\"Games-Howell\") * \" (already family-wise), then \" * bold(\"", adj, "\")"),
      txt, fixed = TRUE)
    new <- sc$clone()
    new$secondary.axis$name <- parse(text = txt)
    suppressMessages(p + new)
  }
  if (inherits(plot, "patchwork")) plot$patches$plots <- lapply(plot$patches$plots, one)
  one(plot)
}
