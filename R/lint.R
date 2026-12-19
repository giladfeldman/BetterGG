#' Check a figure for clipped and overlapping text before it is saved
#'
#' Draws the figure off screen at its saved size (with the 'ragg' device, so
#' text is measured in the real font) and reports:
#'
#' * `clipped`: text that runs past the edge of the figure, or past the edge
#'   of its panel where the panel clips (a cut title, subtitle or label);
#' * `overlap`: two pieces of text drawn over each other (axis labels of many
#'   bars, sample-size labels, bracket labels);
#' * `small_text`: text smaller than `min_size` points at the saved size;
#' * `points_outside`: data points drawn outside their panel.
#'
#' [save_figure()] runs it on every figure it saves and warns (or stops, with
#' `lint = "error"`) when it finds anything.
#'
#' @param plot A ggplot or patchwork object.
#' @param width,height Saved size in inches (`width` also accepts `"single"`,
#'   `"onehalf"`, `"double"`).
#' @param min_size Smallest acceptable text size in points (default 6).
#' @return A data frame with one row per problem (`check`, `text`,
#'   `detail`); no rows when the figure is clean.
#' @examples
#' p <- ggbetweenstats(mtcars, cyl, mpg)
#' figure_lint(p, "single", 3)
#' @export
figure_lint <- function(plot, width = "double", height = NULL, min_size = 6) {
  w <- .figure_width(width)
  h <- height %||% (w * 3 / 4)
  file <- tempfile(fileext = ".png")
  old <- grDevices::dev.cur()
  .measure_device(file, w, h, plot)
  on.exit({
    grDevices::dev.off()
    if (old > 1) grDevices::dev.set(old)
    unlink(file)
  }, add = TRUE)
  print(plot)
  boxes <- .text_boxes()
  out <- list()
  add <- function(check, text, detail) out[[length(out) + 1L]] <<- data.frame(check = check, text = text,
    detail = detail, stringsAsFactors = FALSE)
  tol <- 1 / 72 # one point
  if (nrow(boxes)) {
    for (i in seq_len(nrow(boxes))) {
      b <- boxes[i, ]
      past <- c(left = b$lim_left - b$left, right = b$right - b$lim_right, bottom = b$lim_bottom - b$bottom,
        top = b$top - b$lim_top)
      if (any(past > tol)) {
        add("clipped", b$text, sprintf("%s by %.1f mm (%s)", names(past)[which.max(past)], 25.4 * max(past),
          if (b$in_panel) "panel edge" else "figure edge"))
      }
      if (is.finite(b$size) && b$size < min_size - 1e-6) {
        add("small_text", b$text, sprintf("%.1f pt at the saved size (minimum %g)", b$size, min_size))
      }
    }
    n <- nrow(boxes)
    if (n > 1L) {
      for (i in seq_len(n - 1L)) {
        j <- (i + 1L):n
        ox <- pmin(boxes$right[i], boxes$right[j]) - pmax(boxes$left[i], boxes$left[j])
        oy <- pmin(boxes$top[i], boxes$top[j]) - pmax(boxes$bottom[i], boxes$bottom[j])
        hit <- j[ox > tol & oy > tol]
        for (k in hit) add("overlap", paste0(boxes$text[i], " | ", boxes$text[k]),
          sprintf("overlap %.1f x %.1f mm", 25.4 * (min(boxes$right[i], boxes$right[k]) - max(boxes$left[i], boxes$left[k])),
            25.4 * (min(boxes$top[i], boxes$top[k]) - max(boxes$bottom[i], boxes$bottom[k]))))
      }
    }
  }
  # labels of one axis (one text grob, three or more, side by side in a
  # column) closer than a line apart crowd even when their boxes do not touch
  if (nrow(boxes)) {
    for (g in unique(boxes$grob)) {
      # axis numbers only (1, -.5, 20%, $40, 1,000), drawn outside the panels:
      # annotations and data labels are left out
      b <- boxes[boxes$grob == g & boxes$rot == 0 & !boxes$in_panel, , drop = FALSE]
      if (nrow(b) < 3L || diff(range((b$left + b$right) / 2)) > max(b$right - b$left)) next
      if (!all(grepl("^[-+\u2212]?[$]?(?=[.]?[0-9])(?:[0-9]{1,3}(?:,[0-9]{3})+|[0-9]*)(?:[.][0-9]+)?(?:e[-+]?[0-9]+)?%?$",
        trimws(b$text), perl = TRUE))) next
      cy <- sort((b$bottom + b$top) / 2)
      gap <- min(diff(cy))
      line <- 1.2 * stats::median(b$size, na.rm = TRUE) / 72
      if (is.finite(gap) && is.finite(line) && gap < line) {
        add("overlap", paste(b$text[order((b$bottom + b$top) / 2)], collapse = " "),
          sprintf("axis labels %.1f mm apart, under one line (%.1f mm)", 25.4 * gap, 25.4 * line))
      }
    }
  }
  for (p in .panels_of(plot)) {
    built <- tryCatch(suppressWarnings(ggplot2::ggplot_build(p)), error = function(e) NULL)
    if (is.null(built)) next
    for (k in seq_along(built$data)) {
      if (!inherits(p$layers[[k]]$geom, "GeomPoint")) next
      d <- built$data[[k]]
      if (!nrow(d) || !all(c("x", "y", "PANEL") %in% names(d))) next
      pp <- built$layout$panel_params
      bad <- 0L
      for (pn in unique(d$PANEL)) {
        r <- pp[[as.integer(pn)]]
        xr <- r$x.range %||% r$x$continuous_range
        yr <- r$y.range %||% r$y$continuous_range
        if (is.null(xr) || is.null(yr)) next
        # coord_flip(): the panel's ranges are named after the drawn axes, the data after the mapped ones
        if (inherits(built$layout$coord, "CoordFlip")) { tmp <- xr; xr <- yr; yr <- tmp }
        dd <- d[d$PANEL == pn, , drop = FALSE]
        bad <- bad + sum(dd$x < xr[1] - 1e-9 | dd$x > xr[2] + 1e-9 | dd$y < yr[1] - 1e-9 | dd$y > yr[2] + 1e-9,
          na.rm = TRUE)
      }
      if (bad > 0L) add("points_outside", paste("layer", k), sprintf("%d point(s) outside the panel", bad))
    }
  }
  if (!length(out)) return(data.frame(check = character(), text = character(), detail = character()))
  res <- do.call(rbind, out)
  res[!duplicated(res), , drop = FALSE]
}

.figure_width <- function(width) {
  sizes <- c(single = 3.5, onehalf = 5.5, double = 7.2)
  if (is.character(width)) sizes[[match.arg(width, names(sizes))]] else width
}

.panels_of <- function(plot) {
  if (inherits(plot, "patchwork")) {
    c(Filter(function(p) inherits(p, "ggplot"), plot$patches$plots), if (inherits(plot, "ggplot")) list(plot))
  } else if (inherits(plot, "ggplot")) list(plot) else list()
}

# Every text grob on the current device, one row per label, with its box and
# the box it must stay inside (the panel where the panel clips, else the
# device), all in inches from the device's lower left corner.
.text_boxes <- function() {
  grid::grid.force()
  ls <- grid::grid.ls(grobs = TRUE, viewports = TRUE, fullNames = TRUE, print = FALSE)
  dev <- grDevices::dev.size("in")
  rows <- list()
  for (i in seq_along(ls$name)) {
    if (!startsWith(ls$name[i], "text[")) next
    # full names are "class[name]"; paths join them with "::"
    bare <- function(x) if (!nzchar(x)) character() else sub("^[^[]*\\[(.*)\\]$", "\\1", strsplit(x, "::", fixed = TRUE)[[1]])
    name <- bare(ls$name[i])
    vps <- setdiff(bare(ls$vpPath[i]), "ROOT")
    gps <- bare(ls$gPath[i])
    vp <- paste(vps, collapse = "::")
    grid::upViewport(0)
    ok <- tryCatch({
      if (length(vps)) grid::downViewport(do.call(grid::vpPath, as.list(vps)), strict = TRUE)
      TRUE
    }, error = function(e) FALSE)
    if (!ok) next
    g <- tryCatch(grid::grid.get(do.call(grid::gPath, as.list(c(gps, name))), strict = TRUE), error = function(e) NULL)
    if (is.null(g) || !inherits(g, "text")) next
    labels <- g$label
    # a formula label (a call) is one label, not one per argument
    if (is.language(labels) && !is.expression(labels)) labels <- as.expression(list(labels))
    n <- length(labels)
    if (!n) next
    in_panel <- any(startsWith(vps, "panel"))
    lim <- c(0, 0, dev[1], dev[2])
    if (in_panel) {
      clip <- tryCatch(grid::current.viewport()$clip, error = function(e) NA)
      ll <- grid::deviceLoc(grid::unit(0, "npc"), grid::unit(0, "npc"), valueOnly = TRUE)
      ur <- grid::deviceLoc(grid::unit(1, "npc"), grid::unit(1, "npc"), valueOnly = TRUE)
      if (isTRUE(clip) || identical(clip, "on")) lim <- c(ll$x, ll$y, ur$x, ur$y)
    }
    fontsize <- tryCatch(grid::get.gpar("fontsize")$fontsize, error = function(e) NA_real_)
    gp_size <- g$gp$fontsize %||% fontsize
    cex <- g$gp$cex %||% 1
    x <- rep_len(g$x, n)
    y <- rep_len(g$y, n)
    hj <- rep_len(g$hjust %||% grid::resolveHJust(g$just, NULL), n)
    vj <- rep_len(g$vjust %||% grid::resolveVJust(g$just, NULL), n)
    rot <- rep_len(g$rot %||% 0, n)
    for (k in seq_len(n)) {
      lab <- if (is.expression(labels)) labels[k] else labels[[k]]
      txt <- if (is.expression(lab) || is.language(lab)) {
        paste(deparse(if (is.expression(lab)) lab[[1]] else lab, width.cutoff = 500L), collapse = "")
      } else paste(as.character(lab), collapse = " ")
      if (!length(txt) || is.na(txt) || !nzchar(trimws(txt))) next
      tg <- grid::textGrob(lab, x[k], y[k], hjust = hj[k], vjust = vj[k], rot = rot[k], gp = g$gp)
      box <- tryCatch({
        w <- grid::deviceLoc(grid::grobX(tg, "west"), grid::grobY(tg, "west"), valueOnly = TRUE)
        e <- grid::deviceLoc(grid::grobX(tg, "east"), grid::grobY(tg, "east"), valueOnly = TRUE)
        s <- grid::deviceLoc(grid::grobX(tg, "south"), grid::grobY(tg, "south"), valueOnly = TRUE)
        nn <- grid::deviceLoc(grid::grobX(tg, "north"), grid::grobY(tg, "north"), valueOnly = TRUE)
        c(min(w$x, e$x), min(s$y, nn$y), max(w$x, e$x), max(s$y, nn$y))
      }, error = function(e) NULL)
      if (is.null(box) || any(!is.finite(box))) next
      rows[[length(rows) + 1L]] <- data.frame(grob = i, rot = rot[k], text = substr(txt, 1, 80), left = box[1], bottom = box[2],
        right = box[3], top = box[4], lim_left = lim[1], lim_bottom = lim[2], lim_right = lim[3],
        lim_top = lim[4], in_panel = in_panel, size = gp_size * cex, stringsAsFactors = FALSE)
    }
  }
  grid::upViewport(0)
  if (!length(rows)) {
    return(data.frame(grob = integer(), rot = numeric(), text = character(), left = numeric(), bottom = numeric(), right = numeric(), top = numeric(),
      lim_left = numeric(), lim_bottom = numeric(), lim_right = numeric(), lim_top = numeric(),
      in_panel = logical(), size = numeric()))
  }
  out <- do.call(rbind, rows)
  # a grob reached by two paths is listed twice: keep one
  key <- paste(out$text, round(out$left, 3), round(out$bottom, 3), round(out$right, 3), round(out$top, 3))
  out[!duplicated(key), , drop = FALSE]
}

# Fit the title, subtitle and caption to the saved width: a title (or a text
# subtitle/caption) too wide for its room is wrapped at word boundaries; a
# formula subtitle or caption ('ggstatsplot''s statistics) is set smaller, down
# to 75% of its size. The room is measured from where the text is anchored
# (the panel or the whole plot, by the theme's *.position, and its hjust) to the
# figure edges. What still does not fit is reported by figure_lint().
# Each panel of a combined figure fits its own titles in its share of the
# width and height (the grid of combine_figures(); equal shares unless the
# layout sets widths or heights).
.fit_panels <- function(plot, width, height) {
  n <- length(plot)
  if (!n) return(plot)
  layout <- plot$patches$layout
  dims <- tryCatch(ggplot2::wrap_dims(n, layout$nrow, layout$ncol), error = function(e) c(1L, n))
  share <- function(sizes, k) {
    sizes <- if (is.numeric(sizes) && length(sizes)) rep_len(sizes, k) else rep(1, k)
    min(sizes) / sum(sizes)
  }
  w <- width * share(layout$widths, dims[2])
  h <- height * share(layout$heights, dims[1])
  for (i in seq_len(n)) {
    p <- plot[[i]]
    if (inherits(p, "ggplot") && !inherits(p, "patchwork")) plot[[i]] <- .fit_titles(p, w, h, thin = FALSE)
  }
  # crowded y breaks are thinned once the titles are set, from each panel's
  # height in the assembled figure (the collected legend, the caption and the
  # letters take their room first; an equal share of the page overstates it)
  ph <- .patch_panel_heights(plot, width, height)
  old <- grDevices::dev.cur()
  grDevices::pdf(NULL, width = w, height = h)
  on.exit({
    grDevices::dev.off()
    if (old > 1) grDevices::dev.set(old)
  }, add = TRUE)
  for (i in seq_len(n)) {
    p <- plot[[i]]
    if (!inherits(p, "ggplot") || inherits(p, "patchwork") || is.na(.thin_scale_index(p))) next
    theme <- tryCatch(ggplot2::complete_theme(p$theme), error = function(e) ggplot2::theme_get() + p$theme)
    gt <- tryCatch(ggplot2::ggplotGrob(p), error = function(e) NULL)
    plot[[i]] <- .thin_y_breaks(p, gt, theme, h, panel_h = ph[i])
  }
  plot
}

# The height (inches) of each panel of a combined figure as drawn at width x
# height: the room the fixed-size parts (titles, axes, legend, caption) leave,
# split by the panels' relative heights. NA where a panel cannot be matched
# (a nested patchwork): its own share is used then.
.patch_panel_heights <- function(plot, width, height) {
  n <- length(plot)
  none <- rep(NA_real_, n)
  # panels are matched to plots in reading order (by row): a layout filled by
  # column or drawn from a design keeps each panel's own share instead
  lay0 <- plot$patches$layout
  if (!is.null(lay0$design) || isFALSE(lay0$byrow)) return(none)
  old <- grDevices::dev.cur()
  grDevices::pdf(NULL, width = width, height = height)
  on.exit({
    grDevices::dev.off()
    if (old > 1) grDevices::dev.set(old)
  }, add = TRUE)
  tryCatch({
    g <- patchwork::patchworkGrob(plot)
    lay <- g$layout[grepl("^panel(-[0-9]+)?$|^panel;", g$layout$name), , drop = FALSE]
    if (nrow(lay) != n) return(none)
    lay <- lay[order(lay$t, lay$l), , drop = FALSE]
    nul <- grid::unitType(g$heights) == "null"
    if (!all(nul[lay$t])) return(none)
    fixed <- sum(vapply(which(!nul), function(j) grid::convertHeight(g$heights[j], "in", valueOnly = TRUE), 0))
    rows <- unique(which(nul))
    total <- sum(as.numeric(g$heights[rows]))
    out <- (height - fixed) * as.numeric(g$heights[lay$t]) / total
    if (any(!is.finite(out)) || any(out <= 0)) none else out
  }, error = function(e) none)
}

# A plotmath list(a, b, c, ...) as two lines, displaystyle(atop(list(a, b),
# list(c, ...))), cut where the longer line is shortest; the two halves of a
# confidence interval ("[" lo, hi "]") stay together. NULL when the label is
# not such a list.
.split_plotmath <- function(label, measure) {
  wrapped <- is.expression(label)
  lab <- if (wrapped) label[[1]] else label
  if (!is.call(lab) || !identical(lab[[1]], as.name("list")) || length(lab) < 3L) return(NULL)
  parts <- as.list(lab)[-1]
  k <- length(parts)
  ci <- .ci_position(lab) # index in lab; the pair is parts[ci - 1] and parts[ci]
  best <- NULL
  best_width <- Inf
  for (j in seq_len(k - 1L)) {
    if (!is.na(ci) && j == ci - 1L) next
    a <- as.call(c(as.name("list"), parts[seq_len(j)]))
    b <- as.call(c(as.name("list"), parts[-seq_len(j)]))
    w <- max(measure(a), measure(b))
    if (w < best_width) {
      best_width <- w
      best <- call("displaystyle", call("atop", a, b))
    }
  }
  if (is.null(best)) return(NULL)
  if (wrapped) as.expression(best) else best
}

.fit_titles <- function(plot, width, height, thin = TRUE) {
  if (inherits(plot, "patchwork")) return(.fit_panels(plot, width, height))
  if (!inherits(plot, "ggplot")) return(plot)
  old <- grDevices::dev.cur()
  file <- tempfile(fileext = ".png")
  .measure_device(file, width, height, plot)
  on.exit({
    grDevices::dev.off()
    if (old > 1) grDevices::dev.set(old)
    unlink(file)
  }, add = TRUE)
  theme <- tryCatch(ggplot2::complete_theme(plot$theme), error = function(e) ggplot2::theme_get() + plot$theme)
  margins <- tryCatch(vapply(c(4, 2), function(i) grid::convertWidth(ggplot2::calc_element("plot.margin", theme)[i],
    "in", valueOnly = TRUE), 0), error = function(e) c(0.08, 0.08))
  gt <- tryCatch(ggplot2::ggplotGrob(plot), error = function(e) NULL)
  panel <- c(margins[1], width - margins[2])
  if (!is.null(gt)) {
    cols <- gt$layout[grepl("^panel", gt$layout$name), c("l", "r"), drop = FALSE]
    if (nrow(cols)) {
      left <- grid::convertWidth(sum(gt$widths[seq_len(min(cols$l) - 1L)]), "in", valueOnly = TRUE)
      right <- grid::convertWidth(sum(gt$widths[-seq_len(max(cols$r))]), "in", valueOnly = TRUE)
      if (is.finite(left) && is.finite(right)) panel <- c(left, width - right)
    }
  }
  measure <- function(label, el) {
    gp <- grid::gpar(fontsize = el$size, fontfamily = el$family %||% "", fontface = el$face %||% "plain",
      lineheight = el$lineheight %||% 0.9)
    grid::convertWidth(grid::grobWidth(grid::textGrob(label, gp = gp)), "in", valueOnly = TRUE)
  }
  room <- function(slot, el) {
    pos <- theme[[if (slot == "caption") "plot.caption.position" else "plot.title.position"]] %||% "panel"
    span <- if (identical(pos, "plot")) c(margins[1], width - margins[2]) else panel
    h <- el$hjust %||% 0.5
    anchor <- span[1] + h * diff(span)
    lo <- anchor - margins[1]
    hi <- width - margins[2] - anchor
    min(if (h > 0) lo / h else Inf, if (h < 1) hi / (1 - h) else Inf) - 0.03
  }
  plot <- .fit_sec_title(plot, gt, theme, measure, width, height)
  for (slot in c("title", "subtitle", "caption")) {
    label <- plot$labels[[slot]]
    if (is.null(label) || (is.character(label) && !nzchar(label))) next
    el <- ggplot2::calc_element(paste0("plot.", slot), theme)
    if (is.null(el) || inherits(el, "element_blank")) next
    avail <- room(slot, el)
    wid <- tryCatch(measure(label, el), error = function(e) NA_real_)
    if (!is.finite(wid) || wid <= avail) next
    if (is.character(label)) {
      words <- unlist(strsplit(paste(label, collapse = " "), "\n", fixed = TRUE))
      # an interval "[a, b]" is never split across lines (its space is held
      # by a placeholder while wrapping)
      words <- gsub("(\\[[^]\n]*?),[ \t]+", "\\1\001", words, perl = TRUE)
      for (chars in seq(max(nchar(words)), 10L, by = -2L)) {
        wrapped <- gsub("\001", ", ", paste(unlist(lapply(words, function(w) strwrap(w, chars))), collapse = "\n"),
          fixed = TRUE)
        if (measure(wrapped, el) <= avail) break
      }
      plot$labels[[slot]] <- wrapped
    } else {
      # a statistics line too wide for the figure goes on two lines first
      # (never splitting a confidence interval), then shrinks if still needed
      two <- .split_plotmath(label, function(l) tryCatch(measure(l, el), error = function(e) Inf))
      if (!is.null(two)) {
        plot$labels[[slot]] <- two
        label <- two
        wid <- tryCatch(measure(label, el), error = function(e) NA_real_)
        if (!is.finite(wid) || wid <= avail) next
      }
      shrink <- max(0.75, avail / wid * 0.99)
      args <- list(ggplot2::element_text(size = el$size * shrink))
      names(args) <- paste0("plot.", slot)
      plot <- plot + do.call(ggplot2::theme, args)
    }
  }
  # crowded y breaks are thinned last, from the panel height left once the
  # titles have wrapped (a wrapped title takes height from the panel)
  if (isTRUE(thin) && !is.na(.thin_scale_index(plot))) {
    theme <- tryCatch(ggplot2::complete_theme(plot$theme), error = function(e) ggplot2::theme_get() + plot$theme)
    gt <- tryCatch(ggplot2::ggplotGrob(plot), error = function(e) NULL)
    plot <- .thin_y_breaks(plot, gt, theme, height)
  }
  plot
}

# The pairwise-test note that 'ggstatsplot' puts in the secondary axis title
# (right of the panel; above it when the plot is flipped) runs along the panel:
# too long for it, it goes on two lines first, then shrinks (down to 75%).
# When even that does not fit (a short panel), the note moves under the figure,
# into the caption, where the caption fitting wraps or shrinks it.
.fit_sec_title <- function(plot, gt, theme, measure, width, height) {
  if (is.null(gt)) return(plot)
  sc <- plot$scales$get_scales("y")
  label <- if (!is.null(sc) && !is.null(sc$secondary.axis)) sc$secondary.axis$name else NULL
  if (is.null(label) || inherits(label, "waiver") || is.function(label) ||
    (is.character(label) && !nzchar(paste(label, collapse = "")))) return(plot)
  flipped <- inherits(plot$coordinates, "CoordFlip")
  el <- ggplot2::calc_element(if (flipped) "axis.title.x.top" else "axis.title.y.right", theme)
  if (is.null(el) || inherits(el, "element_blank")) return(plot)
  cells <- gt$layout[grepl("^panel", gt$layout$name), , drop = FALSE]
  if (!nrow(cells)) return(plot)
  # the panel's own size is relative ("null" units): take the figure's size
  # minus the fixed rows (or columns) around the panels
  avail <- tryCatch(if (flipped) {
    out <- setdiff(seq_along(gt$widths), min(cells$l):max(cells$r))
    width - sum(vapply(out, function(i) grid::convertWidth(gt$widths[i], "in", valueOnly = TRUE), 0))
  } else {
    out <- setdiff(seq_along(gt$heights), min(cells$t):max(cells$b))
    height - sum(vapply(out, function(i) grid::convertHeight(gt$heights[i], "in", valueOnly = TRUE), 0))
  }, error = function(e) NA_real_)
  wid <- tryCatch(measure(label, el), error = function(e) NA_real_)
  if (!is.finite(avail) || !is.finite(wid) || wid <= avail) return(plot)
  one <- label
  if (!is.character(label)) {
    two <- .split_plotmath(label, function(l) tryCatch(measure(l, el), error = function(e) Inf))
    if (!is.null(two)) {
      label <- two
      wid <- tryCatch(measure(label, el), error = function(e) NA_real_)
    }
  }
  to_caption <- is.finite(wid) && wid * 0.75 > avail
  plot$scales <- plot$scales$clone()
  i <- which(vapply(plot$scales$scales, function(s) "y" %in% s$aesthetics, logical(1)))[1]
  new <- plot$scales$scales[[i]]$clone()
  axis <- rlang::env_clone(new$secondary.axis) # a copy: the caller's plot keeps its own note
  class(axis) <- class(new$secondary.axis)
  axis$name <- if (to_caption) NULL else label
  new$secondary.axis <- axis
  plot$scales$scales[[i]] <- new
  if (to_caption) {
    plot$labels$caption <- .join_caption(plot$labels$caption, one)
    return(plot + ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0.5)))
  }
  if (is.finite(wid) && wid > avail) {
    args <- list(ggplot2::element_text(size = el$size * max(0.75, avail / wid * 0.99)))
    names(args) <- if (flipped) "axis.title.x.top" else "axis.title.y.right"
    plot <- plot + do.call(ggplot2::theme, args)
  }
  plot
}

# The index of the y scale .thin_y_breaks() may thin, or NA: read from the
# plot alone (nothing is built), so a figure it cannot thin is never rebuilt.
.thin_scale_index <- function(plot) {
  if (!inherits(plot, "ggplot") || !inherits(plot$coordinates, "CoordCartesian") ||
    inherits(plot$coordinates, "CoordFlip") || !is.null(plot$coordinates$limits$y) ||
    !inherits(plot$facet, "FacetNull")) return(NA_integer_)
  i <- which(vapply(plot$scales$scales, function(s) "y" %in% s$aesthetics, logical(1)))[1]
  if (is.na(i)) return(NA_integer_)
  sc <- plot$scales$scales[[i]]
  br <- sc$breaks
  if (!is.numeric(br) || length(br) < 4L || anyNA(br)) return(NA_integer_)
  trans <- tryCatch(sc$get_transformation()$name, error = function(e) sc$trans$name)
  # a secondary axis that draws nothing (dup_axis(breaks = NULL, labels = NULL),
  # as the raincloud layout adds for its pairwise note) does not block thinning
  sec <- sc$secondary.axis
  blank_sec <- inherits(sec, "AxisSecondary") && is.null(sec$breaks) && is.null(sec$labels)
  if (!identical(trans, "identity") || !(inherits(sc$labels, "waiver") || is.function(sc$labels)) ||
    !(is.null(sec) || inherits(sec, "waiver") || blank_sec) ||
    !identical(sc$position %||% "left", "left")) return(NA_integer_)
  i
}

# Whole-number breaks of a short scale (1 to 10) are all labelled; in a short
# panel their labels crowd. When the labels would sit closer than 1.2 line
# heights (figure_lint() calls 1.2 crowded; thinning starts at 1.35, as its panel height is estimated), keep every k-th break or
# round numbers between the ends, always with both ends (1, 4, 7, 10; 0, 50,
# 100), and say so. Only evenly spaced explicit numeric breaks (those drawn,
# inside the axis range) of a plain left y axis are thinned, labelled by default
# or by a function that gives each kept break the label it had: never a scale
# with a vector of labels of its own, a transformed (log, reversed) or zoomed
# scale, a secondary axis that draws breaks or labels, or a facetted plot. If
# no step keeps both ends, the breaks stay and figure_lint() reports the
# crowding. The axis range is unchanged.
.thin_y_breaks <- function(plot, gt, theme, height, panel_h = NA_real_) {
  i <- .thin_scale_index(plot)
  if (is.null(gt) || is.na(i)) return(plot)
  sc <- plot$scales$scales[[i]]
  br <- sc$breaks
  # the breaks drawn: those inside the expanded range (ggplot2 drops the rest),
  # and that range as the span the panel height covers
  pp <- tryCatch(suppressWarnings(suppressMessages(ggplot2::ggplot_build(plot)))$layout$panel_params[[1]]$y,
    error = function(e) NULL)
  rng <- pp$continuous_range %||% pp$range$range
  if (!is.numeric(rng) || length(rng) != 2L || any(!is.finite(rng))) return(plot)
  inside <- br >= min(rng) - 1e-9 * diff(range(rng)) & br <= max(rng) + 1e-9 * diff(range(rng))
  # a label function sees the breaks as given: compared only when they are
  # given in order and all drawn, so its labels are the ones on the figure
  if (is.function(sc$labels) && (is.unsorted(br) || !all(inside))) return(plot)
  br <- sort(br[inside])
  if (length(br) < 4L) return(plot)
  d <- diff(br)
  if (any(abs(d - d[1]) > 1e-8 * max(1, abs(d[1])))) return(plot) # uneven: left for figure_lint()
  cells <- gt$layout[grepl("^panel", gt$layout$name), , drop = FALSE]
  if (!nrow(cells)) return(plot)
  if (!is.finite(panel_h)) panel_h <- tryCatch({
    out <- setdiff(seq_along(gt$heights), min(cells$t):max(cells$b))
    height - sum(vapply(out, function(j) grid::convertHeight(gt$heights[j], "in", valueOnly = TRUE), 0))
  }, error = function(e) NA_real_)
  el <- ggplot2::calc_element("axis.text.y.left", theme)
  if (!is.finite(panel_h) || is.null(el) || inherits(el, "element_blank")) return(plot)
  span <- diff(range(rng))
  if (!is.finite(span) || span <= 0) return(plot)
  # the size the axis numbers are drawn at (the panel's theme can differ from
  # it, e.g. a partial theme completed with ggplot2's default)
  line_h <- (.axis_text_size(gt) %||% el$size %||% 9) / 72
  per_step <- panel_h * d[1] / span # inches between neighbouring labels
  # 1.35, not lint's 1.2: the panel height here is an estimate (a few % off the drawn one)
  if (per_step >= 1.35 * line_h) return(plot)
  n <- length(br)
  # candidates that keep both ends: every k-th break (k dividing the steps:
  # 1, 4, 7, 10) or round numbers between the ends (0, 50, 100); the one with
  # the most labels that still fit
  fits <- function(b) length(b) >= 2L && panel_h * min(diff(b)) / span >= 1.35 * line_h
  steps <- 2:max(2L, n - 1L)
  cands <- lapply(steps[(n - 1L) %% steps == 0L], function(k) br[seq(1L, n, by = k)])
  for (m in seq_len(n - 2L) + 1L) {
    pr <- pretty(range(br), n = m)
    if (isTRUE(all.equal(range(pr), range(br))) && all(abs(diff(pr) - diff(pr)[1]) < 1e-8 * max(1, abs(diff(pr)[1])))) {
      cands[[length(cands) + 1L]] <- pr
    }
  }
  # a label function must give each kept break the label it had: one that
  # labels by position or by the whole vector (seq_along) would relabel them
  if (is.function(sc$labels)) {
    lab <- function(b) tryCatch(as.character(sc$labels(b)), error = function(e) NULL)
    orig <- lab(br)
    same <- function(b) {
      both <- lab(c(br, b))
      own <- lab(b)
      if (is.null(orig) || is.null(both) || is.null(own) || length(own) != length(b) ||
        length(both) != n + length(b)) return(FALSE)
      kept <- match(b, br)
      identical(both[seq_len(n)], orig) && identical(both[-seq_len(n)], own) &&
        identical(own[!is.na(kept)], orig[kept[!is.na(kept)]])
    }
    cands <- Filter(same, cands)
  }
  cands <- Filter(function(b) length(b) < n && fits(b), cands)
  if (!length(cands)) return(plot)
  best <- cands[[which.max(lengths(cands))]]
  new <- sc$clone()
  new$breaks <- best
  plot$scales <- plot$scales$clone()
  plot$scales$scales[[i]] <- new
  message("BetterGG: y-axis labels thinned to ", paste(format(new$breaks, trim = TRUE), collapse = ", "),
    " to fit the panel (save_figure(fit = FALSE) keeps every break).")
  plot
}

# Font size (pt) of the left y axis numbers as drawn in a plot's gtable; NULL
# when it cannot be read.
.axis_text_size <- function(gt) {
  i <- which(grepl("^axis-l", gt$layout$name))
  if (!length(i)) return(NULL)
  find <- function(x, fs = NULL, cex = 1, depth = 0L) {
    if (depth > 12L || is.null(x)) return(NULL)
    if (is.numeric(x$gp$fontsize) && length(x$gp$fontsize)) fs <- x$gp$fontsize[1]
    if (is.numeric(x$gp$cex) && length(x$gp$cex)) cex <- cex * x$gp$cex[1]
    if (inherits(x, "text") && length(x$label) && !is.null(fs)) return(fs * cex)
    kids <- c(if (inherits(x, "gTree")) x$children, if (inherits(x, "gtable")) x$grobs)
    for (k in kids) {
      r <- find(k, fs, cex, depth + 1L)
      if (!is.null(r)) return(r)
    }
    NULL
  }
  tryCatch(find(gt$grobs[[i[1]]]), error = function(e) NULL)
}

# A note added under an existing caption (plotmath or text) as a second line.
.join_caption <- function(old, note) {
  as_call <- function(x) if (is.expression(x)) x[[1]] else x
  if (is.null(old) || (is.character(old) && !nzchar(paste(old, collapse = "")))) return(note)
  if (is.character(old) && is.character(note)) return(paste(c(old, note), collapse = "\n"))
  as.expression(call("atop", as_call(old), as_call(note)))
}

# The off-screen device text is measured on: 'ragg', as when saving, unless the
# plot's font returns broken plotmath metrics in 'ragg' (see .ragg_plotmath_ok);
# then R's Cairo device, the one save_figure() falls back to for that font.
.measure_device <- function(file, width, height, plot) {
  if (.ragg_plotmath_ok(.plot_family(plot), 96)) {
    ragg::agg_png(file, width = width, height = height, units = "in", res = 96)
  } else {
    .cairo_raster("png")(file, width = width, height = height, res = 96)
  }
}
