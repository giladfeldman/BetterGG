#' Raincloud plots with 'ggstatsplot' statistics
#'
#' `ggbetweenrain()` and `ggwithinrain()` take the same arguments as
#' [ggstatsplot::ggbetweenstats()] and [ggstatsplot::ggwithinstats()] and
#' return the same plot (subtitle, Bayesian caption, pairwise brackets,
#' centrality labels, theme) with the violin, box and points redrawn as a
#' raincloud: a half-density "cloud", a narrow box, and the raw data as "rain".
#'
#' The statistics are not recomputed here: 'ggstatsplot' builds the plot and
#' only its drawing layers are replaced, so every number on the plot is the
#' number 'ggstatsplot' reports for the same call.
#'
#' @param ... Passed to [ggstatsplot::ggbetweenstats()] /
#'   [ggstatsplot::ggwithinstats()].
#' @param cloud.args,box.args,rain.args Lists of arguments for the cloud
#'   ([ggdist::stat_slab()]), the box ([ggplot2::geom_boxplot()]) and the rain
#'   ([ggplot2::geom_point()], e.g. `list(size = 2, alpha = 0.4)`).
#' @param orientation `"vertical"` (default, like 'ggstatsplot') or
#'   `"horizontal"` (groups on the y axis, clouds above the rain).
#' @param y.limits Optional response scale, e.g. `c(1, 7)` for a 1-7 rating
#'   scale: the y axis covers it (a tick at every whole number of a short
#'   scale) and the brackets and labels are placed outside it. Use this
#'   instead of adding `scale_y_continuous(limits = ...)`, which removes every
#'   bracket above the limits (and the pairwise note). An error if the data
#'   run outside it.
#' @details
#' **Layout.** The rain is jittered inside a lane of fixed width beside the
#' box (the same in every figure, so it never reaches the neighbouring group's
#' cloud) and, where values are tied (a rating scale, round amounts), a little
#' up and down, so ties show as a small cloud and never as a line
#' (`jitter.width`, `jitter.height`). Only the drawing moves; every statistic
#' uses the exact values. The jitter's seed is fixed, so every run draws the
#' same picture and the session's random numbers are not touched.
#' Within-subjects points are spread by their place in the condition (no
#' random numbers), and each subject's line joins its own points. The
#' labels of the group centres (ggstatsplot's own) sit in one row under the
#' data, every second one a row lower when the groups are close. Pairwise
#' brackets sit in rows above the data: brackets that share no group share a
#' row, and the rows are spaced for their labels (they never overlap one
#' another or the data). The y axis covers the data (or `y.limits`), not the
#' rows of brackets. The space is reserved for a panel at least about 9 cm
#' tall; with many brackets in a smaller figure, draw it taller or use
#' letters.
#'
#' **Letters.** `pairwise.display = "letters"` (passed with the other
#' 'ggstatsplot' arguments) shows every pairwise comparison as a compact
#' letter display above the groups instead of brackets: groups sharing a
#' letter do not differ at `pairwise.alpha` (default .05). The letters come
#' from the adjusted p-values 'ggstatsplot' computes for all pairs (see
#' [pairwise_letters()]); the note on the right names the test and the
#' adjustment. Also for [ggbetweenstats()], [ggwithinstats()] and the
#' `grouped_*` versions.
#'
#' **Games-Howell and Holm.** With `type = "parametric"` (Welch's ANOVA), the
#' pairwise test of 'ggstatsplot' is Games-Howell, whose p-values are already
#' adjusted for all pairs (studentized range), and `p.adjust.method` (default
#' `"holm"`) is then applied to them a second time. The result is labelled
#' "Holm-adj." but is doubly adjusted and conservative. BetterGG keeps
#' 'ggstatsplot''s numbers and says so in the pairwise note ("Games-Howell
#' (already family-wise), then Holm"). For Games-Howell adjusted once, pass
#' `p.adjust.method = "none"` (the labels then read "unadj.", but the
#' Games-Howell p-values are family-wise adjusted).
#' @param jitter.width Half-width of the rain's sideways jitter, in units of the
#'   distance between groups (default `NULL`: 0.11, a lane clear of the box and
#'   the neighbouring cloud).
#' @param jitter.height Half-height of the vertical jitter, in units of the
#'   outcome (default `NULL`: automatic, only where values are tied: 0.2 of the
#'   step of a scale with at most 15 values, else 1.5% of the range; `0` draws
#'   every point at its exact value). A point is never drawn past the scale's
#'   ends (`y.limits`, else the lowest and highest value): tied values at an
#'   end spread inward only.
#' @param jitter.note Print a very small note under the figure when points
#'   were moved up or down ("Points jittered where values are tied; statistics
#'   use the raw values."; default `TRUE`). Grouped figures print it once,
#'   under the whole figure.
#' @param es.ci,es.conf.level Confidence intervals of the effect sizes: see
#'   [ggstatsplot-apa] (`es.ci = FALSE` prints none; an ANOVA's eta or omega
#'   squared gets a two-sided 90% interval by default).
#' @return A `ggplot` object.
#' @examples
#' ggbetweenrain(mtcars, cyl, mpg)
#' ggbetweenrain(mtcars, cyl, mpg, pairwise.display = "letters")
#' ggwithinrain(ggstatsplot::bugs_long, condition, desire, subject.id = subject)
#' @export
ggbetweenrain <- function(..., cloud.args = list(), box.args = list(),
                          rain.args = list(), orientation = c("vertical", "horizontal"), y.limits = NULL,
                          es.ci = TRUE, es.conf.level = 0.90, jitter.width = NULL, jitter.height = NULL,
                          jitter.note = TRUE) {
  .check_own_args(names(rlang::enquos(...)), .rain_own_args, "ggbetweenstats")
  .check_jitter(jitter.width, jitter.height, jitter.note)
  res <- .call_ggstatsplot("ggbetweenstats", sys.call(), parent.frame(), drop = .rain_own_args)
  plot <- .to_raincloud(res$plot, paired = FALSE, cloud.args, box.args, rain.args, match.arg(orientation),
    y.limits = y.limits, letters = res$letters, alpha = res$alpha,
    jitter.width = jitter.width, jitter.height = jitter.height)
  .check_es_args(es.ci, es.conf.level)
  .jitter_note(.finish(plot, res$given, es.ci, es.conf.level), attr(plot, "bgg_jittered"), jitter.note)
}

#' @rdname ggbetweenrain
#' @export
ggwithinrain <- function(..., cloud.args = list(), box.args = list(),
                         rain.args = list(), orientation = c("vertical", "horizontal"), y.limits = NULL,
                          es.ci = TRUE, es.conf.level = 0.90, jitter.width = NULL, jitter.height = NULL,
                          jitter.note = TRUE) {
  .check_own_args(names(rlang::enquos(...)), .rain_own_args, "ggwithinstats")
  .check_jitter(jitter.width, jitter.height, jitter.note)
  res <- .call_ggstatsplot("ggwithinstats", sys.call(), parent.frame(), drop = .rain_own_args)
  plot <- .to_raincloud(res$plot, paired = TRUE, cloud.args, box.args, rain.args, match.arg(orientation),
    y.limits = y.limits, letters = res$letters, alpha = res$alpha,
    jitter.width = jitter.width, jitter.height = jitter.height)
  .check_es_args(es.ci, es.conf.level)
  .jitter_note(.finish(plot, res$given, es.ci, es.conf.level), attr(plot, "bgg_jittered"), jitter.note)
}

#' @rdname ggbetweenrain
#' @param data,grouping.var,plotgrid.args,annotation.args As in
#'   [ggstatsplot::grouped_ggbetweenstats()]: one raincloud per level of
#'   `grouping.var`, titled by the level, combined with
#'   [ggstatsplot::combine_plots()].
#' @export
grouped_ggbetweenrain <- function(data, ..., grouping.var, plotgrid.args = list(),
                                  annotation.args = list(), cloud.args = list(), box.args = list(),
                                  rain.args = list(), orientation = c("vertical", "horizontal"),
                                  y.limits = NULL, es.ci = TRUE, es.conf.level = 0.90,
                                  jitter.width = NULL, jitter.height = NULL, jitter.note = TRUE) {
  .grouped_rain("ggbetweenstats", FALSE, match.call(), parent.frame(), data,
    rlang::enquo(grouping.var), plotgrid.args, annotation.args,
    cloud.args, box.args, rain.args, match.arg(orientation), y.limits, es.ci, es.conf.level,
    jitter.width, jitter.height, jitter.note)
}

#' @rdname ggbetweenrain
#' @export
grouped_ggwithinrain <- function(data, ..., grouping.var, plotgrid.args = list(),
                                 annotation.args = list(), cloud.args = list(), box.args = list(),
                                 rain.args = list(), orientation = c("vertical", "horizontal"),
                                 y.limits = NULL, es.ci = TRUE, es.conf.level = 0.90,
                                 jitter.width = NULL, jitter.height = NULL, jitter.note = TRUE) {
  .grouped_rain("ggwithinstats", TRUE, match.call(), parent.frame(), data,
    rlang::enquo(grouping.var), plotgrid.args, annotation.args,
    cloud.args, box.args, rain.args, match.arg(orientation), y.limits, es.ci, es.conf.level,
    jitter.width, jitter.height, jitter.note)
}

# One panel per level, titled by the level, combined with
# ggstatsplot::combine_plots() -- the same panel logic as ggstatsplot's
# grouped_* functions. Each panel re-runs the user's own call on that level's
# rows, so tidy-eval arguments keep working.
.grouped_rain <- function(upstream, paired, call, env, data, gv, plotgrid.args,
                          annotation.args, cloud.args, box.args, rain.args, orientation, y.limits = NULL,
                          es.ci = TRUE, es.conf.level = 0.90, jitter.width = NULL, jitter.height = NULL,
                          jitter.note = TRUE) {
  .check_es_args(es.ci, es.conf.level)
  .check_jitter(jitter.width, jitter.height, jitter.note)
  data <- dplyr::filter(data, !is.na(!!gv))
  levels <- unique(dplyr::pull(data, !!gv))
  levels <- if (is.factor(levels)) levels(droplevels(levels)) else sort(levels)
  drop <- c("grouping.var", "plotgrid.args", "annotation.args", .rain_own_args)
  .check_own_args(names(call), drop, upstream)
  given <- NULL
  jittered <- FALSE
  # panels side by side are narrower: as many columns as combine_plots() draws
  ncol <- plotgrid.args$ncol %||% if (!is.null(plotgrid.args$nrow)) ceiling(length(levels) / plotgrid.args$nrow) else
    ceiling(sqrt(length(levels)))
  plots <- lapply(levels, function(lv) {
    cl <- call
    cl$data <- dplyr::filter(data, !!gv == lv)
    cl$title <- as.character(lv)
    res <- .call_ggstatsplot(upstream, cl, env, drop = drop)
    given <<- res$given
    panel <- .to_raincloud(res$plot, paired, cloud.args, box.args, rain.args, orientation,
      y.limits = y.limits, letters = res$letters, alpha = res$alpha, width = 150 / ncol,
      jitter.width = jitter.width, jitter.height = jitter.height)
    jittered <<- jittered || isTRUE(attr(panel, "bgg_jittered"))
    panel
  })
  # one jitter note for the whole figure, under it
  if (jittered && isTRUE(jitter.note)) annotation.args <- .note_annotation(annotation.args)
  combined <- ggstatsplot::combine_plots(plots, plotgrid.args = plotgrid.args, annotation.args = annotation.args)
  .finish(combined, given, es.ci, es.conf.level)
}

.default_rain_args <- list(
  cloud = list(adjust = 1, width = 0.5, justification = -0.25, alpha = 0.5, normalize = "groups"),
  box = list(width = 0.12, alpha = 0.6, outlier.shape = NA, na.rm = TRUE),
  # Rain: jittered points of one size in every figure (between and within).
  rain_between = list(size = 1.6, alpha = 0.5, stroke = 0, na.rm = TRUE),
  rain_within = list(size = 1.6, alpha = 0.5, stroke = 0, na.rm = TRUE)
)

# The rain lane: centred 0.22 left of the box, 0.11 either side (clear of the
# box, half-width 0.06, and of the previous group's cloud, which ends 0.425
# before this group).
.rain_nudge <- -0.22
.rain_lane <- 0.11

# Arguments of the 0.2.x dot layout ('ggdist' stat_dots) that the jittered rain
# no longer takes.
.old_dots_args <- c("binwidth", "layout", "overflow", "side", "justification", "scale", "dotsize",
  "stackratio", "quantiles")


.rain_point_args <- function(defaults, rain.args) {
  old <- intersect(names(rain.args), .old_dots_args)
  if (length(old)) {
    warning("BetterGG: the rain is now jittered points (geom_point); ignoring rain.args ",
      paste(old, collapse = ", "), " of the earlier dot layout.", call. = FALSE)
    rain.args <- rain.args[setdiff(names(rain.args), old)]
  }
  utils::modifyList(defaults, rain.args)
}

.rain_own_args <- c("cloud.args", "box.args", "rain.args", "orientation", "y.limits", "es.ci", "es.conf.level",
  "jitter.width", "jitter.height", "jitter.note")

# BetterGG's own arguments come after `...`, where R does not match partial
# names; an abbreviation would otherwise be silently ignored. A name that is an
# argument of the wrapped 'ggstatsplot' function (`y` beside `y.limits`) is
# that argument, not an abbreviation.
.check_own_args <- function(supplied, own, upstream = NULL) {
  upstream_args <- if (is.null(upstream)) character() else names(formals(getExportedValue("ggstatsplot", upstream)))
  supplied <- setdiff(supplied, c("", own, upstream_args))
  for (nm in supplied) {
    hit <- own[startsWith(own, nm)]
    if (length(hit)) {
      stop("BetterGG: argument '", nm, "' looks like an abbreviation of '", hit[1],
        "'; please write it in full.", call. = FALSE)
    }
  }
  invisible(TRUE)
}

#' @importFrom rlang .data
NULL

.to_raincloud <- function(plot, paired, cloud.args, box.args, rain.args, orientation,
                          y.limits = NULL, letters = FALSE, alpha = 0.05, width = 150,
                          jitter.width = NULL, jitter.height = NULL) {
  .check_reserved(c(".bgg_rain_x", ".bgg_rain_y"), names(plot$data))
  geoms <- vapply(plot$layers, function(l) class(l$geom)[1], "")
  own_data <- vapply(plot$layers, function(l) is.data.frame(l$data), logical(1))

  # ggstatsplot's own drawing layers inherit the plot data; its centrality
  # point/label/path layers carry their own data frame and are kept.
  raw_points <- geoms == "GeomPoint" & !own_data
  raw_paths <- geoms == "GeomPath" & !own_data
  drawing <- geoms %in% c("GeomViolin", "GeomBoxplot") | raw_points
  if (!any(geoms == "GeomViolin") || !any(raw_points)) {
    stop("BetterGG: unexpected ggstatsplot layer structure; cannot build the raincloud.", call. = FALSE)
  }

  x <- plot$mapping$x

  cloud <- list(do.call(
    ggdist::stat_slab,
    c(list(mapping = ggplot2::aes(fill = !!x, group = !!x), colour = NA),
      utils::modifyList(.default_rain_args$cloud, cloud.args))
  ))
  box <- do.call(
    ggplot2::geom_boxplot,
    c(list(mapping = ggplot2::aes(group = !!x)), utils::modifyList(.default_rain_args$box, box.args))
  )

  if (paired) {
    # With two conditions the first one is mirrored (cloud outside on the
    # left, rain on the inside) so each subject's line joins the two inner
    # rains instead of crossing a cloud.
    xname <- rlang::as_name(x)
    lv <- levels(droplevels(factor(plot$data[[xname]])))
    mirror <- length(lv) == 2L
    xpos <- match(as.character(plot$data[[xname]]), lv)
    yname <- rlang::as_name(plot$mapping$y)
    jitter <- .rain_layout_env$figure_rain_jitter(plot$data[[yname]], .rain_lane, jitter.width, jitter.height)
    index <- stats::ave(seq_along(xpos), xpos, FUN = seq_along)
    spread <- .rain_layout_env$figure_rain_spread(index, jitter$width, jitter$height)
    plot$data$.bgg_rain_x <- xpos + ifelse(mirror & xpos == 1L, -.rain_nudge, .rain_nudge) + spread$x
    ends <- y.limits %||% range(plot$data[[yname]], na.rm = TRUE)
    plot$data$.bgg_rain_y <- .rain_layout_env$figure_inside(plot$data[[yname]] + spread$y, ends[1], ends[2],
      plot$data[[yname]])

    rain <- do.call(
      ggplot2::geom_point,
      c(list(mapping = ggplot2::aes(x = .data$.bgg_rain_x, y = .data$.bgg_rain_y, colour = !!x)),
        .rain_point_args(.default_rain_args$rain_within, rain.args))
    )
    # keep each subject's line attached to its (moved) points
    plot$layers[raw_paths] <- lapply(plot$layers[raw_paths], function(l) {
      new <- ggplot2::ggproto(NULL, l)
      new$mapping <- ggplot2::aes(x = .data$.bgg_rain_x, y = .data$.bgg_rain_y)
      new
    })
    if (mirror) {
      first <- function(d) d[as.character(d[[xname]]) == lv[1], , drop = FALSE]
      rest <- function(d) d[as.character(d[[xname]]) != lv[1], , drop = FALSE]
      # the mirror's side and offset win over user cloud.args
      left_args <- utils::modifyList(
        utils::modifyList(.default_rain_args$cloud, cloud.args),
        list(side = "left", justification = 1.25)
      )
      cloud <- list(
        do.call(ggdist::stat_slab, c(list(mapping = ggplot2::aes(fill = !!x, group = !!x),
          data = first, colour = NA), left_args)),
        do.call(ggdist::stat_slab, c(list(mapping = ggplot2::aes(fill = !!x, group = !!x),
          data = rest, colour = NA), utils::modifyList(.default_rain_args$cloud, cloud.args)))
      )
    }
  } else {
    # jittered points in a lane left of the box; colour (not fill), so the
    # greyscale palette draws them in its darker greys
    xname <- rlang::as_name(x)
    lv <- levels(droplevels(factor(plot$data[[xname]])))
    plot$data$.bgg_rain_x <- match(as.character(plot$data[[xname]]), lv) + .rain_nudge
    jitter <- .rain_layout_env$figure_rain_jitter(plot$data[[rlang::as_name(plot$mapping$y)]], .rain_lane,
      jitter.width, jitter.height)
    rain <- do.call(
      ggplot2::geom_point,
      c(list(mapping = ggplot2::aes(x = .data$.bgg_rain_x, colour = !!x),
        position = .rain_layout_env$figure_jitter(jitter$width, jitter$height,
          y.ends = .rain_layout_env$figure_ends(plot$data[[rlang::as_name(plot$mapping$y)]], y.limits))),
        .rain_point_args(.default_rain_args$rain_between, rain.args))
    )
  }

  plot$layers <- c(cloud, list(rain, box), plot$layers[!drawing])
  plot <- .place_statistics(plot, labels = TRUE, horizontal = orientation == "horizontal",
    y.limits = y.limits, letters = letters, alpha = alpha, width = width)
  plot <- .fill_like_colour(plot)
  if (orientation == "horizontal") plot <- plot + ggplot2::coord_flip()
  attr(plot, "bgg_jittered") <- jitter$height > 0
  plot
}

# ggstatsplot sets the colour palette only; give the fills their own scale
# with the same settings, so cloud and rain share the group colours (and the
# greyscale option can use lighter fills than outlines).
.fill_like_colour <- function(plot) .add_fill_scale(plot)
