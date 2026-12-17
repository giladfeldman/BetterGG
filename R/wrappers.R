# Each wrapper rebuilds the user's own call with ggstatsplot:: in front and
# evaluates it where the user wrote it, so tidy-eval arguments (bare names,
# !!, {{ }}) behave exactly as with ggstatsplot. The 'ggstatsplot' function is
# looked up when called, not when BetterGG is installed, so updating
# 'ggstatsplot' is enough to get its fixes.
.wrap <- function(name) {
  force(name)
  if (sub("^grouped_", "", name) == "ggbetweenstats") {
    own <- c(.es_own_args, "jitter.width", "jitter.height", "jitter.note")
    return(function(..., es.ci = TRUE, es.conf.level = 0.90, jitter.width = NULL, jitter.height = NULL,
                    jitter.note = TRUE) {
      .check_own_args(names(rlang::enquos(...)), own, name)
      .check_es_args(es.ci, es.conf.level)
      .check_jitter(jitter.width, jitter.height, jitter.note)
      res <- .call_ggstatsplot(name, sys.call(), parent.frame(), drop = own)
      plot <- .jitter_points(res$plot, res$given, jitter.width, jitter.height)
      jittered <- .any_jittered(plot)
      plot <- .place_all(plot, labels = FALSE, horizontal = FALSE, letters = res$letters, alpha = res$alpha)
      .jitter_note(.finish(plot, res$given, es.ci, es.conf.level), jittered, jitter.note)
    })
  }
  if (sub("^grouped_", "", name) == "ggscatterstats") {
    own <- c(.es_own_args, "jitter.note")
    return(function(..., es.ci = TRUE, es.conf.level = 0.90, jitter.note = TRUE) {
      .check_own_args(names(rlang::enquos(...)), own, name)
      .check_es_args(es.ci, es.conf.level)
      .check_jitter(NULL, NULL, jitter.note)
      res <- .call_ggstatsplot(name, sys.call(), parent.frame(), drop = own)
      .jitter_note(.finish(res$plot, res$given, es.ci, es.conf.level), .any_jittered(res$plot), jitter.note)
    })
  }
  function(..., es.ci = TRUE, es.conf.level = 0.90) {
    .check_own_args(names(rlang::enquos(...)), .es_own_args, name)
    .check_es_args(es.ci, es.conf.level)
    res <- .call_ggstatsplot(name, sys.call(), parent.frame(), drop = .es_own_args)
    plot <- res$plot
    if (sub("^grouped_", "", name) %in% c("ggbetweenstats", "ggwithinstats")) {
      plot <- .place_all(plot, labels = FALSE, horizontal = FALSE, letters = res$letters, alpha = res$alpha)
    }
    .finish(plot, res$given, es.ci, es.conf.level)
  }
}

# ggscatterstats' points: 'ggstatsplot' does not jitter them (point.width.jitter
# and point.height.jitter default to 0), so tied values (round amounts, a rating
# scale) stack in rows or columns. Where the user set neither, each axis whose
# values are tied gets the rain's rule (0.2 of the step of a scale with at most
# 15 values, else 1.5% of the range); untied values (aggregated data) are not
# moved. The jitter's seed is fixed (1123), as in the recipe. Only the drawing moves.
.jitter_scatter <- function(plot, given) {
  set_w <- "point.width.jitter" %in% given
  set_h <- "point.height.jitter" %in% given
  if (set_w && set_h) return(plot)
  rule <- .rain_layout_env$figure_rain_jitter
  one <- function(p) {
    if (!inherits(p, "ggplot") || is.null(p$mapping$x) || is.null(p$mapping$y)) return(p)
    xs <- p$data[[rlang::as_name(p$mapping$x)]]
    ys <- p$data[[rlang::as_name(p$mapping$y)]]
    moved <- FALSE
    p$layers <- lapply(p$layers, function(l) {
      if (!inherits(l$geom, "GeomPoint") || !inherits(l$position, "PositionJitter")) return(l)
      old <- l$position
      w <- if (set_w) old$width else rule(xs, 0)$height
      h <- if (set_h) old$height else rule(ys, 0)$height
      moved <<- moved || isTRUE(w > 0) || isTRUE(h > 0)
      new <- ggplot2::ggproto(NULL, l)
      # fixed seed: reproducible, as the recipe; no point is drawn past the data's ends
      new$position <- .rain_layout_env$figure_jitter(w, h, y.ends = .rain_layout_env$figure_ends(ys),
        x.ends = .rain_layout_env$figure_ends(xs))
      new
    })
    attr(p, "bgg_jittered") <- moved
    p
  }
  if (inherits(plot, "patchwork")) plot$patches$plots <- lapply(plot$patches$plots, one)
  one(plot)
}

# ggbetweenstats' points: 'ggstatsplot' jitters them sideways only, so tied
# values (a rating scale, round amounts) line up in rows. The same rule as the
# rain adds a little vertical jitter where values are tied (jitter.height),
# keeping 'ggstatsplot''s own seed and dodge; jitter.width replaces its width.
# (ggplot2 fixes that seed when 'ggstatsplot' builds the layer, so rebuilding
# the plot gives the same points, and random numbers are used as in 'ggstatsplot'.)
# Points the user styled through point.args are left alone.
.jitter_points <- function(plot, given, jitter.width = NULL, jitter.height = NULL) {
  if ("point.args" %in% given) {
    if (!is.null(jitter.width) || !is.null(jitter.height)) {
      warning("BetterGG: point.args is given, so jitter.width and jitter.height are ignored.", call. = FALSE)
    }
    return(plot)
  }
  one <- function(p) {
    if (!inherits(p, "ggplot") || is.null(p$mapping$y)) return(p)
    values <- p$data[[rlang::as_name(p$mapping$y)]]
    moved <- FALSE
    p$layers <- lapply(p$layers, function(l) {
      if (!inherits(l$geom, "GeomPoint") || !inherits(l$position, "PositionJitterdodge")) return(l)
      old <- l$position
      jit <- .rain_layout_env$figure_rain_jitter(values, old$jitter.width, jitter.width, jitter.height)
      moved <<- moved || jit$height > 0
      new <- ggplot2::ggproto(NULL, l)
      new$position <- .rain_layout_env$figure_jitter(jit$width, jit$height,
        y.ends = .rain_layout_env$figure_ends(values), dodge.width = old$dodge.width, seed = old$seed)
      new
    })
    attr(p, "bgg_jittered") <- moved
    p
  }
  if (inherits(plot, "patchwork")) plot$patches$plots <- lapply(plot$patches$plots, one)
  one(plot)
}

# Rebuild the call for ggstatsplot and evaluate it in the user's frame.
# `given` is the set of argument names the user supplied, resolved the way R
# resolves them (partial names, arguments forwarded through `...`), so a
# palette or theme the user chose is always recognised.
.call_ggstatsplot <- function(name, call, env, drop = character()) {
  fn <- getExportedValue("ggstatsplot", name)
  call[[1]] <- call("::", as.name("ggstatsplot"), as.name(name))
  for (d in intersect(drop, names(call))) call[[d]] <- NULL
  given <- names(match.call(fn, call, expand.dots = TRUE, envir = env))
  # grouped_* functions pass `...` on to the base function, which resolves
  # abbreviations (pal =, ggth =) against its own formals: do the same here.
  if (startsWith(name, "grouped_")) given <- .resolve_partial(given, sub("^grouped_", "", name))
  styled <- isTRUE(getOption("BetterGG.theme", TRUE)) && !"ggtheme" %in% given
  if (styled) {
    call$ggtheme <- theme_apa()
    style <- .rng_neutral(.style_args(sub("^grouped_", "", name)))
    for (nm in setdiff(names(style), given)) call[[nm]] <- style[[nm]]
  }
  if (sub("^grouped_", "", name) == "ggbetweenstats") .warn_var_equal(call, env)
  if (sub("^grouped_", "", name) == "ggscatterstats" && "point.args" %in% names(call) &&
    "position" %in% names(eval(call$point.args, env))) {
    stop("BetterGG: ggscatterstats() sets the point position itself; instead of point.args = ",
      "list(position = ...), use point.width.jitter = and point.height.jitter =.", call. = FALSE)
  }
  # pairwise.display = "letters" (BetterGG's own value): ggstatsplot computes
  # every pair ("all"); the brackets are then replaced by letters.
  letters <- FALSE
  if (sub("^grouped_", "", name) %in% c("ggbetweenstats", "ggwithinstats") && "pairwise.display" %in% names(call) &&
    identical(eval(call$pairwise.display, env), "letters")) {
    letters <- TRUE
    call$pairwise.display <- "all"
  }
  alpha <- if ("pairwise.alpha" %in% names(call)) eval(call$pairwise.alpha, env) else 0.05
  plot <- eval(call, env)
  .warn_missing_subtitle(call, env, plot)
  if (styled && sub("^grouped_", "", name) == "ggbetweenstats" && !"point.args" %in% given) {
    plot <- .soften_points(plot)
  }
  if (sub("^grouped_", "", name) == "ggscatterstats") plot <- .jitter_scatter(plot, given)
  list(plot = plot, given = c(given, if (styled) ".bgg_styled"), letters = letters, alpha = alpha)
}

# ggstatsplot catches an error in its statistics (e.g. performance::r2_bayes()
# dropping a grouping column named g) and draws the plot with no subtitle and no
# message. When the subtitle was asked for (the default), say it is missing.
.warn_missing_subtitle <- function(call, env, plot) {
  # grouped_* functions pass results.subtitle on through `...` to the base function
  base <- getExportedValue("ggstatsplot", sub("^grouped_", "", as.character(call[[1]][[3]])))
  if (!"results.subtitle" %in% names(formals(base))) return(invisible())
  wanted <- if ("results.subtitle" %in% names(call)) eval(call$results.subtitle, env) else formals(base)$results.subtitle
  panels <- if (inherits(plot, "patchwork")) c(plot$patches$plots, list(plot)) else list(plot)
  panels <- Filter(function(p) inherits(p, "ggplot"), panels)
  if (isTRUE(wanted) && any(vapply(panels, function(p) is.null(p$labels$subtitle), TRUE))) {
    warning("BetterGG: 'ggstatsplot' could not compute the statistics subtitle for this figure, ",
      "so it is drawn without one (with type = \"bayes\", a grouping column named g is a known cause; ",
      "rename the column).", call. = FALSE)
  }
}

# ggbetweenstats() takes var.equal only through `...` and never uses it: its
# parametric test is always Welch's (statsExpressions is called without it).
# Say so instead of letting var.equal = TRUE look as if it gave Student's t.
.warn_var_equal <- function(call, env) {
  if (!"var.equal" %in% names(call) || !isTRUE(eval(call$var.equal, env))) return(invisible())
  type <- if ("type" %in% names(call)) eval(call$type, env) else "parametric"
  # statsExpressions reads the type by its first letter: "p" is parametric
  if (!is.character(type) || !startsWith(type, "p")) return(invisible())
  warning("BetterGG: 'ggstatsplot' ignores var.equal = TRUE; this figure shows Welch's test ",
    "(and Games-Howell pairwise comparisons). recipe_betweenrain(var.equal = TRUE) draws ",
    "Student's t / Fisher's ANOVA.", call. = FALSE)
}

# The BetterGG points (softer, smaller) are set on ggstatsplot's own jittered
# point layer after the call, not passed as point.args: ggstatsplot's default
# point.args draws a random seed for the jitter, so supplying our own would
# shift the user's random-number stream (and the jitter) away from plain
# ggstatsplot's.
.soften_points <- function(plot) {
  one <- function(p) {
    if (!inherits(p, "ggplot")) return(p)
    p$layers <- lapply(p$layers, function(l) {
      if (!inherits(l$geom, "GeomPoint") || !inherits(l$position, "PositionJitterdodge")) return(l)
      new <- ggplot2::ggproto(NULL, l)
      new$aes_params <- utils::modifyList(l$aes_params, list(alpha = 0.6, size = 2.2))
      new
    })
    p
  }
  if (inherits(plot, "patchwork")) plot$patches$plots <- lapply(plot$patches$plots, one)
  one(plot)
}

# Expand unique partial argument names against the formals of ggstatsplot's
# `base` function, the way R matches them when the call reaches it.
.resolve_partial <- function(given, base) {
  formals_base <- setdiff(names(formals(getExportedValue("ggstatsplot", base))), "...")
  vapply(given, function(nm) {
    if (!nzchar(nm) || nm %in% formals_base) return(nm)
    hit <- formals_base[startsWith(formals_base, nm)]
    if (length(hit) == 1L) hit else nm
  }, "", USE.NAMES = FALSE)
}

# Evaluate `expr` without changing the random-number state, so a user's
# set.seed() gives exactly the same Bayesian/bootstrap results as calling
# 'ggstatsplot' directly.
.rng_neutral <- function(expr) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had) old <- get(".Random.seed", envir = globalenv())
  on.exit(if (had) assign(".Random.seed", old, envir = globalenv())
    else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv()))
  expr
}

# Drawing defaults of the BetterGG look (black mean marker, thin outlines).
# Each is used only when the user did not set that argument. The softer points
# are set afterwards by .soften_points().
.style_args <- function(base) {
  grey <- identical(getOption("BetterGG.palette", "nejm"), "grey")
  centre <- list(centrality.point.args = list(size = 4, colour = "black"))
  switch(base,
    ggbetweenstats = c(centre, list(
      violin.args = list(width = 0.55, alpha = 0.2, linewidth = 0.3,
        colour = if (grey) "black" else "grey40", na.rm = TRUE),
      boxplot.args = list(width = 0.22, alpha = 0, linewidth = 0.35, na.rm = TRUE)
    )),
    ggwithinstats = centre,
    # scatter: 'ggstatsplot''s colours and fit line, smaller points (owner's choice, 0.2.5);
    # tied values are jittered both ways afterwards (.jitter_scatter)
    ggscatterstats = list(point.args = list(size = 2, alpha = 0.4, stroke = 0)),
    list()
  )
}

# Palette (unless the user chose one), font of in-panel text, APA p-values.
.finish <- function(plot, given, es.ci = TRUE, es.conf.level = 0.90) {
  palette <- getOption("BetterGG.palette", "nejm")
  if (!any(c("palette", "package") %in% given)) {
    # greyscale: fill the violins in grey so groups differ by shade
    if (identical(palette, "grey")) plot <- .tint_violins(plot, alpha = 0.6)
    plot <- .apply_palette(plot, palette)
  }
  if (".bgg_styled" %in% given && !identical(bgg_font(), "")) plot <- .set_family(plot, bgg_font())
  if (isTRUE(getOption("BetterGG.apa", TRUE))) plot <- .corr_cells_apa(apa_p(plot))
  plot <- .es_ci(plot, es.ci, es.conf.level)
  plot <- .note_double_adjustment(plot)
  .side_counts_unlabelled(.crosses_under(plot))
}

# ggscatterstats()'s marginal histograms label their counts on axes about 1 cm
# long, where the tick labels collide. Drop those count breaks (as the recipe does).
.side_counts_unlabelled <- function(plot) {
  one <- function(p) {
    if (!inherits(p, c("ggside", "ggside::ggside")) || !requireNamespace("ggside", quietly = TRUE)) return(p)
    suppressMessages(p + ggside::scale_xsidey_continuous(breaks = NULL) +
      ggside::scale_ysidex_continuous(breaks = NULL))
  }
  if (inherits(plot, "patchwork")) plot$patches$plots <- lapply(plot$patches$plots, one)
  one(plot)
}

# Axis and legend labels of a correlation scale, APA style: no zero before the
# point (-1, -.5, 0, .5, 1).
.axis_no_zero <- function(x) sub("^(-?)0[.]", "\\1.", as.character(x))

# ggcorrmat() writes each coefficient as a rounded number (-0.87, 0.1): APA
# style drops the zero before the point of a correlation and keeps the
# decimals (-.87, .10).
.corr_cells_apa <- function(plot) {
  one <- function(p) {
    if (!inherits(p, "ggplot")) return(p)
    geom <- vapply(p$layers, function(l) class(l$geom)[1], "")
    text <- which(geom == "GeomText")
    if (!"GeomTile" %in% geom || length(text) != 1L) return(p)
    value <- p$layers[[text]]$aes_params$label
    if (!is.numeric(value)) return(p)
    # the decimals ggcorrmat() rounded to (its `digits`, kept with the plot)
    digits <- p$plot_env$digits
    if (!is.numeric(digits) || length(digits) != 1L || is.na(digits)) {
      shown <- format(value[!is.na(value)], scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
      digits <- max(2L, nchar(sub("^[^.]*[.]?", "", shown)))
    }
    old <- p$layers[[text]] # a variable: ggproto() resolves its parent lazily
    l <- ggplot2::ggproto(NULL, old)
    text_value <- formatC(value, format = "f", digits = digits)
    text_value <- sub("^-(0[.]0*)$", "\\1", text_value) # a value rounding to 0 has no sign
    l$aes_params$label <- ifelse(is.na(value), "", sub("^(-?)0[.]", "\\1.", text_value))
    p$layers[[text]] <- l
    # the colour legend is on the same correlation scale: -1, -.5, 0, .5, 1
    fill <- which(vapply(p$scales$scales, function(s) "fill" %in% s$aesthetics, logical(1)))
    if (length(fill) == 1L) {
      p$scales <- p$scales$clone() # scales are shared by reference with the original plot
      s <- p$scales$scales[[fill]]$clone()
      s$labels <- .axis_no_zero
      p$scales$scales[[fill]] <- s
    }
    p
  }
  if (inherits(plot, "patchwork")) plot$patches$plots <- lapply(plot$patches$plots, one)
  one(plot)
}

# ggcorrmat() draws its crosses (non-significant cells) in black over the
# coefficients, hiding them. Draw them in grey, under the numbers.
.crosses_under <- function(plot) {
  one <- function(p) {
    if (!inherits(p, "ggplot")) return(p)
    geom <- vapply(p$layers, function(l) class(l$geom)[1], "")
    text <- which(geom == "GeomText")
    cross <- which(geom == "GeomPoint" & vapply(p$layers, function(l) {
      isTRUE(l$aes_params$shape %in% c(4, "cross"))
    }, TRUE))
    if (!"GeomTile" %in% geom || length(text) != 1L || length(cross) != 1L || cross < text) return(p)
    old <- p$layers[[cross]] # a variable: ggproto() resolves its parent lazily
    l <- ggplot2::ggproto(NULL, old)
    l$aes_params$colour <- "grey60"
    p$layers <- append(p$layers[-cross], list(l), after = text - 1L)
    p
  }
  if (inherits(plot, "patchwork")) plot$patches$plots <- lapply(plot$patches$plots, one)
  one(plot)
}

#' 'ggstatsplot' functions with APA styling
#'
#' Same arguments and statistics as the 'ggstatsplot' function of the same
#' name (see its help page, e.g. [ggstatsplot::ggbetweenstats()]), with three
#' defaults changed, each of which you can switch off:
#'
#' * p-values in APA style ([apa_p()]); `options(BetterGG.apa = FALSE)`.
#' * the [theme_apa()] theme, unless you pass `ggtheme =`;
#'   `options(BetterGG.theme = FALSE)`.
#' * the NEJM palette ([bgg_palette()]), unless you pass `palette =`;
#'   `options(BetterGG.palette = "grey")`, `"okabe_ito"` or `"viridis"` to
#'   change it, `NULL` to keep 'ggstatsplot''s palette.
#'
#' 'ggstatsplot''s `ggbetweenstats()` always runs Welch's test and ignores
#' `var.equal = TRUE`; BetterGG warns when it is given. [recipe_betweenrain()]
#' honours it (Student's t / Fisher's ANOVA).
#'
#' `ggbetweenstats()`, `ggwithinstats()` (and their `grouped_*` versions)
#' also:
#'
#' * place the pairwise brackets in rows that never overlap one another or
#'   the data, with the y axis covering the data only;
#' * accept `pairwise.display = "letters"`: every pair as a compact letter
#'   display instead of brackets (see [ggbetweenrain()]);
#' * say in the pairwise note when Games-Howell p-values (already adjusted for
#'   all pairs) are adjusted a second time by `p.adjust.method`.
#'
#' In the subtitle and caption, numbers 'ggstatsplot' prints in scientific
#' notation get fixed decimals, and a one-sided confidence interval ending at
#' 1 is labelled as one-sided (see [apa_p()]).
#'
#' Bar and pie charts (`ggbarstats()`, `ggpiestats()` and their `grouped_*`
#' versions) also:
#'
#' * drop the percentage label of a segment below `min_label_percent` (the
#'   legend still names it), so labels of thin segments do not overlap;
#' * wrap legend labels (and the bar labels of the x axis) at `wrap_width`
#'   characters, and put the legend below the plot when a category name is
#'   longer than that;
#' * colour an ordered factor in scale order: a diverging red-grey-blue
#'   palette for an odd number of levels (a neutral middle), a sequential blue
#'   palette otherwise (greyscale: a grey ramp), when it has at most 11 levels
#'   (a rating scale); a longer ordered factor is coloured as unordered.
#'   Unordered factors keep the categorical palette, or a longer qualitative
#'   palette (`hcl.colors(n, "Dark 3")`) when they have more categories than it
#'   has colours (before, more than 8 categories under the NEJM palette was an
#'   error).
#'
#' **Confidence intervals of effect sizes.** Every effect size printed in a
#' subtitle carries its confidence interval; `es.ci = FALSE` removes the
#' intervals (subtitle and caption). The interval of an ANOVA's eta or omega
#' squared is drawn two-sided at `es.conf.level` (default 90%), recomputed
#' with 'effectsize' from the F test 'ggstatsplot' ran: the F test is
#' one-sided, so a two-sided 90% interval excludes 0 exactly when
#' \emph{p} < .05 and its lower bound equals the one-sided 95% bound
#' 'ggstatsplot' prints, while its upper bound is informative instead of 1.00
#' (Lakens, 2014). (A repeated-measures omega squared, whose estimate needs
#' the model's sums of squares, keeps 'ggstatsplot''s one-sided interval,
#' marked one-sided.) Cramer's V of a chi-squared test of association (also a
#' one-sided test) gets the same two-sided `es.conf.level` interval, recomputed
#' from the figure's table. (A one-way goodness-of-fit test, as in a pie or
#' bar chart without \code{y}, keeps 'ggstatsplot''s interval, at its level
#' and sidedness as labelled.) Other effect sizes (d, g, r, ...) keep
#' 'ggstatsplot''s interval at its `conf.level` (default 95%). [bettergg_stats()] returns the
#' redrawn interval.
#'
#' @param ... Passed to the 'ggstatsplot' function of the same name.
#' @param es.ci Print the confidence intervals of the effect sizes (default
#'   `TRUE`).
#' @param es.conf.level Level of the two-sided interval drawn for an ANOVA's
#'   eta or omega squared and for Cramer's V of a test of association
#'   (default `0.90`; see above).
#' @param jitter.width,jitter.height `ggbetweenstats()`: the points' jitter.
#'   'ggstatsplot' jitters them sideways only, so tied values (a rating scale,
#'   round amounts) line up in rows; BetterGG adds a little vertical jitter
#'   where values are tied (`jitter.height = NULL`: 0.2 of the step of a scale
#'   with at most 15 values, else 1.5% of the range; `0` for none), keeping
#'   'ggstatsplot''s seed. `jitter.width` replaces its sideways width. Ignored
#'   when you give `point.args`. Only the drawing moves, and never past the
#'   lowest or highest value. (`ggscatterstats()` jitters tied values on each
#'   axis by the same rule, unless you set `point.width.jitter` and
#'   `point.height.jitter`.)
#' @param jitter.note `ggbetweenstats()`, `ggscatterstats()` and their grouped
#'   versions: print a very small note under the figure when BetterGG moved
#'   points where values tie ("Points jittered where values are tied;
#'   statistics use the raw values."; default `TRUE`; `FALSE` leaves it out).
#' @param min_label_percent Bar and pie charts: segments below this
#'   percentage get no label (default 5; 0 labels every non-empty segment).
#' @param wrap_width Bar and pie charts: wrap category labels at this many
#'   characters (default 40).
#' @return A `ggplot` (or `patchwork`) object.
#' @name ggstatsplot-apa
#' @examples
#' library(BetterGG)
#' ggbetweenstats(mtcars, cyl, mpg)
NULL

#' @rdname ggstatsplot-apa
#' @export
ggbetweenstats <- .wrap("ggbetweenstats")
#' @rdname ggstatsplot-apa
#' @export
ggwithinstats <- .wrap("ggwithinstats")
#' @rdname ggstatsplot-apa
#' @export
ggscatterstats <- .wrap("ggscatterstats")
#' @rdname ggstatsplot-apa
#' @export
gghistostats <- .wrap("gghistostats")
#' @rdname ggstatsplot-apa
#' @export
ggdotplotstats <- .wrap("ggdotplotstats")
#' @rdname ggstatsplot-apa
#' @export
ggpiestats <- .wrap_categorical("ggpiestats")
#' @rdname ggstatsplot-apa
#' @export
ggbarstats <- .wrap_categorical("ggbarstats")
#' @rdname ggstatsplot-apa
#' @export
ggcoefstats <- .wrap("ggcoefstats")
#' @rdname ggstatsplot-apa
#' @export
grouped_ggbetweenstats <- .wrap("grouped_ggbetweenstats")
#' @rdname ggstatsplot-apa
#' @export
grouped_ggwithinstats <- .wrap("grouped_ggwithinstats")
#' @rdname ggstatsplot-apa
#' @export
grouped_ggscatterstats <- .wrap("grouped_ggscatterstats")
#' @rdname ggstatsplot-apa
#' @export
grouped_gghistostats <- .wrap("grouped_gghistostats")
#' @rdname ggstatsplot-apa
#' @export
grouped_ggdotplotstats <- .wrap("grouped_ggdotplotstats")
#' @rdname ggstatsplot-apa
#' @export
grouped_ggpiestats <- .wrap_categorical("grouped_ggpiestats")
#' @rdname ggstatsplot-apa
#' @export
grouped_ggbarstats <- .wrap_categorical("grouped_ggbarstats")
#' @rdname ggstatsplot-apa
#' @export
ggcorrmat <- .wrap("ggcorrmat")
#' @rdname ggstatsplot-apa
#' @export
grouped_ggcorrmat <- .wrap("grouped_ggcorrmat")

# Fill ggstatsplot's (empty) violins in the group colour, and give the plot a
# fill scale cloned from its colour scale so the palette swap can recolour it.
.tint_violins <- function(plot, alpha) {
  one <- function(p) {
    if (!inherits(p, "ggplot") || !any(vapply(p$layers, function(l) inherits(l$geom, "GeomViolin"), TRUE))) {
      return(p)
    }
    x <- p$mapping$x
    p$layers <- lapply(p$layers, function(l) {
      if (!inherits(l$geom, "GeomViolin")) return(l)
      n <- ggplot2::ggproto(NULL, l)
      keep <- as.list(l$mapping)
      keep$fill <- x
      n$mapping <- ggplot2::aes(!!!keep)
      n$aes_params$alpha <- alpha
      n
    })
    .add_fill_scale(p)
  }
  if (inherits(plot, "patchwork")) plot$patches$plots <- lapply(plot$patches$plots, one)
  one(plot)
}

# A separate fill scale with the colour scale's settings (only if missing).
.add_fill_scale <- function(p) {
  sc <- p$scales$get_scales("colour")
  if (is.null(sc) || !is.null(p$scales$get_scales("fill"))) return(p)
  f <- sc$clone()
  f$aesthetics <- "fill"
  suppressMessages(p + f)
}
