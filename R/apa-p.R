#' Format p-values in APA style
#'
#' Three decimals without a leading zero (`.046`), `< .001` below .001, and
#' `> .999` above .999.
#'
#' @param p Numeric vector of p-values.
#' @param digits Number of decimals (default 3).
#' @return A list with `op` (`"=="`, `"<"` or `">"`) and `value` (character),
#'   one element per p-value.
#' @examples
#' apa_p_value(c(0.0456, 0.0004, 0.9999))
#' @export
apa_p_value <- function(p, digits = 3L) {
  floor_p <- 10^-digits
  lapply(p, function(x) {
    if (is.na(x)) return(list(op = "==", value = "NA"))
    if (x < floor_p) {
      return(list(op = "<", value = .no_lead_zero(formatC(floor_p, format = "f", digits = digits))))
    }
    if (x > 1 - floor_p) {
      return(list(op = ">", value = .no_lead_zero(formatC(1 - floor_p, format = "f", digits = digits))))
    }
    list(op = "==", value = .no_lead_zero(formatC(x, format = "f", digits = digits)))
  })
}

.no_lead_zero <- function(s) sub("^0\\.", ".", s)

#' Convert the p-values on a 'ggstatsplot' plot to APA style
#'
#' Rewrites every `p = ...` shown on the plot: the subtitle, the pairwise
#' comparison brackets, and per-row labels (pie/bar proportion tests,
#' regression coefficient labels). Grouped plots are handled panel by panel.
#'
#' In the subtitle and caption it also writes any other number that
#' 'ggstatsplot' shows in scientific notation (an effect size such as
#' `1.14e-03`) with fixed decimals (two, or three when two would show 0.00),
#' from the exact value when it is stored with the plot; and it marks a
#' confidence interval that ends at exactly 1 (the one-sided intervals of
#' omega/eta/epsilon squared and Cramer's V that 'effectsize' computes by
#' default) as one-sided: `CI95%, one-sided [0.04, 1.00]`.
#'
#' Each new value is computed from the exact p-value that 'ggstatsplot' stored
#' with the plot. Before replacing, the function checks that this exact value
#' rounds to the text currently shown; if it does not (or cannot be found),
#' that label is left unchanged and a warning names it.
#'
#' @param plot A plot returned by a 'ggstatsplot' function.
#' @param digits Number of decimals (default 3).
#' @return The same plot with APA-style p-values.
#' @export
apa_p <- function(plot, digits = 3L) {
  if (inherits(plot, "patchwork") && length(plot$patches$plots)) {
    plot$patches$plots <- lapply(plot$patches$plots, apa_p, digits = digits)
  }
  if (!inherits(plot, "ggplot")) return(plot)

  stats <- if (inherits(plot, "patchwork")) .stats_of_single(plot) else ggstatsplot::extract_stats(plot)

  # 1. subtitle (and caption, in case a frequentist test sits there)
  for (slot in c("subtitle", "caption")) {
    lab <- plot$labels[[slot]]
    src <- stats[[paste0(slot, "_data")]]
    if (!is.null(lab) && .has_p(lab)) {
      raw <- if (!is.null(src) && "p.value" %in% names(src)) src$p.value[1] else NA_real_
      plot$labels[[slot]] <- .rewrite(lab, raw, digits, where = slot)
    }
    if (!is.null(plot$labels[[slot]])) plot$labels[[slot]] <- .fixed_numbers(plot$labels[[slot]], src)
  }

  # 2. layers: pairwise brackets and per-row labels
  mpc <- stats$pairwise_comparisons_data
  plot$layers <- lapply(plot$layers, function(layer) {
    ann <- layer$stat_params$annotations
    data <- layer$data
    touch_ann <- !is.null(ann) && any(vapply(ann, .has_p, logical(1)))
    touch_data <- is.data.frame(data) && "p.value" %in% names(data) &&
      any(vapply(data, function(col) any(vapply(col, .has_p, logical(1))), logical(1)))
    if (!touch_ann && !touch_data) return(layer)

    new <- ggplot2::ggproto(NULL, layer) # copy: layers are shared by reference
    if (touch_ann) {
      raws <- .bracket_p(layer$stat_params$comparisons, mpc, length(ann))
      params <- layer$stat_params
      params$annotations <- vapply(
        seq_along(ann),
        function(i) .rewrite(ann[[i]], raws[i], digits, where = "pairwise comparison"),
        character(1)
      )
      new$stat_params <- params
    }
    if (touch_data) {
      for (col in names(data)) {
        if (!any(vapply(data[[col]], .has_p, logical(1)))) next
        out <- lapply(seq_len(nrow(data)), function(i) {
          if (!.has_p(data[[col]][[i]])) return(data[[col]][[i]])
          .rewrite(data[[col]][[i]], data$p.value[i], digits, where = paste0("label (", col, ")"))
        })
        data[[col]] <- if (is.character(data[[col]])) unlist(out) else out
      }
      new$data <- data
    }
    new
  })
  plot
}

# Exact p-value for each bracket. ggstatsplot draws brackets only for the
# comparisons it displays (by default the significant ones), so match each
# bracket to its row by the two group names, never by position.
.bracket_p <- function(comparisons, mpc, n) {
  if (is.null(mpc) || is.null(comparisons) || length(comparisons) != n) return(rep(NA_real_, n))
  g1 <- as.character(mpc$group1)
  g2 <- as.character(mpc$group2)
  vapply(comparisons, function(cmp) {
    cmp <- as.character(cmp)
    hit <- which((g1 == cmp[1] & g2 == cmp[2]) | (g1 == cmp[2] & g2 == cmp[1]))
    if (length(hit) == 1L) mpc$p.value[hit] else NA_real_
  }, numeric(1))
}

# extract_stats() on a patchwork maps over all panels; we want only the top panel
.stats_of_single <- function(plot) {
  env <- plot$plot_env
  pick <- function(nm) env[[nm]] %||% env[["stats_output"]][[nm]]
  list(
    subtitle_data = pick("subtitle_df"),
    caption_data = pick("caption_df"),
    pairwise_comparisons_data = pick("mpc_df")
  )
}

.has_p <- function(x) {
  if (is.null(x)) return(FALSE)
  s <- if (is.character(x)) x else paste(deparse(x), collapse = "")
  any(grepl("italic(p)", s, fixed = TRUE))
}

# Rewrite one label. `x` is a language object or a character string to parse.
.rewrite <- function(x, raw, digits, where) {
  was_char <- is.character(x)
  expr <- if (was_char) str2lang(x) else x
  state <- new.env()
  state$ok <- TRUE
  out <- .walk(expr, raw, digits, state)
  if (is.null(state$shown)) {
    # A significance threshold ("X = non-significant at p < 0.05", the
    # ggcorrmat caption) states no result, so there is nothing to rewrite.
    if (.is_threshold(expr)) return(x)
    warning(
      "BetterGG: the ", where, " mentions p but not in the form italic(p) == \"value\"; ",
      "left unchanged.",
      call. = FALSE
    )
    return(x)
  }
  if (!state$ok) {
    warning(
      "BetterGG: left the p-value in the ", where, " unchanged (shown value ",
      state$shown, " does not match the stored exact p-value ", format(raw), ").",
      call. = FALSE
    )
    return(x)
  }
  if (was_char) paste(deparse(out, width.cutoff = 500L), collapse = "") else out
}

.is_threshold <- function(expr) {
  s <- paste(deparse(expr, width.cutoff = 500L), collapse = "")
  grepl("italic(p)", s, fixed = TRUE) && grepl("\"< \"", s, fixed = TRUE) && !grepl("==", s, fixed = TRUE)
}

.is_p_symbol <- function(lhs) {
  # italic(p) or italic(p)[subscript]
  if (is.call(lhs) && identical(lhs[[1]], as.name("["))) lhs <- lhs[[2]]
  is.call(lhs) && identical(lhs[[1]], as.name("italic")) && length(lhs) == 2L &&
    identical(lhs[[2]], as.name("p"))
}

.walk <- function(e, raw, digits, state) {
  if (!is.call(e)) return(e)
  if (identical(e[[1]], as.name("==")) && length(e) == 3L && .is_p_symbol(e[[2]]) &&
    is.character(e[[3]])) {
    shown <- e[[3]]
    state$shown <- shown
    if (!.consistent(raw, shown)) {
      state$ok <- FALSE
      return(e)
    }
    f <- apa_p_value(raw, digits)[[1]]
    return(as.call(list(as.name(f$op), e[[2]], f$value)))
  }
  for (i in seq_along(e)[-1]) e[[i]] <- .walk(e[[i]], raw, digits, state)
  e
}

# Does the exact p-value round to the text that ggstatsplot displayed?
.consistent <- function(raw, shown) {
  if (is.null(raw) || length(raw) != 1L || is.na(raw)) return(FALSE)
  num <- suppressWarnings(as.numeric(shown))
  if (is.na(num)) return(FALSE)
  if (grepl("e", shown, ignore.case = TRUE)) {
    parts <- strsplit(tolower(shown), "e", fixed = TRUE)[[1]]
    dec <- nchar(sub("^[^.]*\\.?", "", parts[1]))
    tol <- 0.5 * 10^(as.numeric(parts[2]) - dec)
  } else {
    dec <- nchar(sub("^[^.]*\\.?", "", shown))
    tol <- 0.5 * 10^(-dec)
  }
  # ggstatsplot shows p = 0 as the smallest positive double
  if (raw == 0) raw <- .Machine$double.xmin
  abs(raw - num) <= tol * (1 + 1e-8)
}

# Numbers in scientific notation (not p-values, handled above) in fixed
# decimals, and a confidence interval ending at exactly 1 marked one-sided.
.fixed_numbers <- function(lab, src) {
  if (is.expression(lab)) {
    for (i in seq_along(lab)) lab[[i]] <- .fixed_numbers(lab[[i]], src)
    return(lab)
  }
  if (!is.language(lab)) return(lab)
  vals <- numeric()
  if (is.data.frame(src) && nrow(src)) {
    first <- c("estimate", "conf.low", "conf.high", "statistic")
    cols <- c(intersect(first, names(src)), setdiff(names(src), first))
    cols <- cols[vapply(src[cols], is.numeric, logical(1))]
    vals <- vapply(cols, function(cl) src[[cl]][1], numeric(1))
  }
  one_sided <- is.data.frame(src) && "conf.high" %in% names(src) && isTRUE(src$conf.high[1] == 1)
  walk <- function(e) {
    if (is.character(e) && length(e) == 1L && grepl("^-?[0-9.]+e[-+]?[0-9]+$", e, ignore.case = TRUE)) {
      hit <- vals[!is.na(vals) & vapply(vals, function(v) .consistent(v, e), logical(1))]
      return(.fixed_decimals(if (length(hit)) hit[[1]] else as.numeric(e)))
    }
    if (!is.call(e)) return(e)
    if (one_sided && identical(e[[1]], as.name("[")) && length(e) == 3L &&
      identical(e[[2]], as.name("CI")) && is.character(e[[3]]) && !grepl("one-sided", e[[3]], fixed = TRUE)) {
      e[[3]] <- paste0(e[[3]], ", one-sided")
      return(e)
    }
    for (i in seq_along(e)[-1]) if (!is.null(e[[i]])) e[[i]] <- walk(e[[i]])
    e
  }
  walk(lab)
}

.fixed_decimals <- function(v) {
  s <- formatC(v, format = "f", digits = 2)
  if (v != 0 && as.numeric(s) == 0) s <- formatC(v, format = "f", digits = 3)
  s
}
