#' Mediation path diagram with bootstrap confidence intervals
#'
#' Fits a mediation model with 'lavaan' and draws it as an APA-style path
#' diagram: X on the left, Y on the right, the mediator(s) above. Every path
#' shows its estimate and confidence interval; the direct path shows c'
#' (direct effect) and, on a second line, c (total effect). The subtitle lists
#' every indirect effect and the total indirect effect with their intervals.
#'
#' **Model.** With mediators M1..Mk the 'lavaan' model labels the paths
#' `a1..ak` (X -> Mi), `b1..bk` (Mi -> Y), `cp` (X -> Y, the direct effect)
#' and, for `model = "serial"`, `d21`, `d31`, `d32`, ... (Mi -> Mj, i < j).
#' Defined parameters: `ind1..indk` (ai * bi), for the serial model also
#' every chain (`ind12` = a1 * d21 * b2, `ind123` = a1 * d21 * d32 * b3, ...),
#' `total_ind` (sum of all indirect effects) and `total` = cp + total_ind
#' (the total effect c). In the parallel model the mediator residuals
#' covary (Hayes' PROCESS model 4); the serial model is PROCESS model 6.
#' The diagram draws one or two mediators (more cannot keep every label
#' clear of the arrows); [mediation_table()] fits and tabulates models with
#' up to nine mediators.
#' `covariates` predict every mediator and Y. Rows with a missing value in
#' a used column are dropped first (complete cases; n is stated in the
#' caption). Column names that 'lavaan' cannot read (spaces, hyphens) are
#' replaced by [make.names()] inside the model only.
#'
#' **Intervals.** With `boot > 0` the model is fitted with
#' `lavaan::sem(se = "bootstrap", bootstrap = boot)`; intervals are bootstrap
#' percentile (`ci.type = "perc"`) or bias-corrected (`"bca.simple"`)
#' intervals as [lavaan::parameterEstimates()] computes them. With `boot = 0`
#' the intervals are 'lavaan''s normal-theory (delta-method) intervals; the
#' caption says so. A path whose interval includes 0 is drawn dashed and
#' grey (stated in the caption).
#'
#' **Standardized estimates.** `standardized = TRUE` draws the completely
#' standardized solution (`std.all`) from [lavaan::standardizedSolution()].
#' In 'lavaan' 0.7 that function re-standardizes every bootstrap draw, so the
#' standardized estimates get proper bootstrap intervals of the same
#' `ci.type` (the data are not z-scored).
#'
#' **Random numbers.** With `seed = NULL` the bootstrap draws from your
#' session's random stream, exactly as `lavaan::sem()` would after the same
#' [set.seed()]. With `seed = k` the fit runs inside `withr::with_seed(k)`:
#' reproducible, and your session's stream is left untouched.
#'
#' **Results computed elsewhere.** Pass `estimates`, a data frame with
#' columns `path` (`a1`, `b1`, `cp`, `c` or `total`, `ind1`, `total_ind`,
#' `d21`, ...), `est`, `ci.low`, `ci.high` and optionally `se` and `p`;
#' nothing is fitted and the caption says the estimates were supplied.
#' `x`, `m` and `y` then only name the boxes (`data` may be omitted).
#'
#' @param data A data frame.
#' @param x,y Predictor and outcome columns (bare or quoted).
#' @param m Mediator column(s): one name, a character vector, or `c(m1, m2)`.
#' @param covariates Optional character vector of covariate columns.
#' @param model `"parallel"` or `"serial"` (ignored with one mediator).
#' @param standardized Draw completely standardized estimates.
#' @param boot Number of bootstrap resamples (0 for delta-method intervals).
#' @param ci.type `"perc"` (percentile) or `"bca.simple"` (bias-corrected).
#' @param conf.level Confidence level of the intervals (default 0.95).
#' @param seed `NULL` (use the session's random stream) or a seed.
#' @param labels Named character vector of display names (names = columns).
#' @param title Plot title.
#' @param digits Decimals of the printed estimates (default 2; a nonzero
#'   value is never printed as zero).
#' @param ci Print the confidence intervals (default `TRUE`). With `FALSE`
#'   the figure shows the estimates only; the intervals are still in the
#'   `bettergg_stats` attribute and still decide which paths are dashed.
#' @param estimates Optional data frame of estimates computed elsewhere:
#'   columns `path` (`a1`, `b1`, `cp`, `c`, `ind1`, ...), `est`, `ci.low`,
#'   `ci.high`, and optionally `se`, `p`, `standardized` (one value for every
#'   row) and `conf.level` (the intervals' level; it replaces `conf.level` in
#'   the labels, with a warning if the two differ).
#' @return A `ggplot` object with two attributes: `bettergg_stats`, a data
#'   frame of every drawn estimate (`path`, `effect`, `est`, `se`,
#'   `ci.low`, `ci.high`, `p`, `standardized`, `method`, `conf.level`, `n`),
#'   and `bettergg_model`, the fitted `lavaan` object (`NULL` when
#'   `estimates` is given).
#' @examples
#' \donttest{
#' set.seed(1)
#' d <- data.frame(x = rnorm(100))
#' d$m <- 0.5 * d$x + rnorm(100)
#' d$y <- 0.4 * d$m + 0.1 * d$x + rnorm(100)
#' ggmediation(d, x, m, y, boot = 500, seed = 1)
#' }
#' @export
ggmediation <- function(data, x, m, y, covariates = NULL, model = c("parallel", "serial"),
                        standardized = FALSE, boot = 5000, ci.type = c("perc", "bca.simple"),
                        conf.level = 0.95, seed = NULL, labels = NULL, title = NULL, digits = 2,
                        ci = TRUE, estimates = NULL) {
  model <- match.arg(model)
  ci.type <- match.arg(ci.type)
  .check_conf(conf.level)
  .med_check_flag(ci, "ci")
  .med_check_flag(standardized, "standardized")
  .med_check_digits(digits)
  if (!is.null(estimates)) {
    xn <- .med_name_or(rlang::enquo(x), "X")
    yn <- .med_name_or(rlang::enquo(y), "Y")
    mn <- .med_names_or(rlang::enquo(m), NULL)
    res <- .med_supplied(estimates, xn, mn, yn, conf.level)
  } else {
    if (missing(data)) stop("BetterGG: give 'data' (or 'estimates' computed elsewhere).", call. = FALSE)
    xn <- .column_name(rlang::enquo(x))
    yn <- .column_name(rlang::enquo(y))
    mn <- .med_names(rlang::enquo(m))
    res <- .med_fit(data, xn, mn, yn, covariates, model, standardized, boot, ci.type, conf.level, seed)
  }
  plot <- .med_draw(res, labels, title, digits, ci)
  attr(plot, "bettergg_stats") <- res$stats
  attr(plot, "bettergg_model") <- res$fit
  plot
}

#' Table of a mediation model's paths and effects
#'
#' The numbers behind [ggmediation()] as a tidy data frame for a manuscript
#' table: every path (a, b, d, c'), every indirect effect, the total
#' indirect effect and the total effect, each with its estimate, standard
#' error, confidence interval and p-value. Give either the same arguments as
#' [ggmediation()] (the model is fitted the same way) or a plot that
#' [ggmediation()] returned (nothing is refitted).
#'
#' @param data A data frame, or a plot returned by [ggmediation()].
#' @inheritParams ggmediation
#' @param ... Further arguments of [ggmediation()] (`covariates`, `model`,
#'   `standardized`, `boot`, `ci.type`, `conf.level`, `seed`, `estimates`).
#' @return A data frame with columns `path`, `effect` (a description such
#'   as `"x -> m"`), `est`, `se`, `ci.low`, `ci.high`, `p`, `standardized`,
#'   `method`, `conf.level` and `n`. p-values are 'lavaan''s (z tests with
#'   the bootstrap standard error when bootstrapped).
#' @examples
#' \donttest{
#' set.seed(1)
#' d <- data.frame(x = rnorm(100))
#' d$m <- 0.5 * d$x + rnorm(100)
#' d$y <- 0.4 * d$m + 0.1 * d$x + rnorm(100)
#' mediation_table(d, x, m, y, boot = 500, seed = 1)
#' }
#' @export
mediation_table <- function(data, x, m, y, ...) {
  if (!missing(data) && inherits(data, "ggplot")) {
    stats <- attr(data, "bettergg_stats")
    if (!is.data.frame(stats) || !"path" %in% names(stats)) {
      stop("BetterGG: this plot was not made by ggmediation().", call. = FALSE)
    }
    return(stats)
  }
  dots <- list(...)
  bad <- setdiff(names(dots), c("covariates", "model", "standardized", "boot", "ci.type",
    "conf.level", "seed", "estimates"))
  if (length(bad)) stop("BetterGG: unknown argument(s): ", paste(bad, collapse = ", "), ".", call. = FALSE)
  model <- match.arg(dots$model %||% "parallel", c("parallel", "serial"))
  ci.type <- match.arg(dots$ci.type %||% "perc", c("perc", "bca.simple"))
  conf.level <- dots$conf.level %||% 0.95
  .check_conf(conf.level)
  standardized <- dots$standardized %||% FALSE
  .med_check_flag(standardized, "standardized")
  if (!is.null(dots$estimates)) {
    res <- .med_supplied(dots$estimates, .med_name_or(rlang::enquo(x), "X"),
      .med_names_or(rlang::enquo(m), NULL), .med_name_or(rlang::enquo(y), "Y"), conf.level)
    return(res$stats)
  }
  if (missing(data)) stop("BetterGG: give 'data' (or 'estimates' computed elsewhere).", call. = FALSE)
  res <- .med_fit(data, .column_name(rlang::enquo(x)), .med_names(rlang::enquo(m)),
    .column_name(rlang::enquo(y)), dots$covariates, model, standardized, dots$boot %||% 5000,
    ci.type, conf.level, dots$seed)
  res$stats
}

# ---- argument helpers -------------------------------------------------------

.med_check_flag <- function(v, name) {
  if (!is.logical(v) || length(v) != 1L || is.na(v)) {
    stop("BetterGG: '", name, "' must be TRUE or FALSE.", call. = FALSE)
  }
  invisible(TRUE)
}

.med_check_digits <- function(digits) {
  if (!is.numeric(digits) || length(digits) != 1L || is.na(digits) || digits < 1 || digits > 6 ||
    digits != round(digits)) {
    stop("BetterGG: 'digits' must be a whole number from 1 to 6.", call. = FALSE)
  }
  invisible(TRUE)
}

.med_check_boot <- function(boot) {
  if (!is.numeric(boot) || length(boot) != 1L || is.na(boot) || boot < 0 || boot != round(boot) ||
    (boot > 0 && boot < 100)) {
    stop("BetterGG: 'boot' must be 0 (no bootstrap) or a whole number of at least 100 resamples.",
      call. = FALSE)
  }
  invisible(TRUE)
}

# One or more column names: "m", c("m1", "m2"), m, c(m1, m2).
.med_names <- function(quo) {
  if (rlang::quo_is_null(quo) || rlang::quo_is_missing(quo)) {
    stop("BetterGG: a required column is missing.", call. = FALSE)
  }
  expr <- rlang::quo_get_expr(quo)
  if (is.symbol(expr)) return(as.character(expr))
  if (is.character(expr)) return(expr)
  if (is.call(expr) && identical(expr[[1]], as.name("c"))) {
    parts <- as.list(expr)[-1]
    if (all(vapply(parts, function(e) is.symbol(e) || (is.character(e) && length(e) == 1L), logical(1)))) {
      return(vapply(parts, as.character, character(1)))
    }
  }
  value <- rlang::eval_tidy(quo)
  if (is.character(value) && length(value) >= 1L && !anyNA(value)) return(value)
  stop("BetterGG: give the mediator column name(s).", call. = FALSE)
}

# With supplied estimates there are no columns: x, m and y are only box
# labels. A name that holds text in the caller's scope (x = xname, or a
# function's argument) gives that text, not the name itself. The name is
# evaluated once; any other name is its own label. NULL: not such a name.
.med_label_value <- function(quo) {
  expr <- rlang::quo_get_expr(quo)
  if (!is.symbol(expr)) return(NULL)
  value <- tryCatch(rlang::eval_tidy(quo), error = function(e) NULL)
  if (is.character(value) && length(value) >= 1L && !anyNA(value)) return(value)
  as.character(expr)
}

.med_name_or <- function(quo, default) {
  if (rlang::quo_is_missing(quo) || rlang::quo_is_null(quo)) return(default)
  value <- .med_label_value(quo)
  if (!is.null(value)) {
    if (length(value) != 1L) stop("BetterGG: give one label.", call. = FALSE)
    return(value)
  }
  .column_name(quo)
}

.med_names_or <- function(quo, default) {
  if (rlang::quo_is_missing(quo) || rlang::quo_is_null(quo)) return(default)
  value <- .med_label_value(quo)
  if (!is.null(value)) return(value)
  .med_names(quo)
}

# Complete cases on the used columns, with checks in plain language.
.med_data <- function(data, numeric_cols, min_n) {
  if (!is.data.frame(data)) stop("BetterGG: 'data' must be a data frame.", call. = FALSE)
  missing <- setdiff(numeric_cols, names(data))
  if (length(missing)) stop("BetterGG: column(s) not found: ", paste(missing, collapse = ", "), call. = FALSE)
  if (anyDuplicated(numeric_cols)) stop("BetterGG: a column is used twice.", call. = FALSE)
  d <- as.data.frame(data)[numeric_cols]
  for (v in numeric_cols) {
    if (!is.numeric(d[[v]])) {
      stop("BetterGG: column '", v, "' must be numeric (code a two-level variable as 0/1).", call. = FALSE)
    }
  }
  d <- d[stats::complete.cases(d), , drop = FALSE]
  if (nrow(d) < min_n) {
    stop("BetterGG: only ", nrow(d), " complete rows; at least ", min_n, " are needed.", call. = FALSE)
  }
  for (v in numeric_cols) {
    if (stats::var(d[[v]]) == 0) stop("BetterGG: column '", v, "' has no variance.", call. = FALSE)
  }
  d
}

# Names 'lavaan' can read; the data are renamed inside the model only.
.med_safe_names <- function(cols) {
  safe <- make.names(cols, unique = TRUE)
  stats::setNames(safe, cols)
}

# Run `expr` with the session stream (seed = NULL) or inside with_seed(seed).
.med_with_seed <- function(seed, expr) {
  if (is.null(seed)) return(expr)
  if (!is.numeric(seed) || length(seed) != 1L || is.na(seed)) {
    stop("BetterGG: 'seed' must be NULL or one number.", call. = FALSE)
  }
  if (!requireNamespace("withr", quietly = TRUE)) {
    stop("BetterGG: 'seed' needs the 'withr' package; install it or set the seed yourself.", call. = FALSE)
  }
  withr::with_seed(seed, expr)
}

.med_require_lavaan <- function() {
  if (!requireNamespace("lavaan", quietly = TRUE)) {
    stop("BetterGG: this plot needs the 'lavaan' package; install it with install.packages(\"lavaan\").",
      call. = FALSE)
  }
}

# ---- model ------------------------------------------------------------------

# Serial chains: every increasing sequence of mediators (1, 2, 12, 13, 123, ...).
.med_chains <- function(k, serial) {
  if (!serial) return(lapply(seq_len(k), identity))
  out <- list()
  for (r in seq_len(k)) {
    cmb <- utils::combn(k, r, simplify = FALSE)
    out <- c(out, cmb)
  }
  out
}

.med_chain_formula <- function(chain) {
  terms <- paste0("a", chain[1])
  if (length(chain) > 1L) {
    for (j in 2:length(chain)) terms <- c(terms, paste0("d", chain[j], chain[j - 1L]))
  }
  paste(c(terms, paste0("b", chain[length(chain)])), collapse = "*")
}

.med_syntax <- function(x, m, y, covariates, serial) {
  k <- length(m)
  lines <- character()
  for (j in seq_len(k)) {
    rhs <- paste0("a", j, "*", x)
    if (serial && j > 1L) rhs <- c(rhs, paste0("d", j, seq_len(j - 1L), "*", m[seq_len(j - 1L)]))
    lines <- c(lines, paste(m[j], "~", paste(c(rhs, covariates), collapse = " + ")))
  }
  lines <- c(lines, paste(y, "~", paste(c(paste0("cp*", x), paste0("b", seq_len(k), "*", m), covariates),
    collapse = " + ")))
  if (!serial && k > 1L) {
    pairs <- utils::combn(k, 2L)
    lines <- c(lines, paste(m[pairs[1, ]], "~~", m[pairs[2, ]]))
  }
  chains <- .med_chains(k, serial)
  ind <- paste0("ind", vapply(chains, paste, character(1), collapse = ""))
  lines <- c(lines, paste(ind, ":=", vapply(chains, .med_chain_formula, character(1))))
  lines <- c(lines, paste("total_ind :=", paste(ind, collapse = " + ")), "total := cp + total_ind")
  paste(lines, collapse = "\n")
}

.med_fit <- function(data, x, m, y, covariates, model, standardized, boot, ci.type, conf.level, seed) {
  .med_require_lavaan()
  .med_check_boot(boot)
  if (!length(m)) stop("BetterGG: give at least one mediator.", call. = FALSE)
  if (length(m) > 9L) {
    stop("BetterGG: at most nine mediators (the path names a1, d21, ind123 number each mediator with one digit).",
      call. = FALSE)
  }
  if (!is.null(covariates) && (!is.character(covariates) || anyNA(covariates))) {
    stop("BetterGG: 'covariates' must be column names as text.", call. = FALSE)
  }
  cols <- c(x, m, y, covariates)
  d <- .med_data(data, cols, min_n = max(10L, length(cols) + 5L))
  safe <- .med_safe_names(cols)
  names(d) <- unname(safe[cols])
  serial <- identical(model, "serial") && length(m) > 1L
  syntax <- .med_syntax(safe[[x]], unname(safe[m]), safe[[y]], unname(safe[covariates]), serial)
  fit <- .med_with_seed(seed, if (boot > 0) {
    lavaan::sem(syntax, data = d, se = "bootstrap", bootstrap = boot)
  } else {
    lavaan::sem(syntax, data = d)
  })
  stats <- .med_stats(fit, standardized, ci.type, conf.level, boot)
  stats$effect <- .med_effect_names(stats$path, x, m, y)
  stats$n <- nrow(d)
  stats <- stats[c("path", "effect", "est", "se", "ci.low", "ci.high", "p", "standardized", "method",
    "conf.level", "n")]
  list(stats = stats, fit = fit, x = x, m = m, y = y, serial = serial, n = nrow(d),
    boot = boot, ci.type = ci.type, conf.level = conf.level, standardized = standardized,
    seed = seed, covariates = covariates, supplied = FALSE)
}

# The labelled rows of lavaan's own table: estimates, SEs, CIs and p-values as
# lavaan computes them (never recomputed here).
.med_stats <- function(fit, standardized, ci.type, conf.level, boot) {
  if (standardized) {
    pe <- lavaan::standardizedSolution(fit, type = "std.all", level = conf.level, boot_ci_type = ci.type)
    est <- pe$est.std
  } else {
    pe <- lavaan::parameterEstimates(fit, level = conf.level, boot_ci_type = ci.type)
    est <- pe$est
  }
  keep <- nzchar(pe$label)
  method <- if (boot > 0) {
    paste0("bootstrap ", if (ci.type == "perc") "percentile" else "bias-corrected", " (", boot, " resamples)")
  } else {
    "delta method (normal theory)"
  }
  out <- data.frame(path = pe$label[keep], est = est[keep], se = pe$se[keep], ci.low = pe$ci.lower[keep],
    ci.high = pe$ci.upper[keep], p = pe$pvalue[keep], standardized = standardized, method = method,
    conf.level = conf.level, stringsAsFactors = FALSE)
  out <- out[order(.med_path_order(out$path)), , drop = FALSE]
  rownames(out) <- NULL
  out
}

.med_path_order <- function(path) {
  group <- ifelse(grepl("^a[0-9]+$", path), 1, ifelse(grepl("^d[0-9]+$", path), 2,
    ifelse(grepl("^b[0-9]+$", path), 3, ifelse(path == "cp", 4, ifelse(path %in% c("c", "total"), 5,
      ifelse(grepl("^ind[0-9]+$", path), 6, ifelse(path == "total_ind", 7, 8)))))))
  group * 1e6 + nchar(path) * 1e4 + match(path, path)
}

.med_effect_names <- function(path, x, m, y) {
  arrow <- " -> "
  vapply(path, function(p) {
    if (grepl("^a[0-9]+$", p)) return(paste0(x, arrow, m[as.integer(sub("a", "", p))]))
    if (grepl("^b[0-9]+$", p)) return(paste0(m[as.integer(sub("b", "", p))], arrow, y))
    if (grepl("^d[0-9][0-9]$", p)) {
      to <- as.integer(substr(p, 2, 2))
      from <- as.integer(substr(p, 3, 3))
      return(paste0(m[from], arrow, m[to]))
    }
    if (p == "cp") return(paste0(x, arrow, y, " (direct)"))
    if (p %in% c("total", "c")) return(paste0(x, arrow, y, " (total)"))
    if (p == "total_ind") return("total indirect")
    if (grepl("^ind[0-9]+$", p)) {
      chain <- as.integer(strsplit(sub("ind", "", p), "")[[1]])
      return(paste0("indirect: ", paste(c(x, m[chain], y), collapse = arrow)))
    }
    p
  }, character(1), USE.NAMES = FALSE)
}

# Estimates computed elsewhere (e.g. converted from jamovi output).
.med_supplied <- function(estimates, x, m, y, conf.level) {
  if (!is.data.frame(estimates)) stop("BetterGG: 'estimates' must be a data frame.", call. = FALSE)
  need <- c("path", "est", "ci.low", "ci.high")
  if (!all(need %in% names(estimates))) {
    stop("BetterGG: 'estimates' needs the columns ", paste(need, collapse = ", "), ".", call. = FALSE)
  }
  e <- as.data.frame(estimates, stringsAsFactors = FALSE)
  e$path <- as.character(e$path)
  e$path[e$path == "c"] <- "total"
  e$path[e$path %in% c("c'", "c\u2032", "direct")] <- "cp"
  ok <- grepl("^(a[0-9]|b[0-9]|d[0-9][0-9]|ind[0-9]+)$", e$path) | e$path %in% c("cp", "total", "total_ind")
  if (!all(ok)) {
    stop("BetterGG: unknown path name(s) in 'estimates': ", paste(e$path[!ok], collapse = ", "),
      " (use a1, b1, cp, c, ind1, total_ind, d21, ...).", call. = FALSE)
  }
  if (anyDuplicated(e$path)) stop("BetterGG: a path appears twice in 'estimates'.", call. = FALSE)
  for (v in c("est", "ci.low", "ci.high")) {
    if (!is.numeric(e[[v]]) || anyNA(e[[v]])) stop("BetterGG: 'estimates$", v, "' must be numbers.", call. = FALSE)
  }
  k <- sum(grepl("^a[0-9]$", e$path))
  if (k < 1L || sum(grepl("^b[0-9]$", e$path)) != k || !"cp" %in% e$path) {
    stop("BetterGG: 'estimates' needs a and b paths for every mediator and the direct path cp.", call. = FALSE)
  }
  if (!all(c(paste0("a", seq_len(k)), paste0("b", seq_len(k))) %in% e$path)) {
    stop("BetterGG: number the mediators' paths a1, b1, a2, b2, ...", call. = FALSE)
  }
  if (any(!is.finite(e$est)) || any(!is.finite(e$ci.low)) || any(!is.finite(e$ci.high))) {
    stop("BetterGG: 'estimates' needs finite numbers in est, ci.low and ci.high.", call. = FALSE)
  }
  if (any(e$ci.low > e$ci.high)) {
    stop("BetterGG: 'estimates' has an interval whose lower limit is above its upper limit.", call. = FALSE)
  }
  if ("se" %in% names(e) && !(is.numeric(e$se) || all(is.na(e$se)))) {
    stop("BetterGG: 'estimates$se' must be numbers.", call. = FALSE)
  }
  if ("p" %in% names(e) && (!(is.numeric(e$p) || all(is.na(e$p))) || any(!is.na(e$p) & (e$p < 0 | e$p > 1)))) {
    stop("BetterGG: 'estimates$p' must be numbers between 0 and 1.", call. = FALSE)
  }
  # the table's own interval level and scale win over the plotting defaults
  if ("conf.level" %in% names(e)) {
    lv <- unique(e$conf.level)
    if (!is.numeric(lv) || length(lv) != 1L || is.na(lv) || lv <= 0 || lv >= 1) {
      stop("BetterGG: 'estimates$conf.level' must be one level between 0 and 1 for every row.", call. = FALSE)
    }
    if (!isTRUE(all.equal(lv, conf.level))) {
      warning("BetterGG: the intervals in 'estimates' are ", format(100 * lv), "%; they are labelled so, not ",
        format(100 * conf.level), "%.", call. = FALSE)
    }
    conf.level <- lv
  }
  if ("standardized" %in% names(e) && length(unique(as.logical(e$standardized))) > 1L) {
    stop("BetterGG: 'estimates$standardized' mixes standardized and unstandardized rows; ",
      "give one kind.", call. = FALSE)
  }
  if (is.null(m)) m <- if (k == 1L) "M" else paste0("M", seq_len(k))
  if (length(m) != k) stop("BetterGG: 'm' names ", length(m), " mediators but 'estimates' has ", k, ".", call. = FALSE)
  stats <- data.frame(path = e$path, est = e$est, se = if ("se" %in% names(e)) e$se else NA_real_,
    ci.low = e$ci.low, ci.high = e$ci.high, p = if ("p" %in% names(e)) e$p else NA_real_,
    standardized = if ("standardized" %in% names(e)) as.logical(e$standardized) else NA,
    method = "supplied", conf.level = conf.level, stringsAsFactors = FALSE)
  stats <- stats[order(.med_path_order(stats$path)), , drop = FALSE]
  stats$effect <- .med_effect_names(stats$path, x, m, y)
  stats$n <- NA_integer_
  stats <- stats[c("path", "effect", "est", "se", "ci.low", "ci.high", "p", "standardized", "method",
    "conf.level", "n")]
  rownames(stats) <- NULL
  list(stats = stats, fit = NULL, x = x, m = m, y = y, serial = any(grepl("^d", stats$path)),
    n = NA, boot = NA, ci.type = NA, conf.level = conf.level,
    # unknown unless the supplier says: the caption then says "Coefficients"
    standardized = if ("standardized" %in% names(e) && !all(is.na(stats$standardized))) isTRUE(all(stats$standardized)) else NA,
    seed = NULL, covariates = NULL, supplied = TRUE)
}

# ---- numbers ----------------------------------------------------------------

# .apa_decimals() at the package's two decimals; with other `digits` the same
# rule (a nonzero value is never shown as zero).
.med_num <- function(x, digits = 2) {
  if (digits == 2) return(.apa_decimals(x))
  out <- ifelse(is.na(x), "NA", trimws(formatC(x, format = "f", digits = digits)))
  zero <- paste0("0.", strrep("0", digits))
  tiny <- !is.na(x) & x != 0 & out %in% c(zero, paste0("-", zero))
  out[tiny] <- .apa_decimals(x[tiny])
  out
}

.med_ci_text <- function(lo, hi, digits) paste0("[", .med_num(lo, digits), ", ", .med_num(hi, digits), "]")

.med_level <- function(conf.level) paste0(format(100 * conf.level, trim = TRUE), "%")

# A string for plotmath: "..." with quotes and backslashes escaped.
.pm <- function(s) encodeString(s, quote = "\"")

# ---- drawing ----------------------------------------------------------------

.med_wrap <- function(s, width = 16) {
  # a label the caller broke into lines is drawn as given; others are wrapped
  vapply(s, function(t) if (grepl("\n", t, fixed = TRUE)) t else
    paste(strwrap(t, width = width), collapse = "\n"), character(1), USE.NAMES = FALSE)
}

.med_layout <- function(k, serial) {
  ids <- c("x", paste0("m", seq_len(k)), "y")
  if (k == 1L) {
    cx <- c(1.4, 5, 8.6)
    cy <- c(0, 2.7, 0)
  } else if (!serial) {
    # Hayes' layout: X and Y in the middle row, one mediator above, one below
    cx <- c(1.4, 5, 5, 8.6)
    cy <- c(0, 1.75, -1.75, 0)
  } else {
    cx <- c(1.4, 3.2, 6.8, 8.6)
    cy <- c(0, 3, 3, 0)
  }
  data.frame(id = ids, cx = cx, cy = cy, w = 2.3, h = 0.95)
}

# Where the line between two box centres leaves a box (plus a small gap).
.med_edge <- function(cx, cy, w, h, tx, ty, gap = 0.07) {
  dx <- tx - cx
  dy <- ty - cy
  s <- min(if (dx != 0) (w / 2 + gap) / abs(dx) else Inf, if (dy != 0) (h / 2 + gap) / abs(dy) else Inf)
  c(cx + s * dx, cy + s * dy)
}

.med_draw <- function(res, labels, title, digits, ci) {
  st <- res$stats
  k <- length(res$m)
  if (k > 2L) {
    stop("BetterGG: the diagram draws one or two mediators (", k, " given; a diagram with more ",
      "cannot keep every label clear). mediation_table() gives all paths and effects of larger models.",
      call. = FALSE)
  }
  lab <- function(v) {
    if (!is.null(labels) && !is.null(names(labels)) && v %in% names(labels)) labels[[v]] else v
  }
  boxes <- .med_layout(k, res$serial)
  boxes$name <- .med_wrap(c(lab(res$x), vapply(res$m, lab, character(1)), lab(res$y)))
  boxes$h <- max(boxes$h, 0.45 + 0.3 * lengths(strsplit(boxes$name, "\n", fixed = TRUE)))
  get <- function(p) st[st$path == p, , drop = FALSE]
  sig <- function(r) nrow(r) == 1L && (r$ci.low > 0 || r$ci.high < 0)

  # path label: italic letter (subscript with several mediators) = estimate;
  # the CI on a second line, drawn as its own label under the first
  sym_of <- function(p) {
    if (p == "cp") return("italic(c)*minute")
    paste0("italic(", substr(p, 1, 1), ")", if (k > 1L) paste0("[", substring(p, 2), "]") else "")
  }
  b <- function(id) boxes[boxes$id == id, ]
  seg <- list()
  # Each label is anchored at a point on its arrow and grows into a quadrant
  # the arrow never enters (above-left of a rising arrow, above-right of a
  # falling one, or the mirror below), so it stays clear of the line at any
  # width and height of the figure.
  add_seg <- function(p, from, to, t = 0.5, up = TRUE) {
    r <- get(p)
    if (!nrow(r)) return(invisible())
    f <- b(from)
    g <- b(to)
    s <- .med_edge(f$cx, f$cy, f$w, f$h, g$cx, g$cy)
    e <- .med_edge(g$cx, g$cy, g$w, g$h, f$cx, f$cy)
    slope <- sign((e[2] - s[2]) * (e[1] - s[1]))
    hjust <- if (slope == 0) 0.5 else if ((slope > 0) == up) 1 else 0
    gap <- c(if (hjust == 1) -0.06 else if (hjust == 0) 0.06 else 0, if (up) 0.05 else -0.05)
    seg[[length(seg) + 1L]] <<- data.frame(path = p, x = s[1], y = s[2], xend = e[1], yend = e[2],
      lx = s[1] + t * (e[1] - s[1]) + gap[1], ly = s[2] + t * (e[2] - s[2]) + gap[2],
      hjust = hjust, up = up,
      label = paste0(sym_of(p), "~", .pm(paste("=", .med_num(r$est, digits)))),
      ci_label = .med_ci_text(r$ci.low, r$ci.high, digits), sig = sig(r))
  }
  if (k == 1L) {
    add_seg("a1", "x", "m1")
    add_seg("b1", "m1", "y")
  } else if (!res$serial) {
    for (j in 1:2) {
      add_seg(paste0("a", j), "x", paste0("m", j), up = j == 1L)
      add_seg(paste0("b", j), paste0("m", j), "y", up = j == 1L)
    }
  } else {
    add_seg("a1", "x", "m1")
    add_seg("d21", "m1", "m2")
    add_seg("b2", "m2", "y")
    add_seg("a2", "x", "m2", t = 0.2, up = FALSE)
    add_seg("b1", "m1", "y", t = 0.8, up = FALSE)
  }
  seg <- do.call(rbind, seg)
  # vertical place of the two lines: the estimate stays next to the arrow's
  # outer side, the interval one line further out (vjust is in label heights)
  seg$est_vjust <- if (ci) ifelse(seg$up, -1.05, 1) else ifelse(seg$up, 0, 1)
  seg$ci_vjust <- ifelse(seg$up, 0, 2.05)

  # direct path: c' above the arrow and, below it, the total effect c
  cp <- get("cp")
  tot <- get("total")
  xb <- b("x")
  yb <- b("y")
  direct <- data.frame(x = xb$cx + xb$w / 2 + 0.07, y = xb$cy, xend = yb$cx - yb$w / 2 - 0.07, yend = yb$cy,
    sig = sig(cp))
  dtxt <- function(sym, r) {
    s <- paste0(sym, "~", .pm(paste("=", .med_num(r$est, digits))))
    if (ci) s <- paste0(s, "~", .pm(.med_ci_text(r$ci.low, r$ci.high, digits)))
    s
  }
  dlabs <- data.frame(x = (direct$x + direct$xend) / 2, y = xb$cy, label = dtxt("italic(c)*minute", cp),
    vjust = -0.45)
  if (nrow(tot)) dlabs <- rbind(dlabs, data.frame(x = dlabs$x, y = xb$cy, label = dtxt("italic(c)", tot),
    vjust = 1.45))
  all_sig <- c(seg$sig, direct$sig)
  top <- max(boxes$cy + boxes$h / 2)
  bottom <- min(boxes$cy - boxes$h / 2)
  ylim <- c(bottom - 0.2, top + if (res$serial) 0.3 else 0.2)
  arrow <- grid::arrow(length = grid::unit(0.085, "inches"), type = "closed")
  plot <- ggplot2::ggplot() +
    ggplot2::geom_segment(
      data = rbind(seg[c("x", "y", "xend", "yend", "sig")], direct),
      ggplot2::aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend,
        linetype = .data$sig, colour = .data$sig),
      arrow = arrow, linewidth = 0.5
    ) +
    ggplot2::geom_rect(
      data = boxes, ggplot2::aes(xmin = .data$cx - .data$w / 2, xmax = .data$cx + .data$w / 2,
        ymin = .data$cy - .data$h / 2, ymax = .data$cy + .data$h / 2),
      fill = "white", colour = "black", linewidth = 0.45
    ) +
    ggplot2::geom_text(data = boxes, ggplot2::aes(x = .data$cx, y = .data$cy, label = .data$name),
      size = 3.3, lineheight = 0.9) +
    ggplot2::geom_label(
      data = seg, ggplot2::aes(x = .data$lx, y = .data$ly, label = .data$label, hjust = .data$hjust,
        vjust = .data$est_vjust),
      parse = TRUE, size = 3, fill = "white", border.colour = NA,
      label.padding = grid::unit(0.15, "lines")
    )
  if (ci) {
    plot <- plot + ggplot2::geom_label(
      data = seg, ggplot2::aes(x = .data$lx, y = .data$ly, label = .data$ci_label, hjust = .data$hjust,
        vjust = .data$ci_vjust),
      size = 3, fill = "white", border.colour = NA, label.padding = grid::unit(0.15, "lines")
    )
  }
  plot <- plot +
    ggplot2::geom_label(data = dlabs, ggplot2::aes(x = .data$x, y = .data$y, label = .data$label,
      vjust = .data$vjust), parse = TRUE, size = 3, fill = "white", border.colour = NA,
      label.padding = grid::unit(0.15, "lines")) +
    ggplot2::scale_linetype_manual(values = c(`TRUE` = "solid", `FALSE` = "22"), guide = "none") +
    ggplot2::scale_colour_manual(values = c(`TRUE` = "black", `FALSE` = "grey45"), guide = "none") +
    ggplot2::coord_cartesian(xlim = c(0.1, 9.9), ylim = ylim, expand = FALSE, clip = "off") +
    ggplot2::labs(title = title, subtitle = .med_subtitle(res, digits, ci),
      caption = .med_caption(res, any(!all_sig))) +
    theme_apa() +
    ggplot2::theme(
      axis.line = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
      axis.text = ggplot2::element_blank(), axis.title = ggplot2::element_blank(),
      plot.subtitle = ggplot2::element_text(size = ggplot2::rel(0.85), hjust = 0.5,
        margin = ggplot2::margin(b = 8)),
      plot.caption = ggplot2::element_text(size = ggplot2::rel(0.72), hjust = 0.5,
        margin = ggplot2::margin(t = 8)),
      plot.margin = ggplot2::margin(6, 8, 6, 8)
    )
  if (!identical(bgg_font(), "")) plot <- .set_family(plot, bgg_font())
  plot
}

.med_subtitle <- function(res, digits, ci) {
  st <- res$stats
  ind <- st[grepl("^ind[0-9]+$", st$path), , drop = FALSE]
  k <- length(res$m)
  lvl <- .med_level(res$conf.level)
  one <- function(name, r) {
    s <- paste0(name, " = ", .med_num(r$est, digits))
    if (ci) s <- paste0(s, ", ", lvl, " CI ", .med_ci_text(r$ci.low, r$ci.high, digits))
    s
  }
  prod <- function(p) {
    chain <- strsplit(sub("ind", "", p), "")[[1]]
    if (k == 1L) return("a\u00d7b")
    letters <- paste0("a", chain[1])
    if (length(chain) > 1L) for (j in 2:length(chain)) letters <- c(letters, paste0("d", chain[j], chain[j - 1L]))
    paste(c(letters, paste0("b", chain[length(chain)])), collapse = "\u00d7")
  }
  lines <- vapply(seq_len(nrow(ind)), function(i) one(paste0("Indirect effect (", prod(ind$path[i]), ")"), ind[i, ]),
    character(1))
  ti <- st[st$path == "total_ind", , drop = FALSE]
  if (k > 1L && nrow(ti)) lines <- c(lines, one("Total indirect effect", ti))
  paste(lines, collapse = "\n")
}

.med_caption <- function(res, dashed) {
  lvl <- .med_level(res$conf.level)
  kind <- if (is.na(res$standardized)) "Coefficients" else if (res$standardized) {
    if (res$supplied) "Standardized coefficients" else "Standardized (std.all) coefficients"
  } else "Unstandardized coefficients"
  method <- if (res$supplied) {
    paste0("estimates and ", lvl, " CIs as supplied (not fitted here)")
  } else if (res$boot > 0) {
    paste0(lvl, " CIs: bootstrap ", if (res$ci.type == "perc") "percentile" else "bias-corrected",
      ", ", formatC(res$boot, format = "d", big.mark = ","), " resamples",
      if (!is.null(res$seed)) paste0(" (seed ", res$seed, ")") else "")
  } else {
    paste0(lvl, " CIs: delta method (no bootstrap)")
  }
  parts <- c(paste0(kind, "; ", method), if (!res$supplied) paste0("n = ", res$n),
    if (length(res$covariates)) paste0("covariates: ", paste(res$covariates, collapse = ", ")),
    "c\u2032 = direct effect, c = total effect",
    if (dashed) "dashed grey paths: CI includes 0")
  paste(strwrap(paste0(paste(parts, collapse = "; "), "."), width = 90), collapse = "\n")
}
