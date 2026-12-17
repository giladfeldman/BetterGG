# Confidence intervals of the effect sizes printed on a 'ggstatsplot' figure.
#
# The F test is one-sided, so 'effectsize' gives eta and omega squared a
# one-sided interval ending at 1.00 ([.53, 1.00]), whose upper bound says
# nothing. Lakens (2014) recommends a two-sided 90% interval instead: its lower
# bound is the same number, and it excludes 0 exactly when p < .05. BetterGG
# redraws that interval (es.conf.level, default .90) from the F test
# 'ggstatsplot' stored, with 'effectsize' (the package 'ggstatsplot' itself
# uses), after checking that the recomputed estimate equals the printed one.
# Cramer's V (a chi-squared test, also one-sided) gets the same two-sided
# es.conf.level interval, recomputed from the figure's table. Other effect sizes
# (d, g, r) keep 'ggstatsplot''s interval (its conf.level argument, default
# .95). es.ci = FALSE removes every interval from subtitle and caption.

.es_own_args <- c("es.ci", "es.conf.level")

.check_es_args <- function(es.ci, es.conf.level) {
  if (!isTRUE(es.ci) && !isFALSE(es.ci)) stop("BetterGG: 'es.ci' must be TRUE or FALSE.", call. = FALSE)
  .check_conf(es.conf.level)
  invisible(TRUE)
}

# F-based variance-explained effect sizes whose interval is redrawn.
.f_effect <- function(src) {
  if (!is.data.frame(src) || !nrow(src) || !all(c("statistic", "df", "df.error", "effectsize", "estimate") %in% names(src))) {
    return(NULL)
  }
  es <- tolower(as.character(src$effectsize[1]))
  if (grepl("rank|ordinal", es)) return(NULL)
  if (grepl("^omega2", es)) return(effectsize::F_to_omega2)
  if (grepl("^eta2", es)) return(effectsize::F_to_eta2)
  NULL
}

# Position of the CI element in a subtitle list(): `CI[..] ~ "[" * lo` and the
# next argument `hi * "]"`.
.ci_position <- function(lab) {
  if (!is.call(lab) || !identical(lab[[1]], as.name("list"))) return(NA_integer_)
  for (i in seq_along(lab)[-1]) {
    e <- lab[[i]]
    if (!is.call(e) || !identical(e[[1]], as.name("~")) || length(e) != 3L || i >= length(lab)) next
    lhs <- e[[2]]
    # CI["95%"] or, in a Bayesian caption, CI["95%"]^HDI
    if (is.call(lhs) && identical(lhs[[1]], as.name("^"))) lhs <- lhs[[2]]
    if (is.call(lhs) && identical(lhs[[1]], as.name("[")) && identical(lhs[[2]], as.name("CI"))) return(i)
  }
  NA_integer_
}

# The rule as code text, evaluated by the package (.es_ci_env) and written into
# every recipe with statistics, so the recipe prints the same interval.
.es_ci_code <- function() {
  .code(
    .apa_decimals_code("figure_ci_decimals"),
    "# Effect-size interval in a statsExpressions label. Effect sizes of one-sided tests",
    "# (eta and omega squared from an F test, Cramer's V from a chi-squared test) get a",
    "# two-sided interval at conf.level (default 90%: it excludes 0 exactly when p < .05;",
    "# Lakens, 2014), redrawn with effectsize from the same test (V: from the same table),",
    "# only when the recomputed estimate is the printed one. Other effect sizes keep their",
    "# interval. ci = FALSE removes the interval.",
    "figure_es_ci <- function(label, test = NULL, ci = TRUE, conf.level = 0.90, table = NULL) {",
    "  wrapped <- is.expression(label)",
    "  lab <- if (wrapped) label[[1]] else label",
    "  if (!is.call(lab) || !identical(lab[[1]], as.name(\"list\"))) return(label)",
    "  pos <- NA_integer_",
    "  for (i in seq_along(lab)[-1]) {",
    "    e <- lab[[i]]",
    "    if (!is.call(e) || !identical(e[[1]], as.name(\"~\")) || length(e) != 3L || i >= length(lab)) next",
    "    lhs <- e[[2]]",
    "    if (is.call(lhs) && identical(lhs[[1]], as.name(\"^\"))) lhs <- lhs[[2]] # CI[..]^HDI",
    "    if (is.call(lhs) && identical(lhs[[1]], as.name(\"[\")) && identical(lhs[[2]], as.name(\"CI\"))) { pos <- i; break }",
    "  }",
    "  if (is.na(pos)) return(label)",
    "  if (!isTRUE(ci)) {",
    "    lab <- lab[-c(pos, pos + 1L)]",
    "  } else {",
    "    es <- if (is.data.frame(test) && nrow(test) > 0L && \"effectsize\" %in% names(test)) tolower(as.character(test$effectsize[1])) else \"\"",
    "    f_test <- all(c(\"statistic\", \"df\", \"df.error\", \"estimate\") %in% names(test)) && !grepl(\"rank|ordinal\", es)",
    "    new <- if (f_test && grepl(\"^omega2\", es)) {",
    "      effectsize::F_to_omega2(test$statistic[1], test$df[1], test$df.error[1], ci = conf.level, alternative = \"two.sided\")",
    "    } else if (f_test && grepl(\"^eta2\", es)) {",
    "      effectsize::F_to_eta2(test$statistic[1], test$df[1], test$df.error[1], ci = conf.level, alternative = \"two.sided\")",
    "    } else if (grepl(\"^cramer\", es) && !is.null(table) && \"estimate\" %in% names(test)) {",
    "      effectsize::cramers_v(table, adjust = grepl(\"adj\", es), ci = conf.level, alternative = \"two.sided\")",
    "    } else NULL",
    "    if (is.null(new)) return(label)",
    "    # a repeated-measures omega squared needs the model's sums of squares: left as drawn",
    "    if (!isTRUE(abs(new[[1]][1] - test$estimate[1]) < 1e-8 * max(1, abs(test$estimate[1])))) return(label)",
    "    lab[[pos]] <- call(\"~\", call(\"[\", as.name(\"CI\"), paste0(format(100 * conf.level), \"%\")),",
    "      call(\"*\", \"[\", figure_ci_decimals(new$CI_low)))",
    "    lab[[pos + 1L]] <- call(\"*\", figure_ci_decimals(new$CI_high), \"]\")",
    "  }",
    "  if (wrapped) as.expression(lab) else lab",
    "}"
  )
}

# The two-way table of a ggbarstats/ggpiestats figure (x by y), for Cramer's V;
# NULL for any other figure or a one-way (goodness-of-fit) figure.
.plot_table <- function(p) {
  d <- if (inherits(p, "ggplot")) p$data else NULL
  if (!is.data.frame(d) || !"counts" %in% names(d)) return(NULL)
  f <- names(d)[vapply(d, is.factor, NA)]
  if (length(f) != 2L) return(NULL)
  stats::xtabs(d$counts ~ d[[f[1]]] + d[[f[2]]])
}

# Recipe lines applying the rule to the subtitle (and Bayes caption).
.es_ci_lines <- function(name, es.ci, es.conf.level, caption = TRUE, table = NULL) {
  .check_es_args(es.ci, es.conf.level)
  args <- paste0("ci = ", if (isTRUE(es.ci)) "TRUE" else "FALSE", ", conf.level = ", .num(es.conf.level))
  .code(
    if (isTRUE(es.ci)) paste0("# Effect-size interval (figure_es_ci): eta and omega squared get a two-sided ",
      format(100 * es.conf.level), "% interval.") else "# No effect-size intervals (es.ci = FALSE).",
    paste0(name, "_subtitle <- figure_es_ci(", name, "_subtitle, ", name, "_test, ", args,
      if (!is.null(table)) paste0(",\n  table = ", table), ")"),
    if (isTRUE(caption)) paste0("if (!is.null(", name, "_caption)) ", name, "_caption <- figure_es_ci(", name,
      "_caption, NULL, ", args, ")")
  )
}

.es_ci_env <- local({
  env <- NULL
  function() {
    if (is.null(env)) {
      env <<- new.env(parent = asNamespace("BetterGG"))
      eval(parse(text = .es_ci_code(), keep.source = FALSE), env)
    }
    env
  }
})

.es_ci <- function(plot, es.ci = TRUE, es.conf.level = 0.90) {
  rule <- .es_ci_env()$figure_es_ci
  one <- function(p) {
    if (!inherits(p, "ggplot")) return(p)
    stats <- tryCatch(if (inherits(p, "patchwork")) .stats_of_single(p) else ggstatsplot::extract_stats(p),
      error = function(e) NULL)
    redrawn <- NULL
    for (slot in c("subtitle", "caption")) {
      lab <- p$labels[[slot]]
      if (is.null(lab)) next
      src <- if (slot == "subtitle") stats$subtitle_data else NULL
      new <- rule(lab, src, ci = es.ci, conf.level = es.conf.level, table = if (slot == "subtitle") .plot_table(p))
      if (identical(new, lab)) next
      p$labels[[slot]] <- new
      if (isTRUE(es.ci) && slot == "subtitle") {
        ci <- if (!is.null(.f_effect(src))) {
          .f_effect(src)(src$statistic[1], src$df[1], src$df.error[1], ci = es.conf.level, alternative = "two.sided")
        } else {
          effectsize::cramers_v(.plot_table(p), adjust = grepl("adj", tolower(src$effectsize[1])), ci = es.conf.level,
            alternative = "two.sided")
        }
        redrawn <- data.frame(effectsize = src$effectsize[1], estimate = src$estimate[1],
          conf.level = es.conf.level, conf.low = ci$CI_low, conf.high = ci$CI_high,
          alternative = "two.sided", source = "effectsize", stringsAsFactors = FALSE)
      }
    }
    if (!is.null(redrawn)) attr(p, "bettergg_stats") <- list(effect_size_ci = redrawn)
    p
  }
  if (inherits(plot, "patchwork")) plot$patches$plots <- lapply(plot$patches$plots, one)
  one(plot)
}
