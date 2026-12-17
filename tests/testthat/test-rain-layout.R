# Raincloud consistency (0.2.4): dot size, bracket rows, centre labels, the
# response scale, letters, subtitle numbers and the Games-Howell note.

likert_data <- function(seed = 2026) {
  set.seed(seed)
  shift <- rep(c(0, 0.3, 0.6, 0.9, 1.2), each = 200)
  data.frame(
    group = factor(rep(paste0("Cond", 1:5), each = 200)),
    likert9 = pmin(9, pmax(1, round(5 + shift + rnorm(1000, 0, 1.8)))),
    mean4 = rowMeans(replicate(4, pmin(7, pmax(1, round(3.5 + shift * 0.8 + rnorm(1000, 0, 1.5)))))),
    cont = 50 + shift * 4 + rnorm(1000, 0, 10),
    panel = rep(c("P1", "P2"), 500)
  )
}
lk <- likert_data()

recipe_plot <- function(code, object = "r_plot", ...) {
  set.seed(1)
  run_recipe(code, ...)[[object]]
}

layer_of <- function(p, geom) which(vapply(p$layers, function(l) inherits(l$geom, geom), TRUE))

# Brackets of a built plot: one row per bracket with its x span and its height
# as a share of the panel's y range.
bracket_spans <- function(p) {
  b <- ggplot2::ggplot_build(p)
  d <- b$data[[layer_of(p, "GeomSignif")]]
  yr <- diff(b$layout$panel_params[[1]]$y.range)
  out <- do.call(rbind, lapply(split(d, d$group), function(g) {
    data.frame(left = min(g$x, g$xend), right = max(g$x, g$xend), y = max(g$y, g$yend))
  }))
  out$share <- out$y / yr
  out
}

expect_brackets_apart <- function(p, min_share = 0.05) {
  s <- bracket_spans(p)
  for (i in seq_len(nrow(s))) for (j in seq_len(nrow(s))) {
    if (i >= j) next
    touch <- s$left[i] <= s$right[j] && s$right[i] >= s$left[j]
    if (touch) {
      expect_gte(abs(s$share[i] - s$share[j]), min_share)
    }
  }
  invisible(s)
}

test_that("rain dots: one fixed size, sideways-only jitter inside a lane left of the box (0.2.5)", {
  for (v in c("likert9", "mean4", "cont")) {
    p <- suppressWarnings(ggbetweenrain(lk, group, !!rlang::sym(v), results.subtitle = FALSE, bf.message = FALSE))
    expect_length(layer_of(p, "GeomDots"), 0L)
    i <- layer_of(p, "GeomPoint")
    rain <- i[vapply(i, function(k) inherits(p$layers[[k]]$position, "PositionJitter"), NA)]
    expect_length(rain, 1L)
    layer <- p$layers[[rain]]
    expect_equal(layer$aes_params$size, 1.6)
    # vertical jitter only where values are tied (owner, 0.2.5): the rule's amount
    expect_equal(layer$position$height, jitter_bound(lk[[v]]) - 1e-9)
    expect_equal(layer$position$seed, 1123)
    d <- ggplot2::ggplot_build(p)$data[[rain]]
    # every observation once, within the jitter of its value
    expect_equal(nrow(d), length(lk[[v]]))
    expect_near_values(d$y, lk[[v]], label = v)
    # in its lane: group index - 0.22, +/- 0.11, never reaching the box at the index
    centre <- round(d$x + 0.22)
    expect_lte(max(abs(d$x - (centre - 0.22))), 0.11 + 1e-12)
    expect_lt(max(d$x - centre), -0.1)
    set.seed(7)
    expect_identical(ggplot2::ggplot_build(p)$data[[rain]]$x, d$x)
  }
  # grouped panels: the same dot size in every panel
  g <- suppressWarnings(grouped_ggbetweenrain(lk, group, likert9, grouping.var = panel,
    results.subtitle = FALSE, bf.message = FALSE))
  sizes <- vapply(c(g$patches$plots, list(g)), function(p) {
    k <- layer_of(p, "GeomPoint")
    k <- k[vapply(k, function(j) inherits(p$layers[[j]]$position, "PositionJitter"), NA)]
    format(p$layers[[k[1]]]$aes_params$size)
  }, "")
  expect_identical(unique(sizes), "1.6")
  # the recipe draws the same jitter
  code <- recipe_betweenrain("lk", "group", "likert9")
  expect_match(code, "figure_rain_jitter <- function(values, lane, width = NULL, height = NULL)", fixed = TRUE)
})

test_that("pairwise brackets never overlap each other or the data (5 groups, all pairs)", {
  for (v in c("likert9", "mean4", "cont")) {
    set.seed(1)
    p <- suppressWarnings(ggbetweenrain(lk, group, !!rlang::sym(v), pairwise.display = "all"))
    s <- expect_brackets_apart(p)
    expect_equal(nrow(s), 10L)
    expect_true(all(s$y > max(lk[[v]])), label = v)
  }
  # the class: ggbetweenstats() and ggwithinstats() wrappers, horizontal rainclouds
  set.seed(1)
  expect_brackets_apart(suppressWarnings(ggbetweenstats(lk, group, mean4, pairwise.display = "all")))
  set.seed(1)
  h <- suppressWarnings(ggbetweenrain(lk, group, mean4, pairwise.display = "all", orientation = "horizontal"))
  s <- bracket_spans(h)
  expect_true(all(s$y > max(lk$mean4)))
  rows <- BetterGG:::.rain_layout_env$figure_bracket_rows(s$left, s$right)
  expect_true(all(table(s$y) == table(rows)))
  w <- data.frame(id = rep(1:200, 3), cond = factor(rep(c("A", "B", "C"), each = 200)), y = lk$likert9[1:600])
  set.seed(1)
  expect_brackets_apart(suppressWarnings(ggwithinrain(w, cond, y, subject.id = id, pairwise.display = "all")))
  set.seed(1)
  expect_brackets_apart(suppressWarnings(ggwithinstats(w, cond, y, subject.id = id, pairwise.display = "all")))
})

test_that("bracket rows: overlapping or touching brackets never share a row; disjoint ones may", {
  rows_of <- BetterGG:::.rain_layout_env$figure_bracket_rows
  pairs <- t(utils::combn(5, 2))
  r <- rows_of(pairs[, 1], pairs[, 2])
  for (i in seq_len(nrow(pairs))) for (j in seq_len(nrow(pairs))) {
    if (i >= j) next
    meet <- pairs[i, 1] <= pairs[j, 2] && pairs[i, 2] >= pairs[j, 1]
    if (meet) expect_false(r[i] == r[j])
    # a bracket that contains another is above it
    if (pairs[i, 1] <= pairs[j, 1] && pairs[i, 2] >= pairs[j, 2]) expect_gt(r[i], r[j])
  }
  expect_lt(max(r), nrow(pairs)) # disjoint pairs share rows
  expect_identical(rows_of(c(1, 3), c(2, 4)), c(1L, 1L))
  expect_identical(rows_of(c(1, 2), c(2, 3)), c(1L, 2L))
})

test_that("y.limits: brackets stay (above the scale), axis covers the scale only", {
  set.seed(1)
  p <- suppressWarnings(ggbetweenrain(lk, group, likert9, pairwise.display = "significant", y.limits = c(1, 9)))
  b <- ggplot2::ggplot_build(p)
  mpc <- ggstatsplot::extract_stats(p)$pairwise_comparisons_data
  s <- bracket_spans(p)
  expect_equal(nrow(s), sum(mpc$p.value < 0.05))
  expect_true(all(s$y > 9))
  expect_equal(b$layout$panel_params[[1]]$y$get_breaks()[!is.na(b$layout$panel_params[[1]]$y$get_breaks())], 1:9)
  expect_error(suppressWarnings(ggbetweenrain(lk, group, likert9, y.limits = c(1, 7))), "outside y.limits")
  expect_error(suppressWarnings(ggbetweenrain(lk, group, likert9, y.limits = 9)), "two increasing")
  # without y.limits the axis still stops at the data, not at the brackets
  set.seed(1)
  q <- suppressWarnings(ggbetweenrain(lk, group, likert9, pairwise.display = "all"))
  br <- ggplot2::ggplot_build(q)$layout$panel_params[[1]]$y$get_breaks()
  expect_lte(max(br, na.rm = TRUE), 9)
})

test_that("centre labels: one row under the data, never over the box, cloud or another label", {
  set.seed(1)
  p <- suppressWarnings(ggbetweenrain(lk, group, mean4, pairwise.display = "all"))
  expect_length(layer_of(p, "GeomLabelRepel"), 0L)
  b <- ggplot2::ggplot_build(p)
  lab <- b$data[[layer_of(p, "GeomText")[1]]]
  expect_equal(nrow(lab), 5L)
  expect_length(unique(lab$y), 1L)
  expect_true(all(lab$y < min(lk$mean4)))
  expect_equal(sort(lab$x), 1:5)
  # same labels as ggstatsplot's
  set.seed(1)
  o <- suppressWarnings(ggstatsplot::ggbetweenstats(lk, group, mean4))
  expect_identical(p$layers[[layer_of(p, "GeomText")[1]]]$data$expression,
    o$layers[[layer_of(o, "GeomLabelRepel")]]$data$expression)
  # narrow panels (grouped, side by side): every second label one row lower
  g <- suppressWarnings(grouped_ggbetweenrain(lk, group, mean4, grouping.var = panel,
    results.subtitle = FALSE, bf.message = FALSE))
  gl <- ggplot2::ggplot_build(g$patches$plots[[1]])
  ly <- gl$data[[layer_of(g$patches$plots[[1]], "GeomText")[1]]]$y
  expect_length(unique(ly), 2L)
  expect_true(all(ly[c(1, 3)] > ly[c(2, 4)]))
  expect_equal(ly[5], ly[1])
  # horizontal: labels left of the data
  h <- suppressWarnings(ggbetweenrain(lk, group, mean4, orientation = "horizontal"))
  hl <- ggplot2::ggplot_build(h)$data[[layer_of(h, "GeomText")[1]]]
  expect_true(all(hl$y < min(lk$mean4)))
})

test_that("within-subjects rain: tied values spread sideways and a little up and down", {
  w <- data.frame(id = rep(1:200, 2), cond = factor(rep(c("A", "B"), each = 200)), y = lk$likert9[1:400])
  set.seed(1)
  p <- suppressWarnings(ggwithinrain(w, cond, y, subject.id = id))
  pts <- ggplot2::ggplot_build(p)$data[[layer_of(p, "GeomPoint")[1]]]
  expect_near_values(pts$y, w$y)
  expect_gt(stats::sd(pts$y - round(pts$y)), 0.05) # ties no longer line up
  a <- pts[pts$x < 1.5 & round(pts$y) == 5, ]
  expect_gt(length(unique(round(a$x, 6))), 10L)
  expect_true(all(pts$x[pts$x < 1.5] > 1.06)) # clear of the box (half-width 0.06)
  expect_true(all(pts$x[pts$x > 1.5] < 1.94))
})

test_that("compact letter display: letters exact for every significance pattern", {
  set.seed(7)
  for (rep in 1:200) {
    k <- sample(2:6, 1)
    pr <- t(utils::combn(k, 2))
    p <- stats::runif(nrow(pr))^2
    lt <- pairwise_letters(LETTERS[1:k], LETTERS[pr[, 1]], LETTERS[pr[, 2]], p)
    share <- vapply(seq_len(nrow(pr)), function(i) {
      length(intersect(strsplit(lt[pr[i, 1]], "")[[1]], strsplit(lt[pr[i, 2]], "")[[1]])) > 0L
    }, TRUE)
    expect_identical(share, p >= 0.05)
  }
  expect_identical(pairwise_letters(c("A", "B", "C"), c("A", "A", "B"), c("B", "C", "C"), c(0.2, 0.01, 0.3)),
    c("a", "ab", "b"))
  expect_identical(pairwise_letters(c("A", "B"), "A", "B", 0.5), c("a", "a"))
  expect_identical(pairwise_letters(c("A", "B", "C"), c("A", "A", "B"), c("B", "C", "C"), c(0.01, 0.01, 0.01)),
    c("a", "b", "c"))
})

test_that("pairwise.display = \"letters\": letters from ggstatsplot's own adjusted p-values, no brackets", {
  set.seed(1)
  p <- suppressWarnings(ggbetweenrain(lk, group, mean4, pairwise.display = "letters"))
  expect_length(layer_of(p, "GeomSignif"), 0L)
  mpc <- ggstatsplot::extract_stats(p)$pairwise_comparisons_data
  expect_equal(nrow(mpc), 10L)
  set.seed(1)
  ref <- ggstatsplot::extract_stats(suppressWarnings(ggstatsplot::ggbetweenstats(lk, group, mean4,
    pairwise.display = "all")))$pairwise_comparisons_data
  expect_identical(mpc$p.value, ref$p.value)
  texts <- p$layers[layer_of(p, "GeomText")]
  let <- Filter(function(l) "letters" %in% names(l$data), texts)[[1]]$data$letters
  expect_identical(let, pairwise_letters(levels(lk$group), mpc$group1, mpc$group2, mpc$p.value))
  note <- paste(deparse(p$scales$get_scales("y")$secondary.axis$name), collapse = "")
  expect_match(note, "Same letter")
  expect_match(gsub("[[:space:]]+", " ", note), ">= \".05\"", fixed = TRUE) # the level without a leading zero
  expect_match(note, "already family-wise")
  # pairwise.alpha is honoured
  set.seed(1)
  p2 <- suppressWarnings(ggbetweenrain(lk, group, mean4, pairwise.display = "letters", pairwise.alpha = 0.001))
  let2 <- Filter(function(l) "letters" %in% names(l$data), p2$layers[layer_of(p2, "GeomText")])[[1]]$data$letters
  expect_identical(let2, pairwise_letters(levels(lk$group), mpc$group1, mpc$group2, mpc$p.value, alpha = 0.001))
  # the wrapper and grouped versions too
  set.seed(1)
  wr <- suppressWarnings(ggbetweenstats(lk, group, mean4, pairwise.display = "letters"))
  expect_length(layer_of(wr, "GeomSignif"), 0L)
  g <- suppressWarnings(grouped_ggbetweenrain(lk, group, mean4, grouping.var = panel, pairwise.display = "letters"))
  expect_true(all(vapply(c(g$patches$plots, list(g)), function(q) length(layer_of(q, "GeomSignif")) == 0L, TRUE)))
  # Bayes factors have no p-values
  expect_error(suppressWarnings(ggbetweenrain(mtcars, cyl, mpg, type = "bayes", pairwise.display = "letters")),
    "needs p-values")
})

test_that("Games-Howell + Holm is a second adjustment, and the plot says so", {
  mpc_holm <- statsExpressions::pairwise_comparisons(lk, group, mean4, p.adjust.method = "holm")
  mpc_none <- statsExpressions::pairwise_comparisons(lk, group, mean4, p.adjust.method = "none")
  gh <- PMCMRplus::gamesHowellTest(lk$mean4, lk$group)$p.value
  expect_equal(sort(mpc_none$p.value), sort(gh[!is.na(gh)]), tolerance = 1e-12) # GH p: already adjusted
  expect_equal(mpc_holm$p.value, stats::p.adjust(mpc_none$p.value, "holm"), tolerance = 1e-12)
  set.seed(1)
  p <- suppressWarnings(ggbetweenrain(lk, group, mean4))
  expect_match(paste(deparse(p$scales$get_scales("y")$secondary.axis$name), collapse = ""), "already family-wise")
  set.seed(1)
  q <- suppressWarnings(ggbetweenrain(lk, group, mean4, p.adjust.method = "none"))
  expect_no_match(paste(deparse(q$scales$get_scales("y")$secondary.axis$name), collapse = ""), "already family-wise")
  # Student's t (var.equal) and nonparametric tests are adjusted once: no note
  set.seed(1)
  r <- suppressWarnings(ggbetweenrain(lk, group, mean4, type = "np"))
  expect_no_match(paste(deparse(r$scales$get_scales("y")$secondary.axis$name), collapse = ""), "already family-wise")
})

test_that("subtitle numbers: fixed decimals, one-sided interval named (no 4.71e-03, no bare 1.00)", {
  set.seed(1)
  d <- data.frame(g = factor(rep(1:5, each = 200)), y = round(rnorm(1000, 5, 1.8) + rep(c(0, 0, 0, 0, 0.25), each = 200)))
  set.seed(1)
  orig <- suppressWarnings(ggstatsplot::ggbetweenstats(d, g, y))
  expect_match(paste(deparse(orig$labels$subtitle), collapse = ""), "4.71e-03", fixed = TRUE)
  set.seed(1)
  p <- suppressWarnings(ggbetweenrain(d, g, y))
  sub <- paste(deparse(p$labels$subtitle), collapse = "")
  expect_no_match(sub, "[0-9]e-")
  expect_match(sub, "\".005\"", fixed = TRUE) # 0.00471 from the exact estimate; bounded: no leading zero
  expect_match(sub, "CI[\"90%\"]", fixed = TRUE) # two-sided 90% (0.2.5)
  # the recipe writes the same subtitle
  e <- run_recipe(recipe_betweenrain("d", "g", "y", stats = TRUE), d = d)
  expect_identical(paste(deparse(e$plot_subtitle), collapse = ""), sub)
  # a two-sided interval is left alone
  two <- suppressWarnings(ggbetweenrain(mtcars[mtcars$cyl != 6, ], cyl, mpg))
  expect_no_match(paste(deparse(two$labels$subtitle), collapse = ""), "one-sided")
  # unit: exact value preferred over the shown text
  lab <- quote(list(widehat(omega["p"]^2) == "1.14e-03", CI["95%"] ~ "[" * "0.00", "1.00" * "]"))
  out <- BetterGG:::.fixed_numbers(lab, data.frame(estimate = 0.0011449, conf.low = 0, conf.high = 1,
    effectsize = "Omega2 (partial)"))
  expect_identical(out, quote(list(widehat(omega["p"]^2) == "0.001", CI["95%, one-sided"] ~ "[" * "0.00", "1.00" * "]")))
})

test_that("raincloud recipes place everything as the functions do (5 groups, stats, y.limits, horizontal)", {
  set.seed(1)
  real <- suppressWarnings(ggbetweenrain(lk, group, likert9, bf.message = FALSE, y.limits = c(1, 9)))
  expect_recipe_matches(real, recipe_plot(recipe_betweenrain("lk", "group", "likert9", name = "r", stats = TRUE,
    y.limits = c(1, 9)), lk = lk))
  set.seed(1)
  real <- suppressWarnings(ggbetweenrain(lk, group, mean4, bf.message = FALSE, orientation = "horizontal"))
  expect_recipe_matches(real, recipe_plot(recipe_betweenrain("lk", "group", "mean4", name = "r", stats = TRUE,
    orientation = "horizontal"), lk = lk))
  w <- data.frame(id = rep(1:200, 3), cond = factor(rep(c("A", "B", "C"), each = 200)), y = lk$likert9[1:600])
  set.seed(1)
  real <- suppressWarnings(ggwithinrain(w, cond, y, subject.id = id, bf.message = FALSE))
  expect_recipe_matches(real, recipe_plot(recipe_withinrain("w", "cond", "y", "id", name = "r", stats = TRUE), w = w))
  expect_error(recipe_betweenrain("d", "g", "y", y.limits = c(7, 1)), "two increasing")
})

test_that("a named y = beside y.limits is the ggstatsplot argument, not an abbreviation", {
  expect_s3_class(suppressWarnings(ggbetweenrain(data = mtcars, x = cyl, y = mpg, results.subtitle = FALSE)), "ggplot")
  long <- data.frame(id = rep(1:10, 2), t = factor(rep(c("a", "b"), each = 10)), v = c(1:10, 3:12))
  expect_s3_class(suppressWarnings(ggwithinrain(data = long, x = t, y = v, results.subtitle = FALSE)), "ggplot")
  expect_s3_class(suppressWarnings(grouped_ggbetweenrain(data = mtcars, x = cyl, y = mpg, grouping.var = am,
    results.subtitle = FALSE)), "gg")
  expect_s3_class(suppressWarnings(ggbarstats(data = mtcars, x = am, y = cyl, results.subtitle = FALSE)), "ggplot")
  # a real abbreviation of BetterGG's own argument is still refused
  expect_error(ggbetweenrain(data = mtcars, x = cyl, y = mpg, y.lim = c(0, 40)), "abbreviation of 'y.limits'")
  expect_error(ggbarstats(data = mtcars, x = am, y = cyl, wrap = 20), "abbreviation of 'wrap_width'")
})
