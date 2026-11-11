# Compare rain-dot layouts on tied (Likert) and continuous data.
pkgload::load_all(".", quiet = TRUE)
source("dev/visual-checks/sim-data.R")
d <- sim_rain_data()
out <- "dev/visual-checks/dot-options"; dir.create(out, showWarnings = FALSE)
opts <- list(
  A_swarm_min = list(binwidth = grid::unit(c(1.4, Inf), "mm"), overflow = "compress"),
  B_swarm_fixed = list(binwidth = grid::unit(1.6, "mm"), overflow = "compress"),
  C_weave_fixed = list(binwidth = grid::unit(1.6, "mm"), overflow = "compress", layout = "weave"),
  D_hex_fixed = list(binwidth = grid::unit(1.6, "mm"), overflow = "compress", layout = "hex")
)
for (o in names(opts)) {
  ps <- lapply(c("likert9", "mean4", "cont"), function(v) {
    suppressWarnings(ggbetweenrain(d, group, !!rlang::sym(v), results.subtitle = FALSE, bf.message = FALSE,
      pairwise.display = "none", rain.args = opts[[o]])) + ggplot2::ggtitle(paste(o, v))
  })
  ps[[4]] <- suppressWarnings(ggbetweenrain(mtcars, cyl, mpg, results.subtitle = FALSE, bf.message = FALSE,
      pairwise.display = "none", rain.args = opts[[o]])) + ggplot2::ggtitle("mtcars")
  ragg::agg_png(file.path(out, paste0(o, ".png")), width = 14, height = 9, units = "in", res = 80)
  print(patchwork::wrap_plots(ps, ncol = 2)); dev.off()
}
