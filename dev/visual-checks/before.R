# Renders the 0.2.3 behaviour from the branch's base commit (run with BGG_PATH pointing at it).
pkgload::load_all(Sys.getenv("BGG_PATH", "."), quiet = TRUE)
source("dev/visual-checks/sim-data.R")
d <- sim_rain_data()
out <- Sys.getenv("BGG_OUT", "dev/visual-checks/before")
dir.create(out, showWarnings = FALSE, recursive = TRUE)
save1 <- function(p, f, w = 9, h = 6) { ragg::agg_png(file.path(out, f), width = w, height = h, units = "in", res = 110); on.exit(grDevices::dev.off()); print(p) }
for (v in c("likert9", "mean4", "cont")) {
  set.seed(1)
  p <- suppressWarnings(ggbetweenrain(d, group, !!rlang::sym(v), pairwise.display = "all", p.adjust.method = "holm"))
  save1(p, paste0("between-", v, "-all.png"))
}
set.seed(1)
p <- suppressWarnings(ggbetweenrain(d, group, likert9, pairwise.display = "significant") + ggplot2::scale_y_continuous(limits = c(1, 9), breaks = 1:9))
save1(p, "between-likert9-ylim.png")
set.seed(1)
p <- suppressWarnings(ggbetweenrain(d, group, mean4, orientation = "horizontal", pairwise.display = "all"))
save1(p, "between-mean4-horizontal.png")
