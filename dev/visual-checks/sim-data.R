# Simulated data for the raincloud visual checks (5 groups x 200).
sim_rain_data <- function(seed = 2026) {
  set.seed(seed)
  g <- factor(rep(paste0("Cond", 1:5), each = 200))
  shift <- rep(c(0, 0.3, 0.6, 0.9, 1.2), each = 200)
  likert9 <- pmin(9, pmax(1, round(5 + shift + rnorm(1000, 0, 1.8))))
  items <- replicate(4, pmin(7, pmax(1, round(3.5 + shift * 0.8 + rnorm(1000, 0, 1.5)))))
  mean4 <- rowMeans(items)
  cont <- 50 + shift * 4 + rnorm(1000, 0, 10)
  data.frame(group = g, likert9 = likert9, mean4 = mean4, cont = cont)
}
