# ==================================================================
# Experiment
#   Runtime experiment
# ==================================================================

# Load all R scripts
for (f in list.files("R", "\\.R$", full.names = TRUE)) source(f)
library(ggplot2)

imgs  <- list.files("data/images", pattern = "\\.(jpe?g|png)$", ignore.case = TRUE, full.names = TRUE)[1:3]
grid  <- rbind(
  expand.grid(img = imgs, side = c(20, 30, 40, 50, 60, 80), method = "spectral", rep = 1, stringsAsFactors = FALSE),
  expand.grid(img = imgs, side = c(20, 30, 40, 50, 60, 80, 150, 240, 321, 481), method = "lsc", rep = 1, stringsAsFactors = FALSE),
  stringsAsFactors = FALSE)

res <- do.call(rbind, lapply(seq_len(nrow(grid)), function(i) {
  g  <- grid[i, ]
  im <- load_img(g$img, g$side)
  n  <- prod(dim(im)[1:2])
  r  <- if (g$method == "spectral")
    run_timed(segment_spectral, im, k = 4)
  else
    run_timed(segment_lsc, im, K = max(25, round(n / 150)))
  data.frame(img = basename(g$img), method = g$method, pixels = n,
             time = r$time, mem = r$mem,
             est = storage_estimate(n, if (g$method == "spectral") "spectral_dense" else "lsc"))
}))
saveRDS(res, "results/runtime.rds")

# Median over the images at each size = values in the report table
agg <- aggregate(cbind(time, mem, est) ~ method + pixels, res, median)
print(agg)
write.csv(agg, "results/runtime_table.csv", row.names = FALSE)

# Empirical growth rate: slope of log(time) vs log(pixels) (1 = linear, 3 = cubic)
slopes <- sapply(split(agg, agg$method), function(d) coef(lm(log(time) ~ log(pixels), d))[[2]])
print(round(slopes, 2))
saveRDS(slopes, "results/runtime_slopes.rds")
p <- ggplot(agg, aes(pixels, time, colour = method)) +
  geom_point() + geom_line() + scale_x_log10() + scale_y_log10() +
  labs(x = "Pixels", y = "Runtime (s)", colour = NULL) + theme_bw(base_size = 9)
ggsave("figures/fig_runtime.png", p, width = 3.5, height = 2.5, dpi = 300)