# ==================================================================
# Experiment
#   Head-to-head: same image, same resolution, same number of segments
# ==================================================================

# Load all R files
for (f in list.files("R", "\\.R$", full.names = TRUE)) source(f)

img <- load_img("data/images/IMG_9636.jpeg", max_side = 50)
ks  <- c(10, 25, 50)

rows <- list(); labs <- list(); titles <- c()
for (k in ks) {
  sc  <- run_timed(segment_spectral, img, k = k)
  lsc <- run_timed(segment_lsc, img, K = k, ratio = 0.75)   # same colour weight as the app (CMP_LSC)
  rows[[length(rows) + 1]] <- data.frame(
    segments_target = k, method = c("spectral", "lsc"),
    segments = c(length(unique(as.vector(sc$labels))), length(unique(as.vector(lsc$labels)))),
    time = c(sc$time, lsc$time), mem = c(sc$mem, lsc$mem))
  labs   <- c(labs, list(sc$labels, lsc$labels))
  titles <- c(titles, paste("Spectral k =", k), paste("LSC K =", k))
}
res <- do.call(rbind, rows); print(res)
saveRDS(res, "results/compare.rds")
# top row: boundaries, bottom row: mean colour
save_seg_grid("figures/fig_compare.png", img, labs, titles)
