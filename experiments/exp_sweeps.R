# ==================================================================
# Experiment
#   Effect of K and of the colour/spatial ratio on LSC
# ==================================================================

# Load all R files
for (f in list.files("R", "\\.R$", full.names = TRUE)) source(f)

img <- load_img("data/images/IMG_9636.jpeg", max_side = 240)

# Effect of the number of superpixels K
Ks <- c(10, 100, 300, 800)
runs_K <- lapply(Ks, function(K) run_timed(segment_lsc, img, K = K))   # labels + runtime
labs_K <- lapply(runs_K, `[[`, "labels")
tab_K  <- data.frame(K = Ks,
                     segments = sapply(labs_K, function(l) length(unique(as.vector(l)))),
                     time_s   = sapply(runs_K, `[[`, "time"))
print(tab_K)
saveRDS(tab_K, "results/sweep_K.rds")   # numbers quoted in the report (runtime vs K)
save_seg_grid("figures/fig_K.png", img, labs_K, paste("K =", Ks))   # top: boundaries, bottom: mean colour

# Effect of the colour weight r (space weight = 1)
rs <- c(0.02, 0.2, 0.75, 1.5, 3)   # compact grid -> paper default -> good adherence -> too irregular
runs_r <- lapply(rs, function(r) run_timed(segment_lsc, img, K = 200, ratio = r))
labs_r <- lapply(runs_r, `[[`, "labels")
tab_r  <- cbind(r = rs, do.call(rbind, lapply(labs_r, segment_stats)),
                time_s = sapply(runs_r, `[[`, "time"))
print(tab_r)
saveRDS(tab_r, "results/sweep_ratio.rds")   # segment count and size spread per r
save_seg_grid("figures/fig_ratio.png", img, labs_r, paste("r =", rs))
