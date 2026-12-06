# ==================================================================
# Experiment
#   Effect of K and of the colour/spatial ratio on LSC
# ==================================================================

# Load all R files
for (f in list.files("R", "\\.R$", full.names = TRUE)) source(f)

img <- load_img("data/marie_testset0/IMG_9636.jpeg", max_side = 240)

# Effect of the number of superpixels K
Ks <- c(10, 100, 300, 800)
labs_K <- lapply(Ks, function(K) segment_lsc(img, K = K))
save_seg_grid("figures/fig_K.png", img, labs_K, paste("K =", Ks))   # top: boundaries, bottom: mean colour

# Effect of the colour weight r (space weight = 1)
rs <- c(0.02, 0.2, 0.75, 1.5, 3)   # compact grid -> paper default -> good adherence -> too irregular
labs_r <- lapply(rs, function(r) segment_lsc(img, K = 200, ratio = r))
save_seg_grid("figures/fig_ratio.png", img, labs_r, paste("r =", rs))
