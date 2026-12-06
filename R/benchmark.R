# Wall time and peak R-heap memory of one call
run_timed <- function(fun, ...) {
  # Last gc() column = "max used (Mb)" (column count differs between R versions)
  g <- gc(reset = TRUE); base <- sum(g[, ncol(g)])
  t <- system.time(labels <- fun(...))[["elapsed"]]
  g <- gc();             peak <- sum(g[, ncol(g)]) - base
  list(labels = labels, time = t, mem = peak)       # mem in MB
}

# Theoretical storage in MB of the dominant arrays (8 bytes per double)
#  spectral_dense : one dense N x N matrix (W). A's code holds W, L and the full
#                   eigenvector matrix at once, so real peak is roughly 3x this.
#  spectral_sparse: what W would need if stored sparsely (for comparison only)
#  lsc            : two N x 10 feature matrices (phi and phi/w) + ~10 length-N vectors
storage_estimate <- function(n, method, neighbors = 8, k = 4) {
  switch(method,
         spectral_dense  = n^2 * 8 / 2^20,
         spectral_sparse = (n * (neighbors + 1) * 12 + n * k * 8) / 2^20,
         lsc             = (n * 20 * 8 + n * 10 * 8) / 2^20)
}

# 
segment_stats <- function(labels) {
  sz <- tabulate(as.vector(labels))
  sz <- sz[sz > 0]
  data.frame(segments = length(sz), mean_size = mean(sz),
             min_size = min(sz), max_size = max(sz))
}