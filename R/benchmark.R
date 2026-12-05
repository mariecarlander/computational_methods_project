# Wall time and peak R-heap memory of one call
run_timed <- function(fun, ...) {
  base <- sum(gc(reset = TRUE)[, 6])
  t <- system.time(labels <- fun(...))[["elapsed"]]
  peak <- sum(gc()[, 6]) - base
  list(labels = labels, time = t, mem = peak)       # mem in MB
}

# Theoretical storage in MB, used alongside the measured values
storage_estimate <- function(n, method, neighbors = 8, k = 4) {
  switch(method,
         spectral_dense  = n^2 * 8 / 2^20,
         spectral_sparse = (n * (neighbors + 1) * 12 + n * k * 8) / 2^20,  # dgCMatrix + eigenvectors
         lsc             = (n * 10 * 8 + n * (8 + 8 + 4)) / 2^20)          # phi + weight, dist, label
}

segment_stats <- function(labels) {
  sz <- tabulate(as.vector(labels))
  sz <- sz[sz > 0]
  data.frame(segments = length(sz), mean_size = mean(sz),
             min_size = min(sz), max_size = max(sz))
}