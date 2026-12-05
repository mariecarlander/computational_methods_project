segment_dummy <- function(img, k = 4, K = k, ...) {
  H <- nrow(img); W <- ncol(img)
  X <- cbind(matrix(rgb_to_lab(img), ncol = 3),
             rep(1:H, W) / H * 50, rep(1:W, each = H) / W * 50)
  matrix(kmeans(X, K, iter.max = 20)$cluster, H, W)
}
segment_spectral <- function(img, k, ...) segment_dummy(img, k = k)
segment_lsc      <- function(img, K, ...) segment_dummy(img, K = K)