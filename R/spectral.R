# Spectral clustering (Person A) - functions extracted from 1.1_Spectral_Clustering.Rmd
# Do not edit here; edit the Rmd and re-extract, or edit both.

build_weights <- function(A, neighbors = 8L, sigma_dist = 1.5,
                          sigma_int = 0.15) {
  stopifnot(is.matrix(A), is.numeric(A), all(is.finite(A)),
            all(dim(A) > 0), neighbors %in% c(4L, 8L),
            is.finite(sigma_dist), sigma_dist > 0,
            is.finite(sigma_int), sigma_int > 0)
  m <- nrow(A)
  n <- ncol(A)
  W <- matrix(0, m * n, m * n)
  # Visit each undirected edge once, then fill both symmetric entries.
  offsets <- rbind(c(1L, 0L), c(0L, 1L))
  if (neighbors == 8L) offsets <- rbind(offsets, c(1L, 1L), c(-1L, 1L))
  for (c in seq_len(n)) {
    for (r in seq_len(m)) {
      i <- r + (c - 1L) * m
      for (s in seq_len(nrow(offsets))) {
        rr <- r + offsets[s, 1L]
        cc <- c + offsets[s, 2L]
        if (rr >= 1L && rr <= m && cc >= 1L && cc <= n) {
          j <- rr + (cc - 1L) * m
          spatial_sq <- sum(offsets[s, ]^2)
          intensity_sq <- (A[r, c] - A[rr, cc])^2
          weight <- exp(-spatial_sq / sigma_dist^2 -
                        intensity_sq / sigma_int^2)
          W[i, j] <- W[j, i] <- weight
        }
      }
    }
  }
  W
}

kmeans_manual <- function(X, k, nstart = 5L, max_iter = 300L) {
  stopifnot(is.matrix(X), all(is.finite(X)), k >= 1, k <= nrow(X),
            k == as.integer(k), nstart >= 1, max_iter >= 1)
  N <- nrow(X)
  best <- NULL
  for (start in seq_len(nstart)) {
    centers <- X[sample.int(N, k), , drop = FALSE]
    previous <- integer(N)
    converged <- FALSE
    for (iter in seq_len(max_iter)) {
      distances <- matrix(0, N, k)
      for (g in seq_len(k)) {
        difference <- sweep(X, 2, centers[g, ], "-")
        distances[, g] <- rowSums(difference^2)
      }
      labels <- max.col(-distances, ties.method = "first")
      counts <- tabulate(labels, nbins = k)
      for (g in which(counts == 0L)) {
        candidates <- which(counts[labels] > 1L)
        losses <- distances[cbind(candidates, labels[candidates])]
        chosen <- candidates[which.max(losses)]
        donor <- labels[chosen]
        labels[chosen] <- g
        counts[donor] <- counts[donor] - 1L
        counts[g] <- 1L
      }
      for (g in seq_len(k)) {
        centers[g, ] <- colMeans(X[labels == g, , drop = FALSE])
      }
      if (identical(labels, previous)) {
        converged <- TRUE
        break
      }
      previous <- labels
    }
    objective <- sum((X - centers[labels, , drop = FALSE])^2)
    if (converged && (is.null(best) || objective < best$objective)) {
      best <- list(labels = labels, centers = centers,
                   objective = objective, iterations = iter, converged = TRUE)
    }
  }
  if (is.null(best)) stop("No k-means start converged; increase max_iter.")
  best
}

spectral_segment <- function(A, k = 3L, normalized = TRUE, neighbors = 8L,
                             sigma_dist = 1.5, sigma_int = 0.15,
                             nstart = 5L, seed = 123L) {
  stopifnot(length(k) == 1L, k >= 1, k <= length(A), k == as.integer(k))
  set.seed(seed)
  timing <- system.time({
    W <- build_weights(A, neighbors, sigma_dist, sigma_int)
    degrees <- rowSums(W)
    isolated <- which(degrees == 0)
    active <- which(degrees > 0)
    labels <- integer(length(A))
    if (length(isolated)) labels[isolated] <- seq_along(isolated)
    remaining_k <- k - length(isolated)
    selected_values <- numeric(0)
    eigen_residual <- 0
    orthogonality_error <- 0
    km_objective <- 0
    km_iterations <- 0L
    laplacian_zero_error <- 0
    if (!length(active)) {
      if (k != length(A)) stop("Every pixel is isolated: use one cluster per pixel.")
    } else {
      if (remaining_k < 1 || remaining_k > length(active)) {
        stop("Insufficient or invalid cluster budget after isolating zero-degree pixels.")
      }
      Wa <- W[active, active, drop = FALSE]
      d <- degrees[active]
      if (normalized) {
        L <- diag(length(active)) - Wa / sqrt(outer(d, d))
        zero_vector <- sqrt(d)
      } else {
        L <- diag(d, nrow = length(d)) - Wa
        zero_vector <- rep(1, length(active))
      }
      laplacian_zero_error <- max(abs(L %*% zero_vector))
      # Use base R for the full symmetric eigendecomposition.
      # Reorder to select the smallest eigenvalues, including the zero eigenvalue.
      eig <- eigen(L, symmetric = TRUE)
      indices <- order(eig$values)[seq_len(remaining_k)]
      Q <- eig$vectors[, indices, drop = FALSE]
      selected_values <- eig$values[indices]
      eigen_residual <- max(abs(L %*% Q -
                                 sweep(Q, 2, selected_values, "*")))
      orthogonality_error <- max(abs(crossprod(Q) - diag(remaining_k)))
      embedding <- Q
      if (normalized) {
        row_norms <- sqrt(rowSums(Q^2))
        nonzero <- row_norms > 0
        embedding[nonzero, ] <- sweep(Q[nonzero, , drop = FALSE],
                                      1, row_norms[nonzero], "/")
      }
      km <- kmeans_manual(embedding, remaining_k, nstart = nstart)
      labels[active] <- km$labels + length(isolated)
      km_objective <- km$objective
      km_iterations <- km$iterations
    }
    label_image <- matrix(labels, nrow(A), ncol(A))
    # Show each segment using its mean input intensity.
    # This visualization is not the spectral clustering objective.
    means <- vapply(seq_len(k), function(g) mean(A[labels == g]), numeric(1))
    mean_image <- matrix(means[labels], nrow(A), ncol(A))
  })
  list(labels = label_image, mean_image = mean_image,
       eigenvalues = selected_values, eigen_residual = eigen_residual,
       orthogonality_error = orthogonality_error,
       laplacian_zero_error = laplacian_zero_error,
       isolated = length(isolated), km_objective = km_objective,
       km_iterations = km_iterations, elapsed = unname(timing["elapsed"]),
       graph_bytes = as.numeric(object.size(W)))
}

# ---- Shared interface: img (H x W x 3 RGB in [0,1]) -> H x W label matrix ----
# Dense implementation: keep images small (long side <= ~60 px).
segment_spectral <- function(img, k = 4, sigma_dist = 1.5, sigma_int = 0.1,
                             neighbors = 8, normalized = TRUE) {
  A <- if (length(dim(img)) == 3)
    0.299 * img[, , 1] + 0.587 * img[, , 2] + 0.114 * img[, , 3] else img
  spectral_segment(A, k = as.integer(k), normalized = normalized,
                   neighbors = as.integer(neighbors),
                   sigma_dist = sigma_dist, sigma_int = sigma_int)$labels
}
