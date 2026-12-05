boundary_mask <- function(labels) {
  H <- nrow(labels); W <- ncol(labels)
  b <- matrix(FALSE, H, W)
  b[, -W] <- b[, -W] | (labels[, -W] != labels[, -1])
  b[-H, ] <- b[-H, ] | (labels[-H, ] != labels[-1, ])
  b
}

overlay_boundaries <- function(img, labels, col = c(1, 0, 0)) {
  b <- boundary_mask(labels)
  for (ch in 1:3) { x <- img[, , ch]; x[b] <- col[ch]; img[, , ch] <- x }
  img
}

mean_colour_image <- function(img, labels) {
  H <- nrow(labels); W <- ncol(labels); l <- as.vector(labels)
  for (ch in 1:3) img[, , ch] <- matrix(ave(as.vector(img[, , ch]), l), H, W)
  img
}

plot_img <- function(img, main = "") {
  op <- par(mar = c(0, 0, if (nzchar(main)) 1.5 else 0, 0)); on.exit(par(op))
  plot(as.raster(img)); if (nzchar(main)) title(main, cex.main = 1)
}

# Saves a row of images at IEEE widths: 3.5 in for one column, 7.16 in for two
save_img_grid <- function(file, imgs, titles, width = 7.16, height = 2.2) {
  png(file, width = width, height = height, units = "in", res = 300)
  par(mfrow = c(1, length(imgs)))
  for (i in seq_along(imgs)) plot_img(imgs[[i]], titles[i])
  dev.off()
}