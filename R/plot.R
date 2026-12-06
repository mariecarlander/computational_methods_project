# ------------------------------------------------------------
# Plot images and find boundaries
# ------------------------------------------------------------

# takes the H × W label matrix and returns a TRUE/FALSE matrix of the same size
# a pixel is marked TRUE (a boundary) 
#   if its label differs from the pixel to its right or the pixel below it
boundary_mask <- function(labels) {
  H <- nrow(labels); W <- ncol(labels)
  b <- matrix(FALSE, H, W)
  b[, -W] <- b[, -W] | (labels[, -W] != labels[, -1])
  b[-H, ] <- b[-H, ] | (labels[-H, ] != labels[-1, ])
  b
}

# uses boundary_mask and paints those pixels in colour on a copy of the image
# default colour is red, i.e. R = 1, G = 0, B = 0
overlay_boundaries <- function(img, labels, col = c(1, 0, 0)) {
  b <- boundary_mask(labels)
  for (ch in 1:3) { x <- img[, , ch]; x[b] <- col[ch]; img[, , ch] <- x }
  img
}

# replaces every pixel with the average colour of its segment
mean_colour_image <- function(img, labels) {
  H <- nrow(labels); W <- ncol(labels); l <- as.vector(labels)
  for (ch in 1:3) img[, , ch] <- matrix(ave(as.vector(img[, , ch]), l), H, W)
  img
}

# displays an image array
plot_img <- function(img, main = "") {
  force(img)   # evaluate first, so Shiny's "not run yet" signal stays silent
  op <- par(mar = c(0, 0, if (nzchar(main)) 1.5 else 0, 0)); on.exit(par(op))
  graphics::plot(as.raster(img)); if (nzchar(main)) title(main, cex.main = 1)
}

# Saves a row of images at IEEE widths: 3.5 in for one column, 7.16 in for two
save_img_grid <- function(file, imgs, titles, width = 7.16, height = 2.2) {
  png(file, width = width, height = height, units = "in", res = 300)
  par(mfrow = c(1, length(imgs)))
  for (i in seq_along(imgs)) plot_img(imgs[[i]], titles[i])
  dev.off()
}

# Saves segmentations as two rows: boundaries on top, mean colour below.
# labels_list: list of label matrices for the same image `img`
# titles:      one title per column (shown above the top row)
save_seg_grid <- function(file, img, labels_list, titles, width = 7.16, height = NULL) {
  n <- length(labels_list)
  # Height from the image's aspect ratio so there is no empty space between rows
  if (is.null(height)) height <- 2 * (width / n) * nrow(img) / ncol(img) + 0.3
  png(file, width = width, height = height, units = "in", res = 300)
  layout(matrix(seq_len(2 * n), 2, byrow = TRUE),
         heights = c(1 + 0.3 / ((width / n) * nrow(img) / ncol(img)), 1))
  for (i in seq_len(n)) plot_img(overlay_boundaries(img, labels_list[[i]]), titles[i])
  for (i in seq_len(n)) plot_img(mean_colour_image(img, labels_list[[i]]))
  dev.off()
}
