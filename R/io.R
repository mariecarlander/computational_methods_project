library(imager)

load_img <- function(path, max_side = NULL) {
  im <- imager::load.image(path)
  if (spectrum(im) == 4) im <- rm.alpha(im)
  if (spectrum(im) == 1) im <- add.colour(im)
  if (!is.null(max_side)) {
    s <- max_side / max(width(im), height(im))
    if (s < 1) im <- imresize(im, s)
  }
  a <- as.array(im)[, , 1, ]          # imager: x, y, c
  a <- aperm(a, c(2, 1, 3))           # -> H x W x 3
  pmin(pmax(a, 0), 1)
}

rgb_to_lab <- function(img) {
  d <- dim(img)
  lab <- grDevices::convertColor(matrix(img, ncol = 3), from = "sRGB", to = "Lab")
  array(lab, d)                        # L in [0,100], a/b roughly [-128,127]
}

rgb_to_gray <- function(img) 0.299 * img[, , 1] + 0.587 * img[, , 2] + 0.114 * img[, , 3]