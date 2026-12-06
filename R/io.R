# ---------------------------------------------------------------
# Image I/O 
#   without imager (no X11/XQuartz needed)
# ---------------------------------------------------------------

# Read a .jpg/.jpeg/.png into an H x W x 3 RGB array in [0,1].
# max_side: downscale (nearest neighbour) so the longest side is at most this many px.
load_img <- function(path, max_side = NULL) {
  # Read image
  ext <- tolower(tools::file_ext(path))
  img <- if (ext %in% c("jpg", "jpeg")) jpeg::readJPEG(path) else png::readPNG(path)
  
  # grayscale -> RGB
  if (length(dim(img)) == 2) img <- array(img, c(dim(img), 3))  
  
  # drop alpha (transparency)
  img <- img[, , 1:3, drop = FALSE]   
  
  # downscale if needed
  if (!is.null(max_side)) {
    s <- max_side / max(dim(img)[1:2])
    if (s < 1) {
      r <- round(seq(1, dim(img)[1], length.out = max(1, round(dim(img)[1] * s))))
      c <- round(seq(1, dim(img)[2], length.out = max(1, round(dim(img)[2] * s))))
      img <- img[r, c, , drop = FALSE]
    }
  }
  # Output image (H x W x 3 RGB array in [0,1])
  pmin(pmax(img, 0), 1)
}

# 
rgb_to_lab <- function(img) {
  d <- dim(img)
  lab <- grDevices::convertColor(matrix(img, ncol = 3), from = "sRGB", to = "Lab")
  array(lab, d)
}

# Grayscale
rgb_to_gray <- function(img) 0.299 * img[, , 1] + 0.587 * img[, , 2] + 0.114 * img[, , 3]
