## Including librarys
library(imager)
library(ggplot2)
library(colorspace)

segment_lsc2 <- function(
    ## Parameters
    img,
    scale_factor = 0.25,          # reduce image size
    number_of_superpixels = 1000, # desired number of superpixels
    color_weight = 0.075,         # importance of color
    space_weight = 1,             # importance of space
    tau = 2,                      # search window size
    maximum_iterations = 20      
    
  ){
  
  # resize image
  if (scale_factor < 1) {
    img <- imresize(img, scale = scale_factor)
  }
  
  # read values
  image_array <- as.array(img)
  width <- dim(image_array)[1]
  height <- dim(image_array)[2]
  number_of_pixels <- width * height
  
  red_matrix <- t(image_array[, , 1, 1])
  green_matrix <- t(image_array[, , 1, 2])
  blue_matrix <- t(image_array[, , 1, 3])
  
  cat("Image size:", width, "x", height, "=", number_of_pixels, "pixels\n")

  
  ## Convert color space and order the pixels
  pixel_row <- rep(1:height, times = width)
  pixel_col <- rep(1:width, each = height)
  
  red_values <- as.vector(red_matrix)
  green_values <- as.vector(green_matrix)
  blue_values <- as.vector(blue_matrix)
  
  # convert colorspace
  srgb_colors <- sRGB(R = red_values, G = green_values, B = blue_values)
  lab_colors <- as(srgb_colors, "LAB")
  lab_values <- coords(lab_colors)
  
  # normalize every component to [0, 1]
  l_values <- lab_values[, 1] / 100
  a_values <- (lab_values[, 2] + 128) / 255
  b_values <- (lab_values[, 3] + 128) / 255
  x_values <- (pixel_col - 1) / (width - 1)
  y_values <- (pixel_row - 1) / (height - 1)
  
  lab_normalized <- cbind(l_values, a_values, b_values)

  
  ## Map each p to a 10-dimensional vector
  # define function 
  w <- function(l, a, b, x, y) {
    half_pi <- pi / 2
    mapped_vector <- c(color_weight * cos(half_pi * l),
                       color_weight * sin(half_pi * l),
                       2.55 * color_weight * cos(half_pi * a),
                       2.55 * color_weight * sin(half_pi * a),
                       2.55 * color_weight * cos(half_pi * b),
                       2.55 * color_weight * sin(half_pi * b),
                       space_weight * cos(half_pi * x),
                       space_weight * sin(half_pi * x),
                       space_weight * cos(half_pi * y),
                       space_weight * sin(half_pi * y))
    mapped_vector
  }
  
  # apply function
  weighted_features <- t(sapply(1:number_of_pixels, function(i) {
    w(l_values[i], a_values[i], b_values[i], x_values[i], y_values[i])
  }))
  
  sum_of_all_vectors <- colSums(weighted_features)
  pixel_weights <- as.vector(weighted_features %*% sum_of_all_vectors)
  
  # eliminate pixel weights
  feature_space <- weighted_features / pixel_weights

  
  
  ## Sampling starting points for the k-means algorithm
  # create seeds
  pixels_per_superpixel <- number_of_pixels / number_of_superpixels
  seeds_in_x_direction <- round(width / sqrt(pixels_per_superpixel))
  seeds_in_y_direction <- round(height / sqrt(pixels_per_superpixel))
  seeds_in_x_direction <- max(seeds_in_x_direction, 1)
  seeds_in_y_direction <- max(seeds_in_y_direction, 1)
  
  
  number_of_superpixels <- seeds_in_x_direction * seeds_in_y_direction  # real K
  interval_x <- width / seeds_in_x_direction    # vx
  interval_y <- height / seeds_in_y_direction   # vy
  
  seed_row <- rep(0, number_of_superpixels)
  seed_col <- rep(0, number_of_superpixels)
  
  seed_number <- 0
  for (i in 1:seeds_in_x_direction) {
    for (j in 1:seeds_in_y_direction) {
      seed_number <- seed_number + 1
      seed_col[seed_number] <- round((i - 0.5) * interval_x)
      seed_row[seed_number] <- round((j - 0.5) * interval_y)
    }
  }
  seed_col <- pmin(pmax(seed_col, 1), width)
  seed_row <- pmin(pmax(seed_row, 1), height)
  
  # move each seed to its lowest gradient neighbor in a 3x3 space
  get_gradient <- function(row, col) {
    row_up <- max(row - 1, 1)
    row_down <- min(row + 1, height)
    col_left <- max(col - 1, 1)
    col_right <- min(col + 1, width)
    
    index_up <- (col - 1) * height + row_up
    index_down <- (col - 1) * height + row_down
    index_left <- (col_left - 1) * height + row
    index_right <- (col_right - 1) * height + row
    
    gradient <- 0
    for (channel in 1:3) {
      gradient <- gradient +
        (lab_normalized[index_down, channel] - lab_normalized[index_up, channel])^2 +
        (lab_normalized[index_right, channel] - lab_normalized[index_left, channel])^2
    }
    gradient
  }
  
  for (k in 1:number_of_superpixels) {
    lowest_gradient <- Inf
    best_row <- seed_row[k]
    best_col <- seed_col[k]
    for (row_shift in -1:1) {
      for (col_shift in -1:1) {
        test_row <- seed_row[k] + row_shift
        test_col <- seed_col[k] + col_shift
        if (test_row >= 1 && test_row <= height && test_col >= 1 && test_col <= width) {
          test_gradient <- get_gradient(test_row, test_col)
          if (test_gradient < lowest_gradient) {
            lowest_gradient <- test_gradient
            best_row <- test_row
            best_col <- test_col
          }
        }
      }
    }
    seed_row[k] <- best_row
    seed_col[k] <- best_col
  }

  
  ## Apply k-means algorithm until convergence
  # define start values
  center_row <- seed_row
  center_col <- seed_col
  seed_index <- (seed_col - 1) * height + seed_row
  cluster_means <- feature_space[seed_index, , drop = FALSE]   # K rows, 10 columns
  
  pixel_label <- rep(0, number_of_pixels)
  
  # half size of the search window
  window_half_width <- tau * interval_x / 2
  window_half_height <- tau * interval_y / 2
  
  # update labels
  for (iteration in 1:maximum_iterations) {
    
    old_label <- pixel_label
    best_distance <- rep(Inf, number_of_pixels)   
    
    # assign each pixel to the closest mean (label)
    for (k in 1:number_of_superpixels) {
      
      row_min <- max(1, round(center_row[k] - window_half_height))
      row_max <- min(height, round(center_row[k] + window_half_height))
      col_min <- max(1, round(center_col[k] - window_half_width))
      col_max <- min(width, round(center_col[k] + window_half_width))
      
      window_rows <- row_min:row_max
      window_cols <- col_min:col_max
      
      window_pixels <- as.vector(outer(window_rows, (window_cols - 1) * height, "+"))
      
      distance <- rep(0, length(window_pixels))
      for (dimension in 1:10) {
        distance <- distance +
          (feature_space[window_pixels, dimension] - cluster_means[k, dimension])^2
      }
      
      is_closer <- distance < best_distance[window_pixels]
      best_distance[window_pixels[is_closer]] <- distance[is_closer]
      pixel_label[window_pixels[is_closer]] <- k
    }
    
    # update means (labels)
    cluster_sum_features <- matrix(0, nrow = number_of_superpixels, ncol = 10)
    cluster_sum_weights <- rep(0, number_of_superpixels)
    cluster_sum_rows <- rep(0, number_of_superpixels)
    cluster_sum_cols <- rep(0, number_of_superpixels)
    cluster_size <- rep(0, number_of_superpixels)
    
    for (pixel_number in 1:number_of_pixels) {
      k <- pixel_label[pixel_number]
      if (k > 0) {
        cluster_sum_features[k, ] <- cluster_sum_features[k, ] + weighted_features[pixel_number, ]
        cluster_sum_weights[k] <- cluster_sum_weights[k] + pixel_weights[pixel_number]
        cluster_sum_rows[k] <- cluster_sum_rows[k] + pixel_row[pixel_number]
        cluster_sum_cols[k] <- cluster_sum_cols[k] + pixel_col[pixel_number]
        cluster_size[k] <- cluster_size[k] + 1
      }
    }
    
    for (k in 1:number_of_superpixels) {
      if (cluster_size[k] > 0) {
        cluster_means[k, ] <- cluster_sum_features[k, ] / cluster_sum_weights[k]
        center_row[k] <- cluster_sum_rows[k] / cluster_size[k]
        center_col[k] <- cluster_sum_cols[k] / cluster_size[k]
      }
    }
    
    # amount of pixels, which changed their cluster
    changed_pixels <- sum(pixel_label != old_label)
    cat("Iteration", iteration, ": changed pixels =", changed_pixels, "\n")
    if (changed_pixels <= 0.001 * number_of_pixels) {
      break
    }
  }

  
  ## Merge small superpixels with their neighbours 
  # get neighbors
  get_neighbors <- function(pixel_number) {
    current_row <- pixel_row[pixel_number]
    current_col <- pixel_col[pixel_number]
    neighbors <- c()
    if (current_row > 1) neighbors <- c(neighbors, pixel_number - 1)
    if (current_row < height) neighbors <- c(neighbors, pixel_number + 1)
    if (current_col > 1) neighbors <- c(neighbors, pixel_number - height)
    if (current_col < width) neighbors <- c(neighbors, pixel_number + height)
    neighbors
  }
  
  # amount of connected components
  component_label <- rep(0, number_of_pixels)
  queue <- rep(0, number_of_pixels)
  number_of_components <- 0
  
  for (start_pixel in 1:number_of_pixels) {
    if (component_label[start_pixel] == 0) {
      number_of_components <- number_of_components + 1
      cluster_of_start <- pixel_label[start_pixel]
      component_label[start_pixel] <- number_of_components
      
      queue[1] <- start_pixel
      queue_head <- 1
      queue_tail <- 1
      while (queue_head <= queue_tail) {
        current_pixel <- queue[queue_head]
        queue_head <- queue_head + 1
        for (neighbor in get_neighbors(current_pixel)) {
          if (component_label[neighbor] == 0 && pixel_label[neighbor] == cluster_of_start) {
            component_label[neighbor] <- number_of_components
            queue_tail <- queue_tail + 1
            queue[queue_tail] <- neighbor
          }
        }
      }
    }
  }
  cat("Connected components found:", number_of_components, "\n")
  
  # porperties of each component
  component_size <- rep(0, number_of_components)
  component_sum_features <- matrix(0, nrow = number_of_components, ncol = 10)
  component_sum_weights <- rep(0, number_of_components)
  
  for (pixel_number in 1:number_of_pixels) {
    component <- component_label[pixel_number]
    component_size[component] <- component_size[component] + 1
    component_sum_features[component, ] <- component_sum_features[component, ] +
      weighted_features[pixel_number, ]
    component_sum_weights[component] <- component_sum_weights[component] +
      pixel_weights[pixel_number]
  }
  
  # merge small components
  minimum_size <- (number_of_pixels / number_of_superpixels) / 4
  is_small <- component_size < minimum_size
  small_components <- which(is_small)
  
  member_lists <- vector("list", number_of_components)
  for (pixel_number in 1:number_of_pixels) {
    component <- component_label[pixel_number]
    if (is_small[component]) {
      member_lists[[component]] <- c(member_lists[[component]], pixel_number)
    }
  }
  
  for (small_component in small_components) {
    
    if (component_size[small_component] == 0 || component_size[small_component] >= minimum_size) {
      next
    }
    
    members <- member_lists[[small_component]]
    
    neighbor_components <- c()
    for (pixel_number in members) {
      for (neighbor in get_neighbors(pixel_number)) {
        if (component_label[neighbor] != small_component) {
          neighbor_components <- c(neighbor_components, component_label[neighbor])
        }
      }
    }
    neighbor_components <- unique(neighbor_components)
    
    if (length(neighbor_components) > 0) {
      # choose the closest neighbor in the 10-dimensional feature space
      small_mean <- component_sum_features[small_component, ] / component_sum_weights[small_component]
      smallest_distance <- Inf
      best_neighbor <- neighbor_components[1]
      for (candidate in neighbor_components) {
        candidate_mean <- component_sum_features[candidate, ] / component_sum_weights[candidate]
        candidate_distance <- sum((small_mean - candidate_mean)^2)
        if (candidate_distance < smallest_distance) {
          smallest_distance <- candidate_distance
          best_neighbor <- candidate
        }
      }
      
      # merge
      component_label[members] <- best_neighbor
      if (is_small[best_neighbor]) {
        member_lists[[best_neighbor]] <- c(member_lists[[best_neighbor]], members)
      }
      component_size[best_neighbor] <- component_size[best_neighbor] + component_size[small_component]
      component_sum_features[best_neighbor, ] <- component_sum_features[best_neighbor, ] +
        component_sum_features[small_component, ]
      component_sum_weights[best_neighbor] <- component_sum_weights[best_neighbor] +
        component_sum_weights[small_component]
      component_size[small_component] <- 0
    }
  }
  
  # order remaining labels
  remaining_labels <- unique(component_label)
  final_label <- match(component_label, remaining_labels)
  cat("Final number of superpixels:", length(remaining_labels), "\n")

  
  ## Show the results
  

  label_matrix <- matrix(final_label, nrow = height, ncol = width)
  
  # identify boundary pixels
  is_boundary <- rep(FALSE, number_of_pixels)
  for (row in 1:height) {
    for (col in 1:width) {
      pixel_number <- (col - 1) * height + row
      if (col < width && label_matrix[row, col] != label_matrix[row, col + 1]) {
        is_boundary[pixel_number] <- TRUE
      }
      if (row < height && label_matrix[row, col] != label_matrix[row + 1, col]) {
        is_boundary[pixel_number] <- TRUE
      }
    }
  }
  
  # color boundaries
  boundary_red <- red_values
  boundary_green <- green_values
  boundary_blue <- blue_values
  boundary_red[is_boundary] <- 1
  boundary_green[is_boundary] <- 0
  boundary_blue[is_boundary] <- 0
  
  # assign mean color to superpixels
  number_of_final_superpixels <- length(remaining_labels)
  sum_red <- rep(0, number_of_final_superpixels)
  sum_green <- rep(0, number_of_final_superpixels)
  sum_blue <- rep(0, number_of_final_superpixels)
  superpixel_size <- rep(0, number_of_final_superpixels)
  
  for (pixel_number in 1:number_of_pixels) {
    superpixel <- final_label[pixel_number]
    sum_red[superpixel] <- sum_red[superpixel] + red_values[pixel_number]
    sum_green[superpixel] <- sum_green[superpixel] + green_values[pixel_number]
    sum_blue[superpixel] <- sum_blue[superpixel] + blue_values[pixel_number]
    superpixel_size[superpixel] <- superpixel_size[superpixel] + 1
  }
  
  mean_red <- sum_red[final_label] / superpixel_size[final_label]
  mean_green <- sum_green[final_label] / superpixel_size[final_label]
  mean_blue <- sum_blue[final_label] / superpixel_size[final_label]
  
  # plot results
  plot_data_boundaries <- data.frame(x = pixel_col, y = pixel_row,
                                     color = rgb(boundary_red, boundary_green, boundary_blue))
  plot_data_means <- data.frame(x = pixel_col, y = pixel_row,
                                color = rgb(mean_red, mean_green, mean_blue))
  
  ggplot(plot_data_boundaries, aes(x = x, y = y, fill = color)) +
    geom_raster() +
    scale_fill_identity() +
    scale_y_reverse() +
    coord_fixed() +
    theme_void() +
    ggtitle("LSC superpixel boundaries")
  
  ggplot(plot_data_means, aes(x = x, y = y, fill = color)) +
    geom_raster() +
    scale_fill_identity() +
    scale_y_reverse() +
    coord_fixed() +
    theme_void() +
    ggtitle("Superpixels filled with their mean color")

}


