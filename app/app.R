# =================================================================
#   Shiny app: Image Segmentation Explorer
#   Spectral clustering (baseline) vs LSC superpixels
#
#   Layout of this file:
#     1. Setup        - packages, helper code, data
#     2. SETTINGS     - fixed algorithm parameters (edit here!)
#     3. UI           - what the user sees (tabs, sliders, plots)
#     4. Server       - what happens when the user clicks/changes things
# =================================================================


# -----------------------------------------------------------------
# Setup
# -----------------------------------------------------------------
library(shiny)
library(shinythemes)
library(ggplot2)

# Load all project functions from ../R
for (f in list.files("../R", "\\.R$", full.names = TRUE)) source(f)

# Images shown in the "Image" dropdown
img_dir <- "../data/images"
imgs    <- list.files(img_dir, pattern = "\\.(jpg|jpeg|png)$", ignore.case = TRUE)

# Description of each example image, shown in the About tab.
# Add a row here when you add an image to data/images.
IMG_INFO <- data.frame(
  File     = c("IMG_9636.jpeg", "IMG_9652.jpeg", "IMG_9897.jpeg", "IMG_9999.jpg"),
  Content  = c("Koi fish in a green pond",
               "Ceramic crane relief on a red wall",
               "Black swan on rippled water",
               "White plate on a black background"),
  Source   = c("Own photo (iPhone 16 Pro, Oct 2026)",
               "Own photo (iPhone 16 Pro, Oct 2026)",
               "Own photo (iPhone 16 Pro, Oct 2026)",
               "123RF stock photo, image ID 70167899"),
  `Original size (px)` = c("4032 x 3024", "4032 x 3024", "4032 x 3024", "450 x 300"),
  `Why it is included` = c("Many small, colourful objects on a textured background",
                           "Large uniform regions with sharp colour edges",
                           "Dark object, reflections and water texture",
                           "Simple two-region scene with strong contrast"),
  check.names = FALSE)

# Runtime results for the Performance tab (made by experiments/exp_runtime.R).
# NULL if the experiment has not been run yet -> the tab stays empty.
bench <- if (file.exists("../results/runtime.rds")) readRDS("../results/runtime.rds")


# -----------------------------------------------------------------
#  SETTINGS - parameters that have no slider in the app
#    Change a value here and restart the app.
# -----------------------------------------------------------------

# Image size used by LSC in the Explore tab (long side in px).
# Larger = sharper but slower (481 px takes ~20-60 s)
LSC_MAX_SIDE <- 481

# Spectral clustering parameters used in the COMPARE tab
CMP_SPECTRAL <- list(
  sigma_dist = 1.5,   
  sigma_int  = 0.1, 
  neighbors  = 8,     
  normalized = TRUE  
)

# LSC parameters used in the COMPARE tab
CMP_LSC <- list(
  ratio = 0.75,     
  iters = 20,         
  tau   = 2           
)

# Fixed parameters for the EXPLORE tab
EXPLORE_SPECTRAL <- list(sigma_dist = 1.5, neighbors = 8, normalized = TRUE)
EXPLORE_LSC      <- list(iters = 20, tau = 2)


# -----------------------------------------------------------------
#  UI
#    Every input has an id (first argument, e.g. "k"); the server
#    reads it as input$k. Every output id (e.g. "seg") is filled by
#    output$seg in the server.
# -----------------------------------------------------------------
ui <- navbarPage(
  "Image Segmentation Explorer", theme = shinytheme("flatly"),

  # ---- ABOUT tab: information section (what data, where from, purpose) ----
  tabPanel("About", fluidRow(column(10, offset = 1,

    h3("Image Segmentation Explorer"),
    p("This dashboard accompanies our STAT 4060J final project (Computational Methods for Statistics ",
      "and Data Science, SJTU, Fall 2026). It lets you run and compare two image segmentation ",
      "algorithms that we implemented from scratch in R."),

    h4("Purpose"),
    p("Image segmentation divides an image into regions of similar pixels. We compare:"),
    tags$ul(
      tags$li(strong("Spectral clustering"), " (baseline): pixels form a similarity graph; the eigenvectors of its ",
              "normalized Laplacian are clustered with k-means into k segments."),
      tags$li(strong("Linear Spectral Clustering (LSC)"), ": pixels are mapped to a 10-dimensional colour and ",
              "position feature space where weighted k-means produces K small, compact regions (superpixels).")),
    p("The app shows how the two methods differ in segmentation quality, runtime and memory, and how ",
      "LSC depends on its parameters."),

    h4("The data"),
    p("The data are digital images. Each image is an array of pixels, and every pixel has a red, green ",
      "and blue value between 0 and 1. The app ships with four example images in ",
      code("data/images"), ":"),
    tableOutput("data_table"),
    plotOutput("data_thumbs", height = 170), br(),
    p("You can also upload your own JPEG or PNG image in the Explore tab. Uploaded images are only ",
      "used during your session and are not stored."),

    h4("How the data are processed"),
    tags$ul(
      tags$li("Images are downscaled before segmentation by keeping evenly spaced rows and columns. ",
              "Spectral clustering uses small images (20–100 px on the long side) because it stores an ",
              "N × N matrix for N pixels; LSC uses up to 481 px."),
      tags$li("Spectral clustering works on the ", strong("grayscale"), " image (brightness only). ",
              "LSC works on ", strong("colour"), ", converted to the CIELAB colour space."),
      tags$li("No ground-truth segmentations are used: results are compared visually and by runtime and memory.")),

    h4("How to use the app"),
    tags$ul(
      tags$li(strong("Explore: "), "pick an image, choose a method tab, set its parameters and press Run."),
      tags$li(strong("Compare: "), "run both methods on the same image, resolution and number of segments."),
      tags$li(strong("Performance: "), "runtime of both methods against image size, from our experiments.")),

    h4("References"),
    tags$ol(style = "font-size: 90%;",
      tags$li("J. Chen, Z. Li, B. Huang. Linear Spectral Clustering Superpixel. IEEE Transactions on ",
              "Image Processing, 26(7), 3317–3330, 2017."),
      tags$li("Z. Li, J. Chen. Superpixel Segmentation Using Linear Spectral Clustering. CVPR, 1356–1363, 2015."))
  ))),

  # ---- EXPLORE tab ----
  tabPanel("Explore", sidebarLayout(
    sidebarPanel(
      # Image choice (also used by the Compare tab)
      selectInput("img", "Image", imgs),
      fileInput("upload", "…or upload your own", accept = c(".jpg", ".jpeg", ".png")),

      # Algorithm choice as tabs. The tabset id "method" works like the old
      # radio button: input$method is "spectral" or "lsc" (the tab's value).
      tabsetPanel(id = "method", type = "tabs",

        # ---- Spectral tab ----
        tabPanel("Spectral clustering", value = "spectral",
          # Fixed parameters as a small grey note (values read from EXPLORE_SPECTRAL)
          helpText(style = "margin-top: 8px; font-size: 85%;",
            sprintf("Fixed: σ distance = %s, %s-connected pixels, %s Laplacian, grayscale input.",
                    EXPLORE_SPECTRAL$sigma_dist, EXPLORE_SPECTRAL$neighbors,
                    if (EXPLORE_SPECTRAL$normalized) "normalized" else "unnormalized")),
          # sliderInput(id, label, min, max, default, step)
          # Tick labels are spaced evenly from min to max, so a round min (0) and
          # max give round tick values. Values below a safe minimum are raised
          # in the server (see max(...) in res and cmp).
          sliderInput("k", "Number of segments k", 2, 10, 4),
          sliderInput("sig_int", "σ intensity", 0, 0.5, 0.1, step = 0.01),
          # Spectral is dense (N x N matrix): keep this small
          sliderInput("side", "Downscale to (px, long side)", 20, 100, 40, step = 5)),

        # ---- LSC tab ----
        tabPanel("LSC", value = "lsc",
          # Fixed parameters as a small grey note (values read from EXPLORE_LSC / LSC_MAX_SIDE)
          helpText(style = "margin-top: 8px; font-size: 85%;",
            sprintf("Fixed: image size %s px, max %s iterations, search window τ = %s, spatial weight = 1.",
                    LSC_MAX_SIDE, EXPLORE_LSC$iters, EXPLORE_LSC$tau)),
          sliderInput("K", "Target superpixels K", 0, 500, 50, step = 5),
          sliderInput("ratio", "Colour/spatial ratio r", 0, 3, 0.75, step = 0.05))
      ),

      radioButtons("view", "Display", c("Boundaries" = "bnd", "Mean colour" = "mean"), inline = TRUE),
      actionButton("run", "Run segmentation", class = "btn-primary", width = "100%")),

    mainPanel(
      fluidRow(column(6, plotOutput("orig", height = 320)),
               column(6, plotOutput("seg",  height = 320))),
      h4("Result"), tableOutput("stats")))),

  # ---- COMPARE tab ----
  tabPanel("Compare", sidebarLayout(
    sidebarPanel(
      p("Both methods run on the same image, at the same resolution, with the same number of segments."),
      sliderInput("cmp_side", "Image size (px, long side)", 20, 60, 50, step = 5),
      sliderInput("cmp_n", "Number of segments (k = K)", 0, 50, 10),
      radioButtons("cmp_view", "Display", c("Boundaries" = "bnd", "Mean colour" = "mean"), inline = TRUE),
      actionButton("cmp_run", "Run both", class = "btn-primary", width = "100%")),
    mainPanel(
      fluidRow(column(4, plotOutput("cmp_orig")),
               column(4, plotOutput("cmp_sc")),
               column(4, plotOutput("cmp_lsc"))),
      h4("Result"), tableOutput("cmp_table")))),

  # ---- PERFORMANCE tab ----
  tabPanel("Performance",
    plotOutput("rt_plot", height = 400),
    tableOutput("rt_table"))
)


# -----------------------------------------------------------------
#  Server
#    reactive()       recomputes automatically when its inputs change
#    eventReactive()  recomputes only when its button is clicked
#    render*()        draws an output; re-runs when what it uses changes
# -----------------------------------------------------------------
server <- function(input, output, session) {

  # ---------- Shared: which image file to use ----------
  # Uploaded file wins over the dropdown
  img_path <- reactive(if (!is.null(input$upload)) input$upload$datapath else file.path(img_dir, input$img))

  # Run a segmentation and catch errors, so a failure shows its real message
  safe_run <- function(fun, ...) tryCatch(run_timed(fun, ...), error = function(e)
    list(error = paste0(conditionMessage(e), " [in ", deparse(conditionCall(e))[1], "]")))

  # Boundaries or mean colour, depending on a radio button value
  show_as <- function(view, im, lab) if (view == "bnd") overlay_boundaries(im, lab) else mean_colour_image(im, lab)


  # ================= ABOUT =================
  # Table describing the example images
  output$data_table <- renderTable(IMG_INFO, striped = TRUE, spacing = "s")

  # Small thumbnails of the example images (in the order of IMG_INFO)
  output$data_thumbs <- renderPlot({
    files <- IMG_INFO$File[file.exists(file.path(img_dir, IMG_INFO$File))]
    par(mfrow = c(1, length(files)))
    for (f in files) plot_img(load_img(file.path(img_dir, f), 200), f)
  })


  # ================= EXPLORE =================
  img_full  <- reactive(load_img(img_path(), LSC_MAX_SIDE))   # for LSC and the "Original" plot
  img_small <- reactive(load_img(img_path(), input$side))     # for spectral

  # Runs when "Run segmentation" is clicked.
  # Slider values (input$...) are combined with the fixed EXPLORE_ settings.
  res <- eventReactive(input$run, {
    if (input$method == "spectral") {
      im   <- img_small()
      args <- c(list(img = im, k = input$k, sigma_int = max(input$sig_int, 0.01)), EXPLORE_SPECTRAL)
      fun  <- segment_spectral
    } else {
      im   <- img_full()
      args <- c(list(img = im, K = max(input$K, 2), ratio = max(input$ratio, 0.01)), EXPLORE_LSC)
      fun  <- segment_lsc
    }
    r <- withProgress(message = "Segmenting…", do.call(safe_run, c(list(fun), args)))
    c(r, list(img = im))
  })

  output$orig <- renderPlot(plot_img(img_full(), "Original"))

  output$seg <- renderPlot({
    r <- res()
    validate(need(is.null(r$error), paste("Segmentation failed:", r$error)))
    plot_img(show_as(input$view, r$img, r$labels), "Segmentation")
  })

  output$stats <- renderTable({
    r <- res()
    validate(need(is.null(r$error), ""))
    cbind(data.frame(Pixels = prod(dim(r$img)[1:2]), `Runtime (s)` = r$time,
                     `Peak mem (MB)` = r$mem, check.names = FALSE),
          segment_stats(r$labels))
  }, digits = 3)


  # ================= COMPARE =================
  # Same image at the same size for both methods
  cmp_img <- eventReactive(input$cmp_run, load_img(img_path(), input$cmp_side))

  # Runs both methods when "Run both" is clicked.
  # Number of segments from the slider + fixed CMP_SPECTRAL / CMP_LSC settings.
  # To control a parameter with a slider instead, e.g. LSC ratio:
  #   lsc = do.call(safe_run, c(list(segment_lsc, im, K = input$cmp_n,
  #                                  ratio = input$cmp_ratio), CMP_LSC[-1]))
  cmp <- eventReactive(input$cmp_run, {
    im <- cmp_img()
    n  <- max(input$cmp_n, 2)   # slider starts at 0 for round ticks; at least 2 segments
    withProgress(message = "Running both…", list(
      sc  = do.call(safe_run, c(list(segment_spectral, im, k = n), CMP_SPECTRAL)),
      lsc = do.call(safe_run, c(list(segment_lsc,      im, K = n), CMP_LSC))))
  })

  output$cmp_orig <- renderPlot(plot_img(cmp_img(), "Original"))

  output$cmp_sc <- renderPlot({
    r <- cmp()$sc
    validate(need(is.null(r$error), paste("Spectral clustering failed:", r$error)))
    plot_img(show_as(input$cmp_view, cmp_img(), r$labels), "Spectral clustering")
  })

  output$cmp_lsc <- renderPlot({
    r <- cmp()$lsc
    validate(need(is.null(r$error), paste("LSC failed:", r$error)))
    plot_img(show_as(input$cmp_view, cmp_img(), r$labels), "LSC")
  })

  # One row per method. To add a column, add another `Name` = c(spectral, lsc) line.
  output$cmp_table <- renderTable({
    r <- cmp(); n <- prod(dim(cmp_img())[1:2])
    validate(need(is.null(r$sc$error) && is.null(r$lsc$error), "See the error messages above."))
    data.frame(Method = c("Spectral clustering", "LSC"),
               Pixels = n,
               `Segments (target)` = max(input$cmp_n, 2),
               `Segments (actual)` = c(length(unique(as.vector(r$sc$labels))),
                                       length(unique(as.vector(r$lsc$labels)))),
               `Runtime (s)`       = c(r$sc$time, r$lsc$time),
               `Peak mem (MB)`     = c(r$sc$mem, r$lsc$mem),
               `Storage est. (MB)` = c(storage_estimate(n, "spectral_dense"), storage_estimate(n, "lsc")),
               check.names = FALSE)
  }, digits = 3)


  # ================= PERFORMANCE =================
  output$rt_plot <- renderPlot({
    req(bench)
    agg <- aggregate(time ~ method + pixels, bench, median)
    ggplot(agg, aes(pixels, time, colour = method)) + geom_point(size = 2) + geom_line() +
      scale_x_log10() + scale_y_log10() +
      labs(x = "Pixels (log)", y = "Runtime, s (log)", colour = "Method") + theme_minimal(base_size = 14)
  })

  # time = seconds, mem = measured peak MB, est = theoretical storage MB
  output$rt_table <- renderTable({
    req(bench); aggregate(cbind(time, mem, est) ~ method + pixels, bench, median)
  }, digits = 3)
}

shinyApp(ui, server)