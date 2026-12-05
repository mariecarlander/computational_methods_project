# -------------------------------------------------
#   Shiny app
# -------------------------------------------------

library(shiny); library(shinythemes); library(ggplot2)
for (f in list.files("../R", "\\.R$", full.names = TRUE)) source(f)

img_dir <- "../data/marie_testset0"
imgs    <- list.files(img_dir, pattern = "\\.(jpg|jpeg|png)$", ignore.case = TRUE)
bench   <- if (file.exists("../results/runtime.rds")) readRDS("../results/runtime.rds")

ui <- navbarPage(
  "Image Segmentation Explorer", theme = shinytheme("flatly"),
  
  tabPanel("About", fluidRow(column(8, offset = 2,
                                    h3("Purpose"),
                                    p("Compare pixel-level spectral clustering with Linear Spectral Clustering (LSC) superpixels."),
                                    h4("Data"),
                                    p("Natural images from the Berkeley Segmentation Dataset (BSDS500), 481×321 px. You can also upload your own image."),
                                    h4("Methods"),
                                    tags$ul(
                                      tags$li(strong("Spectral clustering: "), "pixel similarity graph → normalized Laplacian → eigenvectors → k-means."),
                                      tags$li(strong("LSC: "), "10-D kernel feature map → weighted k-means in local windows → connectivity merge.")),
                                    h4("How to use"),
                                    p("Explore: pick an image and a method, set the parameters, press Run. ",
                                      "Compare: both methods side by side. Performance: runtime against image size.")
  ))),
  
  tabPanel("Explore", sidebarLayout(
    sidebarPanel(
      selectInput("img", "Image", imgs),
      fileInput("upload", "…or upload your own", accept = c(".jpg", ".jpeg", ".png")),
      radioButtons("method", "Algorithm",
                   c("Spectral clustering" = "spectral", "LSC superpixels" = "lsc")),
      conditionalPanel("input.method == 'spectral'",
                       sliderInput("k", "Number of segments k", 2, 8, 4),
                       sliderInput("sig_int", "σ intensity", 0.01, 0.5, 0.1, step = 0.01),
                       sliderInput("side", "Downscale to (px, long side)", 40, 150, 80, step = 10)),
      conditionalPanel("input.method == 'lsc'",
                       sliderInput("K", "Target superpixels K", 25, 1000, 200, step = 25),
                       sliderInput("ratio", "Colour/spatial ratio r", 0.01, 0.5, 0.075, step = 0.005)),
      radioButtons("view", "Display", c("Boundaries" = "bnd", "Mean colour" = "mean"), inline = TRUE),
      actionButton("run", "Run segmentation", class = "btn-primary", width = "100%")),
    mainPanel(
      fluidRow(column(6, plotOutput("orig", height = 320)),
               column(6, plotOutput("seg",  height = 320))),
      h4("Result"), tableOutput("stats")))),
  
  tabPanel("Compare",
           fluidRow(column(4, plotOutput("cmp_orig")),
                    column(4, plotOutput("cmp_sc")),
                    column(4, plotOutput("cmp_lsc"))),
           p(em("Uses the parameters from the Explore tab; spectral clustering runs on the downscaled image."))),
  
  tabPanel("Performance",
           plotOutput("rt_plot", height = 400),
           tableOutput("rt_table"))
)

server <- function(input, output, session) {
  img_path <- reactive(if (!is.null(input$upload)) input$upload$datapath else file.path(img_dir, input$img))
  img_full <- reactive(load_img(img_path(), 481))
  img_small <- reactive(load_img(img_path(), input$side))
  
  run_method <- function(method, im) {
    if (method == "spectral") run_timed(segment_spectral, im, k = input$k, sigma_int = input$sig_int)
    else                      run_timed(segment_lsc, im, K = input$K, ratio = input$ratio)
  }
  show <- function(im, lab) if (input$view == "bnd") overlay_boundaries(im, lab) else mean_colour_image(im, lab)
  
  res <- eventReactive(input$run, {
    im <- if (input$method == "spectral") img_small() else img_full()
    withProgress(message = "Segmenting…", c(run_method(input$method, im), list(img = im)))
  })
  
  output$orig  <- renderPlot(plot_img(img_full(), "Original"))
  output$seg   <- renderPlot({ r <- res(); plot_img(show(r$img, r$labels), "Segmentation") })
  output$stats <- renderTable({
    r <- res()
    cbind(data.frame(Pixels = prod(dim(r$img)[1:2]), `Runtime (s)` = r$time,
                     `Peak mem (MB)` = r$mem, check.names = FALSE),
          segment_stats(r$labels))
  }, digits = 3)
  
  cmp <- eventReactive(input$run, withProgress(message = "Running both…", list(
    sc  = run_method("spectral", img_small()),
    lsc = run_method("lsc", img_full()))))
  output$cmp_orig <- renderPlot(plot_img(img_full(), "Original"))
  output$cmp_sc   <- renderPlot(plot_img(show(img_small(), cmp()$sc$labels),
                                         sprintf("Spectral (%.2f s)", cmp()$sc$time)))
  output$cmp_lsc  <- renderPlot(plot_img(show(img_full(), cmp()$lsc$labels),
                                         sprintf("LSC (%.2f s)", cmp()$lsc$time)))
  
  output$rt_plot <- renderPlot({
    req(bench)
    agg <- aggregate(time ~ method + pixels, bench, median)
    ggplot(agg, aes(pixels, time, colour = method)) + geom_point(size = 2) + geom_line() +
      scale_x_log10() + scale_y_log10() +
      labs(x = "Pixels (log)", y = "Runtime, s (log)", colour = "Method") + theme_minimal(base_size = 14)
  })
  output$rt_table <- renderTable({
    req(bench); aggregate(cbind(time, mem, est) ~ method + pixels, bench, median)
  }, digits = 3)
}

shinyApp(ui, server)