library(shiny)
library(imager)
library(dplyr)

ui <- fluidPage(
  titlePanel("Image Processing Project"),

  sidebarLayout(
    sidebarPanel(
      fileInput("image", "Upload Image", accept = c('image/png', 'image/jpeg')),
      actionButton("negative", "Apply Negative"),
      actionButton("threshold", "Apply Threshold"),
      actionButton("average", "Apply Average Filter"),
      actionButton("laplacian", "Apply Laplacian"),
      actionButton("fourier", "Apply Fourier Transform"),
      sliderInput("thresh_val", "Threshold Value", min = 0, max = 255, value = 128)
    ),

    mainPanel(
      h4("Original Image"),
      imageOutput("origImage"),
      h4("Processed Image"),
      plotOutput("procImage")
    )
  )
)

server <- function(input, output) {

  fix_dims <- function(img) {
    dims <- dim(img)
    if (length(dims) == 2) {
      img <- as.cimg(array(img, dim = c(dims[1], dims[2], 1, 1)))
    } else if (length(dims) == 3) {
      img <- as.cimg(array(img, dim = c(dims[1], dims[2], dims[3], 1)))
    } else if (length(dims) == 4) {
      img <- as.cimg(img)
    } else {
      stop("Unsupported image dimensions")
    }
    return(img)
  }

  fftshift <- function(img_matrix) {
    rows <- nrow(img_matrix)
    cols <- ncol(img_matrix)

    row_mid <- ceiling(rows / 2)
    col_mid <- ceiling(cols / 2)

    top_left <- img_matrix[1:row_mid, 1:col_mid]
    top_right <- img_matrix[1:row_mid, (col_mid + 1):cols]
    bottom_left <- img_matrix[(row_mid + 1):rows, 1:col_mid]
    bottom_right <- img_matrix[(row_mid + 1):rows, (col_mid + 1):cols]

    shifted_matrix <- rbind(
      cbind(bottom_right, bottom_left),
      cbind(top_right, top_left)
    )
    return(shifted_matrix)
  }

  next_power_of_2 <- function(n) {
    2^ceiling(log2(n))
  }

  orig <- reactiveVal()
  proc <- reactiveVal()

  observeEvent(input$image, {
    img <- load.image(input$image$datapath)
    gray_img <- grayscale(img)
    gray_img <- fix_dims(gray_img)
    orig(gray_img)
    proc(gray_img)
  })

  output$origImage <- renderImage({
    req(input$image)
    list(
      src = input$image$datapath,
      width = 500,
      alt = "Original Image"
    )
  }, deleteFile = FALSE)

  output$procImage <- renderPlot({
    req(proc())
    plot(proc(), axes = FALSE)
  }, width = 500)

  observeEvent(input$negative, {
    req(orig())
    img <- orig()
    neg <- 1 - img
    proc(neg)
  })

  observeEvent(input$threshold, {
    req(orig())
    img <- orig()
    th_val <- input$thresh_val / 255
    th_mask <- img > th_val
    proc(as.cimg(th_mask))
  })

  observeEvent(input$average, {
    req(orig())
    img <- orig()
    mat <- as.matrix(img)

    pad <- function(m) {
      padded_rows <- rbind(m[1, , drop=FALSE], m, m[nrow(m), , drop=FALSE])
      padded <- cbind(padded_rows[, 1, drop=FALSE], padded_rows, padded_rows[, ncol(padded_rows), drop=FALSE])
      return(padded)
    }

    kernel <- matrix(1/9, nrow=3, ncol=3)
    padded <- pad(mat)
    result <- matrix(0, nrow(mat), ncol(mat))

    for (i in 2:(nrow(padded)-1)) {
      for (j in 2:(ncol(padded)-1)) {
        window <- padded[(i-1):(i+1), (j-1):(j+1)]
        result[i-1, j-1] <- sum(window * kernel)
      }
    }

    result_img <- as.cimg(result)
    result_img <- fix_dims(result_img)
    proc(result_img)
  })

observeEvent(input$laplacian, {
  req(orig())
  img <- orig()
  img <- fix_dims(img)

  laplacian_kernel <- matrix(c(0,  1, 0,
                               1, -4, 1,
                               0,  1, 0), nrow = 3)

  laplacian_kernel <- as.cimg(laplacian_kernel)

  lap_img <- correlate(img, laplacian_kernel)

  lap_img <- (lap_img - min(lap_img)) / (max(lap_img) - min(lap_img))

  edge_mask <- lap_img > 0.5

  edge_img <- as.cimg(as.numeric(edge_mask), dim=dim(lap_img))

  proc(edge_img)
})


  observeEvent(input$fourier, {
    req(orig())
    img <- orig()
    img_matrix <- as.matrix(img)

    orig_rows <- nrow(img_matrix)
    orig_cols <- ncol(img_matrix)

    padded_rows <- next_power_of_2(orig_rows)
    padded_cols <- next_power_of_2(orig_cols)

    padded_img_matrix <- matrix(0, nrow = padded_rows, ncol = padded_cols)

    padded_img_matrix[1:orig_rows, 1:orig_cols] <- img_matrix

    f_transform <- fft(padded_img_matrix)

    shifted_f_transform <- fftshift(f_transform)

    magnitude_spectrum <- log(1 + Mod(shifted_f_transform))

    magnitude_spectrum <- (magnitude_spectrum - min(c(magnitude_spectrum))) /
                          (max(c(magnitude_spectrum)) - min(c(magnitude_spectrum)))

    fourier_img <- as.cimg(magnitude_spectrum)
    proc(fourier_img)
  })
}

shinyApp(ui, server)library(shiny)
library(imager)
library(dplyr)

ui <- fluidPage(
  titlePanel("Image Processing Project"),

  sidebarLayout(
    sidebarPanel(
      fileInput("image", "Upload Image", accept = c('image/png', 'image/jpeg')),
      actionButton("negative", "Apply Negative"),
      actionButton("threshold", "Apply Threshold"),
      actionButton("average", "Apply Average Filter"),
      actionButton("laplacian", "Apply Laplacian"),
      actionButton("fourier", "Apply Fourier Transform"),
      sliderInput("thresh_val", "Threshold Value", min = 0, max = 255, value = 128)
    ),

    mainPanel(
      h4("Original Image"),
      imageOutput("origImage"),
      h4("Processed Image"),
      plotOutput("procImage")
    )
  )
)

server <- function(input, output) {

  fix_dims <- function(img) {
    dims <- dim(img)
    if (length(dims) == 2) {
      img <- as.cimg(array(img, dim = c(dims[1], dims[2], 1, 1)))
    } else if (length(dims) == 3) {
      img <- as.cimg(array(img, dim = c(dims[1], dims[2], dims[3], 1)))
    } else if (length(dims) == 4) {
      img <- as.cimg(img)
    } else {
      stop("Unsupported image dimensions")
    }
    return(img)
  }

  fftshift <- function(img_matrix) {
    rows <- nrow(img_matrix)
    cols <- ncol(img_matrix)

    row_mid <- ceiling(rows / 2)
    col_mid <- ceiling(cols / 2)

    top_left <- img_matrix[1:row_mid, 1:col_mid]
    top_right <- img_matrix[1:row_mid, (col_mid + 1):cols]
    bottom_left <- img_matrix[(row_mid + 1):rows, 1:col_mid]
    bottom_right <- img_matrix[(row_mid + 1):rows, (col_mid + 1):cols]

    shifted_matrix <- rbind(
      cbind(bottom_right, bottom_left),
      cbind(top_right, top_left)
    )
    return(shifted_matrix)
  }

  next_power_of_2 <- function(n) {
    2^ceiling(log2(n))
  }

  orig <- reactiveVal()
  proc <- reactiveVal()

  observeEvent(input$image, {
    img <- load.image(input$image$datapath)
    gray_img <- grayscale(img)
    gray_img <- fix_dims(gray_img)
    orig(gray_img)
    proc(gray_img)
  })

  output$origImage <- renderImage({
    req(input$image)
    list(
      src = input$image$datapath,
      width = 500,
      alt = "Original Image"
    )
  }, deleteFile = FALSE)

  output$procImage <- renderPlot({
    req(proc())
    plot(proc(), axes = FALSE)
  }, width = 500)

  observeEvent(input$negative, {
    req(orig())
    img <- orig()
    neg <- 1 - img
    proc(neg)
  })

  observeEvent(input$threshold, {
    req(orig())
    img <- orig()
    th_val <- input$thresh_val / 255
    th_mask <- img > th_val
    proc(as.cimg(th_mask))
  })

  observeEvent(input$average, {
    req(orig())
    img <- orig()
    mat <- as.matrix(img)

    pad <- function(m) {
      padded_rows <- rbind(m[1, , drop=FALSE], m, m[nrow(m), , drop=FALSE])
      padded <- cbind(padded_rows[, 1, drop=FALSE], padded_rows, padded_rows[, ncol(padded_rows), drop=FALSE])
      return(padded)
    }

    kernel <- matrix(1/9, nrow=3, ncol=3)
    padded <- pad(mat)
    result <- matrix(0, nrow(mat), ncol(mat))

    for (i in 2:(nrow(padded)-1)) {
      for (j in 2:(ncol(padded)-1)) {
        window <- padded[(i-1):(i+1), (j-1):(j+1)]
        result[i-1, j-1] <- sum(window * kernel)
      }
    }

    result_img <- as.cimg(result)
    result_img <- fix_dims(result_img)
    proc(result_img)
  })

observeEvent(input$laplacian, {
  req(orig())
  img <- orig()
  img <- fix_dims(img)

  laplacian_kernel <- matrix(c(0,  1, 0,
                               1, -4, 1,
                               0,  1, 0), nrow = 3)

  laplacian_kernel <- as.cimg(laplacian_kernel)

  lap_img <- correlate(img, laplacian_kernel)

  lap_img <- (lap_img - min(lap_img)) / (max(lap_img) - min(lap_img))

  edge_mask <- lap_img > 0.5

  edge_img <- as.cimg(as.numeric(edge_mask), dim=dim(lap_img))

  proc(edge_img)
})


  observeEvent(input$fourier, {
    req(orig())
    img <- orig()
    img_matrix <- as.matrix(img)

    orig_rows <- nrow(img_matrix)
    orig_cols <- ncol(img_matrix)

    padded_rows <- next_power_of_2(orig_rows)
    padded_cols <- next_power_of_2(orig_cols)

    padded_img_matrix <- matrix(0, nrow = padded_rows, ncol = padded_cols)

    padded_img_matrix[1:orig_rows, 1:orig_cols] <- img_matrix

    f_transform <- fft(padded_img_matrix)

    shifted_f_transform <- fftshift(f_transform)

    magnitude_spectrum <- log(1 + Mod(shifted_f_transform))

    magnitude_spectrum <- (magnitude_spectrum - min(c(magnitude_spectrum))) /
                          (max(c(magnitude_spectrum)) - min(c(magnitude_spectrum)))

    fourier_img <- as.cimg(magnitude_spectrum)
    proc(fourier_img)
  })
}

shinyApp(ui, server)
