library(shiny)

ui <- fluidPage(
  titlePanel("Black & White Image Classifier"),
  
  sidebarLayout(
    sidebarPanel(
      fileInput(
        "image_file",
        "Upload a black & white image",
        accept = c("image/png", "image/jpeg", "image/jpg", "image/bmp", "image/tiff")
      ),
      helpText("Supported formats: PNG, JPEG, BMP, TIFF."),
      radioButtons(
        "tooth_type",
        "Tooth type",
        choices = c("LM1","LM2","LM3","UM1","UM2","UM3"),
        selected = "LM1"
      ),
      actionButton("classify_btn", "Classify", class = "btn-primary"),
      actionButton("closest_btn", "Find Closest Teeth", class = "btn-primary"),
      tags$hr(),
      uiOutput("status_ui")
    ),
    
    mainPanel(
      fluidRow(
        column(
          6,
          h4("Preview"),
          imageOutput("image_preview", height = "350px")
        ),
        column(
          6,
          h4("Predicted Class"),
          uiOutput("result_ui"),
          tableOutput("table")
        )
      )
    )
  )
)


