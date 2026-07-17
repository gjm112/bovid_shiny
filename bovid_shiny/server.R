server <- function(input, output, session) {
  
  # Reactive: load & preprocess the uploaded image
  # Modify this.  
  uploaded_img <- reactive({
    req(input$image_file)
    img <- import_jpg(input$image_file$datapath)[[1]]
    if(polygon_area(img,signed = TRUE) > 0){print("fixing ccw");img <- img[nrow(img):1,]}

    make_same_num_points <- function(x, N = 500){
      out <- resamplecurve(t(x),N, mode = "C")
      return(out)
    }
    
    img <-  make_same_num_points(img, 100)
    v <- inverse_exp_coord_fixed(mean_list_overall[[input$tooth_type]]$betamean, img ,mode = "C", rotated = T)
    v_test <- data.frame(matrix(c(t(v$v)),nrow = 1))
    names(v_test) <- paste0("V",1:200)
    
    v_test
    
  })
  
  # Show a preview of the uploaded image
  output$image_preview <- renderImage({
    req(input$image_file)
    list(
      src = input$image_file$datapath,
      contentType = input$image_file$type,
      width = "100%",
      alt = "Uploaded image preview"
    )
  }, deleteFile = FALSE)
  
  output$status_ui <- renderUI({
    if (is.null(input$image_file)) {
      tags$p(style = "color: #888;", "No image uploaded yet.")
    } else {
      tags$p(style = "color: green;", "Image loaded. Click Classify.")
    }
  })
  
  # Run classification only when the button is clicked
  prediction <- eventReactive(input$classify_btn, {
    req(input$image_file)
    withProgress(message = "Classifying image...", value = 0.5, {
      predict(rf_models[[input$tooth_type]],newdata = uploaded_img(), type = "prob")
    })
  })
  
  output$result_ui <- renderUI({
    if (is.null(input$image_file)) {
      return(tags$p(style = "color: #888;", "Upload an image to get started."))
    }
    if (!is.null(input$classify_btn) && input$classify_btn == 0) {
      return(tags$p(style = "color: #888;", "Ready. Click Classify."))
    }
    
    pred <- tryCatch(prediction(), error = function(e) NULL)
    output$table <- renderTable(data.frame(tribe = colnames(pred),prob = paste0(100*pred,"%")))
    
    if (is.null(pred)) {
      return(tags$p(style = "color: #888;", "Click Classify to see the result."))
    }

    
  })
}