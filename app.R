library(shiny)
library(pdftools)
library(qpdf)
ui <- fluidPage(
  titlePanel("複数のPDFファイルを結合するツール"),
  
  fileInput("pdf_files", "PDFファイルを複数選択してください", 
            accept = ".pdf", multiple = TRUE),
  
  actionButton("merge", "PDFを結合する"),
  br(), br(),
  uiOutput("download_ui"),
  verbatimTextOutput("status")
)
server <- function(input, output, session) {
  pdf_output_file <- reactiveVal(NULL)
  
  output$download <- downloadHandler(
    filename = function() {
      paste0("merged_", format(Sys.time(), "%Y%m%dT%H%M"), ".pdf")
    },
    content = function(file) {
      file.copy(pdf_output_file(), file)
    }
  )
  
  observeEvent(input$merge, {
    req(input$pdf_files)
    
    # ファイル名の自然順で並べ替え
    files_info <- input$pdf_files
    sorted_indices <- order(tolower(files_info$name))
    sorted_paths <- files_info$datapath[sorted_indices]
    
    output_file <- tempfile(fileext = ".pdf")
    
    tryCatch({
      pdf_combine(sorted_paths, output = output_file)
      pdf_output_file(output_file)
      
      output$status <- renderText("PDFファイルを結合しました。")
      output$download_ui <- renderUI({
        downloadButton("download", "ダウンロード")
      })
      
    }, error = function(e) {
      output$status <- renderText(paste("エラー:", e$message))
    })
  })
  
  session$onSessionEnded(function() {
    stopApp()
  })
}
# アプリの起動
shinyApp(ui=ui,server=server) 
