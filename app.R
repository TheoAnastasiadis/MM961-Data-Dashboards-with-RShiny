library(shiny)

ui <- fluidPage(
  tags$head(
    tags$title("Residue Explorer - ThinTin Toy Traders"),
    tags$link(rel = "stylesheet", href = "styles.css")
  ),
  
  div(class = "app-header", h1("Residue Explorer")),
  
  sidebarLayout(
    sidebarPanel(
      h3("Inputs"),
      fileInput(
        "upload", "Upload a data file (5 MB maximum)",
        accept = c(".csv", "text/csv"),
        buttonLabel = "Browse…",
        placeholder = "No file selected"
      ),
      actionButton("go", "Run")
    ),
    mainPanel(
      h3("Results"),
      p("Body text appears in Nursery Teal on Cream.")
    )
  )
)

server <- function(input, output, session) {
  data <- reactive({
    req(input$upload)                       # wait until a file is chosen
    ext <- tools::file_ext(input$upload$name)
    validate(need(ext == "csv", "Please upload a .csv file"))
    read.csv(input$upload$datapath)
  })
  
  output$preview <- renderTable({
    head(data(), 10)
  })
}

shinyApp(ui, server)