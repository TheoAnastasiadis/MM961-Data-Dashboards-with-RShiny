library(shiny)
library(tidyr)

ui <- fluidPage(
  tags$head(
    tags$title("Residue Explorer - ThinTin Toy Traders"),
    tags$link(rel = "stylesheet", href = "styles.css")
  ),
  
  div(class = "app-header", h1("Residue Explorer")),
  
  sidebarLayout(
    sidebarPanel(
      h2("Inputs"),
      fileInput(
        "upload", "Upload a data file (5 MB maximum)",
        accept = c(".csv", "text/csv"),
        buttonLabel = "Browse…",
        placeholder = "No file selected"
      ),
      actionButton("go", "Run")
    ),
    mainPanel(
      h2("Results"),
      fluidRow(
        column(6, selectInput("choice", "Select Product", choices = NULL, width = "100%")),
        column(6, dateRangeInput("dates", "Date range", format = "dd/mm/yyyy", width = "100%"))
      ),
      tableOutput("preview")
    )
  )
)

server <- function(input, output, session) {
  
  # Step 0; Wait for data
  
  data <- reactive({
    req(input$upload) # wait until a file is chosen
    ext <- tools::file_ext(input$upload$name)
    validate(need(ext == "csv", "Please upload a .csv file"))
    df <- read.csv(input$upload$datapath)
    validate(validate_residue_csv(df))
    df
  })
  
  # Step 1; Select subset
  
  observeEvent(data(), {
    df <- data()
    dates <- as.Date(df$date)
    updateSelectInput(session, "choice", choices = setdiff(names(df), "date"))
    updateDateRangeInput(session, "dates",
      start = min(dates), end = max(dates),
      min   = min(dates), max = max(dates)
    )
  })
  
  # Step 2; Filter
  
  filtered <- reactive({
    req(input$choice, input$dates)
    df <- data()
    df$Row <- paste("#", seq_len(nrow(df))) # keep original rows
    df$Date <- as.Date(df$date)
    
    keep <- !is.na(df$date) &
      !is.na(df[, c(input$choice)])
      df$date >= input$dates[1] &
      df$date <= input$dates[2]
    
    df[keep, c("Row", "Date", input$choice)]
   })
  
  output$preview <- renderTable({
    df <- filtered()
    df$Date <- format(df$Date, "%d/%m/%Y")
    df
  }, width = "100%")
}

shinyApp(ui, server)