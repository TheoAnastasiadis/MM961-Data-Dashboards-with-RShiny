library(shiny)

ui <- fluidPage(
  tags$head(
    tags$title("Residue Explorer - ThinTin Toy Traders"),
    tags$link(rel = "stylesheet", href = "styles.css")
  ),
  
  div(class = "app-header", h1("Residue Explorer")),
  
  sidebarLayout(
    sidebarPanel(
      fileInput(
        "upload", "Upload a data file",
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

server <- function(input, output, session) {}

shinyApp(ui, server)