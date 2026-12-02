library(shiny)

ui <- fluidPage(
  tags$head(
    tags$title("Residue Explorer - ThinTin Toy Traders"),
    tags$link(rel = "stylesheet", href = "styles.css")
  ),
  
  div(class = "app-header", h1("Residue Explorer")),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("x", "Choose something", choices = c("A", "B")),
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