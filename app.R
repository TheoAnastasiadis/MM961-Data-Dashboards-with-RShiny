library(shiny)
library(tidyr)
library(DT)
library(plotly)

# Side Panel; Selects file, product and date range, show paginated data

sidePanel <- sidebarPanel(
  # title
  h2("Inputs"),
  # select file (only when no file selected)
  conditionalPanel(
    "!output.has_data",
    div(id = "upload_box", fileInput("upload", "Upload a data file (5 MB maximum)", accept = ".csv"))
  ),
  # Change file (only when file selected)
  conditionalPanel(
    "output.has_data",
    div(
      class = "bordered-box",
      span(class = "file-label", textOutput("file_name")),
      actionButton("new_file",
        "Change File",
        icon = icon("file-arrow-up"),
        onclick = "$('#upload_box input').val(''); $('#upload_box .progress').css('visibility', 'hidden');"
      )
    )
  ),
  # Preview and filter paginated data (only when file selected)
  conditionalPanel(
    "output.has_data",
    fluidRow(
      column(4, selectInput("choice", "Select Product", choices = NULL, width = "100%")),
      column(8, dateRangeInput("dates", "Date range", format = "dd/mm/yyyy", width = "100%")),
    ),
    DTOutput("preview")
  ),
)

mainContent <- mainPanel(
  # title
  h2("Results"),
  # show results (only when file selected)
  conditionalPanel(
    "output.has_data",
    # show thresholds used
    div(
      class = "bordered-box",
      htmlOutput("summary", inline = TRUE),
      " ",
      actionButton("view_thresholds", "View thresholds", inline = TRUE, icon = icon("edit"), onclick = "$('#thresholds').toggle();"),
    ),
    # edit thresholds used
    div(
      id = "thresholds", style = "display: none;",
      p("Editing thersholds updates the results."),
      numericInput("run_threshold", "Run threshold (µg)", value = 70, min = 0),
      numericInput("run_length", "Run length (days)", value = 3, min = 1, step = 1),
      numericInput("single_threshold", "Single-point threshold (µg)", value = 140, min = 0),
      actionButton("hide_thresholds", "Hide thresholds", inline = TRUE, icon = icon("eye-slash"), onclick = "$('#thresholds').hide();"),
    ),
    # result 1; scatter plot
    h3("Time Plot"),
    plotlyOutput("plot"),
    # result 2; values
    h3("Report Values"),
    fluidRow(
      column(6, div(class = "bordered-box", htmlOutput("nonzero_residues"))),
      column(6, div(class = "bordered-box", htmlOutput("p_value")))
    ),
    # result 3; density plot
    h3("Density Plot"),
    plotlyOutput("density"),
  ),
  # prompt user to select file (only when no file selected)
  conditionalPanel("!output.has_data", p("Select a file to get started."))
)

# main content
ui <- fluidPage(
  lang = "en",
  tags$head(
    tags$title("Residue Explorer - ThinTin Toy Traders"), # page title
    tags$link(rel = "stylesheet", href = "styles.css") # import stylesheet
  ),
  # [header]
  div(class = "app-header", h1("Residue Explorer")),
  # [content]
  sidebarLayout(
    sidePanel,
    mainContent
  ),
  useBusyIndicators(), # show spinners (useful for large files)
  busyIndicatorOptions(spinner_color = colors.nursery_teal, spinner_type = "ring"),
)

server <- function(input, output, session) {
  # Inputs & Re-activity

  ## main data
  data <- reactive({
    # Validation 1 (file type)
    req(input$upload) # wait until a file is chosen
    ext <- tools::file_ext(input$upload$name)
    validate(need(ext == "csv", "Please upload a .csv file"))

    # Validation 2 (file schema)
    df <- read.csv(input$upload$datapath)
    validate(validate_residue_csv(df))

    # Output
    df
  })

  ## on main data change -> update filters
  observeEvent(data(), {
    df <- data()
    dates <- as.Date(df$date)
    updateSelectInput(session, "choice", choices = setdiff(names(df), "date"))
    updateDateRangeInput(
      session, "dates",
      start = min(dates), end = max(dates),
      min   = min(dates), max = max(dates)
    )
  })

  ## on filter change -> update final dataset
  filtered <- reactive({
    # Validation 1 (required filters, automatic)
    req(input$choice, input$dates)
    validate(need(input$dates[2] >= input$dates[1], "End date must be greater or equal to start date."))

    # Validation 2 (correct choice, automatic)
    df <- data()
    req(input$choice %in% names(df))
    df$date <- as.Date(df$date)

    # Output
    keep <- !is.na(df$date) &
      !is.na(df[[input$choice]]) &
      df$date >= input$dates[1] &
      df$date <= input$dates[2]

    df[keep, c("date", input$choice)]
  })

  ## on filter or threshold change -> recompute flags
  flags <- reactive({
    # Validation 1 (required)
    req(input$run_threshold, input$run_length, input$single_threshold)

    # Output (imported function)
    flag_points(
      filtered()[[input$choice]],
      run_threshold    = input$run_threshold,
      run_length       = input$run_length,
      single_threshold = input$single_threshold
    )
  })

  ## on main data change -> update conditions
  has_data <- reactiveVal(FALSE) # initially false
  observeEvent(input$upload, has_data(TRUE)) # set to true on upload
  observeEvent(input$new_file, has_data(FALSE)) # set back to false on clear

  # on scatter plot click -> update selected row
  observeEvent(event_data("plotly_click", source = "residue"), {
    i <- event_data("plotly_click", source = "residue")$customdata
    pos <- match(i, input$preview_rows_all)
    dataTableProxy("preview") %>%
      selectRows(i) %>%
      selectPage(ceiling(pos / 10))
  })

  # Outputs & Plots

  ## main data
  output$has_data <- reactive(has_data())
  output$file_name <- renderText({
    paste0("Showing ", input$upload$name)
  })

  ## these need to be computed even when gidden
  outputOptions(output, "has_data", suspendWhenHidden = FALSE)
  outputOptions(output, "file_name", suspendWhenHidden = FALSE)

  # data table
  output$preview <- renderDT({
    df <- filtered()
    df$flag <- flags()
    labels <- paste0("#", rownames(df))
    datatable(
      df,
      options = list(
        pageLength = 10,
        dom = "tip",
        columnDefs = list(
          # column 0 = row names, 1 = date, 2 = residue, 3 = flag
          list(targets = 3, visible = FALSE, searchable = FALSE),
          list(targets = 2, render = JS(
            "function(data, type, row) {",
            "  return type === 'display' && row[3] ? data + ' (above threshold)' : data;",
            "}"
          ))
        )
      ),
      colnames = c("Date", "Residue (µg)", "Flag"),
      rownames = labels,
      selection = "single"
    ) %>%
      formatDate("date", method = "toLocaleDateString", params = "en-GB")
  })

  ## threshold summary
  output$summary <- renderText({
    paste0(
      "Red points are either over <span class='attention'>",
      input$single_threshold,
      " µg</span> or more than <span class='attention'>",
      input$run_threshold, " µg for more than ",
      input$run_length, " days</span>."
    )
  })

  ## scatter plot
  output$plot <- renderPlotly({
    df <- filtered()
    plot_ly(df,
      x = ~date, y = ~ .data[[input$choice]],
      type = "scatter", mode = "lines+markers", source = "residue",
      text = paste0("#", rownames(df)), # use `#` to differentiate id with other numbers
      customdata = seq_len(nrow(df)),
      hovertemplate = paste(
        "Row %{text}",
        "Date: %{x|%d/%m/%Y}",
        "Residue: %{y:.2f}",
        "<extra></extra>",
        sep = "<br>"
      ),
      line = list(color = colors.nursery_teal, width = 2),
      marker = list(color = ifelse(flags(), colors.flagged, colors.ok), size = 9, line = list(color = colors.nursery_teal, width = 1.5))
    ) %>%
      layout(
        xaxis = list(title = "Date"),
        yaxis = list(title = "Residue (µg)"),
        font = list(family = "Nunito, sans-serif", color = colors.nursery_teal),
        shapes = list(
          list(
            type = "line", x0 = 0, x1 = 1, y0 = input$run_threshold, y1 = input$run_threshold,
            line = list(color = colors.black, dash = dashes.run, width = 2), xref = "paper"
          ),
          list(
            type = "line", x0 = 0, x1 = 1, y0 = input$single_threshold, y1 = input$single_threshold,
            line = list(color = colors.black, dash = dashes.single, width = 2), xref = "paper"
          )
        ),
        paper_bgcolor = colors.cream,
        plot_bgcolor = colors.cream,
        hoverlabel = list(bgcolor = colors.nursery_teal, font = list(color = colors.white))
      )
  })

  ## No of non-zero residue rows (of current product)
  output$nonzero_residues <- renderText({
    n <- sum(filtered()[[input$choice]] > 0)
    paste0("Results with 0 residue: <span class='attention'>", n, "</span>")
  })

  ## AD p-value of non-zero residue rows (of current product)
  output$p_value <- renderText({
    x <- filtered()[[input$choice]]
    x <- x[x > 0]
    p <- with_message(ad_pvalue(x), "P-value Error: ")
    paste0("Anderson–Darling p-value: <span class='attention'>", format.pval(p, digits = 3, eps = 0.001), "</span>")
  })

  ## density plot
  output$density <- renderPlotly({
    x <- filtered()[[input$choice]]
    x <- x[x > 0]
    d <- with_message(density(x, from = 0), "Density Plot Error: ")
    plot_ly(
      x = d$x, y = d$y, type = "scatter", mode = "lines",
      line = list(color = colors.nursery_teal, width = 2),
      hovertemplate = "Residue: %{x:.1f}<br>Density: %{y:.4f}<extra></extra>"
    ) %>%
      layout(
        xaxis = list(title = "Residue (µg)"),
        yaxis = list(title = "Density"),
        font = list(family = "Nunito, sans-serif", color = colors.nursery_teal),
        shapes = list(
          list(
            type = "line", y0 = 0, y1 = 1, x0 = input$run_threshold, x1 = input$run_threshold,
            line = list(color = colors.black, dash = dashes.run, width = 2), yref = "paper"
          ),
          list(
            type = "line", y0 = 0, y1 = 1, x0 = input$single_threshold, x1 = input$single_threshold,
            line = list(color = colors.black, dash = dashes.single, width = 2), yref = "paper"
          )
        ),
        paper_bgcolor = colors.cream,
        plot_bgcolor = colors.cream,
        hoverlabel = list(bgcolor = colors.nursery_teal, font = list(color = colors.white))
      )
  })
}

shinyApp(ui, server)
