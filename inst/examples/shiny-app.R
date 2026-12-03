# Explore any CRAN package's function call graph.
# Run with: shiny::runApp(system.file("examples/shiny-app.R", package = "funtangle"))
library(shiny)
library(funtangle)

ui <- fluidPage(
  titlePanel("funtangle: explore any CRAN package"),
  funtangleOutput("web", height = "720px"),
  hr(),
  fluidRow(
    column(6, h4("input$web_package"), verbatimTextOutput("pkg")),
    column(6, h4("input$web_function"), verbatimTextOutput("fn"))
  )
)

server <- function(input, output, session) {
  # Embed one package up front; offer all of CRAN in the search box.
  output$web <- renderFuntangle({
    funtangle("glue", choices = cran_packages())
  })

  # Analyse packages picked in the search box and send them to the widget.
  funtangle_observe("web")

  output$pkg <- renderPrint(input$web_package)
  output$fn <- renderPrint(str(input$web_function))
}

shinyApp(ui, server)
