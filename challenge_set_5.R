library(shiny)
library(ggplot2)

vars <- names(mpg)[sapply(mpg, is.numeric)]

makePlot <- function(a, b) {
  if (a == b) { #hist
    ggplot(mpg, aes(.data[[a]])) +
      geom_histogram(bins = 30, fill = "blue") +
      ggtitle(paste("histogram of", a))
  } else { #scatterplot
    ggplot(mpg, aes(.data[[a]], .data[[b]])) +
      geom_point() +
      ggtitle(paste(b, "vs", a))
  }
}

ui <- fluidPage(
  sidebarLayout(
    sidebarPanel(
      selectInput("var1", "var1:", vars, selected = "displ"),
      selectInput("var2", "var2:", vars, selected = "hwy"),
      selectInput("var3", "var3:", vars, selected = "cty"),
      selectInput("var4", "var4:", vars, selected = "hwy")
    ),
    mainPanel(
      plotOutput("plot1"),
      plotOutput("plot2")
    )
  )
)

server <- function(input, output) {
  output$plot1 <- renderPlot(makePlot(input$var1, input$var2))
  output$plot2 <- renderPlot(makePlot(input$var3, input$var4))
}

shinyApp(ui, server)