# =============================================================================
# USED CAR VALUATION TOOL
#
# What this app is for:
#   Someone is buying or selling a used car and wants to answer two questions:
#     1. "What is a fair price for a car like this one?"
#     2. "Which features am I actually paying for?"
#
#   The sidebar narrows the data down to comparable cars. The tabs then let the
#   user look at how price relates to any single feature, build their own
#   pricing model, and finally price a specific car.
#
# Data: modeldata::car_prices -- 804 used GM cars, 2005 Kelley Blue Book
#       listings. Not used in class.
#
# install.packages("shiny")
# install.packages("ggplot2")
# install.packages("modeldata")
# install.packages("DT")
# =============================================================================

library(shiny)
library(ggplot2)
library(modeldata)
library(DT)

data(car_prices)
cars <- as.data.frame(car_prices)


# -----------------------------------------------------------------------------
# DATA PREP
#
# The make and body style are spread across separate 0/1 columns, which is
# awkward for filtering and for colouring a plot. Collapse each group of
# dummies back into one column. max.col() returns which column is the 1,
# and we already confirmed exactly one dummy is set per row.
# -----------------------------------------------------------------------------

MAKES  <- c("Buick", "Cadillac", "Chevy", "Pontiac", "Saab", "Saturn")
BODIES <- c("convertible", "coupe", "hatchback", "sedan", "wagon")

cars$Make <- factor(MAKES[max.col(cars[, MAKES])],  levels = MAKES)
cars$Body <- factor(BODIES[max.col(cars[, BODIES])], levels = BODIES)

# The options read better as Yes/No than as 0/1
cars$Cruise  <- factor(ifelse(cars$Cruise  == 1, "Yes", "No"), levels = c("No", "Yes"))
cars$Sound   <- factor(ifelse(cars$Sound   == 1, "Yes", "No"), levels = c("No", "Yes"))
cars$Leather <- factor(ifelse(cars$Leather == 1, "Yes", "No"), levels = c("No", "Yes"))

# Columns offered as plot axes and model predictors. The raw dummy columns are
# left out on purpose, since Make and Body now carry the same information.
NUM_VARS <- c("Mileage", "Cylinder", "Doors")
CAT_VARS <- c("Make", "Body", "Cruise", "Sound", "Leather")
ALL_VARS <- c(NUM_VARS, CAT_VARS)

# Columns worth showing in the raw data table. The original dummy columns are
# excluded because Make and Body already say the same thing in one column.
TABLE_VARS <- c("Price", "Mileage", "Make", "Body",
                "Cylinder", "Doors", "Cruise", "Sound", "Leather")

# Small helper so dollar amounts print readably in several places
dollars <- function(x) paste0("$", formatC(round(x), format = "d", big.mark = ","))


# =============================================================================
# UI
# =============================================================================

ui <- fluidPage(
  
  titlePanel("Used Car Valuation Tool"),
  p(em("804 used GM cars, 2005 Kelley Blue Book listings")),
  
  sidebarLayout(
    
    # ---- SIDEBAR: this is the only place the data gets narrowed -------------
    sidebarPanel(
      width = 3,
      
      h4("Comparable cars"),
      
      checkboxGroupInput("make", "Make",
                         choices  = MAKES,
                         selected = MAKES),
      
      checkboxGroupInput("body", "Body style",
                         choices  = BODIES,
                         selected = BODIES),
      
      sliderInput("mileage", "Mileage",
                  min   = min(cars$Mileage),
                  max   = max(cars$Mileage),
                  value = range(cars$Mileage),
                  step  = 1000, sep = ","),
      
      sliderInput("price", "Price",
                  min   = min(cars$Price),
                  max   = max(cars$Price),
                  value = range(cars$Price),
                  step  = 500, pre = "$", sep = ","),
      
      tags$hr(),
      strong(textOutput("nkept"))
    ),
    
    # ---- MAIN: one tab per job ---------------------------------------------
    mainPanel(
      width = 9,
      tabsetPanel(
        
        tabPanel("Overview",
                 br(),
                 verbatimTextOutput("summaryBox"),
                 plotOutput("distPlot", height = "380px")),
        
        tabPanel("Explore",
                 br(),
                 p("TODO: feature picker, scatter/boxplot, matching test")),
        
        tabPanel("Price model",
                 br(),
                 p("TODO: predictor checkboxes, coefficient table, fit stats")),
        
        tabPanel("My car",
                 br(),
                 p("TODO: enter a car's specs, predict its price, show comparables")),
        
        # Lets the user drill down to individual listings behind the summaries
        tabPanel("Raw data",
                 br(),
                 fluidRow(
                   column(8,
                          selectInput("cols", "Columns to show",
                                      choices  = TABLE_VARS,
                                      selected = TABLE_VARS,
                                      multiple = TRUE, width = "100%")),
                   column(4,
                          br(),
                          downloadButton("dl", "Download these rows (.csv)"))
                 ),
                 DT::dataTableOutput("rawTable"))
      )
    )
  )
)


# =============================================================================
# SERVER
# =============================================================================

server <- function(input, output) {
  
  # ---- THE SPINE ---------------------------------------------------------
  # Every output in the app reads from filtered(). That is what guarantees
  # the plots and the statistics always describe the same set of cars, and
  # it means a new tab only has to call filtered() to stay in sync.
  filtered <- reactive({
    d <- cars
    d <- d[d$Make %in% input$make, ]
    d <- d[d$Body %in% input$body, ]
    d <- d[d$Mileage >= input$mileage[1] & d$Mileage <= input$mileage[2], ]
    d <- d[d$Price   >= input$price[1]   & d$Price   <= input$price[2], ]
    d
  })
  
  output$nkept <- renderText({
    paste0(nrow(filtered()), " of ", nrow(cars), " cars selected")
  })
  
  # ---- Tab 1: Overview ---------------------------------------------------
  output$summaryBox <- renderPrint({
    d <- filtered()
    if (nrow(d) == 0) return(cat("No cars match these filters."))
    cat("Cars selected :", nrow(d), "\n")
    cat("Median price  :", dollars(median(d$Price)), "\n")
    cat("Middle 50%    :", dollars(quantile(d$Price, .25)), "to",
        dollars(quantile(d$Price, .75)), "\n")
    cat("Median mileage:", formatC(median(d$Mileage), format = "d", big.mark = ","), "\n")
  })
  
  output$distPlot <- renderPlot({
    d <- filtered()
    validate(need(nrow(d) > 0, "No cars match these filters. Widen the sliders."))
    
    ggplot(d, aes(Price)) +
      geom_histogram(bins = 35, fill = "steelblue", colour = "white") +
      geom_vline(xintercept = median(d$Price), linetype = "dashed", linewidth = 1) +
      scale_x_continuous(labels = scales::comma) +
      labs(title = "Price of the selected cars",
           subtitle = "dashed line = median",
           x = "Price", y = "cars") +
      theme_minimal(base_size = 14)
  })
  
  # ---- Raw data tab ------------------------------------------------------
  # Same filtered() as everything else, so the table always shows exactly the
  # rows the plots and statistics were computed from.
  output$rawTable <- DT::renderDataTable({
    d <- filtered()
    validate(need(nrow(d) > 0, "No cars match these filters."))
    validate(need(length(input$cols) > 0, "Pick at least one column."))
    
    DT::datatable(d[, input$cols, drop = FALSE],
                  rownames = FALSE,
                  filter   = "top",
                  options  = list(pageLength = 15, scrollX = TRUE))
  })
  
  # Export whatever is currently selected, so the user can keep a shortlist
  output$dl <- downloadHandler(
    filename = function() "selected_cars.csv",
    content  = function(file) {
      write.csv(filtered()[, input$cols, drop = FALSE], file, row.names = FALSE)
    }
  )
  
  # ---- Tab 2: Explore ----------------------------------------------------
  # TODO: feature dropdown from ALL_VARS. If the chosen column is numeric,
  #       draw a scatter plus optional lm line and report cor.test().
  #       If it is a factor, draw boxplots and report a one-way aov().
  
  # ---- Tab 3: Price model ------------------------------------------------
  # TODO: checkboxGroupInput over ALL_VARS, fit
  #       lm(reformulate(input$preds, response = "Price"), data = filtered()),
  #       print a coefficient table and R-squared. Remember droplevels() on
  #       factors first, or an empty level will make lm() fail.
  
  # ---- Tab 4: My car -----------------------------------------------------
  # TODO: numericInput for Mileage/Cylinder/Doors plus selectInputs for
  #       Make/Body/options, build a one-row data frame with the SAME factor
  #       levels as cars, then predict(fit, newcar, interval = "prediction").
}

shinyApp(ui, server)