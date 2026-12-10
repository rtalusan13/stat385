# =============================================================================
# USED CAR VALUATION TOOL
#
# What this app is for:
#   Someone is buying or selling a used car and wants to answer two questions:
#     1. "What is a fair price for a car like this one?"
#     2. "Which features am I actually paying for?"
#
# Although this dataset contains data from 2005, I believe this code base can 
# easily be modified to replace the dataset with a more update to date one, 
# piggybacking off of the ideas of the mideterm project. Generally, this project
# aims to compare relative prices of cars based on type, branding, and mileage, 
# which can provide users with a greater sense of how much different conditions
# impact pricing.
#
# Dataset: modeldata::car_prices
# This is one of the datasets I found I could work best with based on the elements.
# =============================================================================

# install.packages("shiny")
# install.packages("ggplot2")
# install.packages("modeldata")
# install.packages("DT")
library(shiny)
library(ggplot2)
library(modeldata)
library(DT)

data(car_prices)
cars <- as.data.frame(car_prices)

# -----------------------------------------------------------------------------
# DATA PREP
# 
# I am using the data set's elements to make a sidebar that contains options for
# users to choose the dataset, modify the visualizations to be less monotonous,
# and make better comparisons and observations based on the user's initial 
# purpose of using this app. Several of these changes are things I would like to
# see implemented generally to make the user experience better and have a more 
# custom feel.
# -----------------------------------------------------------------------------

MAKES  <- c("Buick", "Cadillac", "Chevy", "Pontiac", "Saab", "Saturn")
BODIES <- c("convertible", "coupe", "hatchback", "sedan", "wagon")

# the make is spread over 6 separate 0/1 columns, so I collapse it into one
cars$Make <- NA
for (m in MAKES) {
  cars$Make[cars[[m]] == 1] <- m
}
cars$Make <- factor(cars$Make, levels = MAKES)

# same idea for the 5 body style columns
cars$Body <- NA
for (b in BODIES) {
  cars$Body[cars[[b]] == 1] <- b
}
cars$Body <- factor(cars$Body, levels = BODIES)
cars$Cruise  <- factor(ifelse(cars$Cruise  == 1, "Yes", "No"))
cars$Sound   <- factor(ifelse(cars$Sound   == 1, "Yes", "No"))
cars$Leather <- factor(ifelse(cars$Leather == 1, "Yes", "No"))
# mileage in thousands, otherwise it rounds off to $0 a mile
cars$Mileage_k <- cars$Mileage / 1000
CAT_VARS   <- c("Make", "Body", "Cruise", "Sound", "Leather")
PLOT_VARS  <- c("Mileage", "Cylinder", "Doors", CAT_VARS)
TABLE_VARS <- c("Price", "Mileage", "Make", "Body", "Cylinder",
                "Doors", "Cruise", "Sound", "Leather")
MODEL_VARS <- c("Mileage_k", "Cylinder", "Make", "Body",
                "Cruise", "Sound", "Leather")
# Six colors each, because of make
PALETTES <- list(
  "Ocean"            = c("#2C6E9B","#4FA3C7","#7FC4D8","#1B4965","#5FA8A0","#8ECAE6"),
  "Colorblind-safe" = c("#0072B2","#E69F00","#009E73","#CC79A7","#56B4E9","#D55E00"),
  "Warm"             = c("#B5503C","#D98559","#E8B06A","#8C3A3A","#C96F4A","#F0C987"),
  "Forest"           = c("#2D6A4F","#52B788","#95D5B2","#1B4332","#74C69D","#B7E4C7"),
  "Grayscale"        = c("#2F2F2F","#5C5C5C","#8A8A8A","#B0B0B0","#404040","#737373")
) # schemes adapted from Coolors

# little helpers so I'm not repeating formatting everywhere
dollars <- function(x) paste0("$", formatC(round(x), format = "d", big.mark = ","))
fmtP    <- function(p) if (p < .001) "< .001" else sprintf("= %.3f", p)

ui <- fluidPage(
  titlePanel("Used Car Valuation Tool  --  Raphael Talusan"),
  p(em("804 used GM cars, 2005 Kelley Blue Book listings")),
  sidebarLayout(
    # the sidebar is the only place the data gets narrowed down
    sidebarPanel(width = 3,
                 h4("Comparable cars"),
                 checkboxGroupInput("make", "Make", choices = MAKES, selected = MAKES),
                 checkboxGroupInput("body", "Body style", choices = BODIES, selected = BODIES),
                 sliderInput("mileage", "Mileage", min(cars$Mileage), max(cars$Mileage),
                             range(cars$Mileage), step = 1000, sep = ","),
                 sliderInput("price", "Price", min(cars$Price), max(cars$Price),
                             range(cars$Price), step = 500, pre = "$", sep = ","),
                 tags$hr(),
                 selectInput("palette", "Color scheme", choices = names(PALETTES))),
    mainPanel(width = 9,
              # I keep this on screen so the user always knows which cars they're seeing
              wellPanel(textOutput("summaryLine")),
              tabsetPanel(
                tabPanel("Explore", br(),
                         fluidRow(
                           column(4, selectInput("xvar", "Feature",
                                                 choices = c("Price distribution", PLOT_VARS),
                                                 selected = "Mileage")),
                           column(4, selectInput("colorby", "Color by",
                                                 choices = c("(none)", CAT_VARS), selected = "Make")),
                           column(4, br(), checkboxInput("addfit", "Trend line", TRUE))),
                         plotOutput("featPlot", height = "400px"),
                         h4("Statistical test"),
                         verbatimTextOutput("featStat")),
                tabPanel("My car", br(),
                         fluidRow(
                           column(6,
                                  numericInput("myMileage", "Mileage", 20000, 0, 100000, 1000),
                                  selectInput("myCyl", "Cylinders", c(4, 6, 8), selected = 6),
                                  selectInput("myMake", "Make", MAKES, selected = "Chevy")),
                           column(6,
                                  selectInput("myBody", "Body style", BODIES, selected = "sedan"),
                                  selectInput("myCruise", "Cruise control", c("No", "Yes"), "Yes"),
                                  selectInput("mySound", "Upgraded sound", c("No", "Yes"), "No"),
                                  selectInput("myLeather", "Leather", c("No", "Yes"), "No"))),
                         verbatimTextOutput("myPrice"),
                         h4("Closest real listings"),
                         tableOutput("comparables")),
                tabPanel("Raw data", br(),
                         selectInput("cols", "Columns to show", TABLE_VARS,
                                     selected = TABLE_VARS, multiple = TRUE, width = "100%"),
                         downloadButton("dl", "Download these rows (.csv)"),
                         br(), br(),
                         DT::dataTableOutput("rawTable"))
              ))
  )) # yeah this took a bit, but overall pretty happy with it

server <- function(input, output) {
  # everything below reads from this, so one filter change updates the whole app
  filtered <- reactive({
    d <- cars[cars$Make %in% input$make & cars$Body %in% input$body, ]
    d <- d[d$Mileage >= input$mileage[1] & d$Mileage <= input$mileage[2], ]
    d <- d[d$Price >= input$price[1] & d$Price <= input$price[2], ]
    d
  })
  modelData <- reactive({
    d <- filtered()
    for (v in CAT_VARS) {
      d[[v]] <- droplevels(d[[v]])
    }
    d
  })
  output$summaryLine <- renderText({
    d <- filtered()
    if (nrow(d) == 0) return("No cars match these filters -- widen them.")
    paste0(nrow(d), " of ", nrow(cars), " cars  |  median price ",
           dollars(median(d$Price)), "  |  middle 50% ",
           dollars(quantile(d$Price, .25)), " to ",
           dollars(quantile(d$Price, .75)))
  })
  
  # ---- Explore ------------------------------------------------------------
  # I let the variable type pick the plot so the user can't ask for a bad one
  output$featPlot <- renderPlot({
    d  <- filtered()
    xv <- input$xvar
    cols <- PALETTES[[input$palette]]
    # nothing to draw if the filters left us with almost no cars
    if (nrow(d) < 3) {
      return(ggplot() + theme_void() +
               annotate("text", x = 1, y = 1,
                        label = "No cars match these filters."))
    }
    
    if (xv == "Price distribution") {
      p <- ggplot(d, aes(Price)) +
        geom_histogram(bins = 35, fill = cols[1], color = "white") +
        geom_vline(xintercept = median(d$Price), linetype = "dashed") +
        labs(title = "Price of the selected cars", y = "cars") +
        scale_x_continuous(labels = scales::comma)
      
    } else if (is.factor(d[[xv]])) {
      p <- ggplot(d, aes(.data[[xv]], Price, fill = .data[[xv]])) +
        geom_boxplot(alpha = .85) +
        scale_fill_manual(values = cols) +
        guides(fill = "none") +
        labs(title = paste("Price by", xv)) +
        scale_y_continuous(labels = scales::comma)
      
    } else {
      p <- ggplot(d, aes(.data[[xv]], Price))
      if (input$colorby == "(none)") {
        p <- p + geom_point(color = cols[1], alpha = .55)
      } else {
        p <- p + geom_point(aes(color = .data[[input$colorby]]), alpha = .65)
        p <- p + scale_color_manual(values = cols)
      }
      if (input$addfit) {
        p <- p + geom_smooth(method = "lm", formula = y ~ x, color = "grey20")
      }
      p <- p + labs(title = paste("Price vs.", xv)) +
        scale_y_continuous(labels = scales::comma)
    }
    p + theme_minimal(base_size = 14)
  })
  
  # two groups gets a t-test, three or more gets an ANOVA
  output$featStat <- renderPrint({
    d  <- filtered()
    xv <- input$xvar
    if (nrow(d) < 3) {
      cat("No cars match these filters.\n")
      return(invisible())
    }
    
    if (xv == "Price distribution") {
      cat("Pick a feature above to run a test.\n")
      cat("Mean", dollars(mean(d$Price)), " Median", dollars(median(d$Price)), "\n")
      
    } else if (is.factor(d[[xv]])) {
      g <- droplevels(d[[xv]])
      
      if (nlevels(g) < 2) {
        cat("Only one", xv, "value selected, so there is nothing to compare.\n")
        
      } else if (nlevels(g) == 2) {
        tt <- t.test(d$Price ~ g)
        cat("Two-sample t-test: Price by", xv, "\n")
        cat(sprintf("t(%.1f) = %.2f, p %s\n", tt$parameter, tt$statistic,
                    fmtP(tt$p.value)))
        cat(levels(g)[2], "cars average", dollars(abs(diff(tt$estimate))), "more\n")
        
      } else {
        a <- summary(aov(d$Price ~ g))[[1]]
        cat("One-way ANOVA: Price by", xv, "\n")
        cat(sprintf("F(%d, %d) = %.2f, p %s\n", a[1, "Df"], a[2, "Df"],
                    a[1, "F value"], fmtP(a[1, "Pr(>F)"])))
        cat("\nMedian price in each group:\n")
        for (lv in levels(g)) {
          cat(" ", lv, dollars(median(d$Price[g == lv])), "\n")
        }
      }
      
      # if they picked two categories, I also check whether those are related
      cb <- input$colorby
      if (cb != "(none)" && cb != xv && nlevels(g) > 1) {
        tb <- table(g, droplevels(d[[cb]]))
        if (nrow(tb) > 1 && ncol(tb) > 1) {
          cs <- suppressWarnings(chisq.test(tb))
          cat("\nChi-square test:", xv, "vs.", cb, "\n")
          cat(sprintf("X-squared(%d) = %.2f, p %s\n", cs$parameter,
                      cs$statistic, fmtP(cs$p.value)))
          if (any(cs$expected < 5)) cat("Warning: small expected counts.\n")
          print(tb)
        }
      }
      
    } else {
      ct <- cor.test(d[[xv]], d$Price)
      b  <- coef(lm(d$Price ~ d[[xv]]))[2]
      cat("Correlation:", xv, "vs. Price\n")
      cat(sprintf("r = %.3f, t(%d) = %.2f, p %s\n", ct$estimate, ct$parameter,
                  ct$statistic, fmtP(ct$p.value)))
      cat("Each extra unit of", xv, "is worth", dollars(b), "\n")
    }
  })
  
  # ---- the model behind the My car estimate -------------------------------
  usable <- reactive({
    d    <- modelData()
    keep <- c()
    for (v in MODEL_VARS) {
      if (!is.factor(d[[v]]) || nlevels(d[[v]]) > 1) {
        keep <- c(keep, v)
      }
    }
    keep
  })
  
  fit <- reactive({
    f <- as.formula(paste("Price ~", paste(usable(), collapse = " + ")))
    lm(f, data = modelData())
  })
  
  # ---- My car -------------------------------------------------------------
  
  # this row needs the same factor levels as the data or predict() refuses it
  myCar <- reactive({
    data.frame(Mileage_k = input$myMileage / 1000,
               Cylinder  = as.numeric(input$myCyl),
               Make      = factor(input$myMake,    levels = MAKES),
               Body      = factor(input$myBody,    levels = BODIES),
               Cruise    = factor(input$myCruise,  levels = c("No","Yes")),
               Sound     = factor(input$mySound,   levels = c("No","Yes")),
               Leather   = factor(input$myLeather, levels = c("No","Yes")))
  })
  
  output$myPrice <- renderPrint({
    if (nrow(filtered()) < 21 || length(usable()) == 0) {
      cat("Need at least 20 comparable cars to estimate a price.\n")
      return(invisible())
    }
    p <- predict(fit(), myCar(), interval = "prediction")
    cat("Estimated price:", dollars(p[1]), "\n")
    cat("Likely range:", dollars(p[2]), "to", dollars(p[3]), "\n")
    cat("\nBased on", nrow(modelData()), "comparable cars.\n")
  })
  
  # real listings closest on mileage, so the estimate can be sanity checked
  output$comparables <- renderTable({
    d <- filtered()
    if (nrow(d) == 0) return(NULL)
    same <- d[d$Make == input$myMake & d$Body == input$myBody, ]
    if (nrow(same) == 0) same <- d
    same <- same[order(abs(same$Mileage - input$myMileage)), ]
    out  <- head(same[, TABLE_VARS], 8)
    out$Price   <- dollars(out$Price)
    out$Mileage <- formatC(out$Mileage, format = "d", big.mark = ",")
    out
  })
  
  # ---- Raw data -----------------------------------------------------------
  
  output$rawTable <- DT::renderDataTable({
    d <- filtered()
    if (nrow(d) == 0 || length(input$cols) == 0) return(NULL)
    DT::datatable(d[, input$cols, drop = FALSE], rownames = FALSE,
                  filter = "top", options = list(pageLength = 15, scrollX = TRUE))
  })
  
  output$dl <- downloadHandler(
    filename = function() "selected_cars.csv",
    content  = function(file) {
      write.csv(filtered()[, input$cols, drop = FALSE], file, row.names = FALSE)
    })
}

shinyApp(ui, server)