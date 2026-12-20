
library(shiny)

# Load the fitted Marketing Mix Model
model <- readRDS("mmm_model.rds")

channels <- c(
  "Google Search", "Meta Ads",
  "YouTube", "Display", "Email"
)

variables <- c(
  "Google_Search", "Meta_Ads",
  "YouTube", "Display", "Email"
)

b <- as.numeric(
  coef(model)[paste0("log1p(", variables, ")")]
)

baseline <- c(3, 2.5, 2, 1.5, 1)
lower <- baseline * 0.5
upper <- baseline * 1.5

predictions <- read.csv("mmm_predictions.csv")

rmse <- sqrt(mean(
  (predictions$Revenue -
   predictions$Predicted_Revenue)^2
))

mape <- mean(abs(
  (predictions$Revenue -
   predictions$Predicted_Revenue) /
   predictions$Revenue
)) * 100

r2 <- 1 - sum(
  (predictions$Revenue -
   predictions$Predicted_Revenue)^2
) / sum(
  (predictions$Revenue -
   mean(predictions$Revenue))^2
)

# Budget optimization function
optimize_budget <- function(budget) {

  allocation <- function(lambda) {
    pmin(upper, pmax(lower, b / lambda - 1))
  }

  lambda <- uniroot(
    function(x) sum(allocation(x)) - budget,
    interval = c(0.000001, max(b) + 1),
    tol = 1e-10
  )$root

  allocation(lambda)
}

revenue <- function(spend) {
  sum(b * log1p(spend))
}

# Dashboard design
ui <- fluidPage(

  tags$head(
    tags$style(HTML("
      body {
        background: #f1f5f9;
        color: #163047;
      }
      .kpi {
        background: white;
        padding: 18px;
        margin-bottom: 15px;
        border-radius: 10px;
        border-top: 4px solid #0d9488;
      }
      .kpi h2 {
        font-weight: bold;
        color: #0d9488;
      }
    "))
  ),

  titlePanel("MediaOptix"),

  h4("Marketing Mix Modeling & Budget Intelligence"),

  p("Independent portfolio project | Synthetic data"),

  hr(),

  fluidRow(
    column(4, div(class = "kpi",
      h5("Test R-squared"),
      h2(sprintf("%.2f%%", r2 * 100))
    )),
    column(4, div(class = "kpi",
      h5("Prediction Error (MAPE)"),
      h2(sprintf("%.2f%%", mape))
    )),
    column(4, div(class = "kpi",
      h5("RMSE (INR lakh)"),
      h2(sprintf("%.2f", rmse))
    ))
  ),

  sidebarLayout(

    sidebarPanel(

      h3("Scenario Planning"),

      sliderInput(
        "budget",
        "Weekly Marketing Budget (INR Lakh)",
        min = 8,
        max = 12,
        value = 10,
        step = 0.5
      ),

      h4("Optimization Constraints"),

      p("Minimum spend: 50% of original allocation"),
      p("Maximum spend: 150% of original allocation"),

      downloadButton(
        "download",
        "Download Budget Report"
      )
    ),

    mainPanel(

      fluidRow(
        column(4, div(class = "kpi",
          h5("Predicted Media Revenue"),
          h2(textOutput("optimized_revenue"))
        )),
        column(4, div(class = "kpi",
          h5("Predicted Revenue Uplift"),
          h2(textOutput("uplift"))
        )),
        column(4, div(class = "kpi",
          h5("Optimized ROAS"),
          h2(textOutput("roas"))
        ))
      ),

      tabsetPanel(

        tabPanel(
          "Budget Optimization",
          plotOutput("budget_plot"),
          tableOutput("budget_table")
        ),

        tabPanel(
          "Model Performance",
          plotOutput("prediction_plot")
        ),

        tabPanel(
          "Response Curves",
          plotOutput("response_plot")
        )
      )
    )
  )
)

# Dashboard calculations
server <- function(input, output) {

  optimized <- reactive({
    optimize_budget(input$budget)
  })

  current <- reactive({
    baseline * input$budget / 10
  })

  report <- reactive({
    data.frame(
      Channel = channels,
      Current = round(current(), 3),
      Optimized = round(optimized(), 3),
      Change = round(optimized() - current(), 3),
      Marginal_ROAS = round(
        b / (1 + optimized()), 2
      )
    )
  })

  output$optimized_revenue <- renderText({
    sprintf("%.2f L", revenue(optimized()))
  })

  output$uplift <- renderText({
    sprintf(
      "%.2f%%",
      (revenue(optimized()) /
       revenue(current()) - 1) * 100
    )
  })

  output$roas <- renderText({
    sprintf(
      "%.2fx",
      revenue(optimized()) / input$budget
    )
  })

  output$budget_table <- renderTable({
    report()
  })

  output$budget_plot <- renderPlot({

    par(mar = c(7, 4, 3, 1))

    barplot(
      rbind(current(), optimized()),
      beside = TRUE,
      names.arg = channels,
      col = c("#94a3b8", "#0d9488"),
      las = 2,
      main = "Current vs Optimized Budget",
      ylab = "Budget (INR Lakh)",
      legend.text = c("Current", "Optimized"),
      args.legend = list(x = "topright")
    )
  })

  output$prediction_plot <- renderPlot({

    plot(
      predictions$Revenue,
      type = "l",
      col = "#163047",
      lwd = 2,
      main = "Actual vs Predicted Revenue",
      xlab = "Test Week",
      ylab = "Revenue (INR Lakh)"
    )

    lines(
      predictions$Predicted_Revenue,
      col = "#0d9488",
      lwd = 2,
      lty = 2
    )

    legend(
      "topright",
      legend = c("Actual", "Predicted"),
      col = c("#163047", "#0d9488"),
      lty = c(1, 2),
      bty = "n"
    )
  })

  output$response_plot <- renderPlot({

    spend <- seq(0, 5, length.out = 100)

    curves <- sapply(
      b,
      function(coef) coef * log1p(spend)
    )

    matplot(
      spend, curves,
      type = "l",
      lty = 1,
      lwd = 2,
      col = c("#2563eb", "#0d9488",
              "#d97706", "#9333ea", "#64748b"),
      main = "Media Response Curves",
      xlab = "Marketing Spend (INR Lakh)",
      ylab = "Predicted Media Revenue"
    )

    legend(
      "topleft",
      legend = channels,
      col = c("#2563eb", "#0d9488",
              "#d97706", "#9333ea", "#64748b"),
      lty = 1,
      bty = "n"
    )
  })

  output$download <- downloadHandler(

    filename = function() {
      "optimized_budget.csv"
    },

    content = function(file) {
      write.csv(report(), file, row.names = FALSE)
    }
  )
}

shinyApp(ui = ui, server = server)
