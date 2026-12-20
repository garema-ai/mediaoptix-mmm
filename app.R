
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
      .insight-panel {
        background: white;
        border-radius: 10px;
        padding: 20px;
        margin: 12px 0;
        overflow-x: auto;
      }
      .insight-panel h3 { color: #163047; }
      .insight-panel .lead { color: #0d766e; font-weight: bold; }
      .insight-panel li { margin-bottom: 7px; }
    "))
  ),

  titlePanel("MediaOptix | v2.0"),

  h4("Turning Media Spend into Smarter Decisions"),
  
  p("Marketing Mix Modeling & Budget Intelligence"),

  p("Designed by Garema Dogra | Independent portfolio project | Synthetic data"),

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

      p("Minimum spend: 50% of each channel's original allocation"),
      p("Maximum spend: 150% of each channel's original allocation"),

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
          plotOutput("response_plot"),
          p("Curves are model estimates. Values outside the historical channel spend ranges are extrapolations.")
        ),

        tabPanel(
          "Business Recommendations",
          div(class = "insight-panel",
            h3("Recommended media allocation"),
            uiOutput("recommendation_summary"),
            tableOutput("recommendation_table"),
            h4("Why these allocations?"),
            uiOutput("recommendation_notes"),
            h4("Before implementing"),
            p("Treat these recommendations as simulated scenarios, not guaranteed returns. Validate with real data, channel experiments, uncertainty estimates and business constraints before changing an actual budget.")
          )
        ),

        tabPanel(
          "About & Methodology",
          div(class = "insight-panel",
            h3("Business objective"),
            p("Maximize predicted weekly media-attributed revenue under a fixed marketing budget and channel-level spending limits."),
            h3("Data and validation"),
            p("156 synthetic weekly observations (January 2023 to December 2025), five media channels and a binary promotion indicator. Spending and revenue are measured in INR lakh."),
            p("SQL checks covered record count, duplicate weeks, missing values and invalid negative spending or revenue, as well as invalid promotion codes."),
            h3("Model and evaluation"),
            p("Ordinary least squares regression with log-transformed media spending captures diminishing returns. The first 124 weeks were used for training and the last 32 weeks for testing."),
            tags$pre("Revenue = intercept + sum(beta_i * log(1 + spend_i)) + beta_p * Promotion + error"),
            p(sprintf("Holdout R-squared: %.2f%% | MAPE: %.2f%% | RMSE: %.2f INR lakh.", r2 * 100, mape, rmse)),
            h3("Optimization and interpretation"),
            p("The optimizer maximizes the sum of fitted media response curves. Total spend equals the selected weekly budget; each channel is bounded at 50% to 150% of its original INR 10 lakh allocation. The comparison allocation scales the original channel mix proportionally to the selected budget."),
            p("Marginal ROAS is beta_i / (1 + spend_i): the predicted additional media revenue per additional unit of channel spend. At an interior optimum, marginal returns are equalized; channels at a bound may differ."),
            p("Media revenue and ROAS exclude baseline demand and promotions. Uplift compares the optimized and proportionally scaled allocations at the same budget."),
            h3("Limitations"),
            tags$ul(
              tags$li("Synthetic data were generated with the same functional form as the fitted model; accuracy is not evidence of commercial forecasting performance."),
              tags$li("No adstock, explicit seasonality, causal calibration, or uncertainty intervals are included."),
              tags$li("Zero-spend contribution estimates and curve values outside observed spend ranges depend on extrapolation."),
              tags$li("Predicted uplift is not realized revenue, profit, or a verified causal effect.")
            ),
            h4("Project resources"),
            tags$a(href = "https://github.com/garema-ai/mediaoptix-mmm", target = "_blank", rel = "noopener noreferrer", "Source code and documentation on GitHub")
          )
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

  # Dynamic business recommendations use the same optimization result.
  output$recommendation_summary <- renderUI({
    gain <- revenue(optimized()) - revenue(current())
    uplift <- 100 * gain / revenue(current())
    tagList(
      p(class = "lead", sprintf(
        "At INR %.2f lakh per week: predicted additional media revenue of INR %.2f lakh (%.2f%% uplift), at the same total spend.",
        input$budget, gain, uplift
      )),
      p("Compare the optimized allocation against the original channel mix scaled to the selected budget. All amounts below are in INR lakh per week.")
    )
  })

  output$recommendation_table <- renderTable({
    change <- optimized() - current()
    data.frame(
      Channel = channels,
      Action = ifelse(change > 0.005, "Increase",
        ifelse(change < -0.005, "Reduce", "Maintain")),
      Current = current(),
      Recommended = optimized(),
      Change = change,
      Marginal_ROAS = b / (1 + optimized()),
      Constraint = ifelse(abs(optimized() - lower) < 1e-6,
        "At minimum", ifelse(abs(optimized() - upper) < 1e-6,
          "At maximum", "Within bounds"))
    )
  }, digits = 2, striped = TRUE, bordered = FALSE)

  output$recommendation_notes <- renderUI({
    at_min <- channels[abs(optimized() - lower) < 1e-6]
    at_max <- channels[abs(optimized() - upper) < 1e-6]
    tagList(
      p("The optimizer reallocates spend based on marginal returns, rather than historical average ROAS alone."),
      if (length(at_min)) p(paste(
        "At the minimum permitted spend:", paste(at_min, collapse = ", "),
        "- further reductions are blocked by the spending floor."
      )),
      if (length(at_max)) p(paste(
        "At the maximum permitted spend:", paste(at_max, collapse = ", "),
        "- further increases are blocked by the spending ceiling."
      )),
      p("For channels not at either bound, the optimal marginal returns are approximately equal."),
      p(sprintf("Budget check: allocated INR %.2f lakh against a target of INR %.2f lakh.", sum(optimized()), input$budget))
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
