
# MMM Budget Optimization and Scenario Planning

mmm_model <- readRDS("mmm_model.rds")

channels <- c(
  "Google_Search",
  "Meta_Ads",
  "YouTube",
  "Display",
  "Email"
)

# Extract fitted coefficients

b <- as.numeric(
  coef(mmm_model)[paste0("log1p(", channels, ")")]
)

# Current budget allocation (INR lakh)

baseline <- c(3, 2.5, 2, 1.5, 1)

lower <- baseline * 0.5
upper <- baseline * 1.5

# Predicted media revenue function

revenue <- function(spend) {
  sum(b * log1p(spend))
}

# Constrained budget optimization

optimize_budget <- function(budget) {
  
  stopifnot(
    all(b > 0),
    budget > sum(lower),
    budget < sum(upper)
  )
  
  allocation <- function(lambda) {
    pmin(upper, pmax(lower, b / lambda - 1))
  }
  
  lambda <- uniroot(
    function(x) sum(allocation(x)) - budget,
    interval = c(0.000001, max(b) + 1)
  )$root
  
  allocation(lambda)
}

# Optimize current budget

optimized <- optimize_budget(10)

budget_report <- data.frame(
  Channel = channels,
  Current_Budget = baseline,
  Optimized_Budget = optimized,
  Budget_Change = optimized - baseline,
  Current_Revenue = b * log1p(baseline),
  Optimized_Revenue = b * log1p(optimized),
  Marginal_ROAS = b / (1 + optimized)
)

print(budget_report)

# Scenario planning

budgets <- c(8, 10, 12)

scenario_report <- do.call(
  rbind,
  lapply(budgets, function(budget) {
    
    current <- baseline * budget / 10
    proposed <- optimize_budget(budget)
    
    data.frame(
      Budget = budget,
      Baseline_Revenue = revenue(current),
      Optimized_Revenue = revenue(proposed),
      Revenue_Uplift_Pct =
        (revenue(proposed) / revenue(current) - 1) * 100,
      Optimized_ROAS = revenue(proposed) / budget,
      Budget_Variance = sum(proposed) - budget
    )
  })
)

print(scenario_report)

# Export reports

write.csv(
  budget_report,
  "budget_optimization.csv",
  row.names = FALSE
)

write.csv(
  scenario_report,
  "scenario_analysis.csv",
  row.names = FALSE
)

# Visualize budget allocation

barplot(
  rbind(baseline, optimized),
  beside = TRUE,
  names.arg = channels,
  col = c("grey70", "steelblue"),
  las = 2,
  cex.names = 0.7,
  main = "Current vs Optimized Media Budget",
  ylab = "Budget (INR Lakh)",
  legend.text = c("Current", "Optimized")
)
