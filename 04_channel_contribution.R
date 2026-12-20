
# Marketing Channel Contribution and ROAS

marketing_data <- read.csv("marketing_data.csv")
mmm_model <- readRDS("mmm_model.rds")

# Extract fitted model coefficients

b <- coef(mmm_model)

channels <- c(
  "Google_Search",
  "Meta_Ads",
  "YouTube",
  "Display",
  "Email"
)

# Calculate total marketing spend

total_spend <- sapply(
  channels,
  function(ch) sum(marketing_data[[ch]])
)

# Calculate estimated channel contribution

contribution <- sapply(
  channels,
  function(ch) {
    b[paste0("log1p(", ch, ")")] *
      sum(log1p(marketing_data[[ch]]))
  }
)

# Create performance report

channel_report <- data.frame(
  Channel = channels,
  Total_Spend = as.numeric(total_spend),
  Revenue_Contribution = as.numeric(contribution)
)

# Calculate ROAS

channel_report$ROAS <-
  channel_report$Revenue_Contribution /
  channel_report$Total_Spend

# Calculate contribution percentage

channel_report$Contribution_Pct <-
  channel_report$Revenue_Contribution /
  sum(channel_report$Revenue_Contribution) * 100

# Display results

print(channel_report)

# Export report

write.csv(
  channel_report,
  "channel_performance.csv",
  row.names = FALSE
)

# Visualize estimated channel revenue

barplot(
  channel_report$Revenue_Contribution,
  names.arg = channels,
  col = "steelblue",
  las = 2,
  main = "Marketing Channel Contribution",
  ylab = "Estimated Revenue (INR Lakh)",
  cex.names = 0.8
)
