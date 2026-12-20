
# Marketing Mix Modeling
# Regression with diminishing returns

marketing_data <- read.csv("marketing_data.csv")

marketing_data$Week <- as.Date(marketing_data$Week)

marketing_data <- marketing_data[
  order(marketing_data$Week), 
]

# Split data: 80% training, 20% testing

split <- floor(0.8 * nrow(marketing_data))

train <- marketing_data[1:split, ]

test <- marketing_data[
  (split + 1):nrow(marketing_data), 
]

# Build Marketing Mix Model

mmm_model <- lm(
  Revenue ~
    log1p(Google_Search) +
    log1p(Meta_Ads) +
    log1p(YouTube) +
    log1p(Display) +
    log1p(Email) +
    Promotion,
  data = train
)

# Display model results

print(summary(mmm_model))

# Predict revenue on unseen data

test$Predicted_Revenue <- predict(
  mmm_model,
  newdata = test
)

# Calculate model accuracy

rmse <- sqrt(mean(
  (test$Revenue - test$Predicted_Revenue)^2
))

mape <- mean(abs(
  (test$Revenue - test$Predicted_Revenue) /
    test$Revenue
)) * 100

r_squared <- 1 - sum(
  (test$Revenue - test$Predicted_Revenue)^2
) / sum(
  (test$Revenue - mean(test$Revenue))^2
)

# Display validation metrics

print(data.frame(
  RMSE = rmse,
  MAPE = mape,
  Test_R_Squared = r_squared
))

# Save predictions

write.csv(
  test,
  "mmm_predictions.csv",
  row.names = FALSE
)

saveRDS(mmm_model, "mmm_model.rds")
