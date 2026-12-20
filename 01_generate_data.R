
# Marketing Mix Modeling Project
# Synthetic marketing data - 156 weeks

set.seed(123)

n <- 156

marketing_data <- data.frame(
  Week = seq.Date(
    from = as.Date("2023-01-02"),
    by = "week",
    length.out = n
  ),
  Google_Search = runif(n, 1.5, 4.5),
  Meta_Ads = runif(n, 1.25, 3.75),
  YouTube = runif(n, 1, 3),
  Display = runif(n, 0.75, 2.25),
  Email = runif(n, 0.5, 1.5),
  Promotion = sample(c(0, 1), n, replace = TRUE)
)

marketing_data$Revenue <- with(
  marketing_data,
  20 +
    12 * log1p(Google_Search) +
    10 * log1p(Meta_Ads) +
    8 * log1p(YouTube) +
    6 * log1p(Display) +
    4 * log1p(Email) +
    3 * Promotion +
    rnorm(n, 0, 1.5)
)

write.csv(
  marketing_data,
  "marketing_data.csv",
  row.names = FALSE
)

View(marketing_data)
