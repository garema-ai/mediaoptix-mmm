
library(DBI)
library(RSQLite)

# Import marketing data
marketing_data <- read.csv("marketing_data.csv")

# Create SQL database
con <- dbConnect(SQLite(), "marketing.db")

# Import data into SQL
dbWriteTable(
  con,
  "marketing",
  marketing_data,
  overwrite = TRUE
)

# Check total records
dbGetQuery(con, "
SELECT COUNT(*) AS Total_Records
FROM marketing
")

# Check duplicate weeks
dbGetQuery(con, "
SELECT Week, COUNT(*) AS Record_Count
FROM marketing
GROUP BY Week
HAVING COUNT(*) > 1
")

# Check missing values
dbGetQuery(con, "
SELECT COUNT(*) AS Missing_Records
FROM marketing
WHERE Google_Search IS NULL
OR Meta_Ads IS NULL
OR YouTube IS NULL
OR Display IS NULL
OR Email IS NULL
OR Promotion IS NULL
OR Revenue IS NULL
OR Week IS NULL
")

# Check invalid spending and revenue
dbGetQuery(con, "
SELECT COUNT(*) AS Invalid_Records
FROM marketing
WHERE Google_Search < 0
OR Meta_Ads < 0
OR YouTube < 0
OR Display < 0
OR Email < 0
OR Revenue < 0
OR Promotion NOT IN (0, 1)
")

dbDisconnect(con)
