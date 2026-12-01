# Group 65, dataset ds118. Run from the repository root.
grains <- read.csv("all_grains_data.csv", stringsAsFactors = FALSE)
stopifnot(all(c("date", "commodity", "close") %in% names(grains)))
stopifnot(is.numeric(grains$close))

grains$date <- as.Date(grains$date, format = "%Y-%m-%d")
stopifnot(!anyNA(grains$date), !anyNA(grains$commodity))

prices <- subset(
  grains,
  date >= as.Date("2023-01-01") & date <= as.Date("2023-12-31") &
    commodity %in% c("Corn", "Oat"),
  select = c(date, commodity, close)
)
stopifnot(nrow(prices) > 0, all(is.finite(prices$close)))
stopifnot(anyDuplicated(prices[c("date", "commodity")]) == 0)

corn <- subset(prices, commodity == "Corn", select = c(date, close))
oats <- subset(prices, commodity == "Oat", select = c(date, close))
names(corn)[2] <- "corn_close"
names(oats)[2] <- "oat_close"

# A full join exposes any dates that lack one commodity.
paired <- merge(corn, oats, by = "date", all = TRUE)
stopifnot(nrow(paired) >= 2, !anyNA(paired))
paired$gap <- paired$corn_close - paired$oat_close

print(table(prices$commodity))
cat("Matched trading dates:", nrow(paired), "\n")
cat("Date range:", format(range(paired$date)), "\n")
