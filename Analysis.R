# Group 65, dataset ds118. Run from the repository root.
input_file <- "all_grains_data.csv"
if (!file.exists(input_file)) {
  stop("Missing all_grains_data.csv. Run Analysis.R from the repository root.",
       call. = FALSE)
}

grains <- read.csv(input_file, stringsAsFactors = FALSE, check.names = FALSE)
required_columns <- c("date", "commodity", "close")
missing_columns <- setdiff(required_columns, names(grains))
if (length(missing_columns) > 0) {
  stop("Missing required CSV columns: ", paste(missing_columns, collapse = ", "),
       call. = FALSE)
}
duplicate_columns <- required_columns[vapply(required_columns, function(column) {
  sum(names(grains) == column) > 1
}, logical(1))]
if (length(duplicate_columns) > 0) {
  stop("Duplicate required CSV columns: ", paste(duplicate_columns, collapse = ", "),
       call. = FALSE)
}
if (!is.numeric(grains$close)) {
  stop("The CSV close column must contain numeric prices.", call. = FALSE)
}

parsed_dates <- as.Date(grains$date, format = "%Y-%m-%d")
invalid_dates <- is.na(parsed_dates) | format(parsed_dates, "%Y-%m-%d") != grains$date
if (any(invalid_dates)) {
  stop("Expected a YYYY-MM-DD date at CSV data row ", which(invalid_dates)[1], ".",
       call. = FALSE)
}
grains$date <- parsed_dates

missing_commodity <- is.na(grains$commodity) | trimws(grains$commodity) == ""
if (any(missing_commodity)) {
  stop("Missing commodity at CSV data row ", which(missing_commodity)[1], ".",
       call. = FALSE)
}

prices <- subset(
  grains,
  date >= as.Date("2023-01-01") & date <= as.Date("2023-12-31") &
    commodity %in% c("Corn", "Oat"),
  select = c(date, commodity, close)
)
missing_commodities <- setdiff(c("Corn", "Oat"), prices$commodity)
if (length(missing_commodities) > 0) {
  stop("No 2023 rows for: ", paste(missing_commodities, collapse = ", "), ".",
       call. = FALSE)
}
invalid_close <- which(!is.finite(prices$close))
if (length(invalid_close) > 0) {
  i <- invalid_close[1]
  stop("Missing or non-finite closing price for ", prices$commodity[i],
       " on ", format(prices$date[i]), ".", call. = FALSE)
}
duplicate <- anyDuplicated(prices[c("date", "commodity")])
if (duplicate > 0) {
  stop("Duplicate closing prices for ", prices$commodity[duplicate],
       " on ", format(prices$date[duplicate]), ".", call. = FALSE)
}

corn <- subset(prices, commodity == "Corn", select = c(date, close))
oats <- subset(prices, commodity == "Oat", select = c(date, close))
names(corn)[2] <- "corn_close"
names(oats)[2] <- "oat_close"

# A full join exposes any dates that lack one commodity.
paired <- merge(corn, oats, by = "date", all = TRUE)
unmatched <- which(is.na(paired$corn_close) | is.na(paired$oat_close))
if (length(unmatched) > 0) {
  i <- unmatched[1]
  missing_crop <- if (is.na(paired$corn_close[i])) "Corn" else "Oat"
  stop("Found ", length(unmatched), " unmatched 2023 trading date(s). ",
       "First missing price: ", missing_crop, " on ", format(paired$date[i]), ".",
       call. = FALSE)
}
# Average the matched daily prices within each calendar month. Each month
# contributes one pair to the analysis, irrespective of its trading-day count.
cat("Matched daily trading dates used:", nrow(paired), "\n")
paired$month <- as.Date(format(paired$date, "%Y-%m-01"))
paired <- aggregate(cbind(corn_close, oat_close) ~ month, data = paired, FUN = mean)
expected_months <- seq(as.Date("2023-01-01"), as.Date("2023-12-01"), by = "month")
if (length(setdiff(expected_months, paired$month)) > 0) {
  stop("The analysis requires matched observations in every month of 2023.", call. = FALSE)
}
names(paired)[names(paired) == "month"] <- "date"
if (nrow(paired) < 3) {
  stop("At least three matched dates are required to compare consecutive gaps.",
       call. = FALSE)
}

paired$gap <- paired$corn_close - paired$oat_close
gap_sd <- sd(paired$gap)
if (!is.finite(gap_sd) || gap_sd == 0) {
  stop("The price gaps must have finite, non-zero variation.", call. = FALSE)
}

print(table(prices$commodity))
cat("Matched monthly averages:", nrow(paired), "\n")
cat("Months covered:", format(range(paired$date)), "\n")

# Plot both closing-price series on the same scale.
pdf("closing-prices.pdf", width = 7, height = 4.2, family = "Courier")
par(mar = c(4.5, 4.7, 3, 1))
plot(
  paired$date, paired$corn_close, type = "l", lwd = 2, col = "#245887",
  ylim = range(paired$corn_close, paired$oat_close),
  main = "Monthly average corn and oat closing prices in 2023",
  xlab = "Month", ylab = "Average closing price (US cents per bushel)"
)
lines(paired$date, paired$oat_close, lwd = 2, col = "#A85218", lty = 2)
legend("topright", c("Corn", "Oat"), col = c("#245887", "#A85218"),
       lty = c(1, 2), lwd = 2, bty = "n")
invisible(dev.off())

# Show how the paired price gap changes over time.
pdf("price-gap-over-time.pdf", width = 7, height = 4.2, family = "Courier")
par(mar = c(4.5, 4.7, 3, 1))
plot(
  paired$date, paired$gap, type = "l", lwd = 2, col = "#245887",
  ylim = range(0, paired$gap),
  main = "Monthly corn minus oat price gap in 2023",
  xlab = "Month", ylab = "Average price gap (US cents per bushel)"
)
abline(h = 0, col = "#4B5563", lty = 2, lwd = 2)
invisible(dev.off())

# Assess the shape of the paired differences against a normal curve.
gap_hist <- hist(paired$gap, breaks = "Sturges", plot = FALSE)
curve_x <- seq(min(gap_hist$breaks), max(gap_hist$breaks), length.out = 200)
curve_y <- dnorm(curve_x, mean = mean(paired$gap), sd = gap_sd)

pdf("price-gap-histogram.pdf", width = 7, height = 4.2, family = "Courier")
par(mar = c(4.5, 4.7, 3, 1))
plot(
  gap_hist, freq = FALSE, col = "#C4D9EA", border = "white",
  ylim = c(0, max(gap_hist$density, curve_y) * 1.2),
  main = "Distribution of monthly corn minus oat price gaps",
  xlim = range(0, gap_hist$breaks), xaxt = "n",
  xlab = "Closing price gap (US cents per bushel)", ylab = "Density"
)
axis(1, at = pretty(range(0, gap_hist$breaks), n = 8))
abline(v = 0, col = "#4B5563", lty = 2, lwd = 2)
lines(curve_x, curve_y, col = "#A85218", lwd = 2)
legend("topright", c("Fitted normal curve", "No price difference"),
       col = c("#A85218", "#4B5563"), lty = c(1, 2), lwd = 2, bty = "n")
invisible(dev.off())

# Summarise the prices and test the mean within-month difference.
summary_table <- data.frame(
  series = c("Corn", "Oat", "Corn minus oat"),
  mean = c(mean(paired$corn_close), mean(paired$oat_close), mean(paired$gap)),
  sd = c(sd(paired$corn_close), sd(paired$oat_close), gap_sd),
  minimum = c(min(paired$corn_close), min(paired$oat_close), min(paired$gap)),
  maximum = c(max(paired$corn_close), max(paired$oat_close), max(paired$gap))
)
print(summary_table, row.names = FALSE)
cat("Months with a positive gap:", sum(paired$gap > 0), "\n")

# Consecutive-gap correlation is descriptive, not a second hypothesis test.
earlier_gaps <- head(paired$gap, -1)
later_gaps <- tail(paired$gap, -1)
if (sd(earlier_gaps) == 0 || sd(later_gaps) == 0) {
  cat("Correlation between consecutive monthly price gaps: undefined (a lagged series is constant)\n")
} else {
  lag_one <- cor(earlier_gaps, later_gaps)
  cat("Correlation between consecutive monthly price gaps:", round(lag_one, 4), "\n")
}

cat("Paired t-test: the usual confidence interval and p-value assume independent monthly gaps.\n",
    "Monthly averaging does not remove serial dependence. With 12 months, check the\nnormality of monthly differences and interpret the interval and p-value cautiously.\n",
    sep = "")

result <- t.test(
  paired$corn_close, paired$oat_close, paired = TRUE,
  alternative = "two.sided", conf.level = 0.95
)
print(result)

