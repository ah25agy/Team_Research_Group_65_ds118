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

# Plot both closing-price series on the same scale.
pdf("closing-prices.pdf", width = 7, height = 4.2, family = "Courier")
par(mar = c(4.5, 4.7, 3, 1))
plot(
  paired$date, paired$corn_close, type = "l", lwd = 2, col = "#245887",
  ylim = range(paired$corn_close, paired$oat_close),
  main = "Corn and oat futures closing prices in 2023",
  xlab = "Trading date", ylab = "Closing price (US cents per bushel)"
)
lines(paired$date, paired$oat_close, lwd = 2, col = "#A85218", lty = 2)
legend("topright", c("Corn", "Oat"), col = c("#245887", "#A85218"),
       lty = c(1, 2), lwd = 2, bty = "n")
invisible(dev.off())

# Assess the shape of the paired differences against a normal curve.
gap_hist <- hist(paired$gap, breaks = "Sturges", plot = FALSE)
gap_sd <- sd(paired$gap)
stopifnot(gap_sd > 0)
curve_x <- seq(min(gap_hist$breaks), max(gap_hist$breaks), length.out = 200)
curve_y <- dnorm(curve_x, mean = mean(paired$gap), sd = gap_sd)

pdf("price-gap-histogram.pdf", width = 7, height = 4.2, family = "Courier")
par(mar = c(4.5, 4.7, 3, 1))
plot(
  gap_hist, freq = FALSE, col = "#C4D9EA", border = "white",
  ylim = c(0, max(gap_hist$density, curve_y) * 1.2),
  main = "Distribution of daily corn minus oat price gaps",
  xlim = range(0, gap_hist$breaks), xaxt = "n",
  xlab = "Closing price gap (US cents per bushel)", ylab = "Density"
)
axis(1, at = pretty(range(0, gap_hist$breaks), n = 8))
abline(v = 0, col = "#4B5563", lty = 2, lwd = 2)
lines(curve_x, curve_y, col = "#A85218", lwd = 2)
legend("topright", c("Fitted normal curve", "No price difference"),
       col = c("#A85218", "#4B5563"), lty = c(1, 2), lwd = 2, bty = "n")
invisible(dev.off())

# Summarise the prices and test the mean within-date difference.
summary_table <- data.frame(
  series = c("Corn", "Oat", "Corn minus oat"),
  mean = c(mean(paired$corn_close), mean(paired$oat_close), mean(paired$gap)),
  sd = c(sd(paired$corn_close), sd(paired$oat_close), gap_sd),
  minimum = c(min(paired$corn_close), min(paired$oat_close), min(paired$gap)),
  maximum = c(max(paired$corn_close), max(paired$oat_close), max(paired$gap))
)
print(summary_table, row.names = FALSE)
cat("Days with a positive gap:", sum(paired$gap > 0), "\n")

# Consecutive-gap correlation is descriptive, not a second hypothesis test.
lag_one <- cor(head(paired$gap, -1), tail(paired$gap, -1))
cat("Correlation between consecutive price gaps:", round(lag_one, 4), "\n")

result <- t.test(
  paired$corn_close, paired$oat_close, paired = TRUE,
  alternative = "two.sided", conf.level = 0.95
)
print(result)
