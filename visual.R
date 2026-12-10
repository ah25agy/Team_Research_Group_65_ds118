# ==========================================
# DATA VISUALISATION
# Corn and Oat Price Comparison 2023
# ==========================================

# Load the dataset
data <- read.csv("all_grains_data.csv")
data$date <- as.Date(data$date)

# Filter data for 2023
grains <- subset(
  data,
  format(date, "%Y") == "2023" &
    commodity %in% c("Corn", "Oat") &
    !is.na(close)
)

# Separate Corn and Oat data
corn <- subset(grains, commodity == "Corn")
oat <- subset(grains, commodity == "Oat")

# Match commodities by trading date
paired <- merge(
  corn[, c("date", "close")],
  oat[, c("date", "close")],
  by = "date",
  suffixes = c("_corn", "_oat")
)

paired <- paired[order(paired$date), ]

# Calculate daily price differences
paired$difference <- paired$close_corn - paired$close_oat


# ==========================================
# GRAPH 1: DAILY PRICE COMPARISON
# ==========================================

par(mfrow = c(1, 1))

plot(
  paired$date,
  paired$close_corn,
  type = "l",
  col = "steelblue",
  lwd = 2,
  main = "Corn vs Oat Closing Prices in 2023",
  xlab = "Date",
  ylab = "Closing Price (US cents per bushel)",
  ylim = range(c(paired$close_corn, paired$close_oat))
)

grid()

# Add Oat closing prices
lines(
  paired$date,
  paired$close_oat,
  col = "darkgreen",
  lwd = 2
)

# Add graph legend
legend(
  "topright",
  legend = c("Corn", "Oat"),
  col = c("steelblue", "darkgreen"),
  lty = 1,
  lwd = 2,
  bty = "n"
)


# ==========================================
# GRAPH 2: DAILY PRICE DIFFERENCE
# ==========================================

plot(
  paired$date,
  paired$difference,
  type = "l",
  col = "purple",
  lwd = 2,
  main = "Daily Price Difference: Corn vs Oat",
  xlab = "Date",
  ylab = "Price Difference (US cents per bushel)",
  ylim = range(c(0, paired$difference))
)

grid()

# Reference line for equal prices
abline(h = 0, col = "black", lty = 2)

# Average price difference
abline(
  h = mean(paired$difference),
  col = "red",
  lty = 2,
  lwd = 2
)

# Add graph legend
legend(
  "topright",
  legend = c("Daily Price Difference",
             "Equal Prices",
             "Mean Difference"),
  col = c("purple", "black", "red"),
  lty = c(1, 2, 2),
  lwd = 2,
  bty = "n"
)

print("Visualisation completed successfully")