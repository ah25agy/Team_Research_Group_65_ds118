local({
  
 
  setwd("C:/Team_Research_Group_65_ds118")
  data <- read.csv("all_grains_data.csv")
  
  print(head(data))
  print(dim(data))
  print(str(data))
  print(summary(data))
  print(colSums(is.na(data)))
  
  data$date <- as.Date(data$date)
  
  grains <- subset(
    data,
    format(date, "%Y") == "2023" &
      commodity %in% c("Corn", "Oat") &
      !is.na(close)
  )
  
  print(head(grains))
  print(dim(grains))
  print(table(grains$commodity))
  
  stopifnot(nrow(grains) > 0)
  stopifnot(!anyDuplicated(grains[c("date", "commodity")]))
  
  corn <- subset(grains, commodity == "Corn")
  oat <- subset(grains, commodity == "Oat")
  
  paired <- merge(
    corn[, c("date", "close")],
    oat[, c("date", "close")],
    by = "date",
    suffixes = c("_corn", "_oat")
  )
  
  paired <- paired[order(paired$date), ]
  
  stopifnot(nrow(paired) > 1)
  
  paired$difference <- paired$close_corn - paired$close_oat
  
  print(head(paired))
  print(dim(paired))
  
  statistics <- data.frame(
    Commodity = c("Corn", "Oat"),
    Count = c(length(paired$close_corn),
              length(paired$close_oat)),
    Mean = c(mean(paired$close_corn),
             mean(paired$close_oat)),
    Median = c(median(paired$close_corn),
               median(paired$close_oat)),
    SD = c(sd(paired$close_corn),
           sd(paired$close_oat)),
    Minimum = c(min(paired$close_corn),
                min(paired$close_oat)),
    Maximum = c(max(paired$close_corn),
                max(paired$close_oat))
  )
  
  print(statistics)
  
  # ==============================
  # VISUALISATION SECTION
  # ==============================
  
  # Box plot
  par(mfrow = c(1, 1))
  
  boxplot(
    list(Corn = paired$close_corn,
         Oat = paired$close_oat),
    col = c("skyblue", "lightgreen"),
    main = "Comparison of Daily Closing Prices in 2023",
    xlab = "Commodity",
    ylab = "Closing Price (US cents per bushel)"
  )
  
  # Display mean prices
  means <- c(mean(paired$close_corn),
             mean(paired$close_oat))
  
  points(1:2, means,
         pch = 23,
         bg = "white",
         cex = 1.5)
  
  legend(
    "topright",
    legend = c("Mean", "Median"),
    pch = c(23, NA),
    lty = c(NA, 1),
    pt.bg = "white",
    bty = "n"
  )
  
  
  # ==============================
  # CORN AND OAT HISTOGRAMS
  # ==============================
  
  par(mfrow = c(1, 2))
  
  # Common price intervals
  common_breaks <- pretty(
    range(c(paired$close_corn, paired$close_oat)),
    n = 15
  )
  
  # Common density scale
  corn_hist <- hist(paired$close_corn,
                    breaks = common_breaks,
                    plot = FALSE)
  
  oat_hist <- hist(paired$close_oat,
                   breaks = common_breaks,
                   plot = FALSE)
  
  common_ylim <- c(0, max(corn_hist$density,
                          oat_hist$density,
                          dnorm(0, 0, sd(paired$close_corn)),
                          dnorm(0, 0, sd(paired$close_oat))) * 1.15)
  
  # Corn histogram
  hist(
    paired$close_corn,
    probability = TRUE,
    breaks = common_breaks,
    col = "skyblue",
    border = "white",
    main = "Corn Closing Prices",
    xlab = "Closing Price (US cents)",
    xlim = range(common_breaks),
    ylim = common_ylim
  )
  
  curve(
    dnorm(x, mean(paired$close_corn),
          sd(paired$close_corn)),
    add = TRUE,
    col = "blue",
    lwd = 2
  )
  
  abline(
    v = mean(paired$close_corn),
    col = "red",
    lty = 2,
    lwd = 2
  )
  
  legend(
    "topright",
    legend = c("Normal curve", "Mean"),
    col = c("blue", "red"),
    lty = c(1, 2),
    bty = "n",
    cex = 0.8
  )
  
  # Oat histogram
  hist(
    paired$close_oat,
    probability = TRUE,
    breaks = common_breaks,
    col = "lightgreen",
    border = "white",
    main = "Oat Closing Prices",
    xlab = "Closing Price (US cents)",
    xlim = range(common_breaks),
    ylim = common_ylim
  )
  
  curve(
    dnorm(x, mean(paired$close_oat),
          sd(paired$close_oat)),
    add = TRUE,
    col = "blue",
    lwd = 2
  )
  
  abline(
    v = mean(paired$close_oat),
    col = "red",
    lty = 2,
    lwd = 2
  )
  
  legend(
    "topright",
    legend = c("Normal curve", "Mean"),
    col = c("blue", "red"),
    lty = c(1, 2),
    bty = "n",
    cex = 0.8
  )
  
  
  # ==============================
  # PAIRED DIFFERENCE HISTOGRAM
  # ==============================
  
  par(mfrow = c(1, 1))
  
  hist(
    paired$difference,
    probability = TRUE,
    breaks = 15,
    col = "skyblue",
    border = "white",
    main = "Paired Daily Price Differences",
    xlab = "Corn minus Oat (US cents per bushel)",
    xlim = range(c(0, paired$difference))
  )
  
  curve(
    dnorm(x, mean(paired$difference),
          sd(paired$difference)),
    add = TRUE,
    col = "blue",
    lwd = 2
  )
  
  # Mean difference
  abline(
    v = mean(paired$difference),
    col = "red",
    lty = 2,
    lwd = 2
  )
  
  # Median difference
  abline(
    v = median(paired$difference),
    col = "darkgreen",
    lty = 3,
    lwd = 2
  )
  
  # Equal price reference
  abline(
    v = 0,
    col = "black",
    lty = 2,
    lwd = 2
  )
  
  legend(
    "topright",
    legend = c("Normal curve", "Mean", "Median", "Equal prices"),
    col = c("blue", "red", "darkgreen", "black"),
    lty = c(1, 2, 3, 2),
    bty = "n"
  )
  
  # END OF VISUALISATION SECTION# ==============================
  # VISUALISATION SECTION
  # ==============================
  
  # Box plot
  par(mfrow = c(1, 1))
  
  boxplot(
    list(Corn = paired$close_corn,
         Oat = paired$close_oat),
    col = c("skyblue", "lightgreen"),
    main = "Comparison of Daily Closing Prices in 2023",
    xlab = "Commodity",
    ylab = "Closing Price (US cents per bushel)"
  )
  
  # Display mean prices
  means <- c(mean(paired$close_corn),
             mean(paired$close_oat))
  
  points(1:2, means,
         pch = 23,
         bg = "white",
         cex = 1.5)
  
  legend(
    "topright",
    legend = c("Mean", "Median"),
    pch = c(23, NA),
    lty = c(NA, 1),
    pt.bg = "white",
    bty = "n"
  )
  
  
  # ==============================
  # CORN AND OAT HISTOGRAMS
  # ==============================
  
  par(mfrow = c(1, 2))
  
  # Common price intervals
  common_breaks <- pretty(
    range(c(paired$close_corn, paired$close_oat)),
    n = 15
  )
  
  # Common density scale
  corn_hist <- hist(paired$close_corn,
                    breaks = common_breaks,
                    plot = FALSE)
  
  oat_hist <- hist(paired$close_oat,
                   breaks = common_breaks,
                   plot = FALSE)
  
  common_ylim <- c(0, max(corn_hist$density,
                          oat_hist$density,
                          dnorm(0, 0, sd(paired$close_corn)),
                          dnorm(0, 0, sd(paired$close_oat))) * 1.15)
  
  # Corn histogram
  hist(
    paired$close_corn,
    probability = TRUE,
    breaks = common_breaks,
    col = "skyblue",
    border = "white",
    main = "Corn Closing Prices",
    xlab = "Closing Price (US cents)",
    xlim = range(common_breaks),
    ylim = common_ylim
  )
  
  curve(
    dnorm(x, mean(paired$close_corn),
          sd(paired$close_corn)),
    add = TRUE,
    col = "blue",
    lwd = 2
  )
  
  abline(
    v = mean(paired$close_corn),
    col = "red",
    lty = 2,
    lwd = 2
  )
  
  legend(
    "topright",
    legend = c("Normal curve", "Mean"),
    col = c("blue", "red"),
    lty = c(1, 2),
    bty = "n",
    cex = 0.8
  )
  
  # Oat histogram
  hist(
    paired$close_oat,
    probability = TRUE,
    breaks = common_breaks,
    col = "lightgreen",
    border = "white",
    main = "Oat Closing Prices",
    xlab = "Closing Price (US cents)",
    xlim = range(common_breaks),
    ylim = common_ylim
  )
  
  curve(
    dnorm(x, mean(paired$close_oat),
          sd(paired$close_oat)),
    add = TRUE,
    col = "blue",
    lwd = 2
  )
  
  abline(
    v = mean(paired$close_oat),
    col = "red",
    lty = 2,
    lwd = 2
  )
  
  legend(
    "topright",
    legend = c("Normal curve", "Mean"),
    col = c("blue", "red"),
    lty = c(1, 2),
    bty = "n",
    cex = 0.8
  )
  
  
  # ==============================
  # PAIRED DIFFERENCE HISTOGRAM
  # ==============================
  
  par(mfrow = c(1, 1))
  
  hist(
    paired$difference,
    probability = TRUE,
    breaks = 15,
    col = "skyblue",
    border = "white",
    main = "Paired Daily Price Differences",
    xlab = "Corn minus Oat (US cents per bushel)",
    xlim = range(c(0, paired$difference))
  )
  
  curve(
    dnorm(x, mean(paired$difference),
          sd(paired$difference)),
    add = TRUE,
    col = "blue",
    lwd = 2
  )
  
  # Mean difference
  abline(
    v = mean(paired$difference),
    col = "red",
    lty = 2,
    lwd = 2
  )
  
  # Median difference
  abline(
    v = median(paired$difference),
    col = "darkgreen",
    lty = 3,
    lwd = 2
  )
  
  # Equal price reference
  abline(
    v = 0,
    col = "black",
    lty = 2,
    lwd = 2
  )
  
  legend(
    "topright",
    legend = c("Normal curve", "Mean", "Median", "Equal prices"),
    col = c("blue", "red", "darkgreen", "black"),
    lty = c(1, 2, 3, 2),
    bty = "n"
  )
  
  # END OF VISUALISATION SECTION
  
  wilcox_result <- wilcox.test(
    paired$close_corn,
    paired$close_oat,
    paired = TRUE,
    alternative = "two.sided",
    exact = FALSE
  )
  
  print(wilcox_result)
  
  alpha <- 0.05
  
  if (wilcox_result$p.value < alpha) {
    print("Reject the null hypothesis of zero location shift")
  } else {
    print("Fail to reject the null hypothesis")
  }
  
  cat("\nFinal Results\n")
  cat("Total records:", nrow(data), "\n")
  cat("Filtered records:", nrow(grains), "\n")
  cat("Matching dates:", nrow(paired), "\n")
  cat("Corn mean:", mean(paired$close_corn), "\n")
  cat("Oat mean:", mean(paired$close_oat), "\n")
  cat("Mean difference:", mean(paired$difference), "\n")
  cat("Wilcoxon statistic:", wilcox_result$statistic, "\n")
  cat("P-value:", wilcox_result$p.value, "\n")
  cat("Significance level:", alpha, "\n")
  
  write.csv(
    grains,
    "Filtered_Grain_Data_2023.csv",
    row.names = FALSE
  )
  
  write.csv(
    paired,
    "Paired_Grain_Data_2023.csv",
    row.names = FALSE
  )
  
  write.csv(
    statistics,
    "Descriptive_Statistics.csv",
    row.names = FALSE
  )
  
  capture.output(
    statistics,
    wilcox_result,
    file = "Statistical_Results.txt"
  )
  
  print("Analysis completed successfully")
  print(getwd())
  
})

