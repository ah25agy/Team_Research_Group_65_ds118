local({
  
  setwd("C:/Users/DELL/Desktop")
  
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
  
  par(mfrow = c(1, 1))
  
  boxplot(
    list(Corn = paired$close_corn,
         Oat = paired$close_oat),
    col = c("lightblue", "lightgreen"),
    main = "Daily Closing Prices in 2023",
    xlab = "Commodity",
    ylab = "US cents per bushel"
  )
  
  means <- c(mean(paired$close_corn),
             mean(paired$close_oat))
  
  points(1:2, means, pch = 23,
         bg = "white", cex = 1.5)
  
  legend(
    "topright",
    legend = "Mean",
    pch = 23,
    pt.bg = "white"
  )
  
  par(mfrow = c(1, 2))
  
  hist(
    paired$close_corn,
    probability = TRUE,
    breaks = 10,
    col = "lightblue",
    main = "Corn Closing Prices",
    xlab = "Closing Price (cents)"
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
  
  hist(
    paired$close_oat,
    probability = TRUE,
    breaks = 10,
    col = "lightgreen",
    main = "Oat Closing Prices",
    xlab = "Closing Price (cents)"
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
  
  par(mfrow = c(1, 1))
  
  hist(
    paired$difference,
    probability = TRUE,
    breaks = 10,
    col = "lightblue",
    main = "Paired Daily Price Differences",
    xlab = "Corn minus Oat (cents per bushel)"
  )
  
  curve(
    dnorm(x, mean(paired$difference),
          sd(paired$difference)),
    add = TRUE,
    col = "blue",
    lwd = 2
  )
  
  abline(
    v = mean(paired$difference),
    col = "red",
    lty = 2,
    lwd = 2
  )
  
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
