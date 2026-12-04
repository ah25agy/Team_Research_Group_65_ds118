# Group 65: DS118 grain prices

## Run the analysis

Open `Team_Research_Group_65_ds118.Rproj` in RStudio and run `Analysis.R`, or run `Rscript Analysis.R` from the repository root. The script uses base R and expects `all_grains_data.csv` in that directory; no additional packages are needed.

The script checks the input, matches 2023 corn and oat closing prices by trading date, and prints descriptive statistics, the consecutive-gap correlation and a paired t-test. It also creates `closing-prices.pdf`, `price-gap-over-time.pdf` and `price-gap-histogram.pdf` in the working directory.

## Interpreting the test

The paired t-test compares the mean daily difference (corn minus oat) with zero. Its standard confidence interval and p-value assume the daily differences are independent. Consecutive futures prices can be strongly related, so the printed correlation between consecutive gaps is a useful warning about that assumption. A high correlation does not itself correct the test: treat the usual interval and p-value cautiously and consider a method that accounts for time dependence before drawing inferential conclusions. The comparison concerns the 2023 observations in this dataset; it does not establish why prices differ.
