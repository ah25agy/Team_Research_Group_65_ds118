# Group 65: DS118 grain prices

## Run the analysis

Open `Team_Research_Group_65_ds118.Rproj` in RStudio and run `Analysis.R`, or run `Rscript Analysis.R` from the repository root. The script uses base R and expects `all_grains_data.csv` in that directory.

The script checks and matches 2023 corn and oat prices by trading date, then averages the matched prices within each month. It compares 12 pairs of monthly averages and prints descriptive statistics, consecutive-month gap correlation and a paired t-test. It creates `closing-prices.pdf`, `price-gap-over-time.pdf` and `price-gap-histogram.pdf`.

## Interpreting the test

The paired t-test compares the mean monthly difference (corn minus oat) with zero. Each month receives equal weight, regardless of the number of trading days. The confidence interval and p-value assume independent monthly differences and an approximately normal distribution of those differences. Monthly aggregation does not remove time dependence; with only 12 pairs, interpret the result cautiously and consider methods accounting for serial dependence. The analysis concerns the 2023 observations and does not establish why prices differ.
