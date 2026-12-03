# Marketing Budget Optimization

An R-based project analyzing marketing spending, click-through rate (CTR), and revenue across four retail stores.

## Dataset

The dataset contains 5,329 observations from four stores, including impressions, clicks, marketing costs, and revenue from four channels.

## Analysis

- Exploratory data analysis, outlier detection, and correlation analysis.
- Marketing cost allocation based on revenue share by channel.
- Store-level OLS regression with log transformations, VIF, and robust standard errors.
- Constrained budget optimization using COBYLA to maximize model-predicted revenue while maintaining total spending and limiting each store's budget to 50–150% of its current spending.

The optimization provides model-based scenarios, not guaranteed revenue gains.

## Files

- [code.R](code.R) — R analysis script.
- [dataset.csv](dataset.csv) — Input dataset.

## How to run

Open R or RStudio in the repository folder (R 4.1 or later), then run:

```r
df <- read.csv("dataset.csv")
source("code.R")
```

The script installs missing packages and generates analysis output and plots.
