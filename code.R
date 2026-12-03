
# PACKAGES: Install if missing, then load

needed <- c("readr","dplyr","tidyr","ggplot2","purrr","broom",
            "lmtest","sandwich","stringr","car","corrplot",
            "reshape2","tibble","nloptr")

to_install <- setdiff(needed, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install, dependencies = TRUE)
invisible(lapply(needed, library, character.only = TRUE))


# STANDARDIZING DATA TYPES

df <- df %>%
  mutate(
    date = as.Date(date, format = "%m/%d/%Y"),
    store = as.factor(store),
    total_cost = as.numeric(total_cost),
    impressions = as.numeric(impressions),
    clicks = as.numeric(clicks),
    revenue_channel_1 = as.numeric(revenue_channel_1),
    revenue_channel_2 = as.numeric(revenue_channel_2),
    revenue_channel_3 = as.numeric(revenue_channel_3),
    revenue_channel_other = as.numeric(revenue_channel_other)
  )


# BASIC EDA: Missing values, summary, outliers

cat("\nMissing values by column:\n")
print(colSums(is.na(df)))
cat("\nTotal missing values:", sum(is.na(df)), "\n")
summary(df)

# Outlier detection (IQR method)
detect_outlier <- function(x) {
  if (!is.numeric(x)) return(integer(0))
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR_value <- Q3 - Q1
  lower <- Q1 - 1.5 * IQR_value
  upper <- Q3 + 1.5 * IQR_value
  which(x < lower | x > upper)
}

num_cols <- sapply(df, is.numeric)
outlier_list <- lapply(df[, num_cols, drop = FALSE], detect_outlier)
total_rows <- nrow(df)
outlier_count <- sapply(outlier_list, length)
outlier_percent <- round((outlier_count / total_rows) * 100, 2)

outlier_summary <- data.frame(
  Variable = names(outlier_count),
  Outlier_Count = outlier_count,
  Total_Rows = total_rows,
  Outlier_Percent = outlier_percent,
  row.names = NULL
) %>% arrange(desc(Outlier_Percent))

cat("\nOutlier percentage by variable:\n")
print(outlier_summary[, c("Variable", "Outlier_Percent")])


# DERIVED VARIABLES: total_revenue & CTR

df <- df %>%
  mutate(
    total_revenue = coalesce(revenue_channel_1, 0) +
      coalesce(revenue_channel_2, 0) +
      coalesce(revenue_channel_3, 0) +
      coalesce(revenue_channel_other, 0),
    CTR = if_else(impressions > 0, clicks / impressions, NA_real_)
  )


# LOG TRANSFORMATION (check non-negative)

stopifnot(all(df$total_revenue >= 0 | is.na(df$total_revenue)))
stopifnot(all(df$total_cost >= 0 | is.na(df$total_cost)))

df <- df %>%
  mutate(
    ln_rev = log1p(total_revenue),
    ln_cost = log1p(total_cost)
  )


# CORRELATION & VISUALIZATION

cor_vars <- c("total_cost","total_revenue","CTR")
cor_vars <- intersect(cor_vars, names(df))
cor_matrix <- cor(df[cor_vars], use = "complete.obs")
cat("Correlation matrix:\n")
print(cor_matrix)

while (!is.null(dev.list())) dev.off()  # 🔹 Clear all plots

# Boxplot 
png("boxplot_numeric.png", width = 1200, height = 800, res = 120)
boxplot(df[, names(df)[sapply(df, is.numeric)]],
        main = "Boxplot of Numeric Variables")
dev.off()

# TWO CORRELATION HEATMAPS

# Heatmap 1: Revenue channels + total cost + clicks + impressions
heatmap1_vars <- c("revenue_channel_1", "revenue_channel_2", "revenue_channel_3",
                   "revenue_channel_other", "total_cost", "clicks", "impressions")
heatmap1_vars <- intersect(heatmap1_vars, names(df))
cor_matrix1 <- cor(df[heatmap1_vars], use = "complete.obs")

png("corr_heatmap_1.png", width = 1200, height = 1000, res = 120)
cor_long1 <- reshape2::melt(cor_matrix1)
print(
  ggplot(cor_long1, aes(Var1, Var2, fill = value)) +
    geom_tile(color = "white") +
    geom_text(aes(label = round(value, 2)), color = "black", size = 3) +
    scale_fill_gradient2(low = "blue", high = "red", mid = "white",
                         midpoint = 0, limit = c(-1, 1), name = "Correlation") +
    theme_minimal(base_size = 12) +
    theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1, size = 10),
          axis.text.y = element_text(size = 10)) +
    labs(title = "Heatmap 1: Revenue Channels, Cost, Clicks & Impressions") +
    coord_fixed()
)
dev.off()

# Heatmap 2: Revenue channels + total cost + CTR
heatmap2_vars <- c("revenue_channel_1", "revenue_channel_2", "revenue_channel_3",
                   "revenue_channel_other", "total_cost", "CTR")
heatmap2_vars <- intersect(heatmap2_vars, names(df))
cor_matrix2 <- cor(df[heatmap2_vars], use = "complete.obs")

png("corr_heatmap_2.png", width = 1200, height = 1000, res = 120)
cor_long2 <- reshape2::melt(cor_matrix2)
print(
  ggplot(cor_long2, aes(Var1, Var2, fill = value)) +
    geom_tile(color = "white") +
    geom_text(aes(label = round(value, 2)), color = "black", size = 3) +
    scale_fill_gradient2(low = "blue", high = "red", mid = "white",
                         midpoint = 0, limit = c(-1, 1), name = "Correlation") +
    theme_minimal(base_size = 12) +
    theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1, size = 10),
          axis.text.y = element_text(size = 10)) +
    labs(title = "Heatmap 2: Revenue Channels, Cost & CTR") +
    coord_fixed()
)
dev.off()


# MULTICOLLINEARITY CHECK (VIF)

vif_model <- lm(revenue_channel_1 ~ total_cost + CTR +
                  revenue_channel_2 + revenue_channel_3 + revenue_channel_other,
                data = df)
cat("\nVIF (using CTR):\n")
print(car::vif(vif_model))


# PROBLEM 1: Allocate cost by revenue share

## Revenue of 4 channels
df$revenue_all <- df$revenue_channel_1 +
  df$revenue_channel_2 +
  df$revenue_channel_3 +
  df$revenue_channel_other

## Share of revenue by each channels
df$share_channel_1 <- df$revenue_channel_1 / df$revenue_all
df$share_channel_2 <- df$revenue_channel_2 / df$revenue_all
df$share_channel_3 <- df$revenue_channel_3 / df$revenue_all
df$share_channel_other <- df$revenue_channel_other / df$revenue_all

## Allocate marketing expenses across channels based on their contribution ratio
df$cost_channel_1 <- df$share_channel_1 * df$total_cost
df$cost_channel_2 <- df$share_channel_2 * df$total_cost
df$cost_channel_3 <- df$share_channel_3 * df$total_cost
df$cost_channel_other <- df$share_channel_other * df$total_cost



# Calculate total cost for each channel
# Store A
storeA <- subset(df, store == "Store A")

total_cost_channels <- colSums(storeA[, c("cost_channel_1",
                                          "cost_channel_2",
                                          "cost_channel_3",
                                          "cost_channel_other")],
                               na.rm = TRUE)

print(total_cost_channels)

#Store B
storeB <- subset(df, store == "Store B")

total_cost_channelsB <- colSums(storeB[, c("cost_channel_1",
                                           "cost_channel_2",
                                           "cost_channel_3",
                                           "cost_channel_other")],
                                na.rm = TRUE)

print(total_cost_channelsB)

#Store C
storeC <- subset(df, store == "Store C")

total_cost_channelsC <- colSums(storeC[, c("cost_channel_1",
                                           "cost_channel_2",
                                           "cost_channel_3",
                                           "cost_channel_other")],
                                na.rm = TRUE)

print(total_cost_channelsC)

#Store D
storeD <- subset(df, store == "Store D")

total_cost_channelsD <- colSums(storeD[, c("cost_channel_1",
                                           "cost_channel_2",
                                           "cost_channel_3",
                                           "cost_channel_other")],
                                na.rm = TRUE)

print(total_cost_channelsD)

# PROBLEM 2: OLS LOG MODEL BY STORE
stores <- unique(df$store)

run_model_log <- function(store_name) {
  cat("\n==== Store:", store_name, "(LOG model) ====\n")
  data_store <- df %>% filter(store == store_name)
  
  if (nrow(data_store) < 5) {
    warning(paste("Store", store_name, "has too few observations."))
    return(list(model = NULL, vif = tibble(store = store_name, variable = NA, VIF = NA)))
  }
  
  model <- lm(ln_rev ~ ln_cost + CTR, data = data_store)
  print(summary(model))
  
  # Breusch–Pagan test
  bp_test <- tryCatch(bptest(model), error = function(e) e)
  cat("\n--- Breusch–Pagan test ---\n")
  if (!inherits(bp_test, "error")) print(bp_test)
  
  # Robust SE if heteroskedastic
  if (!inherits(bp_test, "error") && bp_test$p.value < 0.05) {
    cat("\nHeteroskedasticity detected -> robust SE (HC1)\n")
    print(coeftest(model, vcov = vcovHC(model, type = "HC1")))
  }
  
  # VIF
  vif_vals <- tryCatch(car::vif(model), error = function(e) NA)
  cat("\n--- VIF ---\n")
  print(vif_vals)
  
  vif_tbl <- tibble(store = store_name, variable = names(vif_vals), VIF = as.numeric(vif_vals))
  return(list(model = model, vif = vif_tbl))
}

results_log <- lapply(stores, run_model_log)
names(results_log) <- stores

models_log <- lapply(results_log, `[[`, "model")
models_log <- models_log[!sapply(models_log, is.null)]

vif_table <- bind_rows(lapply(results_log, `[[`, "vif")) %>%
  mutate(VIF = round(VIF, 4)) %>%
  arrange(store, desc(VIF))
cat("\nCombined VIF table:\n")
print(vif_table)


# COEFFICIENT TABLE (Robust SE)

tidy_robust <- function(mod, store_name) {
  ct <- coeftest(mod, vcov = vcovHC(mod, type = "HC1"))
  tibble(
    store = store_name,
    term = rownames(ct),
    estimate = as.numeric(ct[, "Estimate"]),
    std.error = as.numeric(ct[, "Std. Error"]),
    statistic = as.numeric(ct[, "t value"]),
    p.value = as.numeric(ct[, "Pr(>|t|)"])
  )
}

coef_table_log <- imap_dfr(models_log, ~ tidy_robust(.x, .y)) %>%
  mutate(across(c(estimate, std.error, statistic, p.value), \(x) round(x, 4))) %>%
  arrange(store, term)

quality_table_log <- imap_dfr(models_log, ~ broom::glance(.x) %>% mutate(store = .y)) %>%
  select(store, r.squared, adj.r.squared, statistic, p.value, df, AIC, BIC) %>%
  mutate(across(where(is.numeric), \(x) round(x, 4)))

cat("\nCoefficient table (robust SE):\n")
print(coef_table_log)
cat("\nModel quality table:\n")
print(quality_table_log)

summary_table_log <- coef_table_log %>%
  filter(term != "(Intercept)") %>%
  left_join(quality_table_log %>% select(store, r.squared, adj.r.squared), by = "store") %>%
  relocate(store, term, estimate, std.error, p.value, r.squared, adj.r.squared)

cat("\nSummary table (without intercept):\n")
print(summary_table_log)

if (nrow(coef_table_log %>% filter(term != "(Intercept)")) > 0) {
  png("coef_compare_log.png", width = 1400, height = 900, res = 130)
  print(
    ggplot(coef_table_log %>% filter(term != "(Intercept)"),
           aes(x = term, y = estimate, fill = store)) +
      geom_col(position = "dodge") +
      geom_errorbar(aes(ymin = estimate - std.error, ymax = estimate + std.error),
                    width = 0.2, position = position_dodge(0.9)) +
      labs(title = "Coefficient Comparison (Robust SE) Across Stores - LOG Model",
           x = "Independent Variable", y = "Estimate") +
      theme_minimal(base_size = 12)
  )
  dev.off()
}

# PROBLEM 3: BUDGET OPTIMIZATION BY STORE

stores <- unique(df$store)
coef_list <- list()

for (s in stores) {
  data_s <- df %>% filter(store == s)
  
# Run log-linear regression per store
  model <- lm(log(total_revenue) ~ CTR + log(total_cost), data = data_s)
  
# Save coefficients and summary info for each store
  coef_list[[s]] <- data.frame(
    store = s,
    beta0 = coef(model)[1],                        # Intercept
    beta1 = coef(model)[2],                        # Coefficient for CTR
    beta2 = coef(model)[3],                        # Coefficient for log(cost)
    ctr_mean = mean(data_s$CTR, na.rm = TRUE),     # Average CTR for prediction
    current_cost = sum(data_s$total_cost, na.rm = TRUE),   # Current spending
    current_revenue = sum(data_s$total_revenue, na.rm = TRUE) # Current revenue
  )
}

# Combine all store results into one dataframe
coef_df <- bind_rows(coef_list)
print(coef_df)


# Define revenue prediction function

# This function uses the log-linear model to estimate expected revenue
# given a cost value and the store's average CTR.
predict_revenue <- function(cost, beta0, beta1, beta2, ctr_mean) {
  exp(beta0 + beta1 * ctr_mean + beta2 * log(cost))
}


# Define optimization problem
# Goal: Maximize total predicted revenue across all stores
# Subject to:
#   1. Total cost remains the same (budget constraint)
#   2. Each store keeps at least 50% of its current cost
#   3. Each store can spend at most 150% of its current cost

# Total available budget (same as current spending)
total_budget <- sum(coef_df$current_cost)

# Objective function (to minimize negative revenue = maximize revenue)
objective <- function(costs) {
  -sum(
    mapply(
      predict_revenue,
      cost = costs,
      beta0 = coef_df$beta0,
      beta1 = coef_df$beta1,
      beta2 = coef_df$beta2,
      ctr_mean = coef_df$ctr_mean
    )
  )
}

# Equality constraint: total spending must equal the current total
eq_constraint <- function(costs) sum(costs) - total_budget   

# Inequality constraint: each store must spend ≥ 50% of its current cost
ineq_constraint <- function(costs) {
  (0.5 * coef_df$current_cost) - costs 
}

# Define lower and upper bounds for each store’s spending
lb <- 0.5 * coef_df$current_cost
ub <- 1.5 * coef_df$current_cost
x0 <- coef_df$current_cost   # starting point (current cost)


# Run optimization with NLOPT_LN_COBYLA
# COBYLA = Constrained Optimization BY Linear Approximations
opt_result <- nloptr(
  x0 = x0,
  eval_f = objective,
  eval_g_eq = eq_constraint,
  eval_g_ineq = ineq_constraint,
  lb = lb,
  ub = ub,
  opts = list(
    algorithm = "NLOPT_LN_COBYLA",
    xtol_rel = 1e-6,
    maxeval = 2000
  )
)

# Store optimized cost for each store
coef_df$opt_cost <- opt_result$solution

# Compute predicted revenues and changes
coef_df <- coef_df %>%
  mutate(
    revenue_current_pred = mapply(predict_revenue, current_cost, beta0, beta1, beta2, ctr_mean),
    revenue_opt_pred = mapply(predict_revenue, opt_cost, beta0, beta1, beta2, ctr_mean),
    cost_change = (opt_cost / current_cost - 1) * 100,                  # % change in cost
    revenue_growth = (revenue_opt_pred / revenue_current_pred - 1) * 100 # % change in predicted revenue
  )

# Display optimization results

cat("\n==============================\n")
cat("OPTIMIZED BUDGET ALLOCATION BY STORE\n")
cat("==============================\n")

print(
  coef_df %>%
    select(store, current_cost, opt_cost, cost_change,
           revenue_current_pred, revenue_opt_pred, revenue_growth)
)

cat("\nTotal current predicted revenue:",
    round(sum(coef_df$revenue_current_pred), 2), "\n")
cat("Total optimized predicted revenue:",
    round(sum(coef_df$revenue_opt_pred), 2), "\n")
cat("Expected total growth:",
    round((sum(coef_df$revenue_opt_pred) / sum(coef_df$revenue_current_pred) - 1) * 100, 2), "%\n")