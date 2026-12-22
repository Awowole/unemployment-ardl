# ==========================================
# PHASE 1: DATA AUDIT AND EXPLORATORY ANALYSIS
# ==========================================

# 1. Load dataset
master_data <- read.csv("macroeconomic_master_data.csv")

# 2. Arrange observations chronologically
master_data <- master_data[
  order(master_data$Year), ]

# 3. Inspect dataset
head(master_data)
str(master_data)
summary(master_data)

# 4. Verify time coverage
range(master_data$Year)
nrow(master_data)

# 5. Check missing values
colSums(is.na(master_data))

# 6. Check duplicate years
anyDuplicated(master_data$Year)

# 7. Descriptive statistics
variables <- setdiff(names(master_data), "Year")

descriptive_stats <- data.frame(
  Variable = variables,
  Mean = sapply(master_data[variables], mean),
  SD = sapply(master_data[variables], sd),
  Minimum = sapply(master_data[variables], min),
  Maximum = sapply(master_data[variables], max),
  row.names = NULL
)

print(descriptive_stats)

# 8. Correlation matrix
cor_matrix <- cor(master_data[variables])
round(cor_matrix, 3)

# 9. Plot each time series
par(mfrow = c(4, 2), mar = c(4, 4, 3, 1))

for (v in variables) {
  plot(
    master_data$Year,
    master_data[[v]],
    type = "l",
    lwd = 2,
    col = "steelblue",
    xlab = "Year",
    ylab = v,
    main = paste("Trend of", v)
  )
}

par(mfrow = c(1, 1))

# =========================================
# PHASE 2B: STATIONARITY TESTING
# =========================================

# Install packages if necessary
# install.packages(c("urca", "tseries"))

library(urca)
library(tseries)

variables <- setdiff(names(master_data), "Year")

# ADF test with intercept
# Use BIC lag selection, maximum 2 lags

adf_results <- lapply(variables, function(v) {
  x <- master_data[[v]]
  
  test <- ur.df(
    x,
    type = "drift",
    lags = 2,
    selectlags = "BIC"
  )
  
  list(
    variable = v,
    test = test
  )
})

names(adf_results) <- variables

# Display ADF test statistic and critical values
for (v in variables) {
  print(summary(adf_results[[v]]$test))
}

# ============================================
# STATIONARITY TESTS: ADF, PP AND KPSS
# ============================================

library(tseries)

# Make sure the data are ordered by year
master_data <- master_data[
  order(master_data$Year), ]

# Prepare analysis data
analysis_data <- master_data

# Log transformations
analysis_data$lexr <- log(analysis_data$ExchangeRate)
analysis_data$loil <- log(analysis_data$oil_price)

# Variables to test
variables <- c(
  "Unemployment",
  "Inflation",
  "GDPGrowth",
  "FDI_GDP",
  "PopulationGrowth",
  "lexr",
  "loil"
)

# Function for stationarity tests
stationarity_test <- function(x) {
  
  x <- na.omit(x)
  
  c(
    ADF = adf.test(x)$p.value,
    PP = pp.test(x)$p.value,
    KPSS = kpss.test(x, null = "Level")$p.value
  )
}

# Tests at levels
level_results <- t(sapply(
  analysis_data[variables],
  stationarity_test
))

# Tests at first differences
diff_results <- t(sapply(
  analysis_data[variables],
  function(x) stationarity_test(diff(x))
))

# Display results
cat("\nUNIT ROOT TESTS AT LEVELS\n")
print(round(level_results, 4))

cat("\nUNIT ROOT TESTS AT FIRST DIFFERENCE\n")
print(round(diff_results, 4))
# ============================================
# PHASE 2C: ADF SPECIFICATION COMPARISON
# ============================================

library(urca)

variables <- c(
  "Unemployment", "Inflation",
  "GDPGrowth", "FDI_GDP",
  "PopulationGrowth", "lexr", "loil"
)

# Helper function
run_adf <- function(x, specification) {
  
  test <- ur.df(
    x,
    type = specification,
    lags = 2,
    selectlags = "BIC"
  )
  
  # tau statistic and 5% critical value
  statistic <- as.numeric(test@teststat[1, 1])
  critical <- as.numeric(test@cval[1, "5pct"])
  
  c(
    Statistic = statistic,
    Critical_5pct = critical,
    Reject_H0 = statistic < critical
  )
}

# ADF with intercept
adf_drift <- t(sapply(
  analysis_data[variables],
  run_adf,
  specification = "drift"
))

# ADF with intercept and trend
adf_trend <- t(sapply(
  analysis_data[variables],
  run_adf,
  specification = "trend"
))

cat("\nADF WITH INTERCEPT\n")
print(adf_drift)

cat("\nADF WITH INTERCEPT AND TREND\n")
print(adf_trend)
# ============================================
# PHASE 2D: ADF TEST AT FIRST DIFFERENCES
# ============================================

library(urca)

variables <- c(
  "Unemployment",
  "Inflation",
  "GDPGrowth",
  "FDI_GDP",
  "PopulationGrowth",
  "lexr",
  "loil"
)

# Function for ADF testing
adf_difference <- function(x) {
  
  dx <- diff(x)
  
  test <- ur.df(
    dx,
    type = "drift",
    lags = 2,
    selectlags = "BIC"
  )
  
  statistic <- as.numeric(test@teststat[1, 1])
  critical <- as.numeric(test@cval[1, "5pct"])
  
  c(
    Statistic = statistic,
    Critical_5pct = critical,
    Reject_H0 = statistic < critical
  )
}

# Run tests
adf_diff_results <- t(sapply(
  analysis_data[variables],
  adf_difference
))

# Display results
cat("\nADF FIRST DIFFERENCE RESULTS\n")
print(adf_diff_results)
# ============================================
# PHASE 2E: STRUCTURAL BREAK UNIT ROOT TEST
# ============================================

library(urca)

# Variables requiring further investigation
break_vars <- c(
  "Unemployment",
  "PopulationGrowth"
)

# Zivot-Andrews test at levels
for (v in break_vars) {
  
  cat("\n===========================\n")
  cat("ZIVOT-ANDREWS TEST:", v, "\n")
  cat("===========================\n")
  
  za_test <- ur.za(
    analysis_data[[v]],
    model = "both",
    lag = 1
  )
  
  print(summary(za_test))
  
  # Display structural break plot
  plot(za_test)
}

# Zivot-Andrews test at first differences
for (v in break_vars) {
  
  cat("\n===========================\n")
  cat("ZA FIRST DIFFERENCE:", v, "\n")
  cat("===========================\n")
  
  za_diff <- ur.za(
    diff(analysis_data[[v]]),
    model = "both",
    lag = 1
  )
  
  print(summary(za_diff))
}
za_pop_level <- ur.za(
  analysis_data$PopulationGrowth,
  model = "both",
  lag = 1
)

cat("Test statistic:\n")
print(za_pop_level@teststat)

cat("Critical values:\n")
print(za_pop_level@cval)

cat("Potential break position:\n")
print(za_pop_level@bpoint)

# ====================================
# FINAL VARIABLE SELECTION
# ====================================

model_data <- analysis_data[, c(
  "Year",
  "Unemployment",
  "Inflation",
  "GDPGrowth",
  "FDI_GDP",
  "lexr",
  "loil"
)]

# Check the dataset
str(model_data)
summary(model_data)

# Check missing values
colSums(is.na(model_data))

# Confirm observations
nrow(model_data)

# Save the modelling dataset
write.csv(
  model_data,
  "unemployment_model_data.csv",
  row.names = FALSE
)
# ====================================
# MULTICOLLINEARITY ANALYSIS
# ====================================

library(car)

# 1. Correlation matrix
predictors <- c(
  "Inflation",
  "GDPGrowth",
  "FDI_GDP",
  "lexr",
  "loil"
)

cor_matrix <- cor(model_data[predictors])

round(cor_matrix, 3)

# 2. Variance Inflation Factor (VIF)
vif_model <- lm(
  Unemployment ~ Inflation + GDPGrowth +
    FDI_GDP + lexr + loil,
  data = model_data
)

vif_results <- vif(vif_model)

round(vif_results, 3)
# ==========================================
# ARDL LAG SELECTION USING AIC
# ==========================================

library(ARDL)

# Define the model
ardl_formula <- Unemployment ~
  Inflation + GDPGrowth + FDI_GDP +
  lexr + loil

# Select optimal lags using AIC
aic_selection <- auto_ardl(
  formula = ardl_formula,
  data = model_data,
  max_order = 2,
  selection = "AIC",
  grid = TRUE,
  start = 3
)

# Display optimal lag structure
aic_selection$best_order

# Display AIC value
AIC(aic_selection$best_model)

# Display model summary
summary(aic_selection$best_model)
# Display the exact selected lag orders
aic_selection$best_order

# Display AIC score
AIC(aic_selection$best_model)
# ==========================================
# ARDL LAG SELECTION USING BIC
# ==========================================

library(ARDL)

# Select optimal lags using BIC
bic_selection <- auto_ardl(
  formula = ardl_formula,
  data = model_data,
  max_order = 2,
  selection = "BIC",
  grid = TRUE,
  start = 3
)

# Display optimal lag structure
bic_selection$best_order

# Display BIC value
BIC(bic_selection$best_model)

# Display model summary
summary(bic_selection$best_model)
# ==========================================
# COMPARE AIC AND BIC SELECTED ARDL MODELS
# ==========================================

# Extract selected models
aic_model <- aic_selection$best_model
bic_model <- bic_selection$best_model

# Confirm selected lag structures
aic_selection$best_order
bic_selection$best_order

# Compare both criteria
comparison <- data.frame(
  Model = c("AIC Selected", "BIC Selected"),
  AIC = c(AIC(aic_model), AIC(bic_model)),
  BIC = c(BIC(aic_model), BIC(bic_model)),
  Parameters = c(length(coef(aic_model)),
                 length(coef(bic_model))),
  Observations = c(nobs(aic_model),
                   nobs(bic_model))
)

print(round(comparison[-1], 3))
# ==========================================
# STEP 2A: SERIAL CORRELATION TEST
# ==========================================

library(lmtest)

# Extract the newly selected models
aic_model <- aic_selection$best_model
bic_model <- bic_selection$best_model

# AIC model
bgtest(aic_model, order = 2)

# BIC model
bgtest(bic_model, order = 2)
# ==========================================
# STEP 2B: HETEROSKEDASTICITY TEST
# ==========================================

library(lmtest)

# AIC-selected model
cat("AIC MODEL: BREUSCH-PAGAN TEST\n")
bptest(aic_model)

# BIC-selected model
cat("BIC MODEL: BREUSCH-PAGAN TEST\n")
bptest(bic_model)
# ==========================================
# STEP 2C: JARQUE-BERA NORMALITY TEST
# ==========================================

library(tseries)

# AIC model
cat("AIC MODEL: NORMALITY TEST\n")
jarque.bera.test(residuals(aic_model))

# BIC model
cat("BIC MODEL: NORMALITY TEST\n")
jarque.bera.test(residuals(bic_model))
# ==========================================
# STEP 2D: RAMSEY RESET TEST
# ==========================================

library(ARDL)
library(lmtest)

# Convert ARDL models to lm objects
aic_lm <- to_lm(aic_model, fix_names = TRUE)
bic_lm <- to_lm(bic_model, fix_names = TRUE)

# AIC model RESET
cat("\nAIC MODEL: RESET TEST\n")

resettest(
  aic_lm,
  power = 2:3,
  type = "fitted"
)

# BIC model RESET
cat("\nBIC MODEL: RESET TEST\n")

resettest(
  bic_lm,
  power = 2:3,
  type = "fitted"
)
# ========================================
# RESET ROBUSTNESS CHECK
# ========================================

library(lmtest)

# AIC model: squared fitted values only
resettest(
  aic_lm,
  power = 2,
  type = "fitted"
)

# BIC model: squared fitted values only
resettest(
  bic_lm,
  power = 2,
  type = "fitted"
)
# ==========================================
# RESIDUAL DIAGNOSTIC PLOTS
# ==========================================

par(mfrow = c(2, 2))

# AIC: Residuals against fitted values
plot(
  fitted(aic_model),
  residuals(aic_model),
  main = "AIC: Residuals vs Fitted",
  xlab = "Fitted values",
  ylab = "Residuals",
  pch = 19
)
abline(h = 0, col = "red", lty = 2)

# BIC: Residuals against fitted values
plot(
  fitted(bic_model),
  residuals(bic_model),
  main = "BIC: Residuals vs Fitted",
  xlab = "Fitted values",
  ylab = "Residuals",
  pch = 19
)
abline(h = 0, col = "red", lty = 2)

# AIC: Residuals over time
plot(
  model_data$Year[3:31],
  residuals(aic_model),
  type = "b",
  main = "AIC: Residuals over Time",
  xlab = "Year",
  ylab = "Residuals"
)
abline(h = 0, col = "red", lty = 2)

# BIC: Residuals over time
plot(
  model_data$Year[3:31],
  residuals(bic_model),
  type = "b",
  main = "BIC: Residuals over Time",
  xlab = "Year",
  ylab = "Residuals"
)
abline(h = 0, col = "red", lty = 2)

par(mfrow = c(1, 1))