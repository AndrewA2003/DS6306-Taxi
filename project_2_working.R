--- # PHASE 1 : Locate and import data -----

library(arrow)
library(dplyr)
library(purrr)
library(lubridate)

data_dir <- "2012_parquet_files"

parquet_files <- list.files(data_dir, pattern = "\\.parquet$", full.names = TRUE)
stopifnot(
  "No .parquet files found — check data_dir" = length(parquet_files) > 0
)

## ---- Define your time window - "Morning-Lunch Rush" (24-hour clock, HH:MM:SS) -----------------

start_hour <- "10:00:00"   # 10:00 AM
end_hour   <- "14:00:00"   # 02:00 PM

start_hour <- as.integer(substr(start_time, 1, 2))
end_hour   <- as.integer(substr(end_time, 1, 2))

## ---- Filter (lazy, pre-collect) + select each month ----------------------

taxi_subset <- purrr::map_dfr(parquet_files, function(f) {
  filtered <- open_dataset(f) |>
    filter(payment_type == 1) |>
    filter(hour(tpep_pickup_datetime) >= start_hour) |>
    filter(hour(tpep_pickup_datetime) < end_hour) |>
    select(
      tpep_pickup_datetime, tpep_dropoff_datetime,
      passenger_count, trip_distance, RatecodeID,
      PULocationID, DOLocationID,
      payment_type, fare_amount, extra, tolls_amount,
      tip_amount
    ) |>
    collect()
  
  cat(basename(f), "-", format(nrow(filtered), big.mark = ","), "rows\n")
  gc()
  filtered
})

cat("\nTotal filtered rows:", format(nrow(taxi_subset), big.mark = ","), "\n")

## ---- Derive tip_percentage -----------------------------------------------

taxi_subset <- taxi_subset |>
  mutate(tip_percentage = tip_amount / fare_amount)

## ---- Rows per month -------------------------------------------------------

taxi_subset <- taxi_subset |>
  mutate(pickup_month = format(tpep_pickup_datetime, "%Y-%m"))

cat("\n--- Rows per month ---\n")
print(table(taxi_subset$pickup_month))

## ---- Proportional random sample --------------------------------

set.seed(6306)
target_total <- 2000000   # <-- adjust as needed

if (nrow(taxi_subset) > target_total) {
  taxi_sample <- taxi_subset |>
    group_by(pickup_month) |>
    slice_sample(prop = target_total / nrow(taxi_subset)) |>
    ungroup()
} else {
  cat("\nFiltered dataset is already at or under target_total — no sampling applied.\n")
  taxi_sample <- taxi_subset
}

cat("\nFinal working subset:", format(nrow(taxi_sample), big.mark = ","), "rows\n")
print(table(taxi_sample$pickup_month))
str(taxi_sample)

write_parquet(taxi_sample, "taxi_2012_working_subset.parquet")
cat("\nSaved to taxi_2012_working_subset.parquet\n")

--- ## PHASE 2: Clean and prepare data --
  
  ## ---- 1. Data quality checks (BEFORE cleaning) ----------------------------

cat("Rows before cleaning:", format(nrow(taxi_sample), big.mark = ","), "\n")

cat("\n--- Missing values per column ---\n")
print(colSums(is.na(taxi_sample)))

cat("\n--- Negative/zero fare_amount ---\n")
print(sum(taxi_sample$fare_amount <= 0))

cat("\n--- Negative/zero trip_distance ---\n")
print(sum(taxi_sample$trip_distance <= 0))

cat("\n--- passenger_count == 0 ---\n")
print(sum(taxi_sample$passenger_count == 0))

cat("\n--- Dropoff before/equal to pickup (bad duration) ---\n")
print(sum(taxi_sample$tpep_dropoff_datetime <= taxi_sample$tpep_pickup_datetime))

cat("\n--- Negative tip_amount ---\n")
print(sum(taxi_sample$tip_amount < 0))

cat("\n--- Extreme trip_distance (> 100 miles) ---\n")
print(sum(taxi_sample$trip_distance > 100))

## ---- 2. Clean --------------------------------------------------------------

taxi_clean <- taxi_sample |>
  filter(
    fare_amount > 0,
    trip_distance > 0,
    passenger_count > 0,
    tip_amount >= 0,
    tpep_dropoff_datetime > tpep_pickup_datetime,
    trip_distance <= 100            # drop clearly bad GPS/data-entry outliers
  )

cat("\nRows after cleaning:", format(nrow(taxi_clean), big.mark = ","), "\n")
cat("Rows removed:", format(nrow(taxi_sample) - nrow(taxi_clean), big.mark = ","), "\n")

## ---- 3. Feature engineering -------------------------------------------------

taxi_clean <- taxi_clean |>
  mutate(
    tip_percentage     = tip_amount / fare_amount,
    trip_duration_min  = as.numeric(difftime(tpep_dropoff_datetime, tpep_pickup_datetime, units = "mins")),
    pickup_dow         = wday(tpep_pickup_datetime, label = TRUE),
    is_weekend         = pickup_dow %in% c("Sat", "Sun"),
    speed_mph          = trip_distance / (trip_duration_min / 60)
  )

## ---- 4. Sanity-check the engineered features --------------------------------

cat("\n--- trip_duration_min summary ---\n")
print(summary(taxi_clean$trip_duration_min))

cat("\n--- speed_mph summary ---\n")
print(summary(taxi_clean$speed_mph))

cat("\n--- Rows with implausible speed (> 80 mph) ---\n")
print(sum(taxi_clean$speed_mph > 80, na.rm = TRUE))

## ---- 5. Save cleaned dataset -------------------------------------------------

write_parquet(taxi_clean, "taxi_2012_cleaned.parquet")
cat("\nSaved to taxi_2012_cleaned.parquet\n")
  
  
#####################################################################
# DS 6306 Final Project — Predicting NYC Yellow Taxi Tips
# Script 04: EDA — Tipping Patterns (Phase 3)
#
# Input: taxi_clean from Script 03. If starting fresh:
# taxi_clean <- read_parquet("taxi_2012_cleaned.parquet")
#####################################################################
##


## --- Run tipping-focused EDA ---



library(dplyr)
library(ggplot2)
library(arrow)

## ---- 1. Overall tipping summary -------------------------------------------

cat("--- tip_amount summary ---\n")
print(summary(taxi_clean$tip_amount))

cat("\n--- tip_percentage summary ---\n")
print(summary(taxi_clean$tip_percentage))

ggplot(taxi_clean, aes(x = tip_percentage)) +
  geom_histogram(binwidth = 0.02, fill = "steelblue", color = "white") +
  coord_cartesian(xlim = c(0, 1)) +
  labs(title = "Distribution of Tip Percentage", x = "Tip % of Fare", y = "Count")

## ---- 2. Correlation among numeric variables --------------------------------

num_vars <- taxi_clean |>
  select(trip_distance, fare_amount, trip_duration_min, speed_mph,
         tip_amount, tip_percentage)

cat("\n--- Correlation matrix ---\n")
print(round(cor(num_vars, use = "complete.obs"), 2))

## ---- 3. Insight angle: passenger count (solo vs. group) ---------------------

cat("\n--- tip_percentage by passenger_count ---\n")
taxi_clean |>
  group_by(passenger_count) |>
  summarise(n = n(), mean_tip_pct = mean(tip_percentage), median_tip_pct = median(tip_percentage)) |>
  print()

ggplot(taxi_clean, aes(x = factor(passenger_count), y = tip_percentage)) +
  geom_boxplot(outlier.alpha = 0.1) +
  coord_cartesian(ylim = c(0, 0.5)) +
  labs(title = "Tip Percentage by Passenger Count", x = "Passenger Count", y = "Tip % of Fare")

# ANOVA: does tip_percentage differ across passenger_count groups?
anova_passenger <- aov(tip_percentage ~ factor(passenger_count), data = taxi_clean)
cat("\n--- ANOVA: tip_percentage ~ passenger_count ---\n")
print(summary(anova_passenger))

## ---- 4. Insight angle: weekday vs. weekend ----------------------------------

cat("\n--- tip_percentage by weekend/weekday ---\n")
taxi_clean |>
  group_by(is_weekend) |>
  summarise(n = n(), mean_tip_pct = mean(tip_percentage), median_tip_pct = median(tip_percentage)) |>
  print()

ggplot(taxi_clean, aes(x = is_weekend, y = tip_percentage)) +
  geom_boxplot(outlier.alpha = 0.1) +
  coord_cartesian(ylim = c(0, 0.5)) +
  labs(title = "Tip Percentage: Weekday vs. Weekend", x = "Weekend?", y = "Tip % of Fare")

# t-test: weekend vs weekday
t_test_weekend <- t.test(tip_percentage ~ is_weekend, data = taxi_clean)
cat("\n--- t-test: tip_percentage by weekend ---\n")
print(t_test_weekend)

## ---- 5. Insight angle: rate type (standard vs. flat-fare/airport) -----------

cat("\n--- tip_percentage by RatecodeID ---\n")
taxi_clean |>
  group_by(RatecodeID) |>
  summarise(n = n(), mean_tip_pct = mean(tip_percentage), median_tip_pct = median(tip_percentage)) |>
  print()

ggplot(taxi_clean, aes(x = factor(RatecodeID), y = tip_percentage)) +
  geom_boxplot(outlier.alpha = 0.1) +
  coord_cartesian(ylim = c(0, 0.5)) +
  labs(title = "Tip Percentage by Rate Code", x = "RatecodeID", y = "Tip % of Fare")

## ---- 6. Continuous relationships: distance, fare, duration vs. tipping ------

ggplot(taxi_clean, aes(x = trip_distance, y = tip_amount)) +
  geom_point(alpha = 0.05) +
  geom_smooth(method = "lm", color = "red") +
  coord_cartesian(xlim = c(0, 30)) +
  labs(title = "Trip Distance vs. Tip Amount", x = "Trip Distance (mi)", y = "Tip ($)")

ggplot(taxi_clean, aes(x = fare_amount, y = tip_amount)) +
  geom_point(alpha = 0.05) +
  geom_smooth(method = "lm", color = "red") +
  coord_cartesian(xlim = c(0, 100)) +
  labs(title = "Fare Amount vs. Tip Amount", x = "Fare ($)", y = "Tip ($)")

cor.test(taxi_clean$trip_distance, taxi_clean$tip_amount)
cor.test(taxi_clean$fare_amount, taxi_clean$tip_amount)
  
taxi_clean <- taxi_clean |>
  mutate(
    distance_bin = cut(
      trip_distance,
      breaks = c(0, 1, 2, 3, 5, 10, 20, Inf),
      labels = c("0-1mi", "1-2mi", "2-3mi", "3-5mi", "5-10mi", "10-20mi", "20mi+")
    )
  )

cat("--- tip_percentage by distance bin ---\n")
taxi_clean |>
  group_by(distance_bin) |>
  summarise(n = n(), mean_tip_pct = mean(tip_percentage), median_tip_pct = median(tip_percentage)) |>
  print()

ggplot(taxi_clean, aes(x = distance_bin, y = tip_percentage)) +
  geom_boxplot(outlier.alpha = 0.05) +
  coord_cartesian(ylim = c(0, 0.5)) +
  labs(title = "Tip Percentage by Trip Distance", x = "Trip Distance", y = "Tip % of Fare")

# Does tip_percentage trend downward as distance increases?
cor.test(taxi_clean$trip_distance, taxi_clean$tip_percentage, method = "spearman")



#####################################################################
# DS 6306 Final Project — Predicting NYC Yellow Taxi Tips
# Script 05: Three Core Insights (tests + plots)
#
# Input: taxi_clean from Script 03/04. If starting fresh:
# taxi_clean <- read_parquet("taxi_2012_cleaned.parquet")
#####################################################################

library(dplyr)
library(ggplot2)
library(arrow)



## --- NARROWING DOWN TO SELECTED INSIGHTS ---



#####################################################################
## INSIGHT 1: Weekday vs. Weekend Tipping
#####################################################################

cat("===== INSIGHT 1: Weekday vs. Weekend =====\n")

cat("\n--- Group summary ---\n")
taxi_clean |>
  group_by(is_weekend) |>
  summarise(n = n(), mean_tip_pct = mean(tip_percentage), median_tip_pct = median(tip_percentage)) |>
  print()

insight1_plot <- ggplot(taxi_clean, aes(x = is_weekend, y = tip_percentage)) +
  geom_boxplot(outlier.alpha = 0.1) +
  coord_cartesian(ylim = c(0, 0.5)) +
  labs(title = "Insight 1: Tip Percentage, Weekday vs. Weekend",
       x = "Weekend?", y = "Tip % of Fare")
print(insight1_plot)

cat("\n--- Welch two-sample t-test ---\n")
t_test_weekend <- t.test(tip_percentage ~ is_weekend, data = taxi_clean)
print(t_test_weekend)

# INSIGHT 1 — Weekday vs. Weekend: Weekday lunch tips average 21.8% vs. 19.9%
# on weekends (p < 2.2e-16). Likely reflects more business/commuter riders
# on weekdays vs. casual riders on weekends.



#####################################################################
## INSIGHT 2: Tipping by Rate Type (Standard / JFK / Newark /
##            Nassau-Westchester / Negotiated)
## Group ride (n=8) and code 99 (n=75) excluded — too small to
## support a reliable comparison.
#####################################################################

cat("\n\n===== INSIGHT 2: Tipping by Rate Type =====\n")

taxi_clean <- taxi_clean |>
  mutate(
    rate_group = case_when(
      RatecodeID == 1 ~ "Standard",
      RatecodeID == 2 ~ "JFK",
      RatecodeID == 3 ~ "Newark",
      RatecodeID == 4 ~ "Nassau/Westchester",
      RatecodeID == 5 ~ "Negotiated",
      TRUE ~ NA_character_   # drops group ride (n=8) and code 99 (n=75)
    )
  )

cat("\n--- Group summary ---\n")
taxi_clean |>
  filter(!is.na(rate_group)) |>
  group_by(rate_group) |>
  summarise(n = n(), mean_tip_pct = mean(tip_percentage), median_tip_pct = median(tip_percentage)) |>
  print()

insight2_plot <- ggplot(taxi_clean |> filter(!is.na(rate_group)),
                        aes(x = rate_group, y = tip_percentage)) +
  geom_boxplot(outlier.alpha = 0.1) +
  coord_cartesian(ylim = c(0, 0.5)) +
  labs(title = "Insight 2: Tip Percentage by Rate Type",
       x = "Rate Type", y = "Tip % of Fare")
print(insight2_plot)

cat("\n--- Kruskal-Wallis test ---\n")
kw_result <- kruskal.test(tip_percentage ~ rate_group,
                          data = taxi_clean |> filter(!is.na(rate_group)))
print(kw_result)

cat("\n--- Pairwise Wilcoxon (BH-corrected), post-hoc ---\n")
pairwise_result <- pairwise.wilcox.test(
  x = taxi_clean$tip_percentage[!is.na(taxi_clean$rate_group)],
  g = taxi_clean$rate_group[!is.na(taxi_clean$rate_group)],
  p.adjust.method = "BH"
)
print(pairwise_result)

# INSIGHT 2 — Rate Type: Standard metered trips tip highest (21.4%);
# negotiated fares tip lowest (15.0%). Tipping is anchored to the meter —
# without one (negotiated fares), the ~20% norm breaks down


#####################################################################
## INSIGHT 3: Short-Trip Minimum-Tip-Floor Effect
## Tip percentage drops sharply from 0-1mi to ~3-5mi, then plateaus
## rather than continuing to decline — consistent with riders
## tipping a flat/round dollar amount on cheap short trips.
#####################################################################

cat("\n\n===== INSIGHT 3: Trip Distance & the Minimum-Tip-Floor Effect =====\n")

taxi_clean <- taxi_clean |>
  mutate(
    distance_bin = cut(
      trip_distance,
      breaks = c(0, 1, 2, 3, 5, 10, 20, Inf),
      labels = c("0-1mi", "1-2mi", "2-3mi", "3-5mi", "5-10mi", "10-20mi", "20mi+")
    )
  )

cat("\n--- tip_percentage by distance bin ---\n")
taxi_clean |>
  group_by(distance_bin) |>
  summarise(n = n(), mean_tip_pct = mean(tip_percentage), median_tip_pct = median(tip_percentage)) |>
  print()

cat("\n--- tip_amount (dollars) by distance bin — supporting evidence ---\n")
taxi_clean |>
  group_by(distance_bin) |>
  summarise(n = n(), mean_tip_amt = mean(tip_amount), median_tip_amt = median(tip_amount)) |>
  print()

insight3_plot_pct <- ggplot(taxi_clean, aes(x = distance_bin, y = tip_percentage)) +
  geom_boxplot(outlier.alpha = 0.05) +
  coord_cartesian(ylim = c(0, 0.5)) +
  labs(title = "Insight 3: Tip Percentage by Trip Distance",
       x = "Trip Distance", y = "Tip % of Fare")
print(insight3_plot_pct)

insight3_plot_floor <- ggplot(taxi_clean |> filter(trip_distance <= 5), aes(x = tip_amount)) +
  geom_histogram(binwidth = 0.5, fill = "steelblue", color = "white") +
  coord_cartesian(xlim = c(0, 10)) +
  facet_wrap(~ distance_bin) +
  labs(title = "Insight 3 (supporting evidence): Tip Amount for Short Trips",
       x = "Tip ($)", y = "Count")
print(insight3_plot_floor)

cat("\n--- Spearman correlation: trip_distance vs. tip_percentage ---\n")
spearman_result <- cor.test(taxi_clean$trip_distance, taxi_clean$tip_percentage, method = "spearman")
print(spearman_result)

cat("\nNote: Spearman tests for a monotonic trend, but the binned table/boxplot\n")
cat("above show the relationship is NOT monotonic across the full range — it\n")
cat("drops sharply through ~3-5mi, then plateaus. Report the binned evidence\n")
cat("alongside the correlation rather than relying on the correlation alone.\n")

# INSIGHT 3 — Distance/Minimum-Tip Floor: Tip % starts high on short trips
# (25.1% under 1mi), drops sharply by 3-5mi (18.9%), then plateaus. Suggests
# short rides get a flat round-dollar tip, not a true percentage calculation.




library(dplyr)
library(car)     # for VIF
library(ggplot2)

#####################################################################
## PHASE 4.1 Select Predictors
#####################################################################

# Candidates, tied directly to the three insights plus EDA:
#   - trip_distance   : core driver of fare/tip size; Insight 3 showed a
#                       nonlinear relationship with tip PERCENTAGE, but
#                       tip dollar amount should still rise with distance
#   - fare_amount     : core driver of tip dollar amount
#   - is_weekend      : Insight 1 — weekday trips tip significantly more
#   - rate_group      : Insight 2 — negotiated/flat-fare trips tip less;
#                       captures something distance/fare alone can't
#   - passenger_count : weak in EDA (tiny effect size) but kept as a
#                       low-cost addition since it's theoretically relevant
#   - tolls_amount, extra : minor, included as low-cost additions
#
# trip_distance and fare_amount are likely correlated (fare is computed
# largely from distance) — check VIF after fitting, before trusting
# individual coefficients.

cat("--- Correlation: trip_distance vs fare_amount ---\n")
print(cor(taxi_clean$trip_distance, taxi_clean$fare_amount))

#####################################################################
## PHASE 4.2: Fit the Linear Regression Model
#####################################################################

# Train/test split (80/20) 

model_data <- taxi_clean |> filter(!is.na(rate_group))

set.seed(6306)
train_idx <- sample(seq_len(nrow(model_data)), size = 0.8 * nrow(model_data))
train_data <- model_data[train_idx, ]
test_data  <- model_data[-train_idx, ]

model1 <- lm(
  tip_amount ~ trip_distance + fare_amount + is_weekend + rate_group +
    passenger_count + tolls_amount + extra,
  data = train_data
)

cat("--- Model summary ---\n")
print(summary(model1))

#####################################################################
## PHASE 4.3: Check Model Assumptions
#####################################################################

## -- Multicollinearity --
cat("\n--- VIF ---\n")
print(vif(model1))
# Rule of thumb: VIF > 5 (some use 10) signals a problem worth
# addressing — e.g., dropping one of trip_distance/fare_amount, or
# combining them, if they come back high.

## -- Linearity & homoscedasticity (visual) --
par(mfrow = c(2, 2))
plot(model1)
par(mfrow = c(1, 1))
# Look at: Residuals vs Fitted (should show no pattern/curve — a curve
# means a nonlinear term is needed), Scale-Location (should be flat —
# a funnel shape means heteroscedasticity).

## -- Normality of residuals --
# NOTE: shapiro.test() caps out at 5000 observations and will error on
# a dataset this size. With n in the hundreds of thousands, formal
# normality tests are also overpowered anyway (trivial deviations
# become "significant"), so rely on the Q-Q plot above plus a
# histogram instead of a formal test.
ggplot(data.frame(resid = residuals(model1)), aes(x = resid)) +
  geom_histogram(bins = 100, fill = "steelblue", color = "white") +
  coord_cartesian(xlim = c(-10, 10)) +
  labs(title = "Residual Distribution", x = "Residual", y = "Count")

#####################################################################
## PHASE 4.4: Identify Outliers and Influential Points
#####################################################################

cooksd <- cooks.distance(model1)
influential_cutoff <- 4 / nrow(train_data)

cat("\n--- Influential points (Cook's D > 4/n) ---\n")
cat("Count:", sum(cooksd > influential_cutoff), "out of", nrow(train_data), "\n")

# Visual check
plot(model1, which = 4)   # Cook's distance
plot(model1, which = 5)   # Residuals vs Leverage

# Decision: with n in the hundreds of thousands, a handful of high-
# Cook's-D points individually can't distort the model much — but
# extreme tip_amount values (e.g., very large tips relative to fare)
# are worth checking for data-entry errors specifically, not just
# statistical leverage.
cat("\n--- Extreme tip_amount values (top 10) ---\n")
train_data |> arrange(desc(tip_amount)) |> select(tip_amount, fare_amount, trip_distance) |> head(10) |> print()

# If any look like obvious errors (e.g., tip >> total realistic fare),
# refit after excluding those specific rows and compare.

#####################################################################
## PHASE 4.5: Evaluate and Iterate
#####################################################################

predictions <- predict(model1, newdata = test_data)

rmse <- sqrt(mean((test_data$tip_amount - predictions)^2))
mae  <- mean(abs(test_data$tip_amount - predictions))

cat("\n--- Model performance on held-out test data ---\n")
cat("RMSE:", round(rmse, 3), " (target: <= 2)\n")
cat("MAE: ", round(mae, 3), " (target: <= 1.5)\n")

if (rmse <= 2 & mae <= 1.5) {
  cat("\nModel clears both thresholds.\n")
} else {
  cat("\nModel does NOT yet clear both thresholds — iterate (see notes below).\n")
}




