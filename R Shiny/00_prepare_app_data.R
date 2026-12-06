#####################################################################
# DS 6306 Final Project — Predicting NYC Yellow Taxi Tips
# R Shiny / 00_prepare_app_data.R
#
# PURPOSE
#   Re-runs the analysis pipeline from R Code/TaxiTipping_2012.Rmd
#   (same filters, same seed, same sampling, same cleaning, same model)
#   ONE time, and saves only the small objects the Shiny app needs:
#     data/app_data.rds   -> summary tables, test results, model results,
#                            and a small random sample for interactive plots
#
#   The Shiny app never touches the 2 GB of parquet files directly, so it
#   loads in a couple of seconds.
#
# HOW TO RUN (from the "R Shiny" folder):
#   setwd(".../Project 2/R Shiny")
#   source("00_prepare_app_data.R")        # ~5-10 minutes
#   source("01_build_knowledge_base.R")    # writes the RAG documents
#####################################################################

# The parquet timestamps are naive NYC wall-clock times. Pin the session to
# UTC so R does not shift them into the laptop's local timezone when it
# computes hour / weekday (Arrow's hour() filter already uses UTC).
Sys.setenv(TZ = "UTC")

library(arrow)
library(dplyr)
library(purrr)
library(lubridate)
library(car)

data_dir <- file.path("..", "2012_parquet_files")
out_dir  <- "data"
dir.create(out_dir, showWarnings = FALSE)

parquet_files <- list.files(data_dir, pattern = "\\.parquet$", full.names = TRUE)
stopifnot("No .parquet files found — check data_dir" = length(parquet_files) > 0)

## ---- Phase 1: Import (identical to the Rmd) ------------------------------
start_hour <- 10L   # 10:00 AM
end_hour   <- 14L   # 2:00 PM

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

n_filtered <- nrow(taxi_subset)

taxi_subset <- taxi_subset |>
  mutate(
    tip_percentage = tip_amount / fare_amount,
    pickup_month   = format(tpep_pickup_datetime, "%Y-%m")
  )

## Proportional random sample (same seed + target as the Rmd)
set.seed(6306)
target_total <- 2000000
if (nrow(taxi_subset) > target_total) {
  taxi_sample <- taxi_subset |>
    group_by(pickup_month) |>
    slice_sample(prop = target_total / nrow(taxi_subset)) |>
    ungroup()
} else {
  taxi_sample <- taxi_subset
}
rm(taxi_subset); gc()
n_sample <- nrow(taxi_sample)

## ---- Phase 2: Clean + feature engineering (identical to the Rmd) ---------
quality_checks <- tibble::tibble(
  check = c("Missing values (any column)", "fare_amount <= 0", "trip_distance <= 0",
            "passenger_count == 0", "dropoff <= pickup", "tip_amount < 0",
            "trip_distance > 100 mi"),
  rows_flagged = c(
    sum(!complete.cases(taxi_sample)),
    sum(taxi_sample$fare_amount <= 0),
    sum(taxi_sample$trip_distance <= 0),
    sum(taxi_sample$passenger_count == 0),
    sum(taxi_sample$tpep_dropoff_datetime <= taxi_sample$tpep_pickup_datetime),
    sum(taxi_sample$tip_amount < 0),
    sum(taxi_sample$trip_distance > 100)
  )
)

taxi_clean <- taxi_sample |>
  filter(
    fare_amount > 0,
    trip_distance > 0,
    passenger_count > 0,
    tip_amount >= 0,
    tpep_dropoff_datetime > tpep_pickup_datetime,
    trip_distance <= 100
  )
rm(taxi_sample); gc()
n_clean <- nrow(taxi_clean)

dist_levels <- c("0-1mi", "1-2mi", "2-3mi", "3-5mi", "5-10mi", "10-20mi", "20mi+")

taxi_clean <- taxi_clean |>
  mutate(
    tip_percentage    = tip_amount / fare_amount,
    trip_duration_min = as.numeric(difftime(tpep_dropoff_datetime, tpep_pickup_datetime, units = "mins")),
    pickup_dow        = wday(tpep_pickup_datetime, label = TRUE),
    pickup_hour       = hour(tpep_pickup_datetime),
    is_weekend        = pickup_dow %in% c("Sat", "Sun"),
    speed_mph         = trip_distance / (trip_duration_min / 60),
    rate_group        = case_when(
      RatecodeID == 1 ~ "Standard",
      RatecodeID == 2 ~ "JFK",
      RatecodeID == 3 ~ "Newark",
      RatecodeID == 4 ~ "Nassau/Westchester",
      RatecodeID == 5 ~ "Negotiated",
      TRUE ~ NA_character_
    ),
    distance_bin = cut(trip_distance, breaks = c(0, 1, 2, 3, 5, 10, 20, Inf),
                       labels = dist_levels),
    # Supporting variable for Insight 3: is the tip a whole-dollar amount?
    round_dollar_tip  = tip_amount > 0 & abs(tip_amount - round(tip_amount)) < 1e-9,
    zero_tip          = tip_amount == 0
  )

## ---- Phase 3: Summary tables + tests -------------------------------------
summ <- function(df) {
  df |> summarise(
    n               = n(),
    mean_tip_pct    = mean(tip_percentage),
    median_tip_pct  = median(tip_percentage),
    mean_tip_amt    = mean(tip_amount),
    median_tip_amt  = median(tip_amount),
    mean_fare       = mean(fare_amount),
    share_round_tip = mean(round_dollar_tip),
    share_zero_tip  = mean(zero_tip),
    .groups = "drop"
  )
}

overall      <- summ(taxi_clean)
by_weekend   <- taxi_clean |> group_by(is_weekend) |> summ()
by_dow       <- taxi_clean |> group_by(pickup_dow) |> summ()
by_hour      <- taxi_clean |> group_by(pickup_hour) |> summ()
by_dow_hour  <- taxi_clean |> group_by(pickup_dow, pickup_hour) |> summ()
by_month     <- taxi_clean |> group_by(pickup_month) |> summ()
by_rate      <- taxi_clean |> filter(!is.na(rate_group)) |> group_by(rate_group) |> summ()
by_distance  <- taxi_clean |> group_by(distance_bin) |> summ()
by_passenger <- taxi_clean |> group_by(passenger_count) |> summ()
by_dist_week <- taxi_clean |> group_by(distance_bin, is_weekend) |> summ()
rate_codes   <- taxi_clean |> count(RatecodeID)

numeric_cor <- taxi_clean |>
  select(trip_distance, fare_amount, trip_duration_min, speed_mph,
         tip_amount, tip_percentage) |>
  filter(is.finite(speed_mph)) |>
  cor(use = "complete.obs")

# Insight 1 — Welch t-test
tt <- t.test(tip_percentage ~ is_weekend, data = taxi_clean)
# Insight 2 — Kruskal-Wallis + pairwise Wilcoxon (BH)
rate_df <- taxi_clean |> filter(!is.na(rate_group))
kw <- kruskal.test(tip_percentage ~ rate_group, data = rate_df)
pw <- pairwise.wilcox.test(rate_df$tip_percentage, rate_df$rate_group, p.adjust.method = "BH")
# Insight 3 — Spearman
sp <- suppressWarnings(cor.test(taxi_clean$trip_distance, taxi_clean$tip_percentage,
                                method = "spearman", exact = FALSE))
# Explored but not selected — passenger count ANOVA + eta-squared
av      <- summary(aov(tip_percentage ~ factor(passenger_count), data = taxi_clean))[[1]]
eta_sq  <- av[1, "Sum Sq"] / sum(av[, "Sum Sq"])

tests <- list(
  weekend = list(t = unname(tt$statistic), df = unname(tt$parameter), p = tt$p.value,
                 ci = tt$conf.int, means = tt$estimate),
  rate    = list(chi2 = unname(kw$statistic), df = unname(kw$parameter), p = kw$p.value,
                 pairwise = pw$p.value),
  distance = list(rho = unname(sp$estimate), p = sp$p.value),
  passenger = list(F = av[1, "F value"], p = av[1, "Pr(>F)"], eta_sq = eta_sq)
)

## ---- Phase 4: Model (identical to the Rmd) --------------------------------
model_data <- taxi_clean |> filter(!is.na(rate_group))

set.seed(6306)
train_idx  <- sample(seq_len(nrow(model_data)), size = 0.8 * nrow(model_data))
train_data <- model_data[train_idx, ]
test_data  <- model_data[-train_idx, ]

model1 <- lm(
  tip_amount ~ trip_distance + fare_amount + is_weekend + rate_group +
    passenger_count + tolls_amount + extra,
  data = train_data
)

ms        <- summary(model1)
coef_tbl  <- as.data.frame(ms$coefficients)
coef_tbl$term <- rownames(coef_tbl)
names(coef_tbl) <- c("estimate", "std_error", "t_value", "p_value", "term")
vif_tbl   <- as.data.frame(vif(model1))
vif_tbl$term <- rownames(vif_tbl)

pred_test <- predict(model1, newdata = test_data)
resid_test <- test_data$tip_amount - pred_test
metrics <- list(
  rmse     = sqrt(mean(resid_test^2)),
  mae      = mean(abs(resid_test)),
  r2_train = ms$r.squared,
  adj_r2   = ms$adj.r.squared,
  r2_test  = 1 - sum(resid_test^2) / sum((test_data$tip_amount - mean(test_data$tip_amount))^2),
  sigma    = ms$sigma,
  n_train  = nrow(train_data),
  n_test   = nrow(test_data)
)

# Error by subgroup on the test set — where does the model miss?
err_by_rate <- test_data |> mutate(resid = resid_test) |>
  group_by(rate_group) |>
  summarise(n = n(), rmse = sqrt(mean(resid^2)), mae = mean(abs(resid)), .groups = "drop")
err_by_dist <- test_data |> mutate(resid = resid_test) |>
  group_by(distance_bin) |>
  summarise(n = n(), rmse = sqrt(mean(resid^2)), mae = mean(abs(resid)), .groups = "drop")

# Influence (Cook's distance) — count only; individual points were reviewed in the Rmd
cooksd     <- cooks.distance(model1)
n_infl     <- sum(cooksd > 4 / nrow(train_data), na.rm = TRUE)
top_tips   <- train_data |> arrange(desc(tip_amount)) |>
  select(tip_amount, fare_amount, trip_distance, rate_group) |> head(10)
rm(cooksd); gc()

# Diagnostic sample (20k test rows) for residual plots in the app
set.seed(6306)
diag_idx <- sample(seq_len(nrow(test_data)), 20000)
diag_sample <- tibble::tibble(
  fitted = pred_test[diag_idx],
  actual = test_data$tip_amount[diag_idx],
  resid  = resid_test[diag_idx],
  rate_group = test_data$rate_group[diag_idx],
  distance_bin = test_data$distance_bin[diag_idx]
)

# Interactive-explorer sample (100k clean rows, small columns only)
set.seed(6306)
explore_sample <- taxi_clean |>
  slice_sample(n = 100000) |>
  transmute(
    tip_amount, tip_percentage, fare_amount, trip_distance, trip_duration_min,
    passenger_count, pickup_dow, pickup_hour, pickup_month, is_weekend,
    rate_group, distance_bin, round_dollar_tip
  )

## ---- Save ------------------------------------------------------------------
app_data <- list(
  built_at   = Sys.time(),
  counts     = list(n_filtered = n_filtered, n_sample = n_sample, n_clean = n_clean,
                    n_model = nrow(model_data)),
  quality_checks = quality_checks,
  overall = overall, by_weekend = by_weekend, by_dow = by_dow, by_hour = by_hour,
  by_dow_hour = by_dow_hour, by_month = by_month, by_rate = by_rate,
  by_distance = by_distance, by_passenger = by_passenger, by_dist_week = by_dist_week,
  rate_codes = rate_codes, numeric_cor = numeric_cor,
  tests = tests,
  model = list(formula = deparse(formula(model1)), coef = coef_tbl, vif = vif_tbl,
               metrics = metrics, err_by_rate = err_by_rate, err_by_dist = err_by_dist,
               n_influential = n_infl, top_tips = top_tips,
               coefficients = coef(model1)),
  diag_sample = diag_sample,
  explore_sample = explore_sample
)

saveRDS(app_data, file.path(out_dir, "app_data.rds"))
cat("\nSaved", file.path(out_dir, "app_data.rds"), "\n")
cat("RMSE:", round(metrics$rmse, 3), " MAE:", round(metrics$mae, 3), "\n")
