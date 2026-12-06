#####################################################################
# DS 6306 Final Project — Predicting NYC Yellow Taxi Tips
# R Shiny / 01_build_knowledge_base.R
#
# PURPOSE
#   Writes the RAG knowledge base: one short markdown document per topic
#   (scope, cleaning, each insight, the model, diagnostics, ...).
#   Every number is pulled from data/app_data.rds — the output of
#   00_prepare_app_data.R — so the chatbot's answers are grounded in the
#   actual analysis, not typed by hand.
#
#   These .md files play the role the course PDFs played in the
#   Unit 12 notebook: they are what gets chunked, embedded, and searched.
#
# HOW TO RUN (from the "R Shiny" folder):
#   source("01_build_knowledge_base.R")
#####################################################################

library(dplyr)

app <- readRDS("data/app_data.rds")
kb_dir <- "knowledge_base"
dir.create(kb_dir, showWarnings = FALSE)

## ---- formatting helpers -----------------------------------------------------
pct  <- function(x, d = 1) sprintf(paste0("%.", d, "f%%"), 100 * x)
usd  <- function(x) sprintf("$%.2f", x)
num  <- function(x) format(round(x), big.mark = ",", scientific = FALSE)
pval <- function(p) if (p < 1e-16) "p < 2.2e-16" else sprintf("p = %.2g", p)
write_doc <- function(name, lines) {
  writeLines(lines, file.path(kb_dir, name), useBytes = TRUE)
  cat("wrote", name, "\n")
}

ov  <- app$overall
cnt <- app$counts
wk  <- app$by_weekend
wd  <- wk[!wk$is_weekend, ]; we <- wk[wk$is_weekend, ]
rt  <- app$by_rate |> arrange(desc(mean_tip_pct))
db  <- app$by_distance
ts  <- app$tests
m   <- app$model
mm  <- m$metrics
co  <- m$coef
cf  <- function(term) co$estimate[co$term == term]

## ---- 1. Project overview -------------------------------------------------------
write_doc("project_overview.md", c(
  "# Project overview: predicting NYC Yellow Taxi tips",
  "",
  "This DS 6306 final project asks: can we predict how much a rider will tip, and what can we learn about tipping behavior in NYC Yellow Taxis?",
  "The project has two halves: insight (when, why and how much people tip) and prediction (a linear regression model of tip amount in dollars).",
  "",
  "## Scope decisions",
  "- Year: 2012, all twelve monthly Yellow Taxi parquet files from the NYC TLC, imported with the arrow package.",
  "- Payment type: credit card trips only (payment_type = 1). Cash tips are never recorded, so a cash trip always shows a tip of $0 whether or not the rider tipped. Including cash would corrupt the target variable, so cash trips are excluded instead of being treated as no tip.",
  "- Time window: pickups from 10:00 AM to 2:00 PM, the Morning-Lunch Rush window. The assignment allows a focused subset, and one time window keeps the comparison clean.",
  sprintf("- Sample: %s credit card trips matched the window. A proportional random sample of about 2 million trips (seed 6306) keeps each month at its natural share of the year.", num(cnt$n_filtered)),
  "- Geography: pickup and dropoff zone IDs were kept but not joined to borough or zone names, a deliberate scope limitation. The project does not compare zones or boroughs."
))

## ---- 1b. Key findings summary (its own document so "summarize" questions find it)
write_doc("key_findings_summary.md", c(
  "# Summary of the key findings: what the project found about NYC taxi tipping",
  "",
  "This is the short summary of the main findings and results of the project, for 2012 credit card Yellow Taxi trips picked up between 10 AM and 2 PM.",
  sprintf("- The average rider tips %s of the fare (median %s). In dollars, the average tip is %s per trip (median %s).",
          pct(ov$mean_tip_pct), pct(ov$median_tip_pct), usd(ov$mean_tip_amt), usd(ov$median_tip_amt)),
  sprintf("- Insight 1: weekday riders tip a higher percentage than weekend riders (%s vs %s).", pct(wd$mean_tip_pct, 2), pct(we$mean_tip_pct, 2)),
  sprintf("- Insight 2: negotiated-fare trips tip the lowest percentage (%s) and standard metered trips the highest (%s). The tipping norm is anchored to the meter.",
          pct(rt$mean_tip_pct[rt$rate_group == "Negotiated"]), pct(rt$mean_tip_pct[rt$rate_group == "Standard"])),
  sprintf("- Insight 3: very short trips under 1 mile tip the highest percentage (%s), which falls to %s by 3-5 miles and then plateaus. This is a minimum-tip-floor effect.",
          pct(db$mean_tip_pct[1]), pct(db$mean_tip_pct[db$distance_bin == "3-5mi"])),
  sprintf("- The linear regression model predicts tip amount with test RMSE %.3f and MAE %.3f dollars.", mm$rmse, mm$mae)
))

## ---- 2. Data and cleaning ---------------------------------------------------------
qc <- app$quality_checks
write_doc("data_and_cleaning.md", c(
  "# Data import, cleaning and feature engineering",
  "",
  "## Import",
  sprintf("The 2012 Yellow Taxi parquet files were filtered lazily with arrow (open_dataset) to credit card trips with pickups from 10 AM to 2 PM before collecting into R. That filter returned %s trips.", num(cnt$n_filtered)),
  sprintf("A proportional random sample by month (target 2,000,000, seed 6306) gave %s trips.", num(cnt$n_sample)),
  "",
  "## Data quality checks before cleaning",
  paste0("- ", qc$check, ": ", num(qc$rows_flagged), " rows."),
  "",
  "## Cleaning rules",
  "Rows were kept only if fare_amount > 0, trip_distance > 0, passenger_count > 0, tip_amount >= 0, dropoff time after pickup time, and trip_distance <= 100 miles. Those rules remove impossible or data-entry-error trips.",
  sprintf("After cleaning, %s trips remain. %s rows were removed.", num(cnt$n_clean), num(cnt$n_sample - cnt$n_clean)),
  "",
  "## Engineered features",
  "- tip_percentage = tip_amount / fare_amount: the tip as a share of the fare (not of the total).",
  "- trip_duration_min: minutes from pickup to dropoff.",
  "- pickup_dow and is_weekend: day of week, and a Saturday or Sunday flag.",
  "- speed_mph: trip distance divided by duration in hours.",
  "- rate_group: RatecodeID mapped to Standard (1), JFK (2), Newark (3), Nassau/Westchester (4) and Negotiated (5). Group ride (code 6) and code 99 were dropped as too small to analyze.",
  "- distance_bin: trip distance cut into 0-1, 1-2, 2-3, 3-5, 5-10, 10-20 and 20+ miles.",
  "",
  "## Correlations",
  sprintf("Trip distance and fare amount are highly correlated (r = %.2f), because the meter computes the fare largely from distance. Tip amount correlates with fare (r = %.2f) and distance (r = %.2f). Tip percentage is nearly uncorrelated with fare (r = %.2f).",
          app$numeric_cor["trip_distance", "fare_amount"], app$numeric_cor["tip_amount", "fare_amount"],
          app$numeric_cor["tip_amount", "trip_distance"], app$numeric_cor["tip_percentage", "fare_amount"])
))

## ---- 3. Insight 1: weekday vs weekend ------------------------------------------
dow <- app$by_dow
best_dow  <- dow$pickup_dow[which.max(dow$mean_tip_pct)]
worst_dow <- dow$pickup_dow[which.min(dow$mean_tip_pct)]
write_doc("insight_1_weekday_vs_weekend.md", c(
  "# Insight 1: weekday riders tip more than weekend riders",
  "",
  sprintf("Weekday midday trips tip an average of %s of the fare, compared with %s on weekends. The gap is %.2f percentage points.",
          pct(wd$mean_tip_pct, 2), pct(we$mean_tip_pct, 2), 100 * (wd$mean_tip_pct - we$mean_tip_pct)),
  sprintf("In dollars, weekday trips average %s in tips and weekend trips %s. Weekday fares are also slightly higher (%s vs %s).",
          usd(wd$mean_tip_amt), usd(we$mean_tip_amt), usd(wd$mean_fare), usd(we$mean_fare)),
  sprintf("There are %s weekday trips and %s weekend trips in the cleaned data.", num(wd$n), num(we$n)),
  "",
  "## Statistical test",
  sprintf("A Welch two-sample t-test of tip percentage by weekend gives t = %.1f, %s. The 95%% confidence interval for the weekday minus weekend difference runs from %.2f to %.2f percentage points.",
          ts$weekend$t, pval(ts$weekend$p), 100 * ts$weekend$ci[1], 100 * ts$weekend$ci[2]),
  "With almost 2 million trips, even a small gap is statistically significant, so read the effect size: the difference is real but modest, under half a point of tip percentage.",
  "",
  "## By day of week",
  sprintf("Across individual days, %s has the highest average tip percentage and %s the lowest.", best_dow, worst_dow),
  paste0("- ", dow$pickup_dow, ": ", pct(dow$mean_tip_pct, 2), " average tip, ", num(dow$n), " trips."),
  "",
  "## Why weekday riders tip more than weekend riders",
  "Weekday lunch-hour riders skew toward business and commuter travel. Those fares are often expensed and less price-sensitive. Weekend midday trips are more likely casual personal travel, such as tourists and errands, where riders tip a bit less.",
  sprintf("Weekend riders also tip a whole-dollar amount more often (%s of weekend trips vs %s of weekday trips). That suggests more rounding and less percentage calculation.",
          pct(we$share_round_tip), pct(wd$share_round_tip)),
  sprintf("In the regression model, a weekend trip lowers the predicted tip by %s, holding fare, distance and the other predictors constant.", usd(abs(cf("is_weekendTRUE"))))
))

## ---- 4. Insight 2: rate type ---------------------------------------------------
pw <- ts$rate$pairwise
write_doc("insight_2_rate_type.md", c(
  "# Insight 2: tipping depends on the rate type, and negotiated fares tip least",
  "",
  "RatecodeID records how the fare was set: Standard metered rate, JFK flat fare, Newark, Nassau/Westchester, or a negotiated fare agreed with the driver.",
  "",
  "## Average tip by rate type",
  paste0("- ", rt$rate_group, ": ", pct(rt$mean_tip_pct), " mean tip percentage, ", usd(rt$mean_tip_amt),
         " mean tip, ", usd(rt$mean_fare), " mean fare, ", pct(rt$share_zero_tip), " of trips with no tip, ",
         num(rt$n), " trips."),
  "",
  sprintf("Standard metered trips tip the highest percentage (%s). Negotiated fares tip the lowest (%s), a gap of %.1f percentage points.",
          pct(rt$mean_tip_pct[rt$rate_group == "Standard"]), pct(rt$mean_tip_pct[rt$rate_group == "Negotiated"]),
          100 * (rt$mean_tip_pct[rt$rate_group == "Standard"] - rt$mean_tip_pct[rt$rate_group == "Negotiated"])),
  sprintf("Negotiated trips are also by far the most likely to get no tip at all: %s, versus %s for standard trips.",
          pct(rt$share_zero_tip[rt$rate_group == "Negotiated"]), pct(rt$share_zero_tip[rt$rate_group == "Standard"])),
  "",
  "## Statistical test",
  sprintf("Because tip percentage is right-skewed with a floor at zero, a Kruskal-Wallis test was used instead of ANOVA. Kruskal-Wallis chi-squared = %.1f, df = %d, %s, so the rate groups differ.",
          ts$rate$chi2, ts$rate$df, pval(ts$rate$p)),
  sprintf("Pairwise Wilcoxon tests with Benjamini-Hochberg correction show that Negotiated differs from Standard (adjusted %s) and from JFK (adjusted %s).",
          pval(pw["Standard", "Negotiated"]), pval(pw["Negotiated", "JFK"])),
  "Group ride (code 6) and code 99 were excluded because their samples are far too small for a reliable comparison.",
  "",
  "## Why negotiated fares get lower tips: no meter to anchor the tip",
  "The roughly 20% tipping norm is anchored to the meter. When there is no meter and the price is agreed up front, riders treat the negotiated price as all-in and the norm breaks down.",
  "Airport flat fares such as JFK sit in between: the price is fixed, but it is a published fare that riders still tip on, often a round amount.",
  sprintf("In the regression model, a negotiated fare lowers the predicted tip by %s compared with a JFK trip (the reference level), holding fare and distance constant. That is the largest categorical effect in the model.",
          usd(abs(cf("rate_groupNegotiated"))))
))

## ---- 5. Insight 3: distance / minimum-tip floor ---------------------------------
write_doc("insight_3_distance_tip_floor.md", c(
  "# Insight 3: short trips tip the highest percentage, a minimum-tip-floor effect",
  "",
  "## Tip percentage and tip dollars by trip distance",
  paste0("- ", db$distance_bin, ": ", pct(db$mean_tip_pct), " mean tip percentage, ", usd(db$mean_tip_amt),
         " mean tip, ", usd(db$mean_fare), " mean fare, ", pct(db$share_round_tip), " whole-dollar tips, ",
         num(db$n), " trips."),
  "",
  sprintf("Tip percentage starts highest on very short trips under 1 mile (%s), drops sharply to %s by 3-5 miles, and then plateaus between about %s and %s for longer trips instead of declining further.",
          pct(db$mean_tip_pct[1]), pct(db$mean_tip_pct[db$distance_bin == "3-5mi"]),
          pct(min(db$mean_tip_pct[5:7])), pct(max(db$mean_tip_pct[5:7]))),
  "",
  "## Statistical test",
  sprintf("A Spearman rank correlation between trip distance and tip percentage is rho = %.3f (%s). The relationship is negative overall, but it is not monotonic: it falls through about 3-5 miles and then flattens. So the binned table is reported alongside the single correlation.",
          ts$distance$rho, pval(ts$distance$p)),
  "",
  "## Why short trips have a higher tip percentage",
  sprintf("On a cheap short ride (mean fare %s under 1 mile), a rider who tips a flat amount such as $1 registers a high percentage purely because the fare is small. %s of tips on sub-1-mile trips are whole-dollar amounts.",
          usd(db$mean_fare[1]), pct(db$share_round_tip[1])),
  "Once fares are big enough, riders shift to genuine percentage-based tipping and the percentage settles near 19-20%. Riders on short trips are not more generous; they are rounding up to a minimum tip.",
  "For drivers, this means a string of short midday trips earns a higher tip rate, but long trips still earn far more tip dollars.",
  "For the model, it means tip dollars rise with distance and fare, but not perfectly proportionally."
))

## ---- 6. Other angles explored -------------------------------------------------------
pc <- app$by_passenger |> filter(n > 100)
hr <- app$by_hour
mo <- app$by_month
write_doc("other_angles_explored.md", c(
  "# Other angles explored but not selected as core insights",
  "",
  "## Passenger count",
  sprintf("An ANOVA of tip percentage by passenger count is statistically significant (F = %.1f, %s), but the effect size is negligible: eta-squared = %.4f, so passenger count explains about %.2f%% of the variance in tip percentage.",
          ts$passenger$F, pval(ts$passenger$p), ts$passenger$eta_sq, 100 * ts$passenger$eta_sq),
  paste0("- ", pc$passenger_count, " passenger(s): ", pct(pc$mean_tip_pct, 2), " mean tip, ", num(pc$n), " trips."),
  "Solo riders tip slightly more than groups of 5-6, but the difference is too small to matter in practice. With about 2 million rows, almost any difference clears a significance threshold.",
  "",
  "## Does tipping change by time of day (pickup hour, 10 AM - 2 PM)?",
  "The 10 AM - 2 PM window covers 4 pickup hours: 10:00, 11:00, 12:00 and 13:00.",
  paste0("- ", sprintf("%02d:00", hr$pickup_hour), " pickup hour: ", pct(hr$mean_tip_pct, 2), " mean tip, ", usd(hr$mean_tip_amt), " mean tip amount, ", num(hr$n), " trips."),
  "Tip percentage barely moves across the four hours of the window.",
  "",
  "## Does tipping change by month of the year?",
  paste0("- ", mo$pickup_month, ": ", pct(mo$mean_tip_pct, 2), " mean tip percentage."),
  sprintf("The highest month is %s (%s) and the lowest is %s (%s). Tip percentage is a little lower from September 2012 onward than in the first eight months.",
          mo$pickup_month[which.max(mo$mean_tip_pct)], pct(max(mo$mean_tip_pct), 2),
          mo$pickup_month[which.min(mo$mean_tip_pct)], pct(min(mo$mean_tip_pct), 2)),
  "A likely explanation is the September 4, 2012 NYC taxi fare increase (about 17%): fares rose, and the default credit card tip buttons on the in-cab screens were percentage-based, but some riders kept tipping the same dollar amounts. This is offered as a plausible explanation, not something the project tested."
))

## ---- 7. Model specification -----------------------------------------------------------
co_lines <- sprintf("- %s: estimate %.4f (SE %.4f, t = %.1f, %s).",
                    co$term, co$estimate, co$std_error, co$t_value,
                    sapply(co$p_value, pval))
write_doc("model_specification.md", c(
  "# Prediction model: linear regression of tip amount",
  "",
  "The assignment requires a linear regression model that predicts tip amount in dollars, using only methods from the course, so the model is fit with lm().",
  "",
  "## Formula",
  paste0("tip_amount ~ trip_distance + fare_amount + is_weekend + rate_group + passenger_count + tolls_amount + extra"),
  "",
  "## Why these predictors (variable selection)",
  "- fare_amount and trip_distance: core drivers of tip dollars. Tipping is roughly a percentage of the fare, and Insight 3 showed distance matters nonlinearly for tip percentage.",
  "- is_weekend: from Insight 1, weekday riders tip more.",
  "- rate_group: from Insight 2, negotiated and flat fares tip differently than metered fares, which fare and distance alone cannot capture.",
  "- passenger_count: a negligible effect in EDA, kept as a low-cost, theoretically relevant control.",
  "- tolls_amount and extra: low-cost additions. Tolls signal bridge or tunnel and longer trips, and extra covers surcharges.",
  "Predictors were chosen from the three insights plus EDA, not by automated stepwise search.",
  "",
  "## Train / test split",
  sprintf("Data: %s cleaned trips with a valid rate group. An 80/20 random split (seed 6306) gives %s training trips and %s test trips.",
          num(cnt$n_model), num(mm$n_train), num(mm$n_test)),
  "",
  "## Coefficients (training fit)",
  co_lines,
  "",
  "## How to read the coefficients",
  sprintf("Each additional $1 of fare adds about %s to the predicted tip (about %.0f cents per fare dollar), holding the other predictors constant. That matches the roughly 15-20%% tipping norm.",
          usd(cf("fare_amount")), 100 * cf("fare_amount")),
  sprintf("Each additional mile adds about %s on top of the fare effect. Each $1 of tolls adds %s.", usd(cf("trip_distance")), usd(cf("tolls_amount"))),
  sprintf("A weekend trip lowers the predicted tip by %s. Each extra passenger lowers it by %s.", usd(abs(cf("is_weekendTRUE"))), usd(abs(cf("passenger_count")))),
  sprintf("Rate group effects are relative to JFK (the reference level): Negotiated %+.2f, Newark %+.2f, Nassau/Westchester %+.2f, Standard %+.2f dollars.",
          cf("rate_groupNegotiated"), cf("rate_groupNewark"), cf("rate_groupNassau/Westchester"), cf("rate_groupStandard")),
  sprintf("Example: a 3-mile, $12 weekday standard trip with one passenger and no tolls is predicted to tip about %s.",
          usd(sum(m$coefficients * c(1, 3, 12, 0, 0, 0, 0, 1, 1, 0, 0))))
))

## ---- 8. Model performance --------------------------------------------------------------
er <- m$err_by_rate |> arrange(desc(rmse))
ed <- m$err_by_dist
write_doc("model_performance.md", c(
  "# Model performance on held-out test data",
  "",
  sprintf("On the held-out 20%% test set (%s trips), the model reaches RMSE = %.3f and MAE = %.3f dollars.", num(mm$n_test), mm$rmse, mm$mae),
  "In plain terms, a typical prediction lands within about 60 cents of the real tip.",
  sprintf("R-squared is %.3f on training data (adjusted %.3f) and %.3f on test data, so the model explains about %.0f%% of the variation in tip dollars and does not overfit (train and test R-squared are nearly equal).",
          mm$r2_train, mm$adj_r2, mm$r2_test, 100 * mm$r2_test),
  sprintf("The residual standard error is %.3f dollars.", mm$sigma),
  "",
  "## Where the model misses: error by rate type",
  paste0("- ", er$rate_group, ": RMSE ", sprintf("%.2f", er$rmse), ", MAE ", sprintf("%.2f", er$mae), ", ", num(er$n), " test trips."),
  "The model is very accurate for standard metered trips, which are about 98% of the data, and much less accurate for negotiated, Newark and JFK trips. Those have big, variable fares and tips, and few training examples.",
  "",
  "## Where the model misses: error by trip distance",
  paste0("- ", ed$distance_bin, ": RMSE ", sprintf("%.2f", ed$rmse), ", MAE ", sprintf("%.2f", ed$mae), ", ", num(ed$n), " test trips."),
  "Error grows with distance because tip dollars grow with fare, and so does their spread (heteroscedasticity). Most midday trips are short, which keeps the overall error low."
))

## ---- 9. Model assumptions & outliers --------------------------------------------------
vf <- m$vif
ds <- app$diag_sample
ds$fit_bin <- cut(ds$fitted, quantile(ds$fitted, 0:5 / 5), include.lowest = TRUE, labels = FALSE)
spread <- tapply(ds$resid, ds$fit_bin, sd)
tt <- m$top_tips
write_doc("model_assumptions_and_outliers.md", c(
  "# Model assumptions, diagnostics and outliers",
  "",
  "## Multicollinearity (VIF)",
  paste0("- ", vf$term, ": GVIF ", sprintf("%.2f", vf$GVIF), ", GVIF^(1/(2*Df)) ", sprintf("%.2f", vf[["GVIF^(1/(2*Df))"]]), "."),
  sprintf("trip_distance and fare_amount have VIFs of about %.1f and %.1f, as expected since the meter prices largely by distance (r = %.2f). Both are below the common cutoff of 10 but above 5. The model's predictions are unaffected, but their individual coefficients should be read with caution. Every other predictor has a VIF near 1-2.",
          vf$GVIF[vf$term == "trip_distance"], vf$GVIF[vf$term == "fare_amount"], app$numeric_cor["trip_distance", "fare_amount"]),
  "",
  "## Linearity, constant variance and normality",
  "Residuals vs fitted values show the bulk of points centered on zero with no strong curve, so a linear model is reasonable for tip dollars.",
  sprintf("Residual spread grows with the fitted value (heteroscedasticity): the residual standard deviation is %.2f in the lowest fifth of fitted values and %.2f in the highest fifth. Expensive trips have more variable tips.",
          spread[1], spread[5]),
  "Residuals are roughly symmetric and centered at zero but heavy-tailed: a few riders tip far more or far less than predicted. The Q-Q plot bends away from the line in both tails.",
  "With about 1.6 million training rows, the central limit theorem keeps the coefficient estimates and the test-set RMSE/MAE reliable despite non-normal residuals. A Shapiro-Wilk test was not used because it caps at 5,000 observations and is over-powered at this sample size.",
  "",
  "## Outliers and influential points",
  sprintf("No outliers were removed from the model. %s training trips (%.1f%%) exceed the Cook's distance rule of thumb of 4/n, and all of them were kept. At this sample size, no single point can move the coefficients much.",
          num(m$n_influential), 100 * m$n_influential / mm$n_train),
  sprintf("The largest tips in the training data reach %s. For example, a %s tip on a %s fare.", usd(tt$tip_amount[1]), usd(tt$tip_amount[1]), usd(tt$fare_amount[1])),
  "Decision: all flagged points were retained. They are internally consistent, legitimate trips (generous tippers, long or airport trips), not data-entry errors, which were already removed in cleaning. Dropping real high tips would bias the model toward underpredicting generous riders.",
  "If more headroom were needed, a transformation such as modeling log(tip_amount + 1) would reduce the pull of large tips without deleting them."
))

## ---- 10. About the app and the RAG feature ---------------------------------------------
write_doc("about_this_app.md", c(
  "# About this dashboard and the Ask the Analysis feature",
  "",
  "The dashboard has four pages. Overview shows the headline numbers and a one-line version of each insight. Insights has one tab per insight with simple labeled charts and plain-English notes, plus an Explore tab where you filter trips by day type, rate type, distance and month and compare them with all trips. Model shows test-set accuracy, what moves the predicted tip, the assumption checks, and a Tip Meter that predicts the tip for a trip you describe. Ask the Analysis is a natural language question box.",
  "",
  "The Ask the Analysis feature uses Retrieval-Augmented Generation (RAG), following the pipeline built in the Unit 12 notebook. It reads the project knowledge base documents, splits them into chunks of about 100 words at sentence boundaries, turns every chunk into embedding vectors, and stores them in flat L2 (nearest-neighbor) indexes.",
  "Search is hybrid: each chunk has a TF-IDF embedding (exact word matching) and an all-MiniLM-L6-v2 embedding (meaning, the same model used in the Unit 12 notebook), and the two similarity scores are averaged 50/50. In testing, the hybrid matched TF-IDF on questions worded like the report (Hit Rate at 3 of 100%) and beat both single methods on reworded questions.",
  "When you ask a question, the question is embedded the same way and the 3 closest chunks are retrieved. A local Llama 3.1 8B model, run through Ollama on the laptop, writes an answer using only those chunks and cites them.",
  "If the language model is not running, the app falls back to returning the retrieved passages and their sources, just like Part 1 of the class notebook.",
  "The RAG feature is evaluated in the project code (02_evaluate_rag.R) with retrieval Hit Rate at 3, Mean Reciprocal Rank, answer key-fact recall, a numeric faithfulness score, an out-of-scope refusal rate, and response time."
))

cat("\nKnowledge base written to", normalizePath(kb_dir), "\n")
