# Data import, cleaning and feature engineering

## Import
The 2012 Yellow Taxi parquet files were filtered lazily with arrow (open_dataset) to credit card trips with pickups from 10 AM to 2 PM before collecting into R. That filter returned 14,719,111 trips.
A proportional random sample by month (target 2,000,000, seed 6306) gave 1,999,994 trips.

## Data quality checks before cleaning
- Missing values (any column):      0 rows.
- fare_amount <= 0:      0 rows.
- trip_distance <= 0:  9,184 rows.
- passenger_count == 0: 15,073 rows.
- dropoff <= pickup:  3,557 rows.
- tip_amount < 0:      0 rows.
- trip_distance > 100 mi:      1 rows.

## Cleaning rules
Rows were kept only if fare_amount > 0, trip_distance > 0, passenger_count > 0, tip_amount >= 0, dropoff time after pickup time, and trip_distance <= 100 miles. Those rules remove impossible or data-entry-error trips.
After cleaning, 1,975,479 trips remain. 24,515 rows were removed.

## Engineered features
- tip_percentage = tip_amount / fare_amount: the tip as a share of the fare (not of the total).
- trip_duration_min: minutes from pickup to dropoff.
- pickup_dow and is_weekend: day of week, and a Saturday or Sunday flag.
- speed_mph: trip distance divided by duration in hours.
- rate_group: RatecodeID mapped to Standard (1), JFK (2), Newark (3), Nassau/Westchester (4) and Negotiated (5). Group ride (code 6) and code 99 were dropped as too small to analyze.
- distance_bin: trip distance cut into 0-1, 1-2, 2-3, 3-5, 5-10, 10-20 and 20+ miles.

## Correlations
Trip distance and fare amount are highly correlated (r = 0.92), because the meter computes the fare largely from distance. Tip amount correlates with fare (r = 0.78) and distance (r = 0.74). Tip percentage is nearly uncorrelated with fare (r = -0.08).
