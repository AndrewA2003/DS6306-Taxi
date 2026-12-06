# Prediction model: linear regression of tip amount

The assignment requires a linear regression model that predicts tip amount in dollars, using only methods from the course, so the model is fit with lm().

## Formula
tip_amount ~ trip_distance + fare_amount + is_weekend + rate_group + passenger_count + tolls_amount + extra

## Why these predictors (variable selection)
- fare_amount and trip_distance: core drivers of tip dollars. Tipping is roughly a percentage of the fare, and Insight 3 showed distance matters nonlinearly for tip percentage.
- is_weekend: from Insight 1, weekday riders tip more.
- rate_group: from Insight 2, negotiated and flat fares tip differently than metered fares, which fare and distance alone cannot capture.
- passenger_count: a negligible effect in EDA, kept as a low-cost, theoretically relevant control.
- tolls_amount and extra: low-cost additions. Tolls signal bridge or tunnel and longer trips, and extra covers surcharges.
Predictors were chosen from the three insights plus EDA, not by automated stepwise search.

## Train / test split
Data: 1,975,366 cleaned trips with a valid rate group. An 80/20 random split (seed 6306) gives 1,580,292 training trips and 395,074 test trips.

## Coefficients (training fit)
- (Intercept): estimate 0.2764 (SE 0.0106, t = 26.1, p < 2.2e-16).
- trip_distance: estimate 0.0530 (SE 0.0009, t = 61.1, p < 2.2e-16).
- fare_amount: estimate 0.1496 (SE 0.0003, t = 453.9, p < 2.2e-16).
- is_weekendTRUE: estimate -0.0813 (SE 0.0023, t = -34.8, p < 2.2e-16).
- rate_groupNassau/Westchester: estimate -0.0213 (SE 0.0276, t = -0.8, p = 0.44).
- rate_groupNegotiated: estimate -1.8642 (SE 0.0333, t = -56.0, p < 2.2e-16).
- rate_groupNewark: estimate 0.2130 (SE 0.0252, t = 8.4, p < 2.2e-16).
- rate_groupStandard: estimate 0.0958 (SE 0.0097, t = 9.9, p < 2.2e-16).
- passenger_count: estimate -0.0148 (SE 0.0008, t = -19.2, p < 2.2e-16).
- tolls_amount: estimate 0.1667 (SE 0.0012, t = 144.9, p < 2.2e-16).
- extra: estimate 0.2934 (SE 0.0860, t = 3.4, p = 0.00064).

## How to read the coefficients
Each additional $1 of fare adds about $0.15 to the predicted tip (about 15 cents per fare dollar), holding the other predictors constant. That matches the roughly 15-20% tipping norm.
Each additional mile adds about $0.05 on top of the fare effect. Each $1 of tolls adds $0.17.
A weekend trip lowers the predicted tip by $0.08. Each extra passenger lowers it by $0.01.
Rate group effects are relative to JFK (the reference level): Negotiated -1.86, Newark +0.21, Nassau/Westchester -0.02, Standard +0.10 dollars.
Example: a 3-mile, $12 weekday standard trip with one passenger and no tolls is predicted to tip about $2.31.
