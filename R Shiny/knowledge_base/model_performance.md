# Model performance on held-out test data

On the held-out 20% test set (395,074 trips), the model reaches RMSE = 1.302 and MAE = 0.614 dollars.
In plain terms, a typical prediction lands within about 60 cents of the real tip.
R-squared is 0.619 on training data (adjusted 0.619) and 0.615 on test data, so the model explains about 62% of the variation in tip dollars and does not overfit (train and test R-squared are nearly equal).
The residual standard error is 1.287 dollars.

## Where the model misses: error by rate type
- Negotiated: RMSE 8.40, MAE 6.26,     429 test trips.
- Newark: RMSE 6.00, MAE 4.17,     777 test trips.
- JFK: RMSE 4.08, MAE 2.72,   6,849 test trips.
- Nassau/Westchester: RMSE 3.66, MAE 1.40,     625 test trips.
- Standard: RMSE 1.13, MAE 0.56, 386,394 test trips.
The model is very accurate for standard metered trips, which are about 98% of the data, and much less accurate for negotiated, Newark and JFK trips. Those have big, variable fares and tips, and few training examples.

## Where the model misses: error by trip distance
- 0-1mi: RMSE 0.66, MAE 0.30,  87,884 test trips.
- 1-2mi: RMSE 0.80, MAE 0.39, 135,196 test trips.
- 2-3mi: RMSE 1.12, MAE 0.55,  68,387 test trips.
- 3-5mi: RMSE 1.22, MAE 0.78,  48,855 test trips.
- 5-10mi: RMSE 1.78, MAE 1.21,  32,750 test trips.
- 10-20mi: RMSE 3.33, MAE 2.11,  20,506 test trips.
- 20mi+: RMSE 6.09, MAE 3.79,   1,496 test trips.
Error grows with distance because tip dollars grow with fare, and so does their spread (heteroscedasticity). Most midday trips are short, which keeps the overall error low.
