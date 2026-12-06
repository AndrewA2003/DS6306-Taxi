# Model assumptions, diagnostics and outliers

## Multicollinearity (VIF)
- trip_distance: GVIF 8.45, GVIF^(1/(2*Df)) 2.91.
- fare_amount: GVIF 8.34, GVIF^(1/(2*Df)) 2.89.
- is_weekend: GVIF 1.02, GVIF^(1/(2*Df)) 1.01.
- rate_group: GVIF 2.08, GVIF^(1/(2*Df)) 1.10.
- passenger_count: GVIF 1.00, GVIF^(1/(2*Df)) 1.00.
- tolls_amount: GVIF 1.99, GVIF^(1/(2*Df)) 1.41.
- extra: GVIF 1.00, GVIF^(1/(2*Df)) 1.00.
trip_distance and fare_amount have VIFs of about 8.4 and 8.3, as expected since the meter prices largely by distance (r = 0.92). Both are below the common cutoff of 10 but above 5. The model's predictions are unaffected, but their individual coefficients should be read with caution. Every other predictor has a VIF near 1-2.

## Linearity, constant variance and normality
Residuals vs fitted values show the bulk of points centered on zero with no strong curve, so a linear model is reasonable for tip dollars.
Residual spread grows with the fitted value (heteroscedasticity): the residual standard deviation is 0.47 in the lowest fifth of fitted values and 2.61 in the highest fifth. Expensive trips have more variable tips.
Residuals are roughly symmetric and centered at zero but heavy-tailed: a few riders tip far more or far less than predicted. The Q-Q plot bends away from the line in both tails.
With about 1.6 million training rows, the central limit theorem keeps the coefficient estimates and the test-set RMSE/MAE reliable despite non-normal residuals. A Shapiro-Wilk test was not used because it caps at 5,000 observations and is over-powered at this sample size.

## Outliers and influential points
No outliers were removed from the model. 68,285 training trips (4.3%) exceed the Cook's distance rule of thumb of 4/n, and all of them were kept. At this sample size, no single point can move the coefficients much.
The largest tips in the training data reach $165.00. For example, a $165.00 tip on a $165.00 fare.
Decision: all flagged points were retained. They are internally consistent, legitimate trips (generous tippers, long or airport trips), not data-entry errors, which were already removed in cleaning. Dropping real high tips would bias the model toward underpredicting generous riders.
If more headroom were needed, a transformation such as modeling log(tip_amount + 1) would reduce the pull of large tips without deleting them.
