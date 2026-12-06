# Insight 1: weekday riders tip more than weekend riders

Weekday midday trips tip an average of 20.37% of the fare, compared with 19.94% on weekends. The gap is 0.43 percentage points.
In dollars, weekday trips average $2.32 in tips and weekend trips $2.13. Weekday fares are also slightly higher ($11.80 vs $11.14).
There are 1,448,855 weekday trips and 526,624 weekend trips in the cleaned data.

## Statistical test
A Welch two-sample t-test of tip percentage by weekend gives t = 25.5, p < 2.2e-16. The 95% confidence interval for the weekday minus weekend difference runs from 0.40 to 0.47 percentage points.
With almost 2 million trips, even a small gap is statistically significant, so read the effect size: the difference is real but modest, under half a point of tip percentage.

## By day of week
Across individual days, Mon has the highest average tip percentage and Sat the lowest.
- Sun: 19.94% average tip, 257,536 trips.
- Mon: 20.52% average tip, 254,249 trips.
- Tue: 20.41% average tip, 286,564 trips.
- Wed: 20.33% average tip, 304,362 trips.
- Thu: 20.36% average tip, 308,350 trips.
- Fri: 20.25% average tip, 295,330 trips.
- Sat: 19.93% average tip, 269,088 trips.

## Why weekday riders tip more than weekend riders
Weekday lunch-hour riders skew toward business and commuter travel. Those fares are often expensed and less price-sensitive. Weekend midday trips are more likely casual personal travel, such as tourists and errands, where riders tip a bit less.
Weekend riders also tip a whole-dollar amount more often (32.2% of weekend trips vs 29.9% of weekday trips). That suggests more rounding and less percentage calculation.
In the regression model, a weekend trip lowers the predicted tip by $0.08, holding fare, distance and the other predictors constant.
