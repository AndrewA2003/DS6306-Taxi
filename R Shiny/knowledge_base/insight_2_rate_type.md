# Insight 2: tipping depends on the rate type, and negotiated fares tip least

RatecodeID records how the fare was set: Standard metered rate, JFK flat fare, Newark, Nassau/Westchester, or a negotiated fare agreed with the driver.

## Average tip by rate type
- Standard: 20.3% mean tip percentage, $2.12 mean tip, $10.81 mean fare, 2.5% of trips with no tip, 1,932,301 trips.
- Newark: 20.1% mean tip percentage, $11.84 mean tip, $59.59 mean fare, 6.4% of trips with no tip,     4,025 trips.
- Nassau/Westchester: 19.4% mean tip percentage, $3.76 mean tip, $20.79 mean fare, 5.5% of trips with no tip,     3,055 trips.
- JFK: 18.7% mean tip percentage, $8.88 mean tip, $47.52 mean fare, 5.9% of trips with no tip,    33,703 trips.
- Negotiated: 15.5% mean tip percentage, $10.20 mean tip, $70.75 mean fare, 19.4% of trips with no tip,     2,282 trips.

Standard metered trips tip the highest percentage (20.3%). Negotiated fares tip the lowest (15.5%), a gap of 4.8 percentage points.
Negotiated trips are also by far the most likely to get no tip at all: 19.4%, versus 2.5% for standard trips.

## Statistical test
Because tip percentage is right-skewed with a floor at zero, a Kruskal-Wallis test was used instead of ANOVA. Kruskal-Wallis chi-squared = 994.4, df = 4, p < 2.2e-16, so the rate groups differ.
Pairwise Wilcoxon tests with Benjamini-Hochberg correction show that Negotiated differs from Standard (adjusted p < 2.2e-16) and from JFK (adjusted p < 2.2e-16).
Group ride (code 6) and code 99 were excluded because their samples are far too small for a reliable comparison.

## Why negotiated fares get lower tips: no meter to anchor the tip
The roughly 20% tipping norm is anchored to the meter. When there is no meter and the price is agreed up front, riders treat the negotiated price as all-in and the norm breaks down.
Airport flat fares such as JFK sit in between: the price is fixed, but it is a published fare that riders still tip on, often a round amount.
In the regression model, a negotiated fare lowers the predicted tip by $1.86 compared with a JFK trip (the reference level), holding fare and distance constant. That is the largest categorical effect in the model.
