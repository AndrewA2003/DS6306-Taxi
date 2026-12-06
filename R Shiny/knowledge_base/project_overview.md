# Project overview: predicting NYC Yellow Taxi tips

This DS 6306 final project asks: can we predict how much a rider will tip, and what can we learn about tipping behavior in NYC Yellow Taxis?
The project has two halves: insight (when, why and how much people tip) and prediction (a linear regression model of tip amount in dollars).

## Scope decisions
- Year: 2012, all twelve monthly Yellow Taxi parquet files from the NYC TLC, imported with the arrow package.
- Payment type: credit card trips only (payment_type = 1). Cash tips are never recorded, so a cash trip always shows a tip of $0 whether or not the rider tipped. Including cash would corrupt the target variable, so cash trips are excluded instead of being treated as no tip.
- Time window: pickups from 10:00 AM to 2:00 PM, the Morning-Lunch Rush window. The assignment allows a focused subset, and one time window keeps the comparison clean.
- Sample: 14,719,111 credit card trips matched the window. A proportional random sample of about 2 million trips (seed 6306) keeps each month at its natural share of the year.
- Geography: pickup and dropoff zone IDs were kept but not joined to borough or zone names, a deliberate scope limitation. The project does not compare zones or boroughs.
