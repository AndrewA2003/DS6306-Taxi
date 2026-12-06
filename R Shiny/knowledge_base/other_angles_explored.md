# Other angles explored but not selected as core insights

## Passenger count
An ANOVA of tip percentage by passenger count is statistically significant (F = 68.8, p < 2.2e-16), but the effect size is negligible: eta-squared = 0.0002, so passenger count explains about 0.02% of the variance in tip percentage.
- 1 passenger(s): 20.33% mean tip, 1,465,961 trips.
- 2 passenger(s): 20.25% mean tip,   228,364 trips.
- 3 passenger(s): 20.18% mean tip,    65,925 trips.
- 4 passenger(s): 20.15% mean tip,    26,513 trips.
- 5 passenger(s): 19.76% mean tip,   129,949 trips.
- 6 passenger(s): 19.64% mean tip,    58,765 trips.
Solo riders tip slightly more than groups of 5-6, but the difference is too small to matter in practice. With about 2 million rows, almost any difference clears a significance threshold.

## Does tipping change by time of day (pickup hour, 10 AM - 2 PM)?
The 10 AM - 2 PM window covers 4 pickup hours: 10:00, 11:00, 12:00 and 13:00.
- 10:00 pickup hour: 20.19% mean tip, $2.21 mean tip amount, 489,584 trips.
- 11:00 pickup hour: 20.28% mean tip, $2.26 mean tip amount, 483,150 trips.
- 12:00 pickup hour: 20.28% mean tip, $2.26 mean tip amount, 506,328 trips.
- 13:00 pickup hour: 20.26% mean tip, $2.34 mean tip amount, 496,417 trips.
Tip percentage barely moves across the four hours of the window.

## Does tipping change by month of the year?
- 2012-01: 21.41% mean tip percentage.
- 2012-02: 20.57% mean tip percentage.
- 2012-03: 20.55% mean tip percentage.
- 2012-04: 20.48% mean tip percentage.
- 2012-05: 20.42% mean tip percentage.
- 2012-06: 20.50% mean tip percentage.
- 2012-07: 20.53% mean tip percentage.
- 2012-08: 20.62% mean tip percentage.
- 2012-09: 19.42% mean tip percentage.
- 2012-10: 19.51% mean tip percentage.
- 2012-11: 19.65% mean tip percentage.
- 2012-12: 19.71% mean tip percentage.
The highest month is 2012-01 (21.41%) and the lowest is 2012-09 (19.42%). Tip percentage is a little lower from September 2012 onward than in the first eight months.
A likely explanation is the September 4, 2012 NYC taxi fare increase (about 17%): fares rose, and the default credit card tip buttons on the in-cab screens were percentage-based, but some riders kept tipping the same dollar amounts. This is offered as a plausible explanation, not something the project tested.
