# Insight 3: short trips tip the highest percentage, a minimum-tip-floor effect

## Tip percentage and tip dollars by trip distance
- 0-1mi: 23.0% mean tip percentage, $1.26 mean tip, $5.64 mean fare, 34.7% whole-dollar tips, 441,564 trips.
- 1-2mi: 20.2% mean tip percentage, $1.60 mean tip, $7.99 mean fare, 29.7% whole-dollar tips, 675,323 trips.
- 2-3mi: 18.9% mean tip percentage, $2.05 mean tip, $10.93 mean fare, 29.0% whole-dollar tips, 341,261 trips.
- 3-5mi: 18.3% mean tip percentage, $2.64 mean tip, $14.54 mean fare, 29.3% whole-dollar tips, 244,794 trips.
- 5-10mi: 19.1% mean tip percentage, $4.17 mean tip, $21.78 mean fare, 27.3% whole-dollar tips, 163,639 trips.
- 10-20mi: 19.9% mean tip percentage, $7.36 mean tip, $37.60 mean fare, 30.0% whole-dollar tips, 101,393 trips.
- 20mi+: 18.8% mean tip percentage, $9.96 mean tip, $55.07 mean fare, 40.2% whole-dollar tips,   7,505 trips.

Tip percentage starts highest on very short trips under 1 mile (23.0%), drops sharply to 18.3% by 3-5 miles, and then plateaus between about 18.8% and 19.9% for longer trips instead of declining further.

## Statistical test
A Spearman rank correlation between trip distance and tip percentage is rho = -0.184 (p < 2.2e-16). The relationship is negative overall, but it is not monotonic: it falls through about 3-5 miles and then flattens. So the binned table is reported alongside the single correlation.

## Why short trips have a higher tip percentage
On a cheap short ride (mean fare $5.64 under 1 mile), a rider who tips a flat amount such as $1 registers a high percentage purely because the fare is small. 34.7% of tips on sub-1-mile trips are whole-dollar amounts.
Once fares are big enough, riders shift to genuine percentage-based tipping and the percentage settles near 19-20%. Riders on short trips are not more generous; they are rounding up to a minimum tip.
For drivers, this means a string of short midday trips earns a higher tip rate, but long trips still earn far more tip dollars.
For the model, it means tip dollars rise with distance and fare, but not perfectly proportionally.
