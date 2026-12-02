# Time Series Forecasting

How does day-ahead forecast accuracy for California electricity demand vary by forecast horizon, time of day and demand level?

**Full write-up:** https://srw-data-portfolio.pages.dev/projects/forecasting.html

## Data

The U.S. Energy Information Administration's EIA-930 dataset contains 97,368 hourly rows for the California region from July 2015 through August 2026. Removing 24 rows with missing demand left 97,344 observations with no gaps in the hourly series. The analysis retained 28 unusually low demand observations.

## Methods

- Compared daily and weekly seasonal naïve forecasts, Fourier models with ARIMA errors, and a fixed 50/50 average of the daily naïve forecast and the trailing-56-day Fourier model.
- Evaluated 24-hour forecasts over the final 90 days using one forecast origin per day and then four. Measured mean absolute error (MAE) and root mean squared error in megawatts.
- Checked timestamp alignment for the published EIA forecast and examined errors by Pacific clock hour, forecast horizon and demand level.

## Key findings

- Across four forecast origins per day, the ensemble reduced MAE from 1,796 to 1,606 MW relative to the daily seasonal naïve forecast, about 11 percent. Most of the improvement occurred in the first 12 hours.
- The published EIA forecast averaged 2,845 MW below actual demand. Nine daytime hours accounted for 84 percent of its net underforecast.
- During the top 5 percent of demand hours in the single-origin evaluation, EIA had the lowest MAE at 1,725 MW, compared with 2,024 MW for the ensemble.

## Repository contents

- `time_series.R` — prepares hourly demand, generates rolling forecasts and evaluates forecast errors.
- `Region_CAL.xlsx` — EIA-930 hourly data for the California region.
- `srw-charts-theme.R` — chart theme used by the script.
- `forecast-*.csv` — exported results: model scores, errors by horizon, hour, weekday and demand level, EIA alignment and signed-error checks, and daily winners.
- `images/` — figures.

## How to run

From the repository root, run `Rscript time_series.R`. It reads the `Published Hourly Data` worksheet of `Region_CAL.xlsx` and sources `srw-charts-theme.R`, both already in place. R packages: `ggplot2`, `dplyr`, `readxl`, `lubridate`, `tsibble`, `feasts`, `fable`, `fabletools`, `tidyr` and `scales`.

## Limitations

- The internally generated forecasts use historical demand alone, excluding weather, holidays and solar generation.
- The evaluation spans approximately mid-May through August 10, 2026, so it primarily describes late-spring and summer conditions.
- The published EIA forecast may use different inputs or a different operational definition of demand. The cause of its daytime shortfall remains unresolved.
