![Electric production forecast](electric-banner.jpg)

# Electric Production: Seasonal Adjustment, Stationarity and an ARIMA Forecast

Can monthly US electric production be modelled well enough to forecast the next twenty years, and does a classical decomposition or an ARIMA model do it better?

![Power lines and a control room](electric-hero.png)

## The question

Monthly electric production rises over time and moves with the seasons. This project asks whether that series can be made stationary, what ARIMA order describes it, and what the fitted model says about production over the next twenty years. A classical multiplicative decomposition is fitted alongside it, and the two forecasts are compared on the same year.

## The data

Monthly electric production, in millions of kilowatt-hours (the report labels the unit MWh), from January 1985 to December 2017: 396 observations. The source is the Time Series Datasets collection on Kaggle, and the script reads the series `IPG2211A2N` from `Electric_Production.xlsx`. No data file is included here; the workbook is not redistributed.

## The method

**Modern approach.** The series is plotted first, and it shows strong seasonality and a positive trend. A Kruskal-Wallis test confirms the seasonality, and the data is then averaged by year to 33 yearly observations, which removes it. Stationarity is checked on the yearly series with ACF and PACF plots. A log transform is tried and makes no difference, so it is dropped. One difference still leaves the variance unstable, so a second difference is taken. From the ACF and PACF the initial order is ARIMA(2,2,1): the ACF cuts off after the first lag and the PACF after the second.

Eleven ARIMA orders are then fitted. Only two have significant coefficients and residuals that behave as white noise, ARIMA(2,2,0) and ARIMA(2,2,1), and the two are compared on accuracy. ARIMA(2,2,1) wins, and it is then set against the simpler AR(2) and MA(1) models on forecast error:

| Model | MAD | MSE | MAPE |
| --- | --- | --- | --- |
| ARIMA(2,2,1) | 1.11658 | 1.95980 | 1.25900 |
| AR(2) | 1.23548 | 2.25025 | 1.39433 |
| MA(1) | 1.29658 | 2.20470 | 1.25353 |

The estimated coefficients are φ1 = −0.5252, φ2 = −0.5222 and θ = −0.5976. Written out, the model is an ARMA(4,1) on the twice-differenced series:

Yt = 1.4748 Yt−1 − 0.4718 Yt−2 + 0.5192 Yt−3 − 0.5222 Yt−4 + εt − 0.5976 εt−1

**Diagnostics.** All coefficients are significant. A Ljung-Box test gives p = 0.7317, above 0.05, so the residuals are white noise and carry no further information. The stationarity conditions hold: φ1 + φ2 = −1.047 < 1 and φ2 − φ1 = 0.00294 < 1, and the invertibility condition on θ is satisfied too. `auto.arima` was run as a check and selected the same order, ARIMA(2,2,1).

**Classical approach.** The monthly series is decomposed multiplicatively, with a 12-month centred moving average for the trend, giving twelve seasonal indices. Production runs above trend in January (+14.92%), December (+7.17%), August (+6.82%), February (+6.59%) and July (+6.54%), and below it in April (−10.39%), May (−10.32%), October (−9.92%) and November (−6.69%). Dividing the series by the indices removes the seasonality. The trend is then fitted three ways, by moving average and by regression: linear (ŷ = 66.6576 + 0.1113t), quadratic (ŷ = 59.241 + 0.2231t − 0.0002816t²) and cubic. The t² term in the cubic fit is insignificant, so that model is excluded, and the quadratic fit has lower MSE, MAD and MAPE than the linear one, so it is the trend used. The forecast is the fitted trend multiplied by the seasonal index for the month, Ŷt = T̂t × St.

## Main finding

The modern model expects production to stay flat or edge down. Its twenty-year forecast runs from 102.3939 in 2018 to 101.0983 in 2037, with a small peak of 102.454 in 2019. The classical model is more optimistic: averaging its twelve monthly forecasts gives 103.83 for 2018.

| Approach | 2017 actual | 2018 forecast | Difference |
| --- | --- | --- | --- |
| Modern (ARIMA) | 101.25 | 102.39 | +1.14 |
| Classical | 101.25 | 103.83 | +2.58 |

Both approaches predict more production than the last observed year, and the classical one predicts more than the modern one. The classical forecast also carries the seasonal pattern month by month, while the ARIMA forecast is a flatter, more stable path. The report reads the flat path as an argument for improving efficiency and keeping the existing plants running rather than building new capacity, and the classical path as the more optimistic case.

## Tools used

R. `forecast` for `Arima`, `auto.arima`, `accuracy` and `forecast`; `tseries` for `adf.test`; `seastests` for the Kruskal-Wallis seasonality test (`kw`); `lmtest` for coefficient tests; `readxl` to read the workbook; `knitr` for the tables; `ggplot2` for the classical forecast plots.

## How to run / reproduce

Open `electric-production-modern.R` in R or RStudio and install the packages listed at the top of the file. Put `Electric_Production.xlsx` on disk and change the `read_excel` path, which is still the original local Windows path. Run the file top to bottom: the modern section first, through the ARIMA fit, the diagnostics and the twenty-year forecast, then the classical section, which decomposes the monthly series, builds the seasonal indices, fits the three trend models and produces the monthly forecast. The yearly averages used by the modern section are built earlier in the same script.

## Contents

- `README.md`: this file.
- `electric-hero.png`: the illustration under the intro.
- `electric-banner.jpg`: the banner above; the figure inside it is the report's own forecast plot for ARIMA(2,2,1).
- `electric-production-report.pdf`: the full report, 36 pages, including an appendix of the R code.
- `electric-production-modern.R`: the analysis script, modern and classical sections.

## Notes

- Every figure quoted above comes from the report in this repository, `electric-production-report.pdf`.
- The report is included as submitted, with the three ID numbers on its cover removed.
- The appendix prints the R code as screenshots. The script file is the readable copy of the same code.
- The data is not included. It comes from the Time Series Datasets collection on Kaggle.

---


Hamsa Hani Elassal · [github.com/Hamsa-Elasaal](https://github.com/Hamsa-Elasaal)
