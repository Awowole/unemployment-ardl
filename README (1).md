# Determinants of Unemployment in [Country]: An ARDL Analysis (R)

**Status:** Work in progress

## Research question
How are inflation, GDP growth, FDI, the exchange rate and oil prices related to unemployment in [Country]?

## Data
Annual observations, [start year] to [end year]. Source: [source and link].

| Variable | Description |
|---|---|
| `Unemployment` | Unemployment rate (dependent variable) |
| `Inflation` | Inflation rate |
| `GDPGrowth` | GDP growth |
| `FDI_GDP` | Foreign direct investment relative to GDP |
| `lexr` | Log of exchange rate |
| `loil` | Log of oil price |

`PopulationGrowth` was examined in the stationarity tests but is not in the final model because [your reason].

## Method
1. Data audit: missing values, duplicate years, descriptive statistics, plots
2. Stationarity tests: ADF, Phillips-Perron, KPSS and Zivot-Andrews
3. Multicollinearity check: correlations and VIF
4. ARDL lag selection (maximum 2 lags) using AIC and BIC
5. Diagnostics: Breusch-Godfrey, Breusch-Pagan, Jarque-Bera and Ramsey RESET

## Progress
- [x] Data audit and stationarity testing
- [x] Lag selection
- [x] Diagnostic test code
- [ ] ARDL bounds test
- [ ] Long-run and error correction estimates
- [ ] Stability tests (CUSUM)
- [ ] Interpretation and conclusions

## Repository structure
- `data/`: datasets
- `scripts/`: R code
- `outputs/`: plots and tables

## How to run
```r
install.packages(c("urca", "tseries", "car", "ARDL", "lmtest"))
```
Open R in the repository's root folder and run the script in `scripts/`.

## Limitations
The annual sample is small relative to the number of model parameters, so results should be interpreted with caution.

## Author
[Your name], [LinkedIn or email]
