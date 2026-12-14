# predictive-modelling-and-portfolio-evaluation
## Predictive Modelling & Portfolio Evaluation
A quantitative analysis of foundational vs transformative healthcare stocks — CAPM risk profiling, option hedging, exponential-smoothing forecasting, and Monte Carlo project appraisal, built in R.

## Language Framework

### What this project does
Johnson & Johnson (a century-old defensive giant) and CRISPR Therapeutics (a gene-editing pure-play) sit at opposite poles of healthcare investing. This project takes ~8 years of monthly market data (Jan 2019 – Nov 2026) for both stocks, the Nasdaq Composite, and the 10-Year Treasury yield, and asks the questions a portfolio analyst would actually ask:

#### How much of each stock's risk is market risk? (CAPM regression)
#### Would a protective put make sense as insurance for the defensive holding? (option payoff construction from live quotes)
#### Can JNJ's price level be forecast six months ahead? (ETS with holdout validation)
#### Is the associated investment project worth funding? (NPV, IRR, and a 1,000-path Monte Carlo)
#### The full pipeline runs under the OSEMN framework (Obtain → Scrub → Explore → Model → iNterpret), on a cache-first data design: local CSV snapshots make the analysis deterministic and offline-safe, with a single flag (refresh_data <- TRUE) re-pulling live data from Yahoo Finance.

## Key results
#### 1 
##### Question  
Systematic risk	
##### Finding 
JNJ is a low-beta defensive (β ≈ 0.19, sig.), CRSP a high-beta growth play (β ≈ 1.69)	
##### Evidence
CAPM regressions on 94 monthly excess returns

#### 2
##### Question  
Abnormal returns?
##### Finding 
Neither stock shows statistically significant alpha — returns are consistent with their risk exposure
##### Evidence
intercept p-values 0.30 (JNJ), 0.25 (CRSP)

#### 3
##### Question  
Diversification	
##### Finding 
JNJ–CRSP return correlation ≈ 0.15 — the two-asset portfolio is close to the textbook diversification demo
##### Evidence
correlation matrix, monthly log returns

#### 4
##### Question  
Hedge economics
##### Finding 
A 7%-out-of-the-money put on JNJ (strike $250, ~1 month to expiry) caps maximum loss at ≈ $2,541 per 100 shares, for a $445 premium	
##### Evidence
live option-chain quotes, liquidity-filtered

#### 5
##### Question  
Forecastability
##### Finding 
JNJ's price level cannot be beaten by ETS vs a naïve benchmark on the holdout (MASE 5.29 vs 5.25) — the series behaves like a random walk; the prediction intervals are the deliverable
##### Evidence
holdout validation, 22 months, RMSE $78

#### 6
##### Question  
Project viability
##### Finding 
Base-case NPV +$29,079 at a 10% discount rate (IRR 13.2%); Monte Carlo puts viability at 77.3%, with a 5th-percentile NPV of ≈ −$33,143
##### Evidence
1,000 simulated 5-year cash-flow paths

## Method & craft details
A few deliberate methodology choices worth a reviewer's attention:

### Lookahead-safe excess returns 
CAPM excess returns subtract the lagged risk-free rate (the rate observable at the start of each holding month), not the concurrent one.
### Sample-consistent SML 
The market risk premium used in the Security Market Line is derived from the sample itself, so the chart and the regression testify to the same truth rather than mixing a textbook assumption with measured data.
### Quote-quality guardrails
The option chain is passed through a liquidity filter (live two-sided quotes, meaningful open interest) before any contract is selected, explicitly guarding against stale last-trade prices on thinly traded strikes. The chosen contract's Black-Scholes price (using historical volatility from the project's own data) is printed as a cross-check against the live ask — and the gap between them is itself discussed as implied-vs-historical volatility.
### Honest forecasting benchmarks
The ETS model is compared against a naïve benchmark on a true holdout, and the analysis says plainly that it fails to beat it, using that as evidence about the series rather than the model.
### Deterministic reproduction
Seeded simulations (set.seed(42)), cache-first data loading, and every chart label computed from the underlying variables rather than typed.

## Reproducing
Requires R (≥ 4.1) with:

install.packages(c("quantmod", "tidyverse", "xts",
                   "forecast", "reshape2"))

Run the script top to bottom — it loads from the cached snapshots by default. To refresh the market data (rewrites the snapshots in place):

refresh_data <- TRUE   # then run, then set back to FALSE

Note: the option-chain section queries live quotes; the remainder of the analysis is fully reproducible from the cached data.

## Notes
Built as coursework for a postgraduate financial analytics subject, subsequently revised for portfolio presentation — revisions included a data-refresh to a current window, lookahead-bias correction in the excess-return construction, liquidity filtering of option quotes, and consistency fixes between modeled and plotted figures.
Market data via Yahoo Finance; option quotes are point-in-time illustrations rather than tradeable prices, and the hedge section frames its numbers accordingly.
