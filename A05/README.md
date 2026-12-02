# BDA400 A05 - Technical Analysis using R, Development Phase
Student: Vivek Kakkar

## Run
Extract this archive, set the working directory to TechnicalAnalysis/A05, then run:

    Rscript test_indicators.R
    Rscript main.R

In RStudio: source("test_indicators.R"); source("main.R").
All indicator code uses base R only. No package installation is needed.
Verified in R 4.5.0: all 46 checks passed.

## Interface choices
- Use source("load_all.R") to load shared validation and all nine functions.
- SMA is compact; the integration prepends warm-up NA values.
- EMA is seeded with the first value, as in the supplied pseudocode.
- stdev is population SD (denominator n).
- linreg preserves the exact pseudocode subset, which may contain length+1
  points for offset zero. It returns local-subset fitted values.
- RSI seeds once at period+1, avoiding the pseudocode's duplicate seed update.
  Flat prices map to 50, pure gains to 100 and pure losses to 0.
- StochRSI follows full-sample normalization then SMA K/D. Initial NAs are
  excluded from range estimation. Flat range produces NA. This variant has
  look-ahead and is not used in trading rules or the stock screen.
- crossover returns Up/Down/None; crossunder returns character True/False
  after an initial None, matching the pseudocode output examples.
- Main uses MACD crosses plus SMA20 for long entry; crossunder or RSI>70
  exits. Decisions are shifted one session for next-open order eligibility.
- No return/profit simulation or transaction-cost assumption is made.

## Data
AAPL, MSFT and IBM, 252 observations each, Jan 2-Dec 31, 2015.
Reused unchanged from the A02 archive. Original source: Yahoo Finance via
quantmod, retrieved Dec 2, 2026. See data/PROVENANCE.txt. A05 does not fetch
live prices or load packages. Analyses use Close, not Adjusted.

## Outputs
summary.csv, screen.csv, per-stock indicators, orders, weekly and monthly
OHLCV, execution_log.txt, test_log.txt, sessionInfo.txt and MSFT_analysis.png.
The report includes full source and the validation transcript.

## Online repository handoff
Upload A05 into TechnicalAnalysis (retain earlier assignments if present).
The online repository URL must be added to the PDF cover page before LMS
submission. GitHub is not connected in this session; no URL is invented.
