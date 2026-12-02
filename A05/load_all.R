# Run from the A05 directory. No install.packages() or library() calls.
source("helpers.R")
for (f in c("sma", "ema", "macd", "stdev", "linreg", "rsi",
            "stoch_rsi", "crossover", "crossunder"))
  source(file.path("indicators", paste0(f, ".R")))
