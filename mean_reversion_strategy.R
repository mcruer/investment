# Mean Reversion Strategy
# Strategy: Short yesterday's biggest winner, Long yesterday's biggest loser
# Filter: Only stocks with >$1M dollar volume on previous day
# Entry: Opening price, Exit: Closing price (same day)
# Starting capital: $5000 per leg (long and short)

# Load data
cat("Loading data...\n")
data <- readRDS('/home/user/investment/data/price_data.rds')

# Calculate dollar volume
data$dollar_volume <- data$close * data$volume

# Remove any rows with missing values
data <- data[!is.na(data$open) & !is.na(data$close) & !is.na(data$dollar_volume), ]

# Sort by ticker and date
data <- data[order(data$ticker, data$date), ]

# Calculate previous day's return and dollar volume for each stock
tickers <- unique(data$ticker)
data$prev_close <- NA
data$prev_dollar_volume <- NA
data$prev_return <- NA

for (tick in tickers) {
  idx <- which(data$ticker == tick)
  if (length(idx) > 1) {
    data$prev_close[idx[-1]] <- data$close[idx[-length(idx)]]
    data$prev_dollar_volume[idx[-1]] <- data$dollar_volume[idx[-length(idx)]]
    data$prev_return[idx[-1]] <- (data$close[idx[-1]] - data$close[idx[-length(idx)]]) / data$close[idx[-length(idx)]]
  }
}

# Get all unique dates
dates <- sort(unique(data$date))

# Initialize results storage
results <- list()

# Starting capital
long_capital <- 5000
short_capital <- 5000

cat("\nRunning strategy...\n")
cat(sprintf("Starting capital: $%.2f long, $%.2f short, $%.2f total\n",
            long_capital, short_capital, long_capital + short_capital))
cat("=====================================\n\n")

# Start from the 3rd date (need at least 2 days of history)
trade_count <- 0

for (i in 3:length(dates)) {
  current_date <- dates[i]
  prev_date <- dates[i-1]

  # Get stocks that traded on both previous day and current day
  # and had >$1M dollar volume on previous day
  prev_data <- data[data$date == prev_date &
                    data$prev_dollar_volume > 1000000 &
                    !is.na(data$prev_return), ]

  # Skip if we don't have enough stocks
  if (nrow(prev_data) < 2) {
    next
  }

  # Sort by previous return
  prev_data <- prev_data[order(prev_data$prev_return), ]

  # Get the biggest loser (most negative return) - for LONG position
  loser <- prev_data[1, ]

  # Get the biggest winner (most positive return) - for SHORT position
  winner <- prev_data[nrow(prev_data), ]

  # Get current day data for these stocks
  loser_today <- data[data$ticker == loser$ticker & data$date == current_date, ]
  winner_today <- data[data$ticker == winner$ticker & data$date == current_date, ]

  # Skip if either stock didn't trade today
  if (nrow(loser_today) == 0 || nrow(winner_today) == 0) {
    next
  }

  # Calculate returns
  # LONG: Buy at open, sell at close
  long_entry <- loser_today$open
  long_exit <- loser_today$close
  long_return <- (long_exit - long_entry) / long_entry
  long_profit <- long_capital * long_return

  # SHORT: Sell at open, buy back at close
  short_entry <- winner_today$open
  short_exit <- winner_today$close
  short_return <- (short_entry - short_exit) / short_entry  # Reversed for short
  short_profit <- short_capital * short_return

  # Update capital with profits
  long_capital <- long_capital + long_profit
  short_capital <- short_capital + short_profit

  # Store results
  trade_count <- trade_count + 1
  results[[trade_count]] <- data.frame(
    date = current_date,
    long_ticker = loser$ticker,
    long_prev_return = loser$prev_return,
    long_entry = long_entry,
    long_exit = long_exit,
    long_return = long_return,
    long_capital = long_capital,
    short_ticker = winner$ticker,
    short_prev_return = winner$prev_return,
    short_entry = short_entry,
    short_exit = short_exit,
    short_return = short_return,
    short_capital = short_capital,
    total_capital = long_capital + short_capital,
    stringsAsFactors = FALSE
  )
}

# Combine results
results_df <- do.call(rbind, results)

# Calculate summary statistics
cat("\n=====================================\n")
cat("STRATEGY RESULTS\n")
cat("=====================================\n\n")

cat(sprintf("Number of trading days: %d\n", nrow(results_df)))
cat(sprintf("Date range: %s to %s\n\n", min(results_df$date), max(results_df$date)))

final_capital <- tail(results_df$total_capital, 1)
cat(sprintf("Starting capital: $%.2f\n", 10000))
cat(sprintf("Final capital: $%.2f\n", final_capital))
cat(sprintf("Total return: %.2f%%\n", (final_capital - 10000) / 10000 * 100))

# Annualized return
days_elapsed <- as.numeric(difftime(max(results_df$date), min(results_df$date), units="days"))
annualized_return <- (final_capital / 10000)^(365/days_elapsed) - 1
cat(sprintf("Annualized return: %.2f%%\n\n", annualized_return * 100))

final_long <- tail(results_df$long_capital, 1)
final_short <- tail(results_df$short_capital, 1)

cat(sprintf("Long leg:\n"))
cat(sprintf("  Starting: $%.2f\n", 5000))
cat(sprintf("  Final: $%.2f\n", final_long))
cat(sprintf("  Return: %.2f%%\n", (final_long - 5000) / 5000 * 100))
cat(sprintf("  Win rate: %.2f%%\n", sum(results_df$long_return > 0) / nrow(results_df) * 100))
cat(sprintf("  Avg daily return: %.4f%%\n\n", mean(results_df$long_return) * 100))

cat(sprintf("Short leg:\n"))
cat(sprintf("  Starting: $%.2f\n", 5000))
cat(sprintf("  Final: $%.2f\n", final_short))
cat(sprintf("  Return: %.2f%%\n", (final_short - 5000) / 5000 * 100))
cat(sprintf("  Win rate: %.2f%%\n", sum(results_df$short_return > 0) / nrow(results_df) * 100))
cat(sprintf("  Avg daily return: %.4f%%\n\n", mean(results_df$short_return) * 100))

cat("Combined:\n")
combined_daily <- results_df$long_return + results_df$short_return
cat(sprintf("  Avg daily return: %.4f%%\n", mean(combined_daily) * 100))
cat(sprintf("  Best day: %.2f%% on %s\n", max(combined_daily) * 100,
            results_df$date[which.max(combined_daily)]))
cat(sprintf("  Worst day: %.2f%% on %s\n", min(combined_daily) * 100,
            results_df$date[which.min(combined_daily)]))

# Calculate Sharpe ratio (assuming 0% risk-free rate)
sharpe_ratio <- mean(combined_daily) / sd(combined_daily) * sqrt(252)
cat(sprintf("  Sharpe ratio: %.2f\n\n", sharpe_ratio))

# Show first 20 trades
cat("\n=====================================\n")
cat("FIRST 20 TRADES\n")
cat("=====================================\n\n")
print(head(results_df[, c("date", "long_ticker", "long_prev_return", "long_return",
                          "short_ticker", "short_prev_return", "short_return",
                          "total_capital")], 20))

# Show last 20 trades
cat("\n=====================================\n")
cat("LAST 20 TRADES\n")
cat("=====================================\n\n")
print(tail(results_df[, c("date", "long_ticker", "long_prev_return", "long_return",
                          "short_ticker", "short_prev_return", "short_return",
                          "total_capital")], 20))

# Save results
saveRDS(results_df, '/home/user/investment/mean_reversion_results.rds')
write.csv(results_df, '/home/user/investment/mean_reversion_results.csv', row.names = FALSE)

cat("\n\nResults saved to:\n")
cat("  - mean_reversion_results.rds (R data format)\n")
cat("  - mean_reversion_results.csv (CSV format)\n")
