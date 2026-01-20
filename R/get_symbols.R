library(tidyverse)
library(readxl)
library(gplyr)
library(tidyquant)


symbols <- read_excel("data/symbols_TSXV_2026_01_20.xlsx") %>%
  quickm(symbol, str_c, ".V") %>%
  pull(symbol)
end_date <- today()
start_date <- end_date - 365

# Safe wrapper - returns NULL on failure
safe_tq_get <- possibly(tq_get, otherwise = NULL)

# Download in batches to avoid overwhelming Yahoo
download_batch <- function(tickers, batch_size = 50, sleep_between = 2) {
  
  # Filter out problematic ticker patterns before we even try
  clean_tickers <- tickers |>
    str_subset("\\.H\\.", negate = TRUE) |>
    str_subset("\\.P\\.", negate = TRUE) |>
    str_subset("\\.UN\\.", negate = TRUE)
  
  message("Filtered to ", length(clean_tickers), " tickers (removed ", 
          length(tickers) - length(clean_tickers), " problematic symbols)")
  
  n_batches <- ceiling(length(clean_tickers) / batch_size)
  
  results <- map(seq_len(n_batches), \(i) {
    start_idx <- (i - 1) * batch_size + 1
    end_idx <- min(i * batch_size, length(clean_tickers))
    batch_tickers <- clean_tickers[start_idx:end_idx]
    
    message("Batch ", i, "/", n_batches, " (tickers ", start_idx, "-", end_idx, ")")
    
    batch_data <- map(batch_tickers, \(ticker) {
      Sys.sleep(0.1)
      result <- safe_tq_get(ticker, from = start_date, to = end_date)
      
      # More defensive check
      if (is.null(result)) return(NULL)
      if (!is.data.frame(result)) return(NULL)
      if (nrow(result) == 0) return(NULL)
      if (all(is.na(result$close))) return(NULL)
      
      result |> mutate(ticker = ticker, .before = 1)
      
    }) |>
      compact() |>
      bind_rows()
    
    Sys.sleep(sleep_between)
    batch_data
  })
  
  bind_rows(results)
}
# This will take a LONG time for the full universe
# Start with a sample to test:
sample_tickers <- symbols #sample(symbols, 100)  # Test with 100 first
price_data <- download_batch(sample_tickers)

# Save as RDS (compact, preserves types)
saveRDS(price_data, "data/price_data.rds")

# Once you're confident it works, run the full thing:
# price_data <- download_batch(all_tickers)

message("Downloaded data for ", n_distinct(price_data$ticker), " tickers")


# ============================================================================
# STEP 4: CALCULATE DOLLAR VOLUME & FILTER
# ============================================================================

price_data <- price_data |>
  mutate(dollar_volume = close * volume)

dollar_volume_summary <- price_data |>
  group_by(ticker) |>
  summarise(
    mean_dollar_vol = mean(dollar_volume, na.rm = TRUE),
    median_dollar_vol = median(dollar_volume, na.rm = TRUE),
    mean_price = mean(close, na.rm = TRUE),
    mean_volume = mean(volume, na.rm = TRUE),
    n_days = n(),
    .groups = "drop"
  ) |>
  arrange(mean_dollar_vol)
