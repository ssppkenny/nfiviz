#' Load candles from local Freqtrade feather files (fast, offline)
#' @param candle_dir Path to user_data/data/bybit/ or binance/
#' @param symbol_pair Trading pair e.g. "DYDX/USDT"
#' @param interval Candle interval e.g. "5m", "1h"
#' @param start Time window start (POSIXct)
#' @param end Time window end (POSIXct)
#' @return Data frame with timestamp, open, high, low, close, volume
load_local_candles <- function(candle_dir, symbol_pair, interval, start, end) {
  if (!requireNamespace("arrow", quietly = TRUE)) {
    stop("Package 'arrow' is required for local feather files")
  }

  # Convert pair to Freqtrade filename format: DYDX/USDT -> DYDX_USDT-5m.feather
  pair_name <- gsub("/", "_", symbol_pair)
  fname <- file.path(candle_dir, paste0(pair_name, "-", interval, ".feather"))
  if (!file.exists(fname)) {
    stop("Feather file not found: ", fname)
  }

  df <- arrow::read_feather(fname)
  df$timestamp <- as.POSIXct(df$date, origin = "1970-01-01", tz = "UTC")

  # Filter to window
  df <- df[df$timestamp >= start & df$timestamp <= end, ]
  df
}
