#' Download OHLCV candlestick data from Bybit public REST API
#' @param symbol_pair Exchange pair like "DYDX/USDT"
#' @param interval Candle interval: "5", "15", "60", "240", "D"
#' @param limit Max 200 per request
#' @param end_time POSIXct end of time window (NULL = most recent)
#' @return Data frame with columns: timestamp(POSIXct), open, high, low, close, volume
download_bybit_klines <- function(symbol_pair, interval = "5", limit = 200L,
                                   end_time = NULL) {
  symbol <- gsub("/", "", symbol_pair)
  
  url <- "https://api.bybit.com/v5/market/kline"
  query <- list(
    category = "spot",
    symbol  = symbol,
    interval = interval,
    limit   = as.character(limit)
  )
  if (!is.null(end_time)) {
    query$end <- sprintf("%.0f", as.numeric(end_time) * 1000)
  }
  
  resp <- httr::GET(url, query = query, httr::timeout(10))
  if (httr::status_code(resp) != 200) return(NULL)
  
  data <- jsonlite::fromJSON(rawToChar(resp$content))
  candles <- data$result$list
  if (length(candles) == 0 || nrow(candles) == 0) return(NULL)
  
  df <- data.frame(
    timestamp = as.POSIXct(as.numeric(candles[, 1]) / 1000,
                           origin = "1970-01-01", tz = "UTC"),
    open  = as.numeric(candles[, 2]),
    high  = as.numeric(candles[, 3]),
    low   = as.numeric(candles[, 4]),
    close = as.numeric(candles[, 5]),
    volume = as.numeric(candles[, 6]),
    stringsAsFactors = FALSE
  )
  df[order(df$timestamp), ]
}


#' Download candles covering a time window — paginates Bybit API if needed
#' @param symbol_pair "DYDX/USDT"
#' @param start_time POSIXct window start
#' @param end_time POSIXct window end
#' @param interval Candle interval string
#' @param max_pages Max pagination requests (each gets ~200 candles)
#' @return Data frame with candle data
#' @export
download_candles <- function(symbol_pair, start_time, end_time,
                              interval = "5", max_pages = 5L) {
  all_candles <- NULL
  page_end <- end_time
  
  for (page in seq_len(max_pages)) {
    df <- download_bybit_klines(symbol_pair, interval = interval,
                                limit = 200L, end_time = page_end)
    if (is.null(df) || nrow(df) == 0) break
    
    all_candles <- rbind(df, all_candles)
    
    # Check if we've gone far enough back
    earliest <- min(df$timestamp, na.rm = TRUE)
    if (earliest <= start_time) break
    
    # Next page: go further back from the earliest candle we just got
    page_end <- earliest
  }
  
  if (is.null(all_candles)) return(NULL)
  
  all_candles <- all_candles[!duplicated(all_candles$timestamp), ]
  all_candles <- all_candles[order(all_candles$timestamp), ]
  all_candles[all_candles$timestamp >= start_time & all_candles$timestamp <= end_time, ]
}
