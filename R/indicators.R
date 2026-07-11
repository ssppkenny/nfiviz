#' Compute NostalgiaForInfinityX7 strategy indicators on 5m candle data
#'
#' @param df Data frame with columns: timestamp, open, high, low, close, volume
#' @return Original data frame with indicator columns appended
#' @export
compute_nfi_indicators <- function(df) {
  if (!requireNamespace("TTR", quietly = TRUE)) {
    stop("Package 'TTR' is required")
  }

  df$Close  <- as.numeric(df$close)
  df$High   <- as.numeric(df$high)
  df$Low    <- as.numeric(df$low)
  df$Volume <- as.numeric(df$volume)

  n <- nrow(df)

  safe_ema <- function(x, period) {
    if (n < period) return(rep(NA_real_, n))
    tryCatch(TTR::EMA(x, n = period), error = function(e) rep(NA_real_, n))
  }
  safe_sma <- function(x, period) {
    if (n < period) return(rep(NA_real_, n))
    tryCatch(TTR::SMA(x, n = period), error = function(e) rep(NA_real_, n))
  }
  safe_rsi <- function(x, period) {
    if (n < period + 1) return(rep(NA_real_, n))
    tryCatch(TTR::RSI(x, n = period), error = function(e) rep(NA_real_, n))
  }
  safe_ta <- function(FUN, min_len = 1) {
    if (n < min_len) return(rep(NA_real_, n))
    tryCatch(FUN(), error = function(e) rep(NA_real_, n))
  }

  # RSI family
  df$RSI_3  <- safe_rsi(df$Close, 3)
  df$RSI_14 <- safe_rsi(df$Close, 14)
  df$RSI_20 <- safe_rsi(df$Close, 20)

  # AROON
  df$AROONU_14 <- safe_ta(function() {
    a <- TTR::aroon(df[, c("High", "Low")], n = 14); a[, "aroonUp"]
  }, 15)
  df$AROOND_14 <- safe_ta(function() {
    a <- TTR::aroon(df[, c("High", "Low")], n = 14); a[, "aroonDn"]
  }, 15)

  # StochRSI_k: (current_RSI - min_RSI_14) / (max_RSI_14 - min_RSI_14)
  # This is NFI's approach — stochastic of RSI values
  if (n >= 20) {
    rsi14 <- df$RSI_14
    roll_max <- zoo::rollapply(rsi14, 14, max, fill = NA, align = "right")
    roll_min <- zoo::rollapply(rsi14, 14, min, fill = NA, align = "right")
    df$STOCHRSIk <- (rsi14 - roll_min) / (roll_max - roll_min + 1e-10)
  } else {
    df$STOCHRSIk <- rep(NA_real_, n)
  }

  # Bollinger Bands (20,2)
  df$BBL_20 <- safe_ta(function() {
    bb <- TTR::BBands(df[, c("High", "Low", "Close")], n = 20, sd = 2); bb[, "dn"]
  }, 20)
  df$BBU_20 <- safe_ta(function() {
    bb <- TTR::BBands(df[, c("High", "Low", "Close")], n = 20, sd = 2); bb[, "up"]
  }, 20)
  df$BBB_20 <- safe_ta(function() {
    bb <- TTR::BBands(df[, c("High", "Low", "Close")], n = 20, sd = 2); bb[, "mavg"]
  }, 20)

  # EMAs
  df$EMA_9   <- safe_ema(df$Close, 9)
  df$EMA_12  <- safe_ema(df$Close, 12)
  df$EMA_26  <- safe_ema(df$Close, 26)
  df$EMA_50  <- safe_ema(df$Close, 50)
  df$EMA_200 <- safe_ema(df$Close, 200)

  # SMAs
  df$SMA_9   <- safe_sma(df$Close, 9)
  df$SMA_21  <- safe_sma(df$Close, 21)
  df$SMA_30  <- safe_sma(df$Close, 30)

  # CMF
  df$CMF_20 <- safe_ta(function() {
    TTR::CMF(df$High, df$Low, df$Close, df$Volume, n = 20)
  }, 20)

  # Williams %R
  df$WILLR_14 <- safe_ta(function() {
    TTR::WPR(df[, c("High", "Low", "Close")], n = 14)
  }, 14)

  # ROC
  df$ROC_9 <- safe_ta(function() {
    TTR::ROC(df$Close, n = 9) * 100
  }, 10)

  # MACD histogram
  df$MACD_hist <- safe_ta(function() {
    m <- TTR::MACD(df$Close, nFast = 12, nSlow = 26, nSig = 9)
    m[, "macd"] - m[, "signal"]
  }, 30)

  df
}
