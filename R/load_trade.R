#' Load trade and order data from a Freqtrade tradesv3.sqlite database
#' @param db_path Path to tradesv3.sqlite
#' @param trade_id Trade ID to load
#' @return List with trade_info, orders, and custom_data data frames
#' @export
load_trade <- function(db_path, trade_id) {
  con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  
  trade <- DBI::dbGetQuery(con, sprintf(
    "SELECT * FROM trades WHERE id = %d", trade_id
  ))
  if (nrow(trade) == 0) stop("Trade ID ", trade_id, " not found")
  
  orders <- DBI::dbGetQuery(con, sprintf(
    "SELECT ft_order_side AS side, ft_order_tag AS tag,
            average AS price, filled AS amount,
            order_filled_date AS filled_at, status
     FROM orders WHERE ft_trade_id = %d
     ORDER BY order_filled_date", trade_id
  ))
  
  custom <- DBI::dbGetQuery(con, sprintf(
    "SELECT cd_key, cd_value FROM trade_custom_data WHERE ft_trade_id = %d",
    trade_id
  ))
  
  tag_info <- list()
  if (nrow(custom) > 0) {
    for (i in seq_len(nrow(custom))) {
      tag_info[[custom$cd_key[i]]] <- custom$cd_value[i]
    }
  }
  
  # Parse times
  trade$open_date  <- as.POSIXct(trade$open_date,  tz = "UTC")
  trade$close_date <- as.POSIXct(trade$close_date, tz = "UTC")
  
  list(
    id            = trade$id,
    pair          = trade$pair,
    enter_tag     = trade$enter_tag,
    open_date     = trade$open_date,
    close_date    = trade$close_date,
    open_rate     = trade$open_rate,
    close_rate    = trade$close_rate,
    stake_amount  = trade$stake_amount,
    pnl_abs       = trade$close_profit_abs,
    pnl_pct       = trade$close_profit * 100,
    exit_reason   = trade$exit_reason,
    max_rate      = trade$max_rate,
    min_rate      = trade$min_rate,
    leverage      = trade$leverage,
    orders        = orders,
    tag_info      = tag_info
  )
}
