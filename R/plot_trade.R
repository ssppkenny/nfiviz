#' Visualize an NFI trade with all strategy indicators
#'
#' @param trade_id Trade ID from tradesv3.sqlite
#' @param db_path Path to the tradesv3.sqlite database
#' @param days_before Number of days before entry to show
#' @param days_after Number of days after exit to show
#' @import ggplot2 gridExtra scales dplyr
#' @return A ggplot object
#' @export
plot_trade <- function(trade_id, db_path = "tradesv3.sqlite",
                        days_before = 3, days_after = 1) {

  # ---- Candlestick geometry helper ----
  candle_body <- function(bar_width = 120) {
    list(
      geom_rect(aes(xmin = timestamp - bar_width, xmax = timestamp + bar_width,
                     ymin = pmin(open, close), ymax = pmax(open, close),
                     fill = close >= open), alpha = 0.85, na.rm = TRUE),
      geom_segment(aes(x = timestamp, xend = timestamp, y = low, yend = high),
                   linewidth = 0.3, na.rm = TRUE),
      scale_fill_manual(values = c("TRUE" = "#6bcb77", "FALSE" = "#e94560"), guide = "none")
    )
  }

  trade <- load_trade(db_path, trade_id)
  cat(sprintf("\n===== Trade #%d: %s | Entry: %s | P&L: $%.2f (%.1f%%) =====\n",
              trade$id, trade$pair, trade$enter_tag, trade$pnl_abs, trade$pnl_pct))

  window_start <- trade$open_date - as.difftime(days_before, units = "days")
  window_end   <- trade$close_date + as.difftime(days_after, units = "days")
  if (is.na(window_end)) window_end <- Sys.time()

  df5 <- download_candles(trade$pair, window_start, window_end, interval = "5")

  if (nrow(df5) < 10) stop("Insufficient candle data for the trade window")
  df <- compute_nfi_indicators(df5)

  # Annotate trade events
  df$event      <- ""
  df$evt_color  <- NA_character_
  df$evt_shape  <- NA_real_
  df$evt_y      <- NA_real_

  mark <- function(df, ts, label, color, shape, y_val) {
    idx <- which.min(abs(difftime(df$timestamp, ts, units = "secs")))
    if (length(idx) > 0 && idx <= nrow(df)) {
      df$event[idx]     <- label
      df$evt_color[idx] <- color
      df$evt_shape[idx] <- shape
      df$evt_y[idx]     <- y_val
    }
    df
  }

  first_entry <- trade$orders[trade$orders$side == "buy", ][1, ]
  if (nrow(first_entry) > 0)
    df <- mark(df, first_entry$filled_at, "ENTRY", "#00c853", 24, first_entry$price)

  for (i in seq_len(nrow(trade$orders))) {
    o <- trade$orders[i, ]
    if (o$side == "buy" && grepl("grind|rebuy|buyback", o$tag, ignore.case = TRUE))
      df <- mark(df, o$filled_at, paste0("+", o$tag), "#ff6b6b", 17, o$price)
    else if (o$side == "sell" && grepl("derisk", o$tag, ignore.case = TRUE))
      df <- mark(df, o$filled_at, paste0("-", o$tag), "#e94560", 18, o$price)
    else if (o$side == "sell" && grepl("stoploss|doom", o$tag, ignore.case = TRUE))
      df <- mark(df, o$filled_at, "DOOM", "#c1121f", 15, o$price)
  }

  last_exit <- trade$orders[trade$orders$side == "sell", ]
  if (nrow(last_exit) > 0) {
    latest <- last_exit[nrow(last_exit), ]
    df <- mark(df, latest$filled_at, "EXIT", "#c1121f", 25, latest$price)
  }

  event_pts <- df[df$event != "", ]

  xr <- range(df$timestamp, na.rm = TRUE)
  price_range <- range(c(df$high, df$low), na.rm = TRUE)
  price_min <- price_range[1] * 0.97
  price_max <- price_range[2] * 1.03

  # Panel 1: Price + BB + EMAs, with trade period highlighted
  trade_rect <- data.frame(
    xmin = trade$open_date, xmax = trade$close_date,
    ymin = -Inf, ymax = Inf
  )
  p1 <- ggplot(df, aes(x = timestamp)) +
    geom_rect(data = trade_rect,
              aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
              fill = "yellow", alpha = 0.10, inherit.aes = FALSE) +
    geom_ribbon(aes(ymin = BBL_20, ymax = BBU_20), fill = "grey85", alpha = 0.3, na.rm = TRUE) +
    geom_line(aes(y = EMA_200), color = "darkred", linewidth = 0.7, alpha = 0.7, na.rm = TRUE) +
    geom_line(aes(y = EMA_26), color = "steelblue", linewidth = 0.5, alpha = 0.5, na.rm = TRUE) +
    geom_line(aes(y = close), color = "#1a1a2e", linewidth = 0.6, na.rm = TRUE) +
    geom_point(data = event_pts, aes(y = evt_y, color = evt_color, shape = factor(evt_shape)),
               size = 3, stroke = 1.2, na.rm = TRUE) +
    scale_color_identity() +
    scale_shape_manual(values = c("24" = 24, "25" = 25, "17" = 17, "18" = 18, "15" = 15), guide = "none") +
    scale_y_continuous(limits = c(price_min, price_max)) +
    labs(title = paste0(trade$pair, " — Trade #", trade$id, " (tag: ", trade$enter_tag, ")"),
         subtitle = paste0("P&L: $", round(trade$pnl_abs, 2), " (", round(trade$pnl_pct, 1),
                          "%) | Exit: ", trade$exit_reason),
         y = "Price", x = NULL) +
    theme_minimal(base_size = 10) +
    theme(legend.position = "bottom", plot.title = element_text(face = "bold", size = 12))

  # Panel 1b: Zoomed price — trade duration ±1×
  trade_dur <- as.numeric(difftime(trade$close_date, trade$open_date, units = "secs"))
  zoom_start <- trade$open_date - trade_dur
  zoom_end   <- trade$close_date + trade_dur
  df_zoom <- df[df$timestamp >= zoom_start & df$timestamp <= zoom_end, ]
  event_zoom <- event_pts[event_pts$timestamp >= zoom_start & event_pts$timestamp <= zoom_end, ]

  price_zmin <- min(df_zoom$low, na.rm = TRUE) * 0.97
  price_zmax <- max(df_zoom$high, na.rm = TRUE) * 1.03

  p1b <- ggplot(df_zoom, aes(x = timestamp)) +
    geom_rect(data = trade_rect,
              aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
              fill = "yellow", alpha = 0.12, inherit.aes = FALSE) +
    geom_ribbon(aes(ymin = BBL_20, ymax = BBU_20), fill = "grey85", alpha = 0.3, na.rm = TRUE) +
    geom_line(aes(y = EMA_200), color = "darkred", linewidth = 0.7, alpha = 0.7, na.rm = TRUE) +
    geom_line(aes(y = EMA_26), color = "steelblue", linewidth = 0.5, alpha = 0.5, na.rm = TRUE) +
    candle_body(90) +
    geom_point(data = event_zoom, aes(y = evt_y, color = evt_color, shape = factor(evt_shape)),
               size = 3.5, stroke = 1.4, na.rm = TRUE) +
    scale_color_identity() +
    scale_shape_manual(values = c("24" = 24, "25" = 25, "17" = 17, "18" = 18, "15" = 15), guide = "none") +
    scale_y_continuous(limits = c(price_zmin, price_zmax)) +
    labs(title = paste0(trade$pair, " — Trade #", trade$id, " (ZOOM: ±1× duration)"),
         subtitle = paste0("Entry: ", format(trade$open_date, "%H:%M"),
                          " → Exit: ", format(trade$close_date, "%H:%M"),
                          " (", round(trade_dur / 3600, 1), "h) | P&L: $",
                          round(trade$pnl_abs, 2)),
         y = "Price", x = NULL) +
    theme_minimal(base_size = 10) +
    theme(legend.position = "bottom", plot.title = element_text(face = "bold", size = 12))

  # Panel 2: RSI_3 + RSI_14
  p2 <- ggplot(df, aes(x = timestamp)) +
    geom_hline(yintercept = c(30, 70), linetype = "dashed", color = "grey70", linewidth = 0.3) +
    geom_hline(yintercept = 84, linetype = "dotted", color = "#e94560", linewidth = 0.3, alpha = 0.5) +
    annotate("text", x = xr[1] + 3600, y = c(31, 71, 83),
             label = c("30", "70", "84"), hjust = 0, size = 2.5,
             color = c("grey50", "grey50", "#e94560")) +
    geom_line(aes(y = RSI_3), color = "#e94560", linewidth = 0.5, na.rm = TRUE) +
    geom_line(aes(y = RSI_14), color = "#4361ee", linewidth = 0.7, na.rm = TRUE) +
    geom_point(data = event_pts, aes(y = 90, color = evt_color, shape = factor(evt_shape)),
               size = 2.5, stroke = 1, na.rm = TRUE) +
    scale_color_identity() +
    scale_shape_manual(values = c("24" = 24, "25" = 25, "17" = 17, "18" = 18, "15" = 15), guide = "none") +
    scale_y_continuous(limits = c(0, 100)) +
    labs(title = "RSI (3) + RSI (14)", y = "RSI", x = NULL) +
    theme_minimal(base_size = 10) + theme(legend.position = "none")

  # Panel 3: AROONU_14
  p3 <- ggplot(df, aes(x = timestamp)) +
    geom_hline(yintercept = c(25, 50), linetype = "dashed",
               color = c("#ff6b6b", "#ffd93d"), linewidth = 0.3, alpha = 0.5) +
    annotate("text", x = xr[1] + 3600, y = c(26, 51),
             label = c("Dip (25)", "Stall (50)"), hjust = 0, size = 2.5,
             color = c("#ff6b6b", "#ffd93d")) +
    geom_line(aes(y = AROONU_14), color = "#7209b7", linewidth = 0.7, na.rm = TRUE) +
    geom_point(data = event_pts, aes(y = 95, color = evt_color, shape = factor(evt_shape)),
               size = 2.5, stroke = 1, na.rm = TRUE) +
    scale_color_identity() +
    scale_shape_manual(values = c("24" = 24, "25" = 25, "17" = 17, "18" = 18, "15" = 15), guide = "none") +
    scale_y_continuous(limits = c(0, 100)) +
    labs(title = "AROON Up (14)", y = "AROONU", x = NULL) +
    theme_minimal(base_size = 10) + theme(legend.position = "none")

  # Panel 4: StochRSI_k
  p4 <- ggplot(df, aes(x = timestamp)) +
    geom_hline(yintercept = c(20, 80), linetype = "dashed", color = "grey70", linewidth = 0.3) +
    annotate("text", x = xr[1] + 3600, y = c(21, 81),
             label = c("Oversold (20)", "Overbought (80)"), hjust = 0, size = 2.5,
             color = c("#6bcb77", "#e94560")) +
    geom_line(aes(y = STOCHRSIk * 100), color = "#7209b7", linewidth = 0.7, na.rm = TRUE) +
    geom_point(data = event_pts, aes(y = 95, color = evt_color, shape = factor(evt_shape)),
               size = 2.5, stroke = 1, na.rm = TRUE) +
    scale_color_identity() +
    scale_shape_manual(values = c("24" = 24, "25" = 25, "17" = 17, "18" = 18, "15" = 15), guide = "none") +
    scale_y_continuous(limits = c(0, 100)) +
    labs(title = "StochRSI_k — RSI position within its recent range",
         subtitle = "Low (<20) = RSI near recent low (oversold/dip). High (>80) = RSI near recent high.",
         y = "StochRSI", x = NULL) +
    theme_minimal(base_size = 10) + theme(legend.position = "none",
          plot.subtitle = element_text(size = 7, color = "grey50"))

  # Panel 5: Volume
  p5 <- ggplot(df, aes(x = timestamp, y = volume)) +
    geom_area(fill = "#4361ee", alpha = 0.3, na.rm = TRUE) +
    geom_line(color = "#4361ee", linewidth = 0.4, na.rm = TRUE) +
    scale_y_continuous(expand = c(0, 0)) +
    labs(title = "Volume", y = NULL, x = NULL) +
    theme_minimal(base_size = 10) + theme(legend.position = "none")

  # Panel 6: Orders — simple text panel
  ot <- trade$orders
  ot <- ot[order(ot$filled_at), ]
  ot$text <- sprintf("%-4s %-35s  %7s  %8s",
                      ifelse(ot$side == "buy", "BUY", "SELL"),
                      ot$tag,
                      paste0("$", format(ot$price, digits = 6)),
                      paste0("$", format(ot$price * ot$amount, digits = 4)))
  ot$y <- seq(nrow(ot), 1, -1)
  ot$color <- ifelse(ot$side == "buy", "#6bcb77", "#e94560")

  p6 <- ggplot(ot, aes(x = 0, y = y)) +
    geom_text(aes(label = text), color = ot$color, hjust = 0, size = 3.2,
              family = "mono") +
    xlim(-0.1, 5) +
    ylim(0.5, max(ot$y) + 1) +
    labs(title = "Orders", x = NULL, y = NULL) +
    theme_minimal(base_size = 10) +
    theme(axis.text = element_blank(), panel.grid = element_blank(),
          axis.ticks = element_blank(), legend.position = "none")

  # ---- Layout with viewports (bulletproof, no overlap) ----
  grid::grid.newpage()
  panels  <- list(p1, p1b, p2, p3, p4, p5, p6)
  raw_h   <- c(3, 2.5, 1.5, 1.5, 2, 1.5, 1.2)
  heights <- raw_h / sum(raw_h)
  y_top   <- 1 - c(0, cumsum(heights)[1:(length(heights) - 1)])
  for (i in seq_along(panels)) {
    grid::pushViewport(grid::viewport(x = 0, y = y_top[i], width = 1,
                         height = heights[i], just = c("left", "top")))
    grid::grid.draw(ggplot2::ggplotGrob(panels[[i]]))
    grid::popViewport()
  }
}
