# Vendored house plotCumDrawdown; initial-wealth DD and label-gutter fixes.
# common/charts.R — shared chart helpers (source_common("charts"))
# ================================================================
# House style for EVERY cumulative-return chart in this tree:
#   1. stacked cumulative-return (top) + drawdown (bottom) panels;
#   2. every series labeled at the end of its line (name + CAGR + Sharpe,
#      drawdown level on the dd panel) — never legend-only;
#   3. viridis + economist, @StockViz caption bottom-right, no subtitle
#      (user removed the subtitle twice);
#   4. date breaks 6m (<7y span) / 1y otherwise; right-side pad for labels.
#
# Reference implementation was momentum-roundup/core-charts.R; this module is
# the single source of truth. Log-scale is optional (multi-arm charts whose
# wealth levels differ a lot).

mergeRetList <- function(retList) {
  args <- unname(retList)
  if (!length(args)) stop("retList must not be empty")
  merged <- Reduce(function(a, b) xts::merge.xts(a, b, all = TRUE), args)
  colnames(merged) <- names(retList)
  merged
}

plotCumDrawdown <- function(retList, dateRange = NULL, title, subtitle, outPath,
                            logScale = FALSE, save = TRUE, linetypeBySeries = FALSE,
                            exactEnd = FALSE) {
  retList <- lapply(retList, function(x) if (is.null(dateRange)) x else x[dateRange])
  merged <- mergeRetList(retList)
  nms <- colnames(merged)
  dates <- index(merged)
  cored <- coredata(merged)
  cored[is.na(cored)] <- 0                    # leading NA warm-up = flat
  cumM <- apply(1 + cored, 2, cumprod)
  ddM  <- cumM / apply(cumM, 2, function(v) cummax(c(1, v))[-1]) - 1
  ann <- sapply(nms, function(n) as.numeric(Return.annualized(merged[, n])))
  sr  <- sapply(nms, function(n) as.numeric(SharpeRatio.annualized(merged[, n])))

  toLong <- function(m, vname) {
    d <- as.data.frame(m)
    d$Date <- dates
    d |>
      pivot_longer(-Date, names_to = "System", values_to = vname) |>
      mutate(System = factor(System, levels = nms))
  }
  cumDf <- toLong(cumM, "Value")
  ddDf  <- toLong(ddM, "Drawdown")

  # End-of-line labels. Repulsion is needed when several strategies finish at
  # similar wealth/drawdown levels; fixed proportional nudges still bunch up.
  k <- length(nms)
  cumLast <- cumDf |>
    group_by(System) |>
    slice_max(Date, n = 1) |>
    ungroup() |>
    mutate(lab = sprintf("%s\n%.1f%%  SR %.2f", as.character(System),
                         100 * ann[as.character(System)], sr[as.character(System)]),
           rk = rank(Value, ties.method = "first"))
  ddLast <- ddDf |>
    group_by(System) |>
    slice_max(Date, n = 1) |>
    ungroup() |>
    mutate(lab = sprintf("%s %.1f%%", as.character(System), 100 * Drawdown),          # name only: dd % is visible on the axis
           rk = rank(Drawdown, ties.method = "first"))

  # Put labels in evenly spaced vertical lanes. This is more reliable than
  # nudging/re-pelling when many strategies finish at nearly identical levels.
  cumRange <- range(cumDf$Value, na.rm = TRUE)
  ddRange <- range(ddDf$Drawdown, na.rm = TRUE)
  cumPad <- max(diff(cumRange) * 0.08, 0.05)
  ddPad <- max(diff(ddRange) * 0.08, 0.02)
  cumLast$labelY <- seq(cumRange[1] - cumPad, cumRange[2] + cumPad,
                        length.out = k)[cumLast$rk]
  ddLast$labelY <- seq(ddRange[1] - ddPad, ddRange[2] + ddPad,
                       length.out = k)[ddLast$rk]

  xlim <- range(dates)
  spanDays <- as.numeric(diff(xlim))
  padDays <- spanDays * 0.08
  cumLast$xend <- if (exactEnd) cumLast$Date else cumLast$Date + padDays
  ddLast$xend  <- if (exactEnd) ddLast$Date else ddLast$Date + padDays
  dateBrk <- if (spanDays > 7 * 365) "1 year" else "6 months"
  dateLbl <- if (spanDays > 7 * 365) "%Y" else "%b %Y"
  axisEnd <- max(dates) + 3 * padDays
  ticks <- scales::breaks_width(dateBrk)(range(dates))
  ticks <- ticks[ticks >= min(dates) & ticks <= max(dates)]
  xScale <- scale_x_date(limits = c(min(dates), axisEnd),
                         breaks = ticks, date_labels = dateLbl,
                         expand = expansion(mult = c(0.01, 0.05)))

  yCum <- if (logScale) scale_y_continuous(trans = "log10", labels = scales::comma)
          else scale_y_continuous(labels = scales::comma)

  pCum <- ggplot(cumDf, aes(x = Date, y = Value, color = System,
                            linetype = if (linetypeBySeries) System else NULL)) +
    geom_line(linewidth = 0.7) +
    geom_segment(data = cumLast,
                 aes(x = Date, y = Value, xend = xend, yend = labelY),
                 linewidth = 0.25, alpha = 0.6) +
    geom_text(data = cumLast, aes(x = xend, y = labelY, label = lab),
              hjust = if (exactEnd) 1 else 0, size = 3.6, fontface = "bold") +
    scale_color_viridis_d(end = 0.9) +
    xScale +
    yCum +
    labs(title = title, subtitle = subtitle, x = "", y = "Cumulative Return") +
    theme_economist(base_size = 13) +
    theme(legend.position = "none",
          axis.text.x = element_blank(), axis.ticks.x = element_blank(),
          plot.margin = margin(5, 5, 0, 5))

  pDD <- ggplot(ddDf, aes(x = Date, y = Drawdown, color = System)) +
    geom_line(linewidth = 0.5) +
    geom_segment(data = ddLast,
                 aes(x = Date, y = Drawdown, xend = xend, yend = labelY),
                 linewidth = 0.25, alpha = 0.6) +
    geom_text(data = ddLast, aes(x = xend, y = labelY, label = lab),
              hjust = if (exactEnd) 1 else 0, size = 3.2, fontface = "bold") +
    scale_color_viridis_d(end = 0.9) +
    xScale +
    scale_y_continuous(labels = scales::percent,
                       expand = expansion(mult = c(0.05, 0.15))) +
    labs(x = "", y = "Drawdown", caption = "@StockViz") +
    theme_economist(base_size = 13) +
    theme(legend.position = "none",
          plot.caption = element_text(hjust = 1, size = 9, color = "grey50"),
          axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1,
                                     margin = margin(0, 0, 0, 0)))

  both <- pCum / pDD + plot_layout(heights = c(2.4, 1))
  if (save) ggsave(outPath, both, width = 13, height = 8.5, dpi = 120)
  invisible(both)
}
