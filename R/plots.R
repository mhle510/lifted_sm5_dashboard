# Time-series figure: precipitation (bars) + API (line) on reversed axes at the top,
# soil moisture below, withheld period shaded.

gap_shapes <- function(date, is_gap, y1 = 0.66) {
  if (all(is_gap) || !any(is_gap)) return(list())
  r    <- rle(is_gap)
  ends <- cumsum(r$lengths)
  sts  <- ends - r$lengths + 1
  lapply(which(r$values), function(j) list(
    type = "rect", xref = "x", yref = "paper", layer = "below",
    x0 = as.character(date[sts[j]] - 0.5), x1 = as.character(date[ends[j]] + 0.5),
    y0 = 0, y1 = y1, fillcolor = PAL$gap, opacity = 0.6, line = list(width = 0)))
}

ts_plot <- function(d, api, is_gap, lifted, lifted_ref = NULL, show_all = FALSE, xrange = NULL) {
  obs_kept   <- ifelse(is_gap, NA, d$sm5_obs)
  obs_hidden <- ifelse(is_gap, d$sm5_obs, NA)
  show <- if (show_all) rep(TRUE, nrow(d)) else is_gap
  l1   <- ifelse(show & lifted$flag %in% 70L, lifted$value, NA)
  l2   <- ifelse(show & lifted$flag %in% 71L, lifted$value, NA)

  p <- plotly::plot_ly()
  p <- plotly::add_bars(p, x = d$date, y = d$precip_mm, yaxis = "y2", name = "Precipitation (mm/day)",
                        marker = list(color = PAL$precip), hovertemplate = "P %{y:.1f} mm<extra></extra>")
  p <- plotly::add_lines(p, x = d$date, y = api, yaxis = "y3", name = "API (mm)",
                         line = list(color = PAL$api, width = 1.2), hovertemplate = "API %{y:.1f} mm<extra></extra>")
  p <- plotly::add_lines(p, x = d$date, y = d$sm20, name = "Native SM20",
                         line = list(color = PAL$sm20, width = 1), hovertemplate = "SM20 %{y:.3f}<extra></extra>")
  p <- plotly::add_lines(p, x = d$date, y = d$sm10, name = "Native SM10",
                         line = list(color = PAL$sm10, width = 1), hovertemplate = "SM10 %{y:.3f}<extra></extra>")
  p <- plotly::add_lines(p, x = d$date, y = obs_kept, name = "Native SM5 (kept)",
                         line = list(color = PAL$sm5_obs, width = 1.5), hovertemplate = "SM5 %{y:.3f}<extra></extra>")
  p <- plotly::add_lines(p, x = d$date, y = obs_hidden, name = "Native SM5 withheld (truth)",
                         line = list(color = PAL$sm5_hidden, width = 1.5, dash = "dot"),
                         hovertemplate = "SM5 truth %{y:.3f}<extra></extra>")
  if (!is.null(lifted_ref)) {
    ref <- ifelse(show, lifted_ref$value, NA)
    p <- plotly::add_lines(p, x = d$date, y = ref, name = "Lifted SM5, paper coefficients",
                           line = list(color = PAL$lifted_ref, width = 2),
                           hovertemplate = "lifted (paper) %{y:.3f}<extra></extra>")
  }
  p <- plotly::add_lines(p, x = d$date, y = l1, name = "Lifted SM5 opt1 (flag 70)",
                         line = list(color = PAL$lifted_opt1, width = 2), hovertemplate = "lifted opt1 %{y:.3f}<extra></extra>")
  p <- plotly::add_lines(p, x = d$date, y = l2, name = "Lifted SM5 opt2 (flag 71)",
                         line = list(color = PAL$lifted_opt2, width = 2), hovertemplate = "lifted opt2 %{y:.3f}<extra></extra>")

  plotly::layout(p,
    xaxis  = list(title = "", type = "date", domain = c(0, 0.93),
                  range = if (is.null(xrange)) NULL else as.character(xrange)),
    yaxis  = list(title = "Soil moisture (m³/m³)", domain = c(0, 0.66), zeroline = FALSE),
    yaxis2 = list(title = "P (mm/day)", domain = c(0.72, 1), autorange = "reversed", zeroline = FALSE),
    yaxis3 = list(title = "API (mm)", overlaying = "y2", side = "right", autorange = "reversed",
                  showgrid = FALSE, zeroline = FALSE),
    shapes = gap_shapes(d$date, is_gap),
    bargap = 0, hovermode = "x unified",
    legend = list(orientation = "h", x = 0, y = -0.12),
    margin = list(t = 10, r = 60))
}
