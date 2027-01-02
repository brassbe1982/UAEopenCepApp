choices <- function(run, ids) setNames(ids, display(run, ids))

line_chart <- function(data, title) {
  lines <- nlevels(data$series)
  # Values, not formulas: recent versions of plotly and jsonlite warn about formulas
  p <- plotly::plot_ly(x = data$year, y = data$percent, color = data$series, type = "scatter",
                       mode = "lines+markers", colors = CHART_COLOURS[seq_len(lines)],
                       hovertemplate = "%{x}: %{y:.2f}%<extra>%{fullData.name}</extra>")
  plotly::layout(p, title = list(text = title, font = list(size = 15), x = 0),
                 xaxis = list(title = "", dtick = if (diff(range(data$year)) > 12) 5 else 1),
                 yaxis = list(title = "Change from baseline (%)", zeroline = TRUE),
                 legend = list(orientation = "h", y = -0.15), margin = list(t = 45),
                 paper_bgcolor = CLEAR, plot_bgcolor = CLEAR)
}

bar_chart <- function(data, title) {
  data <- data[order(data$percent), ]
  data$name <- factor(data$name, levels = data$name)
  p <- plotly::plot_ly(x = data$percent, y = data$name, type = "bar", orientation = "h",
                       marker = list(color = ifelse(data$percent < 0, CHART_COLOURS[2], CHART_COLOURS[1])),
                       hovertemplate = "%{y}: %{x:.2f}%<extra></extra>")
  plotly::layout(p, title = list(text = title, font = list(size = 15), x = 0),
                 xaxis = list(title = "Change from baseline (%)", zeroline = TRUE),
                 yaxis = list(title = "", automargin = TRUE), margin = list(t = 45),
                 paper_bgcolor = CLEAR, plot_bgcolor = CLEAR)
}
CLEAR <- "rgba(0,0,0,0)"
