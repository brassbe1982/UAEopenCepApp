test_that("the charts hold values, not formulas, which newer versions of plotly warn about", {
  lines <- data.frame(year = c(2025, 2026, 2025, 2026), percent = c(0, 0.2, 0, -0.1), series = factor(c("GDP", "GDP", "Exports", "Exports")))
  bars <- data.frame(name = c("Food", "Services"), percent = c(0.3, -0.2))
  for (chart in list(line_chart(lines, "Lines"), bar_chart(bars, "Bars"))) {
    expect_false(any(unlist(lapply(chart$x$attrs, function(a) vapply(a, inherits, NA, "formula")))))
  }
  built <- plotly::plotly_build(line_chart(lines, "Lines"))$x$data
  expect_setequal(vapply(built, `[[`, "", "name"), c("GDP", "Exports"))
})
