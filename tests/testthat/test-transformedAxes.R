test_that("editing a title preserves log and Weibull probability axes", {
  weibull <- scales::new_transform(
    "weibullProbability",
    transform = function(p) log(-log1p(-p)),
    inverse = function(x) -expm1(-exp(x))
  )
  data <- data.frame(time = c(500, 550, 600, 650), probability = c(0.01, 0.2, 0.7, 0.99))
  plot <- ggplot2::ggplot(data, ggplot2::aes(time, probability)) +
    ggplot2::geom_point() +
    ggplot2::scale_x_log10(breaks = data$time, limits = range(data$time)) +
    ggplot2::scale_y_continuous(
      transform = weibull, limits = c(0.001, 0.999),
      breaks = c(0.01, 0.5, 0.7, 0.8, 0.9, 0.99), labels = scales::label_percent()
    )

  before <- ggplot2::ggplot_build(plot)$layout$panel_params[[1L]]
  options <- plotEditingOptions(plot)
  options$xAxis$settings$title <- "Voltage"
  edited <- plotEditing(plot, options)
  after <- ggplot2::ggplot_build(edited)$layout$panel_params[[1L]]

  expect_equal(after$x$scale$name, "Voltage")
  for (axis in c("x", "y")) {
    expect_equal(after[[axis]]$get_breaks(), before[[axis]]$get_breaks())
    expect_equal(after[[axis]]$get_labels(), before[[axis]]$get_labels())
    expect_equal(after[[axis]]$get_limits(), before[[axis]]$get_limits())
  }
})
