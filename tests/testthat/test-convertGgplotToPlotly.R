test_that("convertGgplotToPlotly: structural conversion to plotly object", {
  skip_on_cran()
  skip_if_not_installed("plotly")

  p <- ggplot2::qplot(1:10, rnorm(10)) + themeJaspRaw()

  # confirm it converts and returns the structured plotly conversion
  res <- convertGgplotToPlotly(p, returnJSON = FALSE)
  testthat::expect_true(inherits(res$plotly, "plotly"))

  # basic structural checks: traces should be present and layout exists
  expect_true(length(res$plotly$x$data) >= 1)
  expect_true(!is.null(res$plotly$x$layout))
  expect_false(is.null(res$hasRangeFrame))

  # also ensure ggplotly yields similar structure (non-image test)
  res2 <- plotly::ggplotly(p)
  testthat::expect_true(inherits(res2, "plotly"))
  expect_true(length(res2$x$data) >= 1)
})

test_that("convertGgplotToPlotly: jaspMatrixPlot conversion preserves matrix layout", {
  skip_on_cran()
  skip_if_not_installed("plotly")

  vars <- c("disp", "hp")
  plotMatrix <- matrix(data = list(), nrow = 2, ncol = 2, dimnames = list(vars, vars))

  for (i in seq_along(vars)) for (j in seq_along(vars)) {
    plotMatrix[[i, j]] <- ggplot2::ggplot(mtcars, ggplot2::aes_string(x = vars[i], y = vars[j])) +
      ggplot2::geom_point() +
      geom_rangeframe() +
      themeJaspRaw()
  }

  p <- ggMatrixPlot(plotMatrix)
  res <- convertGgplotToPlotly(p, returnJSON = FALSE)

  testthat::expect_true(inherits(res$plotly, "plotly"))

  xaxes <- grep("^xaxis", names(res$plotly$x$layout), value = TRUE)
  yaxes <- grep("^yaxis", names(res$plotly$x$layout), value = TRUE)
  testthat::expect_equal(length(xaxes), prod(dim(p$plotArgs$layout)))
  testthat::expect_equal(length(yaxes), prod(dim(p$plotArgs$layout)))

  xWidths <- unique(round(vapply(xaxes, function(ax) diff(res$plotly$x$layout[[ax]]$domain), numeric(1L)), 2L))
  yHeights <- unique(round(vapply(yaxes, function(ax) diff(res$plotly$x$layout[[ax]]$domain), numeric(1L)), 2L))
  testthat::expect_gt(length(xWidths), 1L)
  testthat::expect_gt(length(yHeights), 1L)
  testthat::expect_true(length(res$plotly$x$layout$shapes) > 0L)

  annotations <- res$plotly$x$layout$annotations
  testthat::expect_false(is.null(annotations))
  testthat::expect_true(any(vapply(annotations, function(annotation) identical(annotation$textangle, -90), logical(1L))))

  p_shared <- ggMatrixPlot(plotMatrix, shareX = TRUE, shareY = TRUE)
  res_shared <- convertGgplotToPlotly(p_shared, returnJSON = FALSE)
  xaxes_shared <- grep("^xaxis", names(res_shared$plotly$x$layout), value = TRUE)
  yaxes_shared <- grep("^yaxis", names(res_shared$plotly$x$layout), value = TRUE)
  testthat::expect_lt(length(xaxes_shared), length(xaxes))
  testthat::expect_lt(length(yaxes_shared), length(yaxes))
})

test_that("convertGgplotToPlotly preserves a matrix recipe's traces and annotations", {
  panel <- createJaspPlotRecipe(plotQQnorm, list(residuals = seq(-2, 2, length.out = 20)))
  labels <- c("First", "Second")
  recipe <- createJaspPlotRecipe("jaspGraphs::ggMatrixPlot", list(
    plotList = matrix(list(panel, NULL, panel, panel), 2L), topLabels = labels, widths = c(1, 2)
  ))
  drawn <- materializeJaspPlotRecipe(panel)
  matrixPlot <- ggMatrixPlot(matrix(list(drawn, NULL, drawn, drawn), 2L), topLabels = labels, widths = c(1, 2))
  expected <- convertGgplotToPlotly(matrixPlot, returnJSON = FALSE)
  actual <- convertGgplotToPlotly(unserialize(serialize(recipe, NULL)), returnJSON = FALSE)
  expect_s3_class(actual, "plotly")
  expect_equal(actual$x$data, expected$x$data)
  expect_equal(actual$x$layout, expected$x$layout)
})
