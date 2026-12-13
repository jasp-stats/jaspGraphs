test_that("plot recipes materialize without retaining a ggplot", {
  recipe <- createJaspPlotRecipe(
    "jaspGraphs::plotQQnorm",
    list(residuals = stats::rnorm(20))
  )

  expect_true(isJaspPlotRecipe(recipe))
  expect_false(ggplot2::is_ggplot(recipe))
  expect_true(ggplot2::is_ggplot(materializeJaspPlotRecipe(recipe)))
})

test_that("plot recipes reject environment-bearing arguments", {
  expect_error(
    createJaspPlotRecipe("ggplot2::ggplot", list(data = new.env())),
    "cannot contain environments or functions"
  )
  expect_error(
    createJaspPlotRecipe("ggplot2::ggplot", list(mapping = y ~ x)),
    "cannot contain environments or functions"
  )
})

test_that("package functions are stored as serializable namespace references", {
  recipe <- createJaspPlotRecipe(plotQQnorm, list(residuals = seq(-2, 2, length.out = 20)))
  expect_identical(recipe$fun, "jaspGraphs::plotQQnorm")
  expect_identical(unserialize(serialize(recipe, NULL)), recipe)
  expect_true(ggplot2::is_ggplot(materializeJaspPlotRecipe(recipe)))

  # An internal function in the same module needs no package qualifier.
  internal <- createJaspPlotRecipe(normalizeJaspPlotRecipeEditOptions, list(editOptions = list()))
  expect_identical(internal$fun, "jaspGraphs:::normalizeJaspPlotRecipeEditOptions")
  expect_identical(materializeJaspPlotRecipe(internal), list(resetPlot = FALSE))

  external <- createJaspPlotRecipe(stats::median, list(x = c(1, 3, 5)))
  expect_identical(external$fun, "stats::median")
  expect_identical(materializeJaspPlotRecipe(external), 3)
})

test_that("non-syntactic namespace bindings round-trip", {
  recipe <- createJaspPlotRecipe(base::`%in%`, list(x = 1:3, table = 2:3))
  expect_identical(recipe$fun, "base::%in%")
  expect_identical(materializeJaspPlotRecipe(recipe), c(FALSE, TRUE, TRUE))
})

test_that("plot recipes reject functions without a namespace binding", {
  expect_error(createJaspPlotRecipe(function(x) x), "not defined in a package namespace")
  expect_error(createJaspPlotRecipe(sum), "non-primitive function")
  unbound <- function(x) x
  environment(unbound) <- asNamespace("jaspGraphs")
  expect_error(createJaspPlotRecipe(unbound), "no matching namespace binding")
  for (fun in list(NA_character_, "", character(), c("stats::median", "stats::mean")))
    expect_error(createJaspPlotRecipe(fun), "single non-empty function reference")
})

test_that("plot recipe edit options can be stored and reset", {
  recipe <- createJaspPlotRecipe(
    "jaspGraphs::plotQQnorm",
    list(residuals = stats::rnorm(20))
  )
  options <- plotEditingOptions(recipe)
  options$xAxis$settings$title <- "Edited x"

  edited <- plotEditing(recipe, options)
  expect_false(edited$editOptions$resetPlot)
  expect_identical(edited$editOptions[names(options)], options)
  expect_true(ggplot2::is_ggplot(materializeJaspPlotRecipe(edited)))

  reset <- plotEditing(edited, list(resetPlot = TRUE))
  expect_null(reset$editOptions)
})

test_that("matrix recipes preserve labelled layouts and empty cells on redraw", {
  panel <- createJaspPlotRecipe(plotQQnorm, list(residuals = seq(-2, 2, length.out = 20)))
  plots <- matrix(list(panel, NULL, list(), panel), 2L,
                  dimnames = list(c("R1", "R2"), c("C1", "C2")))
  recipe <- createJaspPlotRecipe(ggMatrixPlot, list(plotList = plots, widths = c(1, 2), heights = c(2, 1)))
  expect_identical(unserialize(serialize(recipe, NULL)), recipe)

  actual <- materializeJaspPlotRecipe(recipe)
  expect_s3_class(actual, "jaspMatrixPlot")
  drawn <- materializeJaspPlotRecipe(panel)
  plots[] <- list(drawn, NULL, list(), drawn)
  expected <- ggMatrixPlot(plots, widths = c(1, 2), heights = c(2, 1))
  expect_equal(actual$plotArgs, expected$plotArgs)
  buildPanels <- function(matrixPlot) lapply(matrixPlot$subplots, ggplot2::layer_data)
  expect_equal(buildPanels(actual), buildPanels(expected))

  plots[[1L, 1L]] <- panel
  mixed <- ggMatrixPlot(plots, widths = c(1, 2), heights = c(2, 1))
  expect_equal(mixed$plotArgs, expected$plotArgs)
  expect_equal(buildPanels(mixed), buildPanels(expected))

  recipe <- createJaspPlotRecipe(ggMatrixPlot, list(plotList = list(panel, NULL), layout = matrix(c(2L, 1L), 1L)))
  actual <- materializeJaspPlotRecipe(recipe)
  expect_identical(actual$plotArgs$names, "graph-1-2")
  expect_error(createJaspPlotRecipe(ggMatrixPlot, list(plotList = list(drawn))),
               "cannot contain environments or functions")
  invalid <- createJaspPlotRecipe(stats::median, list(x = 1:3))
  expect_error(ggMatrixPlot(matrix(list(invalid))), "Matrix panel recipes must draw ggplots")
})
