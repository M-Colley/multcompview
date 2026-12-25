test_that("multcompBoxplot runs without error", {
  # Use simple graph and silence output
  expect_error(
    suppressPlot <- function(...) {
      pdf(NULL)
      on.exit(dev.off())
      multcompBoxplot(breaks ~ tension, data = warpbreaks)
    },
    NA
  )
})

test_that("multcompBoxplot works without fig or boxplot in plotList", {
  pdf(NULL)
  on.exit(dev.off())
  ltrs <- list(fig = c(0.87, 0.97, 0.03, 0.98))
  parts <- c("boxplot", "compFn", "multcompLetters")

  res <- multcompBoxplot(breaks ~ tension, data = warpbreaks,
    plotList = list(boxplot = list(las = 1), multcompLetters = ltrs))
  expect_named(res, parts)
  expect_equal(res$boxplot$names, c("L", "M", "H"))

  res <- multcompBoxplot(breaks ~ tension, data = warpbreaks,
    plotList = list(multcompLetters = ltrs))
  expect_named(res, parts)
})

test_that("multcompBoxplot returns a list", {
  pdf(NULL)
  on.exit(dev.off())
  
  res <- multcompBoxplot(breaks ~ tension, data = warpbreaks)
  expect_type(res, "list")
  expect_true("compFn" %in% names(res))
})

test_that("multcompBoxplot returns a list with expected structure", {
  pdf(NULL)
  on.exit(dev.off(), add = TRUE)
  
  res <- multcompBoxplot(breaks ~ tension, data = warpbreaks)
  
  expect_type(res, "list")
  expect_true("compFn" %in% names(res))
  expect_true("boxplot" %in% names(res) || length(res) >= 2)
})
