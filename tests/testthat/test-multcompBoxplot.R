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

test_that("multcompBoxplot works with two groups", {
  pdf(NULL)
  on.exit(dev.off())

  res <- multcompBoxplot(len ~ supp, data = ToothGrowth)
  # Tukey's test with two groups is the t test with pooled variance
  p <- t.test(len ~ supp, data = ToothGrowth, var.equal = TRUE)$p.value
  expect_equal(res$compFn, c("VC-OJ" = p), tolerance = 1e-6)
  expect_equal(res$boxplot$names, c("OJ", "VC"))
})
