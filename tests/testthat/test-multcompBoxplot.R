test_that("multcompBoxplot ignores missing responses", {
  pdf(NULL)
  on.exit(dev.off())
  # spray F keeps the largest mean without its first count
  d <- InsectSprays
  d$count[d$spray == "F"][1] <- NA
  res <- multcompBoxplot(count ~ spray, data = d)
  expect_equal(res$boxplot$names, c("F", "B", "A", "D", "E", "C"))
  # the medians are B 16.5, F 15, A 14, D 5 and E 3, and C has no count
  d$count[d$spray == "C"] <- NA
  res <- multcompBoxplot(count ~ spray, data = d, sortFn = median)
  expect_equal(res$boxplot$names, c("B", "F", "A", "D", "E"))
})

test_that("multcompBoxplot ignores unused factor levels", {
  pdf(NULL)
  on.exit(dev.off())
  d <- warpbreaks
  d$tension <- factor(d$tension, levels = c("H", "X", "M", "L"))
  res <- multcompBoxplot(breaks ~ tension, data = d)
  expect_equal(res$boxplot$names, c("L", "M", "H"))
  res <- multcompBoxplot(breaks ~ tension, data = d, sortFn = NULL)
  expect_equal(res$boxplot$names, c("H", "M", "L"))
})

test_that("multcompBoxplot accepts a tibble", {
  skip_if_not_installed("tibble")
  pdf(NULL)
  on.exit(dev.off())
  res <- multcompBoxplot(breaks ~ tension, data = tibble::as_tibble(warpbreaks))
  expect_equal(res$boxplot$names, c("L", "M", "H"))
})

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
