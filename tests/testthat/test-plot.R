test_that("plot methods keep the rows of a matrix 'at' and 'width'", {
  x <- c("A-B" = 0.01, "A-C" = 0.5, "B-C" = 0.01)
  positions <- cbind(bottom = 3:1 - 0.4, center = 3:1, top = 3:1 + 0.4)

  pdf(NULL)
  on.exit(dev.off())
  for (obj in list(multcompLetters(x), multcompTs(x))) {
    for (at in list(positions, positions[, c(1, 3)], positions[, 2, drop = FALSE])) {
      expect_equal(unname(plot(obj, at = at)$at), unname(positions))
    }
    width <- plot(obj, width = matrix(2:1))$width
    expect_equal(unname(width[, "center"]), c(2, 1))
  }
})
