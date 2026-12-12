test_that("lavaanPlot draws manifest interactions as separate nodes", {
  data <- data.frame(X = mtcars$wt, M = mtcars$disp / 100, Y = mtcars$mpg)
  fit <- lavaan::sem("Y ~ c*X\nM ~ a*X\nY ~ b*M + M:X", data = data)

  diagram <- lavaanPlot(fit, labels = list("M:X" = "Interaction term"))$x$diagram

  expect_match(diagram, 'X; M; "M:X"; Y', fixed = TRUE)
  expect_match(diagram, 'M->Y "M:X"->Y', fixed = TRUE)
  expect_match(diagram, '"M:X" [label = "Interaction term"]', fixed = TRUE)
})
