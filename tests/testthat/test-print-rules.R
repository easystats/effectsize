test_that("print | rules", {
  skip_on_cran()
  r1 <- rules(1:3, letters[1:4], name = "XX")
  expect_output(print(r1), regexp = "Thresholds")
  expect_output(print(r1), regexp = "<=")
  expect_output(print(r1), regexp = "XX")
  expect_output(
    print(r1, digits = "scientific1"),
    regexp = "2.0e+00",
    fixed = TRUE
  )

  r2 <- rules(c(1, 2, 3.1), letters[1:3], name = "YY")
  expect_output(print(r2), regexp = "Values")
  expect_output(print(r2), regexp = "YY")
  expect_output(print(r2, digits = "signif3"), regexp = "3.1")
  expect_output(
    print(r2, digits = "scientific1"),
    regexp = "1.0e+00",
    fixed = TRUE
  )

  expect_output(print(c(r1, r2)), regexp = "Mixed")
  expect_output(print(c(r1, r1)), regexp = "Thresholds")
  expect_output(print(c(r2, r2)), regexp = "Values")

  expect_output(print(interpret(0, r1)), '"a"')
  expect_output(print(interpret(0, r1)), "XX")
})
