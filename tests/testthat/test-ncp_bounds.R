test_that(".get_ncp_F() bounds satisfy their definition", {
  # df and df_error include non-integer values. The first case had a lower
  # bound with tail probability 0.931 instead of 0.95 when only optim() was used.
  cases <- list(
    c(f = 4.066534, df = 3.875, df_error = 58.125),
    c(f = 3.2, df = 2, df_error = 30),
    c(f = 7.5, df = 4, df_error = 100),
    c(f = 2.1, df = 1, df_error = 12),
    c(f = 12, df = 2.75, df_error = 40)
  )
  for (case in cases) {
    for (lvl in c(0.8, 0.9, 0.95, 0.99)) {
      probs <- c((1 - lvl) / 2, 1 - (1 - lvl) / 2)
      lambda <- .get_ncp_F(case[["f"]], case[["df"]], case[["df_error"]], lvl)
      expect_lt(lambda[1], lambda[2])
      for (i in 1:2) {
        if (lambda[i] > 0) {
          p <- stats::pf(
            case[["f"]],
            case[["df"]],
            case[["df_error"]],
            ncp = lambda[i]
          )
          expect_lt(abs(p - rev(probs)[i]), 1e-6)
        }
      }
    }
  }
})

test_that(".get_ncp_chi() bounds satisfy their definition", {
  cases <- list(
    c(chisq = 11.5, df = 2),
    c(chisq = 11.9, df = 2),
    c(chisq = 8, df = 1),
    c(chisq = 30, df = 4),
    c(chisq = 5.5, df = 2.5)
  )
  for (case in cases) {
    for (lvl in c(0.8, 0.9, 0.95, 0.99)) {
      probs <- c((1 - lvl) / 2, 1 - (1 - lvl) / 2)
      lambda <- .get_ncp_chi(case[["chisq"]], case[["df"]], lvl)
      expect_lt(lambda[1], lambda[2])
      for (i in 1:2) {
        if (lambda[i] > 0) {
          p <- stats::pchisq(case[["chisq"]], case[["df"]], ncp = lambda[i])
          expect_lt(abs(p - rev(probs)[i]), 1e-6)
        }
      }
    }
  }
})

test_that("noncentrality bounds at 0", {
  # F and chi-square values below the central quantiles give a lower bound of 0
  expect_identical(.get_ncp_F(0.5, 3, 40, 0.9)[1], 0)
  expect_identical(.get_ncp_F(0, 3, 40, 0.9), c(0, 0))
  expect_identical(.get_ncp_chi(1, 3, 0.9)[1], 0)
  expect_identical(.get_ncp_chi(0, 3, 0.9), c(0, 0))
  expect_identical(.get_ncp_F(Inf, 3, 40), c(NA, NA))
})
