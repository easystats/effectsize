test_that("contingency table", {
  contingency_table <- as.table(rbind(
    c(762, 327, 468),
    c(484, 239, 477),
    c(484, 239, 477)
  ))
  res <- cramers_v(contingency_table, adjust = FALSE)

  expect_equal(res$Cramers_v, 0.072, tolerance = 0.01)
  expect_equal(res$CI_low, 0.051, tolerance = 0.01)
  expect_equal(res$CI_high, 1, tolerance = 1e-4)

  expect_error(phi(contingency_table), "appropriate")

  expect_equal(
    tschuprows_t(contingency_table, adjust = FALSE),
    res,
    ignore_attr = TRUE
  )

  ## Size does not affect estimate
  xtab <- rbind(
    c(760, 330, 470),
    c(480, 240, 480),
    c(480, 240, 480)
  )

  cv1 <- cramers_v(xtab, adjust = FALSE)
  cv2 <- cramers_v(xtab / 2, adjust = FALSE)

  expect_equal(cv1$Cramers_v, cv2$Cramers_v, tolerance = 1e-4)

  # Upper bound of phi is the ratio between phi / V and sqrt(min(K,L)-1)
  expect_equal(
    cohens_w(xtab, alternative = "greater")$CI_high,
    sqrt(2),
    tolerance = 1e-4
  )
  expect_equal(
    cohens_w(xtab, adjust = FALSE)[[1]] / cramers_v(xtab, adjust = FALSE)[[1]],
    sqrt(2),
    tolerance = 1e-4
  )

  # Tschuprows_t with non-square tables
  xtab <- rbind(
    c(9, 0, 1),
    c(0, 1, 0)
  )
  expect_equal(cramers_v(xtab, adjust = FALSE)[[1]], 1, tolerance = 1e-4)
  expect_lt(
    tschuprows_t(xtab, adjust = FALSE)[[1]],
    cramers_v(xtab, adjust = FALSE)[[1]]
  )
  expect_lt(tschuprows_t(xtab)[[1]], cramers_v(xtab)[[1]])

  ## 2*2 tables return phi and cramers_v
  xtab <- rbind(
    c(760, 330),
    c(480, 240)
  )

  expect_equal(
    cramers_v(xtab, adjust = FALSE)[[1]],
    phi(xtab, adjust = FALSE)[[1]],
    tolerance = 1e-4
  )

  res <- pearsons_c(xtab, adjust = FALSE)
  expect_equal(res[[1]], 0.032, tolerance = 0.01)

  ## 2*2 perfect correlation
  xtab <- rbind(
    c(100, 0),
    c(0, 200)
  )

  V <- cramers_v(xtab, adjust = FALSE)[[1]]
  expect_equal(V, 1, tolerance = 1e-4)
  expect_lt(pearsons_c(xtab)[[1]], V) # C is not perfect

  ## 2*2 0 correlation
  xtab <- rbind(
    c(50, 50),
    c(100, 100)
  )
  expect_equal(cramers_v(xtab, adjust = FALSE)$Cramers_v, 0, tolerance = 1e-5)

  ## Empty rows/columns
  xtab <- rbind(
    c(50, 50, 0),
    c(100, 100, 0)
  )
  expect_error(cramers_v(xtab, adjust = FALSE), "empty")

  ## 0
  xtab <- table(mtcars$am, mtcars$vs)
  phi3 <- phi(xtab, adjust = TRUE)
  expect_equal(phi3$phi_adjusted, 0, tolerance = 1e-4)
  expect_equal(phi3$CI_low, 0, tolerance = 1e-4)
  expect_equal(phi3$CI_high, 1, tolerance = 1e-4)
})


test_that("goodness of fit", {
  expect_error(cramers_v(table(mtcars$cyl)), "goodness")

  w1 <- cohens_w(table(mtcars$cyl), p = c(0.34375, 0.21875, 0.43750))
  w2 <- cohens_w(table(mtcars$cyl), p = c(0.8, 0.1, 0.1), adjust = FALSE)

  Fei1 <- fei(table(mtcars$cyl), p = c(0.34375, 0.21875, 0.43750))
  Fei2 <- fei(table(mtcars$cyl), p = c(0.8, 0.1, 0.1), adjust = FALSE)

  expect_equal(w1[[1]], 0, tolerance = 1e-4)
  expect_lt(w1[[1]], w2[[1]])
  expect_lt(Fei1[[1]], Fei2[[1]])
  expect_lt(Fei2[[1]], w2[[1]])
  expect_equal(w2[[1]] * sqrt(0.1 / 0.9), Fei2[[1]], tolerance = 1e-4)
  expect_lt(w1$CI_low, w2$CI_low)
  expect_lt(w2$CI_low, w2$CI_high)
  expect_equal(w2$CI_high, sqrt(0.9 / 0.1), tolerance = 1e-4)

  C <- pearsons_c(table(mtcars$cyl), p = c(0.8, 0.1, 0.1), adjust = FALSE)
  expect_equal(
    C[[1]],
    sqrt(49.289 / (49.289 + sum(table(mtcars$cyl)))),
    tolerance = 0.001
  )
  expect_equal(C$CI_high, 1, tolerance = 1e-4)

  # some weird exeptions...
  df <- subset(mtcars, am == "0")
  expect_equal(
    cohens_w(table(df$am, df$cyl), adjust = FALSE)[[1]],
    0.64,
    tolerance = 0.01
  )
  expect_equal(
    cohens_w(table(df$am, df$cyl)),
    cohens_w(table(df$cyl)),
    tolerance = 1e-4
  )
  expect_equal(
    cohens_w(table(df$am, df$cyl)),
    cohens_w(table(df$cyl, df$am)),
    tolerance = 1e-4
  )

  # p is a table
  O <- as.table(c(10, 20, 30, 40))
  E_vec <- c(11, 13, 44, 23)
  E_tab <- as.table(E_vec)

  expect_equal(
    cohens_w(O, p = E_vec, rescale.p = TRUE),
    cohens_w(O, p = E_tab, rescale.p = TRUE),
    tolerance = 1e-4
  )
  expect_equal(
    fei(O, p = E_vec, rescale.p = TRUE),
    fei(O, p = E_tab, rescale.p = TRUE),
    tolerance = 1e-4
  )
  expect_equal(
    pearsons_c(O, p = E_vec, rescale.p = TRUE),
    pearsons_c(O, p = E_tab, rescale.p = TRUE),
    tolerance = 1e-4
  )
})

test_that("oddsratio & riskratio", {
  ## Risk ratio
  RCT <- rbind(
    c(30, 71),
    c(100, 50)
  )
  OR <- oddsratio(RCT)
  RR <- riskratio(RCT)
  ARR <- arr(RCT)
  NNT <- nnt(RCT)
  p0 <- RCT[1, 2] / sum(RCT[, 2])

  expect_lt(NNT$CI_low, NNT$CI_high)
  expect_lt(NNT$CI_high, 0)

  NNT_0 <- nnt(RCT / 9.8)
  expect_lt(NNT_0$CI_low, NNT_0$CI_high)
  expect_lt(NNT_0$CI_low, 0)
  expect_gt(NNT_0$CI_high, 0)

  expect_equal(
    oddsratio_to_riskratio(OR$Odds_ratio, p0),
    RR$Risk_ratio,
    tolerance = 1e-4
  )
  expect_equal(
    riskratio_to_oddsratio(RR$Risk_ratio, p0),
    OR$Odds_ratio,
    tolerance = 1e-4
  )
  expect_equal(
    oddsratio_to_arr(OR$Odds_ratio, p0),
    ARR$ARR,
    tolerance = 1e-4
  )

  # verified with PropCIs::riskscoreci
  expect_equal(RR$CI_low, 0.2777954, tolerance = 1e-4)
  expect_equal(RR$CI_high, 0.5567815, tolerance = 1e-4)

  expect_warning(riskratio(RCT, log = TRUE), "log")

  ## OR
  data("mtcars")
  expect_error(oddsratio(mtcars$am, mtcars$cyl), "only")

  mtcars$Ind <- mtcars$cyl > 4

  # confirmed by emmeans
  or <- oddsratio(mtcars$am, mtcars$Ind)
  expect_equal(or[[1]], 0.1171875, tolerance = 0.001)
  expect_equal(or$CI_low, 0.02219195, tolerance = 0.001)
  expect_equal(or$CI_high, 0.6188238, tolerance = 0.001)

  ARR <- arr(mtcars$am, mtcars$Ind)
  expect_equal(ARR[[1]], -0.4891775, tolerance = 0.001)
  expect_equal(ARR$CI_low, -0.8092576, tolerance = 0.001)
  expect_equal(ARR$CI_high, -0.1690974, tolerance = 0.001)

  # fix
  set.seed(111)
  x <- rbinom(10, 1, 0.5)
  y <- rbinom(10, 1, 0.5)

  expect_no_error(NNT <- nnt(x, y))
  expect_equal(NNT[[1]], arr_to_nnt(arr(x, y)[[1]]))
})

test_that("nnt() one-sided CIs invert the finite ARR bound", {
  # ARR > 0 (NNT > 0)
  RCT_pos <- rbind(
    c(100, 50),
    c(30, 71)
  )
  nnt_pos_2s <- nnt(RCT_pos, ci = 0.90, alternative = "two.sided")
  nnt_pos_gt <- nnt(RCT_pos, ci = 0.95, alternative = "greater")
  nnt_pos_lt <- nnt(RCT_pos, ci = 0.95, alternative = "less")
  arr_pos_lt <- arr(RCT_pos, ci = 0.95, alternative = "less")

  expect_equal(nnt_pos_gt$CI_low, 1 / arr_pos_lt$CI_high, tolerance = 1e-12)
  expect_equal(nnt_pos_gt$CI_low, nnt_pos_2s$CI_low, tolerance = 1e-12)
  expect_identical(nnt_pos_gt$CI_high, Inf)
  expect_identical(nnt_pos_lt$CI_low, -Inf)
  expect_equal(nnt_pos_lt$CI_high, nnt_pos_2s$CI_high, tolerance = 1e-12)

  # ARR < 0 (NNT < 0)
  RCT_neg <- rbind(
    c(30, 71),
    c(100, 50)
  )
  nnt_neg_2s <- nnt(RCT_neg, ci = 0.90, alternative = "two.sided")
  nnt_neg_lt <- nnt(RCT_neg, ci = 0.95, alternative = "less")
  nnt_neg_gt <- nnt(RCT_neg, ci = 0.95, alternative = "greater")
  arr_neg_gt <- arr(RCT_neg, ci = 0.95, alternative = "greater")

  expect_identical(nnt_neg_lt$CI_low, -Inf)
  expect_equal(nnt_neg_lt$CI_high, 1 / arr_neg_gt$CI_low, tolerance = 1e-12)
  expect_equal(nnt_neg_lt$CI_high, nnt_neg_2s$CI_high, tolerance = 1e-12)
  expect_equal(nnt_neg_gt$CI_low, nnt_neg_2s$CI_low, tolerance = 1e-12)
  expect_identical(nnt_neg_gt$CI_high, Inf)
})


test_that("fei() for 1D tables", {
  data(Titanic)
  Titanic_xtab <- as.table(apply(Titanic, c(2, 4), sum))
  expect_error(fei(Titanic_xtab))
  testthat::expect_no_error(fei(as.matrix(1:10)))
})

test_that("cohens_w() and pearsons_c() adjust for small-sample bias by default", {
  # Bergsma (2013): phi2_adj = max(0, phi2 - df / (n - 1))
  data("Music_preferences")
  chi <- suppressWarnings(chisq.test(Music_preferences))
  n <- sum(Music_preferences)
  w_ref <- sqrt(max(0, unname(chi$statistic) / n - chi$parameter / (n - 1)))

  w <- cohens_w(Music_preferences)
  expect_equal(w[[1]], unname(w_ref), tolerance = 1e-10)
  expect_identical(colnames(w)[1], "Cohens_w_adjusted")

  c_adj <- pearsons_c(Music_preferences)
  expect_equal(c_adj[[1]], unname(w_ref / sqrt(w_ref^2 + 1)), tolerance = 1e-10)
  expect_identical(colnames(c_adj)[1], "Pearsons_c_adjusted")

  w_raw <- cohens_w(Music_preferences, adjust = FALSE)
  c_raw <- pearsons_c(Music_preferences, adjust = FALSE)
  expect_lt(w[[1]], w_raw[[1]])
  expect_lt(c_adj[[1]], c_raw[[1]])
  expect_identical(colnames(w_raw)[1], "Cohens_w")
  expect_identical(colnames(c_raw)[1], "Pearsons_c")

  converted_c <- chisq_to_pearsons_c(
    unname(chi$statistic),
    n = n,
    nrow = nrow(Music_preferences),
    ncol = ncol(Music_preferences)
  )
  expect_equal(converted_c, c_adj, ignore_attr = TRUE)

  # 2x2: w equals phi
  data("RCT_table")
  expect_identical(
    cohens_w(RCT_table)[[1]],
    phi(RCT_table, adjust = TRUE)[[1]]
  )

  # goodness of fit, df = k - 1; via htest
  data("Smoking_FASD")
  p <- c(0.015, 0.010, 0.975)
  chi <- chisq.test(Smoking_FASD, p = p)
  n <- sum(Smoking_FASD)
  w_ref <- sqrt(max(0, unname(chi$statistic) / n - 2 / (n - 1)))
  expect_equal(
    cohens_w(Smoking_FASD, p = p)[[1]],
    w_ref,
    tolerance = 1e-10
  )
  expect_equal(
    effectsize(chi, type = "cohens_w")[[1]],
    w_ref,
    tolerance = 1e-10
  )
  expect_equal(
    cohens_w(Smoking_FASD, p = p, ci = NULL)[[1]],
    w_ref,
    tolerance = 1e-10
  )
})

test_that("fei() adjusts for small-sample bias by default", {
  # w_adj^2 = max(0, w^2 - df / (n - 1)); Fei = w / sqrt(1 / min(p) - 1)
  data("Smoking_FASD")
  p <- c(0.015, 0.010, 0.975)
  chi <- chisq.test(Smoking_FASD, p = p)
  n <- sum(Smoking_FASD)
  w_ref <- sqrt(max(0, unname(chi$statistic) / n - 2 / (n - 1)))
  fei_ref <- w_ref / sqrt(1 / min(p) - 1)

  Fei <- fei(Smoking_FASD, p = p)
  expect_equal(Fei[[1]], fei_ref, tolerance = 1e-10)
  expect_identical(colnames(Fei)[1], "Fei_adjusted")
  expect_equal(fei(Smoking_FASD, p = p, ci = NULL)[[1]], fei_ref, tolerance = 1e-10)
  expect_equal(effectsize(chi, type = "fei")[[1]], fei_ref, tolerance = 1e-10)

  Fei_raw <- fei(Smoking_FASD, p = p, adjust = FALSE)
  expect_identical(colnames(Fei_raw)[1], "Fei")
  expect_lt(Fei[[1]], Fei_raw[[1]])
  expect_lte(Fei$CI_low, Fei_raw$CI_low)
  expect_identical(Fei$CI_high, 1)

  converted <- chisq_to_fei(
    unname(chi$statistic),
    n = n,
    nrow = 3,
    ncol = 1,
    p = p
  )
  expect_equal(converted, Fei, ignore_attr = TRUE)

  # bounded in [0, 1] when the correction exceeds the estimate
  Fei0 <- fei(table(mtcars$cyl), p = c(0.34375, 0.21875, 0.43750))
  expect_identical(Fei0[[1]], 0)
  expect_gte(Fei0$CI_low, 0)
})

test_that("alternative = NULL uses the default of contingency table effect sizes", {
  xtab <- rbind(c(762, 327, 468), c(484, 239, 477))
  for (fun in list(cramers_v, tschuprows_t, cohens_w, pearsons_c)) {
    expect_identical(
      fun(xtab, alternative = NULL),
      fun(xtab, alternative = "greater")
    )
  }

  expect_identical(
    chisq_to_pearsons_c(21, n = 100, nrow = 2, ncol = 3, alternative = NULL),
    chisq_to_pearsons_c(21, n = 100, nrow = 2, ncol = 3)
  )
})
