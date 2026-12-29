test_that("bootstrap_es() gives percentile bootstrap CIs (#578)", {
  skip_if_not_installed("boot")

  mt <- mtcars
  mt$am <- factor(mt$am)

  set.seed(1)
  res <- bootstrap_es(mt, cohens_d, mpg ~ am, iterations = 300)
  expect_identical(res$Cohens_d, cohens_d(mpg ~ am, data = mt)$Cohens_d)

  # Reference: boot::boot.ci(type = "perc") on the same resamples
  # (Davison & Hinkley, 1997)
  set.seed(1)
  R <- boot::boot(
    mt,
    function(d, i) cohens_d(mpg ~ am, data = d[i, ], ci = NULL)[[1]],
    R = 300
  )
  ref <- boot::boot.ci(R, conf = 0.95, type = "perc")$percent
  expect_identical(res$CI_low, ref[4])
  expect_identical(res$CI_high, ref[5])
  expect_identical(attr(res, "ci_method")$method, "percentile bootstrap")
  expect_lt(res$CI_low, res$Cohens_d)
  expect_lt(res$Cohens_d, res$CI_high)

  # `ci` and `alternative` set the bootstrap CI
  res1 <- bootstrap_es(
    mt,
    cohens_d,
    mpg ~ am,
    ci = 0.9,
    alternative = "greater",
    iterations = 100
  )
  expect_identical(res1$CI, 0.9)
  expect_identical(res1$CI_high, Inf)
  res0 <- bootstrap_es(mt, cohens_d, mpg ~ am, ci = NULL)
  expect_false("CI_low" %in% colnames(res0))

  # functions without a `ci` argument that return a number
  res2 <- bootstrap_es(
    mt,
    function(data) cor(data$mpg, data$wt),
    iterations = 100
  )
  expect_identical(res2[[1]], cor(mt$mpg, mt$wt))
  expect_true(all(c("CI_low", "CI_high") %in% colnames(res2)))
})

test_that("bootstrap_es() resamples within strata (#578)", {
  skip_if_not_installed("boot")

  mt <- mtcars
  mt$am <- factor(mt$am)
  n_per_group <- function(data, ci = NULL) sum(data$am == "1")

  # the group sizes are fixed, so every resample has the same count
  res <- bootstrap_es(mt, n_per_group, strata = "am", iterations = 50)
  n_am <- as.double(sum(mt$am == "1"))
  expect_identical(c(res$CI_low, res$CI_high), c(n_am, n_am))

  # the same resamples as boot::boot() with strata
  set.seed(2)
  res <- bootstrap_es(mt, cohens_d, mpg ~ am, strata = "am", iterations = 200)
  set.seed(2)
  R <- boot::boot(
    mt,
    function(d, i) cohens_d(mpg ~ am, data = d[i, ], ci = NULL)[[1]],
    R = 200,
    strata = as.integer(mt$am)
  )
  ref <- boot::boot.ci(R, conf = 0.95, type = "perc")$percent
  expect_identical(c(res$CI_low, res$CI_high), ref[4:5])
})

test_that("bootstrap_es() resamples levels of `group` (#578)", {
  skip_if_not_installed("boot")

  mt <- mtcars
  mt$am <- factor(mt$am)

  # one row per level: the same resamples as resampling rows
  mt$id <- sprintf("%02d", seq_len(nrow(mt)))
  set.seed(3)
  res_rows <- bootstrap_es(
    mt,
    cohens_d,
    mpg ~ am,
    strata = "am",
    iterations = 100
  )
  set.seed(3)
  res_group <- bootstrap_es(
    mt,
    cohens_d,
    mpg ~ am,
    group = "id",
    strata = "am",
    iterations = 100
  )
  expect_identical(res_group$CI_low, res_rows$CI_low)
  expect_identical(res_group$CI_high, res_rows$CI_high)

  # a level keeps all its rows, and a level sampled twice is relabeled
  d <- data.frame(id = rep(1:5, each = 3), x = 1:15)
  n_units <- function(data, ci = NULL) length(unique(data$id))
  n_rows <- function(data, ci = NULL) nrow(data)
  res <- bootstrap_es(d, n_units, group = "id", iterations = 50)
  expect_identical(c(res$CI_low, res$CI_high), c(5, 5))
  res <- bootstrap_es(d, n_rows, group = "id", iterations = 50)
  expect_identical(c(res$CI_low, res$CI_high), c(15, 15))

  # repeated measures: participants are resampled with all their trials
  data("rouder2016")
  set.seed(4)
  res <- bootstrap_es(
    rouder2016,
    repeated_measures_d,
    rt ~ cond | id,
    verbose = FALSE,
    group = "id",
    iterations = 100
  )
  expect_identical(
    res$d_rm,
    repeated_measures_d(rt ~ cond | id, data = rouder2016, verbose = FALSE)$d_rm
  )
  expect_lt(res$CI_low, res$d_rm)
  expect_lt(res$d_rm, res$CI_high)
})

test_that("bootstrap_es() checks its input (#578)", {
  skip_if_not_installed("boot")

  mt <- mtcars
  mt$am <- factor(mt$am)
  expect_error(bootstrap_es(mt, cohens_d, mpg ~ am, group = "id"), "not found")
  expect_error(
    bootstrap_es(mt, function(data, ci = NULL) c(1, 2)),
    "single effect size"
  )
  # a level of `group` in two strata
  mt$id <- rep(1:16, 2)
  expect_error(
    bootstrap_es(mt, cohens_d, mpg ~ am, group = "id", strata = "am"),
    "single level of `strata`"
  )
})

test_that("bootstrap_es() allows one `group` variable (#578)", {
  skip_if_not_installed("boot")

  d <- expand.grid(s = factor(1:5), i = factor(1:4))
  d$y <- seq_len(nrow(d))
  expect_error(
    bootstrap_es(d, function(data) mean(data$y), group = c("s", "i")),
    "highest level"
  )
})

test_that("bootstrap_es() drops rows with missing `group` or `strata` (#578)", {
  skip_if_not_installed("boot")

  mt <- mtcars
  mt$am <- factor(mt$am)
  mt$id <- rep(1:16, each = 2)
  mt$am[1:3] <- NA
  complete <- mt[-(1:3), ]

  # same result as the data without these rows
  run <- function() bootstrap_es(mt, cohens_d, mpg ~ am, strata = "am", iterations = 100)
  expect_message(run(), "Dropped 3 row")
  set.seed(1)
  res <- suppressMessages(run())
  set.seed(1)
  ref <- bootstrap_es(complete, cohens_d, mpg ~ am, strata = "am", iterations = 100)
  expect_identical(res, ref)

  # the estimate and the resamples use the same rows
  mt$id[1:3] <- NA
  run <- function() bootstrap_es(mt, function(data) nrow(data), group = "id", iterations = 50)
  expect_message(run(), "Dropped 3 row")
  res <- suppressMessages(run())
  expect_identical(res[[1]], as.double(nrow(complete)))
  # 15 units, of which one has a single row (row 4)
  expect_gte(res$CI_low, 15)
  expect_lte(res$CI_high, 30)
})
