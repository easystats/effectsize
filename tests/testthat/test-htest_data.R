test_that("basic examples", {
  if (getRversion() < "4.1.3") {
    skip_on_os("linux")
  }

  skip_if_not_installed("boot")

  # t.test
  x <- t.test(mpg ~ vs, data = mtcars)
  expect_warning(effectsize(x), "Unable to retrieve data")
  expect_no_warning(effectsize(x, data = mtcars))

  # cor.test
  # no need to specify the data argument
  x <- cor.test(~ qsec + drat, data = mtcars)
  expect_warning(effectsize(x), "'htest' method is not")

  # wilcox.test
  x <- wilcox.test(mpg ~ vs, data = mtcars, exact = FALSE)
  expect_error(effectsize(x), "Unable to retrieve data")
  expect_no_warning(effectsize(x, data = mtcars))

  # friedman.test
  wb <- aggregate(
    warpbreaks$breaks,
    by = list(
      w = warpbreaks$wool,
      t = warpbreaks$tension
    ),
    FUN = mean
  )
  x <- friedman.test(x ~ w | t, data = wb)
  expect_error(effectsize(x), "Unable to retrieve data")
  expect_no_warning(effectsize(x, data = wb))

  # kruskal.test
  airquality2 <- airquality
  airquality2$Month <- as.factor(airquality2$Month)
  airquality2$Ozone <- ifelse(is.na(airquality2$Ozone), 10, airquality2$Ozone)
  x <- kruskal.test(Ozone ~ Month, data = airquality2)
  expect_error(effectsize(x), "Unable to retrieve data")
  expect_no_warning(effectsize(x, data = airquality2))
})

test_that("kruskal.test with numeric groups", {
  # kruskal.test() treats a numeric grouping vector as a factor
  x <- kruskal.test(mtcars$mpg, mtcars$cyl)
  expect_equal(
    effectsize(x, ci = NULL)[[1]],
    rank_epsilon_squared(mpg ~ factor(cyl), data = mtcars, ci = NULL)[[1]],
    tolerance = 1e-10
  )
})

test_that("edge cases", {
  skip_if_not_installed("boot")

  # Example 1
  tt1 <- t.test(mpg ~ I(am + cyl == 4), data = mtcars)
  dd1 <- cohens_d(mpg ~ I(am + cyl == 4), data = mtcars, pooled_sd = FALSE)

  expect_warning(effectsize(tt1), "Unable to retrieve data")
  expect_no_warning(effectsize(tt1, data = mtcars))
  expect_identical(effectsize(tt1, data = mtcars)[[1]], dd1[[1]])

  # Example 2
  dat <- mtcars
  tt2 <- t.test(dat$mpg[dat$am == 1], dat$mpg[dat$am == 0])
  dd2 <- cohens_d(dat$mpg[dat$am == 1], dat$mpg[dat$am == 0], pooled_sd = FALSE)

  rm("dat")
  expect_warning(effectsize(tt2), "Unable to retrieve data")
  expect_no_warning(effectsize(tt2, data = mtcars))

  expect_identical(effectsize(tt2, data = mtcars)[[1]], dd2[[1]])

  # Example 3
  col_y <- "mpg"
  tt3 <- t.test(mtcars[[col_y]])
  dd3 <- cohens_d(mtcars[[col_y]])

  rm("col_y")
  expect_warning(effectsize(tt3), "Unable to retrieve data")
  expect_no_warning(effectsize(tt3, data = mtcars))
  expect_identical(effectsize(tt3, data = mtcars)[[1]], dd3[[1]])

  # Example 4
  tt4 <- t.test(mpg ~ as.factor(am), data = mtcars)

  expect_warning(effectsize(tt4), "Unable to retrieve data")
  expect_no_warning(effectsize(tt4, data = mtcars))

  # wilcox.test
  x <- wilcox.test(mpg ~ as.factor(vs), data = mtcars, exact = FALSE)
  expect_error(effectsize(x), "Unable to retrieve data")
  expect_no_warning(effectsize(x, data = mtcars))

  # friedman.test does not allow formula modifiers, skipping

  # kruskal.test
  airquality2 <- airquality
  airquality2$Month <- as.factor(airquality2$Month)
  airquality2$Ozone <- ifelse(is.na(airquality2$Ozone), 10, airquality2$Ozone)
  x <- kruskal.test(Ozone ~ as.factor(Month), data = airquality2)

  expect_error(effectsize(x), "Unable to retrieve data")
  expect_no_warning(effectsize(x, data = airquality2))

  # Paired t-test
  x <- t.test(mpg ~ 1, data = mtcars)
  expect_no_warning(effectsize(x, data = mtcars))

  x <- t.test(Pair(mpg, hp) ~ 1, data = mtcars)
  expect_no_warning(effectsize(x, data = mtcars))
})

test_that("subset and na.action", {
  if (getRversion() < "4.1.3") {
    skip_on_os("linux")
  }

  # t.test
  some_data <- mtcars
  some_data$mpg[1] <- NA

  tt <- t.test(
    mpg ~ am,
    data = some_data,
    alternative = "less",
    mu = 1,
    var.equal = TRUE,
    subset = cyl == 4,
    na.action = na.omit
  )

  d1 <- effectsize(
    tt,
    data = some_data,
    alternative = "less",
    mu = 1,
    var.equal = TRUE,
    subset = cyl == 4,
    na.action = na.omit
  )

  d2 <- cohens_d(
    mpg ~ am,
    data = some_data,
    alternative = "less",
    mu = 1,
    pooled_sd = TRUE,
    subset = cyl == 4,
    na.action = na.omit
  )

  expect_equal(d1, d2, ignore_attr = TRUE)

  # Paired t.test with formula
  sleep2 <- reshape(sleep, direction = "wide", idvar = "ID", timevar = "group")
  sleep2$ID <- as.numeric(sleep2$ID)
  sleep2$extra.2[1] <- NA

  tt_paired <- t.test(
    Pair(extra.1, extra.2) ~ 1,
    data = sleep2,
    alternative = "less",
    var.equal = TRUE,
    subset = ID > 3,
    na.action = na.omit
  )

  d1_paired <- effectsize(
    tt_paired,
    data = sleep2,
    alternative = "less",
    var.equal = TRUE,
    subset = ID > 3,
    na.action = na.omit
  )

  d2_paired <- cohens_d(
    tt_paired,
    data = sleep2,
    alternative = "less",
    paired = TRUE,
    var.equal = TRUE,
    subset = ID > 3,
    na.action = na.omit
  )

  expect_identical(d1_paired, d2_paired)

  # wilcox.test
  x <- wilcox.test(
    mpg ~ vs,
    data = some_data,
    alternative = "less",
    mu = 1,
    var.equal = TRUE,
    subset = cyl == 4,
    na.action = na.omit,
    exact = FALSE
  )

  d1 <- effectsize(
    x,
    data = some_data,
    alternative = "less",
    mu = 1,
    var.equal = TRUE,
    subset = cyl == 4,
    na.action = na.omit
  )

  d2 <- rank_biserial(
    mpg ~ vs,
    data = some_data,
    alternative = "less",
    mu = 1,
    pooled_sd = TRUE,
    subset = cyl == 4,
    na.action = na.omit
  )

  expect_equal(d1, d2, ignore_attr = TRUE)

  # friedman.test
  wb <- aggregate(
    warpbreaks$breaks,
    by = list(
      w = warpbreaks$wool,
      t = warpbreaks$tension
    ),
    FUN = mean
  )
  new_row <- data.frame(w = "B", t = "H", x = 99, stringsAsFactors = FALSE)
  wb <- rbind(wb, wb[6, ], new_row)
  wb$x[7] <- NA

  x <- friedman.test(
    x ~ w | t,
    data = wb,
    subset = x < 99,
    na.action = na.omit
  )

  d1 <- effectsize(
    x,
    data = wb,
    subset = x < 99,
    na.action = na.omit
  )

  d2 <- kendalls_w(
    x ~ w | t,
    data = wb,
    subset = x < 99,
    na.action = na.omit
  )

  expect_equal(d1, d2, ignore_attr = FALSE)

  # kruskal.test
  airquality2 <- airquality
  airquality2$Month <- as.factor(airquality2$Month)
  airquality2$Ozone <- ifelse(is.na(airquality2$Ozone), 10, airquality2$Ozone)

  x <- kruskal.test(
    Ozone ~ Month,
    data = airquality2,
    subset = Month != 5,
    na.action = na.omit
  )

  set.seed(42)
  d1 <- effectsize(
    x,
    data = airquality2,
    alternative = "less",
    subset = Month != 5,
    na.action = na.omit
  )

  set.seed(42)
  d2 <- rank_epsilon_squared(
    Ozone ~ Month,
    data = airquality2,
    alternative = "less",
    subset = Month != 5,
    na.action = na.omit
  )

  expect_equal(d1, d2, ignore_attr = TRUE)

  # subset and na.omit arguments do not apply to square bracket subsetting
  # using the S3 method instead of the formula interface because no other
  # dataframe is provided on which to do the subsetting. So no test is
  # necessary here.

  # paired t-test with formula
  # Removing this test because paired t-test with formula isn't supported anymore
  #
  # before <- c(200.1, 190.9, 192.7, 213, 241.4, 196.9, 172.2, 185.5, NA, 999)
  # after <- c(392.9, 393.2, 345.1, 393, 434, 427.9, 422, 383.9, NA, 999)
  # my_data <- data.frame(
  #   group = rep(c("before", "after"), each = 10),
  #   weight = c(before, after),
  #   stringsAsFactors = FALSE
  # )
  #
  # res <- t.test(weight ~ group,
  #   data = my_data, paired = TRUE,
  #   alternative = "less", na.omit = TRUE
  # )
  #
  # d1 <- effectsize(
  #   res,
  #   data = my_data,
  #   subset = weight < 999,
  #   na.action = na.omit
  # )
  #
  # d2 <- cohens_d(weight ~ group,
  #   data = my_data,
  #   paired = TRUE,
  #   alternative = "less",
  #   subset = weight < 999,
  #   na.action = na.omit
  # )
  #
  # expect_equal(d1, d2, ignore_attr = TRUE)
})

test_that("data argument with other arguments and names with 'and' or 'by'", {
  # friedman.test: `ci` must not be added to the model frame
  wb <- aggregate(
    warpbreaks$breaks,
    by = list(
      w = warpbreaks$wool,
      t = warpbreaks$tension
    ),
    FUN = mean
  )
  x <- friedman.test(x ~ w | t, data = wb)
  expect_equal(
    effectsize(x, data = wb, ci = 0.9, verbose = FALSE)[[1]],
    kendalls_w(x ~ w | t, data = wb, ci = 0.9, verbose = FALSE)[[1]],
    tolerance = 1e-10
  )

  # variable names that contain "and" or "by"
  d <- data.frame(standby = mtcars$mpg, brand = mtcars$am)
  x <- wilcox.test(standby ~ brand, data = d, exact = FALSE)
  expect_equal(
    effectsize(x, data = d, ci = NULL)[[1]],
    rank_biserial(standby ~ brand, data = d, ci = NULL)[[1]],
    tolerance = 1e-10
  )
})

test_that("subset of a grouping variable with more than two levels", {
  tt <- t.test(mpg ~ gear, data = mtcars, subset = gear != 5)
  expect_equal(
    effectsize(tt, data = mtcars, subset = gear != 5, verbose = FALSE),
    cohens_d(
      mpg ~ gear,
      data = subset(mtcars, gear != 5),
      pooled_sd = FALSE,
      verbose = FALSE
    ),
    ignore_attr = TRUE
  )

  wt <- wilcox.test(mpg ~ gear, mtcars, subset = gear != 5, exact = FALSE)
  expect_equal(
    effectsize(wt, data = mtcars, subset = gear != 5, verbose = FALSE),
    rank_biserial(
      mpg ~ gear,
      data = subset(mtcars, gear != 5),
      verbose = FALSE
    ),
    ignore_attr = TRUE
  )
})

test_that("paired tests with missing data", {
  # different pairs are incomplete in each of the two samples
  sleep_na <<- reshape(
    sleep,
    direction = "wide",
    idvar = "ID",
    timevar = "group"
  )
  sleep_na$extra.1[2] <<- NA
  sleep_na$extra.2[9] <<- NA
  # more missing values in one of the samples
  sleep_na2 <<- sleep_na
  sleep_na2$extra.1[5] <<- NA
  on.exit(rm(sleep_na, sleep_na2, envir = globalenv()))

  tt <- list(
    t.test(sleep_na$extra.1, sleep_na$extra.2, paired = TRUE),
    t.test(sleep_na2$extra.1, sleep_na2$extra.2, paired = TRUE)
  )
  wt <- list(
    wilcox.test(
      sleep_na$extra.1,
      sleep_na$extra.2,
      paired = TRUE,
      exact = FALSE
    ),
    wilcox.test(
      sleep_na2$extra.1,
      sleep_na2$extra.2,
      paired = TRUE,
      exact = FALSE
    )
  )

  dats <- list(sleep_na, sleep_na2)
  for (i in 1:2) {
    x <- dats[[i]]$extra.1
    y <- dats[[i]]$extra.2

    d <- effectsize(tt[[i]], verbose = FALSE)
    # d_z = t / sqrt(n)
    expect_equal(
      d$Cohens_d,
      unname(tt[[i]]$statistic / sqrt(tt[[i]]$parameter + 1))
    )
    expect_equal(
      d,
      cohens_d(x, y, paired = TRUE, verbose = FALSE),
      ignore_attr = TRUE
    )
    expect_equal(
      effectsize(tt[[i]], type = "rm_av"),
      rm_d(x, y, method = "av"),
      ignore_attr = TRUE
    )
    expect_equal(
      effectsize(wt[[i]], verbose = FALSE),
      rank_biserial(x, y, paired = TRUE, verbose = FALSE),
      ignore_attr = TRUE
    )
  }
})

test_that("paired tests with Pair() and the data argument", {
  sleep_wide <- reshape(
    sleep,
    direction = "wide",
    idvar = "ID",
    timevar = "group"
  )
  sleep_miss <- sleep_wide
  sleep_miss$extra.1[2] <- NA
  sleep_miss$extra.2[9] <- NA

  for (dat in list(sleep_wide, sleep_miss)) {
    tt <- t.test(Pair(extra.1, extra.2) ~ 1, data = dat)
    d <- effectsize(tt, data = dat, verbose = FALSE)
    # d_z = t / sqrt(n)
    expect_equal(d$Cohens_d, unname(tt$statistic / sqrt(tt$parameter + 1)))
    expect_equal(
      d,
      cohens_d(dat$extra.1, dat$extra.2, paired = TRUE, verbose = FALSE),
      ignore_attr = TRUE
    )
    expect_equal(
      effectsize(tt, data = dat, type = "rm_av"),
      rm_d(dat$extra.1, dat$extra.2, method = "av"),
      ignore_attr = TRUE
    )

    wt <- wilcox.test(Pair(extra.1, extra.2) ~ 1, data = dat, exact = FALSE)
    expect_equal(
      effectsize(wt, data = dat, verbose = FALSE),
      rank_biserial(
        dat$extra.1,
        dat$extra.2,
        paired = TRUE,
        verbose = FALSE
      ),
      ignore_attr = TRUE
    )
  }
})


test_that("missing values (outside data=)", {
  ## Independent sample
  y <<- rnorm(12)
  g <<- c(rep(letters[1:2], each = 5), NA, NA)
  tt <- t.test(y ~ g, var.equal = TRUE)

  expect_equal(
    effectsize(tt),
    cohens_d(y ~ g, verbose = FALSE),
    ignore_attr = TRUE
  )

  ## Paired sample (#774)
  set.seed(3)
  b <- rnorm(40, 50, 10)
  pre <- b + rnorm(40, 0, 3)
  post <- b + 3 + rnorm(40, 0, 3)
  pre[c(4, 20)] <- NA
  post[c(11, 33)] <- NA
  pre <<- pre
  post <<- post

  tt <- t.test(post, pre, paired = TRUE)
  expect_equal(
    effectsize(tt),
    cohens_d(post, pre, paired = TRUE, verbose = FALSE),
    ignore_attr = TRUE
  )

  ww <- wilcox.test(post, pre, paired = TRUE)
  expect_equal(
    effectsize(ww),
    rank_biserial(post, pre, paired = TRUE, verbose = FALSE),
    ignore_attr = TRUE
  )

  PP <<- Pair(post, pre)
  tt2 <- t.test(PP ~ 1)
  expect_equal(effectsize(tt2), effectsize(tt), ignore_attr = TRUE)
  ww2 <- wilcox.test(PP ~ 1)
  expect_equal(effectsize(ww2), effectsize(ww), ignore_attr = TRUE)
})

test_that("missing values (inside data=)", {
  ## Independent sample
  df <- data.frame(
    y = rnorm(12),
    g = c(rep(letters[1:2], each = 5), NA, NA)
  )
  tt <- t.test(y ~ g, data = df, var.equal = TRUE)

  expect_equal(
    effectsize(tt, data = df),
    cohens_d(y ~ g, data = df, verbose = FALSE),
    ignore_attr = TRUE
  )

  ## Paired sample (#774)
  set.seed(3)
  df <- data.frame(
    pre = rnorm(40, 50, 10) + rnorm(40, 0, 3),
    post = rnorm(40, 50, 10) + 3 + rnorm(40, 0, 3)
  )
  df$pre[c(4, 20)] <- NA
  df$post[c(11, 33)] <- NA

  tt <- t.test(Pair(post, pre) ~ 1, data = df)
  expect_equal(
    effectsize(tt, data = df),
    cohens_d(Pair(post, pre) ~ 1, data = df, verbose = FALSE),
    ignore_attr = TRUE
  )

  ww <- wilcox.test(Pair(post, pre) ~ 1, data = df)
  expect_equal(
    effectsize(ww, data = df),
    rank_biserial(Pair(post, pre) ~ 1, data = df, verbose = FALSE),
    ignore_attr = TRUE
  )

  df$PP <- Pair(df$post, df$pre)
  tt2 <- t.test(PP ~ 1, data = df)
  expect_equal(
    effectsize(tt2, data = df),
    effectsize(tt, data = df),
    ignore_attr = TRUE
  )
  ww2 <- wilcox.test(PP ~ 1, data = df)
  expect_equal(
    effectsize(ww2, data = df),
    effectsize(ww, data = df),
    ignore_attr = TRUE
  )
})

test_that("data= is used over objects with the same names", {
  df <- data.frame(
    y = c(1, 2, 4, 6, 5, 8, 9, 12, 11),
    g = rep(c("a", "b", "c"), 3),
    id = gl(3, 3)
  )
  df2 <- df[df$g != "c", ]

  y <<- c(3, 1, 2, 9, 7, 8, 20, 1, 5)
  g <<- rep(c("a", "b", "c"), each = 3)
  id <<- gl(3, 1, 9)
  on.exit(rm(list = c("y", "g", "id"), envir = globalenv()))

  expect_equal(
    effectsize(t.test(y ~ g, data = df2, var.equal = TRUE), data = df2)[[1]],
    cohens_d(df2$y[df2$g == "a"], df2$y[df2$g == "b"])[[1]]
  )
  expect_equal(
    effectsize(t.test(y ~ 1, data = df), data = df)[[1]],
    mean(df$y) / sd(df$y)
  )
  expect_equal(
    effectsize(wilcox.test(y ~ g, data = df2), data = df2)[[1]],
    rank_biserial(df2$y[df2$g == "a"], df2$y[df2$g == "b"])[[1]]
  )
  expect_equal(
    effectsize(kruskal.test(y ~ g, data = df), data = df)[[1]],
    rank_epsilon_squared(split(df$y, df$g))[[1]]
  )
  expect_equal(
    effectsize(friedman.test(y ~ g | id, data = df), data = df)[[1]],
    kendalls_w(matrix(df$y, 3, byrow = TRUE))[[1]]
  )
})

test_that("data= is not used for samples that are not columns of it", {
  y <<- c(1, 2, 3, 4, 6)
  z <<- c(3, 4, 9, 6, 7)
  ok <<- c(TRUE, TRUE, TRUE, FALSE, FALSE)
  on.exit(rm(list = c("y", "z", "ok"), envir = globalenv()))
  df <- data.frame(y, z, ok)

  tests <- list(
    t.test(y, z, var.equal = TRUE),
    t.test(y[ok]),
    wilcox.test(y, z, exact = FALSE),
    kruskal.test(list(y, z))
  )
  for (tt in tests) {
    set.seed(1)
    expected <- effectsize(tt, verbose = FALSE)
    set.seed(1)
    expect_equal(effectsize(tt, data = df, verbose = FALSE), expected)
  }
})
