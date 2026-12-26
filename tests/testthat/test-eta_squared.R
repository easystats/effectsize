test_that("alternative = NULL", {
  m <- aov(mpg ~ factor(cyl) + hp, mtcars)
  expect_equal(
    eta_squared(m),
    eta_squared(m, alternative = NULL)
  )
})

# anova() -----------------------------------------------------------------
test_that("anova()", {
  # Make minimal ANOVA table
  mod <- anova(lm(mpg ~ cyl + hp, mtcars))

  mod1 <- mod
  mod1$DenDF <- mod1$Df[nrow(mod1)]
  mod1 <- mod1[-nrow(mod1), ]

  expect_error(eta_squared(mod1), regexp = NA)
  expect_equal(
    eta_squared(mod1)[, -1],
    F_to_eta2(mod1[["F value"]], mod1$Df, mod1$DenDF),
    ignore_attr = TRUE
  )
  expect_warning(eta_squared(mod1, partial = FALSE), "partial")
  expect_warning(eta_squared(mod1, generalized = TRUE), "Generalized")

  mod2 <- mod1
  mod2$`F value` <- NULL
  expect_error(eta_squared(mod2), "does not")
})

# aov ---------------------------------------------------------------------
test_that("aov", {
  df <- iris
  df$Sepal.Big <- ifelse(df$Sepal.Width >= 3, "Yes", "No")

  fit <- aov(Sepal.Length ~ Species * Sepal.Big, df)

  # eta
  expect_equal(
    eta_squared(fit, partial = FALSE, verbose = FALSE)$Eta2,
    c(0.618, 0.046, 0.000),
    tolerance = 0.01
  )
  expect_equal(
    eta_squared(fit, partial = TRUE, verbose = FALSE)$Eta2_partial,
    c(0.649, 0.121, 0.001),
    tolerance = 0.01
  )

  # omega
  expect_equal(
    omega_squared(fit, partial = FALSE, verbose = FALSE)$Omega2,
    c(0.612, 0.043, 0),
    tolerance = 0.01
  )
  expect_equal(
    omega_squared(fit, partial = TRUE, verbose = FALSE)$Omega2_partial,
    c(0.638, 0.112, 0),
    tolerance = 0.01
  )

  # epsilon
  expect_equal(
    epsilon_squared(fit, partial = FALSE, verbose = FALSE)$Epsilon2,
    c(0.614, 0.044, 0),
    tolerance = 0.001
  )
  expect_equal(
    epsilon_squared(fit, partial = TRUE, verbose = FALSE)$Epsilon2_partial,
    c(0.644, 0.115, 0),
    tolerance = 0.01
  )

  # Cohen's f/f2
  expect_equal(
    cohens_f_squared(fit, partial = FALSE, verbose = FALSE)$Cohens_f2,
    c(1.623, 0.049, 0.000),
    tolerance = 0.001
  )
  expect_equal(
    cohens_f_squared(fit, partial = TRUE, verbose = FALSE)$Cohens_f2_partial,
    c(1.850, 0.139, 0.001),
    tolerance = 0.001
  )
  expect_equal(
    cohens_f(fit, partial = FALSE, verbose = FALSE)$Cohens_f,
    c(1.273, 0.220, 0.021),
    tolerance = 0.01
  )
  expect_equal(
    cohens_f(fit, partial = TRUE, verbose = FALSE)$Cohens_f_partial,
    c(1.360, 0.373, 0.036),
    tolerance = 0.001
  )
  # Warn of deprecated squared argument
  expect_warning(cohens_f(fit, squared = TRUE), "cohens_f_squared()")
  expect_warning(cohens_f_squared(fit, squared = FALSE), "cohens_f()")

  #### One way-between
  expect_message(eta_squared(aov(mpg ~ factor(gear), mtcars)))
  expect_message(eta_squared(aov(mpg ~ factor(gear) + am, mtcars)), regexp = NA)

  #### Alternative
  m <<- aov(mpg ~ factor(gear) + am, mtcars)
  et1 <- eta_squared(m)
  et2 <- eta_squared(m, ci = 0.9, alternative = "two.sided")
  expect_equal(et1$CI_low, et2$CI_low)

  ### parameters:
  expect_equal(
    eta_squared(parameters::model_parameters(m)),
    eta_squared(m)
  )
})


# aovlist -----------------------------------------------------------------
test_that("aovlist", {
  skip_on_cran()
  df <- iris
  df$Sepal.Big <- ifelse(df$Sepal.Width >= 3, "Yes", "No")

  model <<- aov(Sepal.Length ~ Sepal.Big + Error(Species), data = df)

  res <- eta_squared(model, partial = TRUE)
  expect_true(all(c("Group", "Parameter") %in% colnames(res)))
  expect_equal(res$Eta2_partial, c(0.4472423, 0.1217329), tolerance = 0.001)
  expect_equal(
    eta_squared(model, partial = FALSE)$Eta2,
    c(0.27671136, 0.04641607),
    tolerance = 0.001
  )

  res <- omega_squared(model, partial = TRUE)
  expect_true(all(c("Group", "Parameter") %in% colnames(res)))
  expect_equal(res$Omega2_partial, c(0, 0.04141846), tolerance = 0.001)
  expect_equal(
    omega_squared(model, partial = FALSE)$Omega2,
    c(0, 0.03287821),
    tolerance = 0.001
  )

  res <- epsilon_squared(model, partial = TRUE)
  expect_true(all(c("Group", "Parameter") %in% colnames(res)))
  expect_equal(res$Epsilon2_partial, c(0, 0.1157174), tolerance = 0.001)
  expect_equal(
    epsilon_squared(model, partial = FALSE)$Epsilon2,
    c(0, 0.04412238),
    tolerance = 0.001
  )

  expect_equal(
    eta_squared(parameters::model_parameters(model)),
    eta_squared(model)
  )

  skip_if_not_installed("afex")
  # non-partial Eta2 should be the same for aov and aovlist
  data(obk.long, package = "afex")
  suppressMessages({
    model <- afex::aov_car(
      value ~ treatment * gender + Error(id / (phase * hour)),
      data = obk.long,
      observed = "gender",
      include_aov = TRUE
    )
  })

  model2 <- aov(
    value ~ treatment * gender * phase * hour,
    data = model$data$long,
    contrasts = list(
      treatment = contr.sum,
      gender = contr.sum,
      phase = contr.sum,
      hour = contr.sum
    )
  )

  a1 <- eta_squared(model2, partial = FALSE)
  a2 <- eta_squared(model$aov, partial = FALSE)

  rownames(a1) <- a1$Parameter
  rownames(a2) <- a2$Parameter

  expect_equal(
    a1[a1$Parameter, "Eta2"],
    a2[a1$Parameter, "Eta2"]
  )
})

# mlm / anova table -------------------------------------------------------
test_that("mlm / anova table", {
  data("mtcars")
  mtcars$am_f <- factor(mtcars$am)
  mtcars$cyl_f <- factor(mtcars$cyl)

  mod <- lm(cbind(mpg, qsec) ~ am_f * cyl_f, data = mtcars)
  m1 <- lm(mpg ~ am_f * cyl_f, data = mtcars)
  m2 <- lm(qsec ~ am_f * cyl_f, data = mtcars)

  expect_equal(
    eta_squared(mod)$Eta2_partial[1:3],
    eta_squared(m1)$Eta2_partial
  )

  expect_equal(
    eta_squared(mod)$Eta2_partial[4:6],
    eta_squared(m2)$Eta2_partial
  )

  expect_equal(
    eta_squared(mod, partial = FALSE)$Eta2[1:3],
    eta_squared(m1, partial = FALSE)$Eta2
  )

  expect_equal(
    eta_squared(mod, partial = FALSE)$Eta2[4:6],
    eta_squared(m2, partial = FALSE)$Eta2
  )

  # MANOVA table
  mod <- manova(cbind(mpg, qsec) ~ am_f * cyl_f, data = mtcars)
  expect_identical(nrow(eta_squared(mod)), 3L)

  # Row order
  fit <- lm(cbind(mpg, disp, hp) ~ factor(cyl), data = mtcars)
  out <- eta_squared(fit, partial = FALSE, ci = NULL)
  expect_equal(as.character(out$Response), c("mpg", "disp", "hp"))
})


# Cohen's f - R2 change ---------------------------------------------------
test_that("Cohen's f - R2 change", {
  data(hardlyworking)
  m1 <- lm(salary ~ xtra_hours, data = hardlyworking)
  m2 <- lm(salary ~ xtra_hours + n_comps, data = hardlyworking)

  fsD <- cohens_f_squared(m1, model2 = m2)[, 1:4]
  fs <- cohens_f_squared(m2, verbose = FALSE)[-1, -1] # this ONLY works because of the default type-I errors!!!!
  rownames(fsD) <- rownames(fs) <- 1
  expect_equal(fsD, fs, tolerance = 0.01, ignore_attr = TRUE)

  fsD <- cohens_f_squared(m1, model2 = m2)
  R2_1 <- performance::r2(m1)[[1]]
  R2_2 <- performance::r2(m2)[[1]]
  expect_equal(
    fsD$Cohens_f2_partial,
    unname((R2_2 - R2_1) / (1 - R2_2))
  )
})

test_that("cohens_f() and cohens_f_squared() forward generalized", {
  df <- mtcars
  df$am_f <- factor(df$am)
  df$cyl_f <- factor(df$cyl)
  mod <- aov(mpg ~ am_f * cyl_f, data = df)

  eta_gen <- eta_squared(mod, generalized = "cyl_f", verbose = FALSE)
  f_gen <- cohens_f(mod, generalized = "cyl_f", verbose = FALSE)
  f2_gen <- cohens_f_squared(mod, generalized = "cyl_f", verbose = FALSE)

  expect_equal(f_gen$Cohens_f, eta2_to_f(eta_gen$Eta2_generalized))
  expect_equal(f2_gen$Cohens_f2, eta2_to_f2(eta_gen$Eta2_generalized))
  # no CIs for generalized indices
  expect_true(all(is.na(c(f_gen$CI_low, f_gen$CI_high))))
  expect_true(all(is.na(c(f2_gen$CI_low, f2_gen$CI_high))))
})

# generalized Eta -------------------------------------------------------------
test_that("generalized | between", {
  skip_if_not_installed("afex")
  skip_if_not_installed("car")

  data(obk.long, package = "afex")
  suppressMessages(suppressWarnings(
    m <- afex::aov_car(
      value ~ treatment * gender + Error(id),
      data = obk.long,
      observed = "gender",
      include_aov = TRUE
    )
  ))

  Aov <- car::Anova(m$aov, type = 3)

  expect_equal(
    anova(m, es = "ges", observed = NULL)$ges,
    eta_squared(Aov, generalized = TRUE, verbose = FALSE)$Eta2_generalized
  )

  expect_equal(
    anova(m, es = "ges", observed = "gender")$ges,
    eta_squared(Aov, generalized = "gender", verbose = FALSE)$Eta2_generalized
  )

  # in a completely between design, with all measured,
  # all are equal to total
  expect_equal(
    eta_squared(Aov, generalized = c("gender", "treatment"), verbose = FALSE)[[
      2
    ]],
    eta_squared(Aov, partial = FALSE, verbose = FALSE)[[2]]
  )
})


test_that("generalized | within-mixed", {
  skip_if_not_installed("afex")
  data(obk.long, package = "afex")

  # estimate mixed ANOVA on the full design:
  suppressMessages(
    m <- afex::aov_car(
      value ~ treatment * gender + Error(id / (phase * hour)),
      data = obk.long,
      observed = "gender",
      include_aov = TRUE
    )
  )

  ef <- eta_squared(m$aov, generalized = "gender", verbose = FALSE)
  af <- anova(m, es = "ges", observed = "gender")
  expect_equal(
    ef$Eta2_generalized,
    c(
      0.211,
      0.083,
      0.186,
      0.193,
      0.099,
      0.002,
      0.015,
      0.132,
      0.001,
      0.004,
      0.011,
      0.016,
      0.008,
      0.01,
      0.02
    ),
    tolerance = 0.05
  )
  expect_equal(ef$Eta2_generalized, af$ges, tolerance = 0.1)

  ef <- eta_squared(m$aov, generalized = TRUE, verbose = FALSE)
  af <- anova(m, es = "ges", observed = NULL)
  expect_equal(
    ef$Eta2_generalized,
    c(
      0.286,
      0.111,
      0.218,
      0.264,
      0.142,
      0.004,
      0.021,
      0.185,
      0.002,
      0.005,
      0.016,
      0.023,
      0.013,
      0.014,
      0.029
    ),
    tolerance = 0.05
  )
  expect_equal(ef$Eta2_generalized, af$ges, tolerance = 0.1)
})


# rm-omega ----------------------------------------------------------------
test_that("omega", {
  skip_if_not_installed("afex")
  # cross validated with MOTE
  data(obk.long, package = "afex")

  suppressMessages(suppressWarnings(
    m <- afex::aov_car(
      value ~ treatment * gender + Error(id / (phase)),
      data = obk.long,
      observed = "gender",
      include_aov = TRUE
    )
  ))

  ef <- omega_squared(m, partial = TRUE, alternative = "two")
  expect_equal(
    ef$Omega2_partial,
    c(0.3115, 0.1814, 0.2221, 0.2637, 0.1512, 0, 0),
    tolerance = 0.01
  )
  expect_equal(ef$CI_low, c(0, 0, 0, 0, 0, 0, 0), tolerance = 0.01)

  expect_equal(
    ef$CI_high,
    c(0.626, 0.553, 0.557, 0.518, 0.355, 0, 0),
    tolerance = 0.01
  )
})


# failed CIs --------------------------------------------------------------

test_that("failed CIs", {
  model <- aov(wt ~ cyl + Error(gear), data = mtcars)

  expect_warning(eta_squared(model), regexp = "CIs")
  expect_warning(eta <- eta_squared(model, verbose = FALSE), regexp = NA)
  expect_identical(nrow(eta), 2L)
  expect_equal(eta[1, "Eta2_partial"], 1)

  expect_warning(eta_squared(model, partial = FALSE), regexp = "CIs")
  expect_warning(
    eta <- eta_squared(model, partial = FALSE, verbose = FALSE),
    regexp = NA
  )
  expect_identical(nrow(eta), 2L)
  expect_equal(eta[1, "Eta2"], 0.34, tolerance = 0.01)
})


# Include intercept -------------------------------------------------------
test_that("include_intercept | car", {
  skip_on_cran()
  skip_if_not_installed("car")

  m <- lm(mpg ~ factor(cyl) * factor(am), data = mtcars)
  AOV <- car::Anova(m, type = 3)

  res0 <- eta_squared(AOV, verbose = FALSE)
  res1 <- eta_squared(AOV, include_intercept = TRUE, verbose = FALSE)
  expect_identical(nrow(res0), 3L)
  expect_identical(nrow(res1), nrow(res0) + 1L)
  expect_identical(res1[[1]][1], "(Intercept)")
  expect_equal(res1[[2]][1], 0.8680899, tolerance = 0.01)

  res0 <- epsilon_squared(AOV, verbose = FALSE)
  res1 <- epsilon_squared(AOV, include_intercept = TRUE, verbose = FALSE)
  expect_identical(nrow(res0), 3L)
  expect_identical(nrow(res1), nrow(res0) + 1L)
  expect_equal(res1[[1]][1], "(Intercept)")

  res0 <- omega_squared(AOV, verbose = FALSE)
  res1 <- omega_squared(AOV, include_intercept = TRUE, verbose = FALSE)
  expect_identical(nrow(res0), 3L)
  expect_identical(nrow(res1), nrow(res0) + 1L)
  expect_identical(res1[[1]][1], "(Intercept)")

  # generalized
  res1 <- eta_squared(
    AOV,
    generalized = "cyl",
    include_intercept = TRUE,
    verbose = FALSE
  )
  expect_equal(res1[[1]][1], "(Intercept)")
  expect_equal(res1[[2]][1], 0.784483, tolerance = 0.01)
})


test_that("include_intercept | afex", {
  skip_if_not_installed("afex")
  data(obk.long, package = "afex")

  suppressWarnings(suppressMessages(
    a <- afex::aov_car(
      value ~ treatment * gender + Error(id),
      include_aov = TRUE,
      data = obk.long
    )
  ))

  resE0 <- eta_squared(a, verbose = FALSE)
  resA0 <- anova(a, es = "pes")
  expect_identical(nrow(resE0), 3L)
  expect_identical(nrow(resE0), nrow(resA0))

  resE1 <- eta_squared(a, include_intercept = TRUE, verbose = FALSE)
  resA1 <- anova(a, es = "pes", intercept = TRUE)
  expect_identical(nrow(resE1), nrow(resE0) + 1L)
  expect_identical(nrow(resE1), nrow(resA1))

  skip_if_not_installed("car")
  resE1 <- eta_squared(
    car::Anova(a$aov, type = 3),
    include_intercept = TRUE,
    generalized = "gender",
    verbose = FALSE
  )
  resA1 <- anova(a, es = "ges", intercept = TRUE, observed = "gender")
  expect_equal(resE1[[2]][1], 0.9386555, tolerance = 0.01)
  expect_equal(resE1[[2]][1], resA1[[5]][1], tolerance = 0.01)
})

# Special cases --------------------------------------------------------------

## afex --------------------------------------------------------------------
test_that("afex | within-mixed", {
  skip_if_not_installed("afex")

  data(obk.long, package = "afex")

  suppressMessages(
    mod <- afex::aov_ez(
      "id",
      "value",
      obk.long,
      between = c("treatment", "gender"),
      within = c("phase", "hour"),
      observed = "gender"
    )
  )

  x <- eta_squared(mod, generalized = TRUE, verbose = FALSE)
  a <- anova(mod, observed = "gender")
  expect_equal(a$ges, x$Eta2_generalized)

  x <- eta_squared(mod)
  a <- anova(mod, es = "pes")
  expect_equal(a$pes, x$Eta2_partial)

  x <- eta_squared(mod, include_intercept = TRUE)
  a <- anova(mod, es = "pes", intercept = TRUE)
  expect_equal(a$pes, x$Eta2_partial)

  # see issue #389
  data <- data.frame(
    subject = c(
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L,
      1L,
      2L
    ),
    y = c(
      0.0586978983148275,
      -0.159870038198774,
      0.0125690871484012,
      -0.0152529928817782,
      0.092433880558952,
      0.0359796249184537,
      -0.00786545388312909,
      0.0340005375703463,
      0.165294695432772,
      0.0201040753050847,
      0.0741924965491503,
      -0.0345053066539826,
      0.0108194665250311,
      -0.163941830205729,
      0.310344189786906,
      -0.106627229564326
    ),
    A = c(
      "A1",
      "A1",
      "A1",
      "A1",
      "A1",
      "A1",
      "A1",
      "A1",
      "A2",
      "A2",
      "A2",
      "A2",
      "A2",
      "A2",
      "A2",
      "A2"
    ),
    B = c(
      "B1",
      "B1",
      "B1",
      "B1",
      "B2",
      "B2",
      "B2",
      "B2",
      "B1",
      "B1",
      "B1",
      "B1",
      "B2",
      "B2",
      "B2",
      "B2"
    ),
    C = c(
      "C1",
      "C1",
      "C2",
      "C2",
      "C1",
      "C1",
      "C2",
      "C2",
      "C1",
      "C1",
      "C2",
      "C2",
      "C1",
      "C1",
      "C2",
      "C2"
    )
  )
  suppressMessages(
    mod <- afex::aov_ez("subject", "y", data, within = c("A", "B", "C"))
  )
  tab <- as.data.frame(anova(mod, es = "pes"))
  res <- eta_squared(mod)

  tab <- tab[order(rownames(tab)), ]
  res <- res[order(res$Parameter), ]

  expect_equal(res$Eta2_partial, tab$pes, tolerance = 0.001)
})


test_that("afex | mixed()", {
  skip_if_not_installed("afex")
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("base", minimum_version = "3.6.1")

  data(md_15.1, package = "afex")
  # random intercept plus random slope
  suppressMessages(
    t15.4a <- afex::mixed(
      iq ~ timecat + (1 + time | id),
      data = md_15.1,
      method = "S"
    )
  )
  expect_equal(
    eta_squared(t15.4a),
    eta_squared(t15.4a$full_model)
  )

  # Intercept
  data("stroop", package = "afex")
  stroop <- subset(stroop, study == 1 & acc == 1 & trialnum < 20)
  suppressMessages({
    m1 <- afex::mixed(
      rt ~ condition + (condition | pno),
      data = stroop,
      method = "KR"
    )
  })
  suppressMessages({
    m2 <- afex::mixed(
      rt ~ condition + (condition | pno),
      data = stroop,
      test_intercept = TRUE,
      method = "KR"
    )
  })

  expect_warning(
    {
      a1a <- eta_squared(m1, include_intercept = TRUE)
    },
    regexp = "Intercept"
  )
  expect_warning(
    {
      a1b <- eta_squared(m1, include_intercept = FALSE)
    },
    regexp = NA
  )
  expect_equal(a1a, a1b)
  expect_equal(nrow(a1a), 1L)

  expect_warning(
    {
      a2a <- eta_squared(m2, include_intercept = TRUE)
    },
    regexp = NA
  )
  expect_warning(
    {
      a2b <- eta_squared(m2, include_intercept = FALSE)
    },
    regexp = NA
  )
  expect_equal(nrow(a2a), 2L)
  expect_equal(nrow(a2b), 1L)
  expect_equal(a1a, a2a[2L, ], ignore_attr = TRUE)
})


## car ---------------------------------------------------------------------
test_that("car MVM", {
  skip_if_not_installed("afex")
  skip_if_not_installed("car")

  # Simple ---
  ds <- data.frame(
    I = c(116, 96, 120, 110, 116, 126, 86, 80),
    II = c(76, 93, 112, 113, 75, 120, 90, 105),
    III = c(85, 63, 89, 60, 115, 101, 129, 67),
    IV = c(50, 87, 100, 60, 79, 70, 65, 65),
    id = 1:8
  )

  ds_long <- datawizard::reshape_longer(
    ds,
    select = 1:4,
    names_to = "ind_var",
    values_to = "score"
  )

  fit <- lm(cbind(I, II, III, IV) ~ 1, data = ds)
  in_rep <- data.frame(ind_var = gl(4L, 1L))
  suppressMessages({
    A_car <- car::Anova(fit, idata = in_rep, idesign = ~ind_var)
  })

  eta_car <- effectsize::eta_squared(A_car, ci = NULL)[[2]]

  eta_afex <- afex::aov_ez(
    "id",
    "score",
    ds_long,
    within = "ind_var",
    anova_table = list(es = "pes")
  )$anova_table$pes

  expect_equal(eta_car, eta_afex)

  # Complex ---
  data(obk.long, package = "afex")

  suppressMessages({
    mod <- afex::aov_ez(
      "id",
      "value",
      obk.long,
      between = c("treatment", "gender"),
      within = c("phase", "hour"),
      observed = "gender"
    )
  })
  expect_equal(
    sort(eta_squared(mod$Anova, generalized = "gender", verbose = FALSE)[[2]]),
    sort(mod$anova_table$ges)
  )
})


test_that("Anova.mlm Manova", {
  skip_if_not_installed("car")

  data("mtcars")
  mtcars <- mtcars[c(1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 18L, 29L, 31L), ]
  mtcars$am_f <- factor(mtcars$am)
  mtcars$cyl_f <- factor(mtcars$cyl)

  mod <- lm(cbind(mpg, qsec, disp) ~ am_f * cyl_f, data = mtcars)

  Manova <- car::Manova(mod, type = 2L)

  expect_true(is.null(summary(Manova, univariate = TRUE)[["univariate.tests"]]))
  expect_error(eta_squared(Manova), regexp = NA)
  expect_equal(
    eta_squared(manova(mod))[[2]][2:3],
    eta_squared(Manova)[[2]][2:3]
  )

  Anova <- car::Anova(mod, idesign = ~g, idata = data.frame(g = factor(1:3)))
  mtcars$id <- factor(seq(nrow(mtcars)))
  mtcars_long <- datawizard::reshape_longer(
    mtcars,
    select = c("mpg", "qsec", "disp"),
    names_to = "g"
  )
  a1 <- aov(value ~ am_f * cyl_f * g + Error(id / g), data = mtcars_long)

  A1 <- eta_squared(Anova)
  A2 <- eta_squared(a1)
  expect_equal(A1$Parameter, A2$Parameter)
  expect_equal(A1[c(2:4, 6:7), ], A2[c(2:4, 6:7), -1], ignore_attr = TRUE)
})

test_that("Anova.mlm / afex | overlapping factor names", {
  skip_if_not_installed("car")
  skip_if_not_installed("afex")

  # fmt: skip
  data <- data.frame(
    subject = c(1L, 2L, 1L, 2L, 1L, 2L, 1L, 2L, 9L, 10L, 9L, 10L, 9L, 10L, 9L, 10L),
    XBlock = factor(c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L), labels = c("a1", "a2")),
    Block = factor(c(1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L, 1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L), labels = c("aa1", "aa2")),
    C = factor(c(1L, 1L, 2L, 2L, 1L, 1L, 2L, 2L, 1L, 1L, 2L, 2L, 1L, 1L, 2L, 2L), labels = c("C_c1", "C_c2")),
    y = c(-0.09, -0.29, 0.13, 0.06, 0.17, -0.01, 0.07, 0.27, 0.05, -0.01, -0.07, -0.05, 0.15, 0.12, 0.09, 0.26)
  )
  contrasts(data$XBlock) <- contr.sum
  data$X <- data$XBlock

  # list partial eta_squared:
  aov_overlap <- afex::aov_ez(
    "subject",
    "y",
    data,
    between = "XBlock",
    within = c("Block", "C"),
    anova_table = list(es = "pes")
  )

  aov_nooverlap <- afex::aov_ez(
    "subject",
    "y",
    data,
    between = "X",
    within = c("Block", "C"),
    anova_table = list(es = "pes")
  )

  expect_equal(
    aov_overlap$anova_table$pes,
    eta_squared(aov_overlap)$Eta2_partial
  )

  expect_equal(
    eta_squared(aov_overlap)$Eta2_partial,
    eta_squared(aov_nooverlap)$Eta2_partial
  )

  expect_equal(
    eta_squared(aov_overlap)$Eta2_partial,
    eta_squared(aov_overlap$Anova)$Eta2_partial
  )
})


## merMod --------------------

test_that("merMod and lmerModLmerTest", {
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("lme4")

  data("sleepstudy", package = "lme4")

  m <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = sleepstudy)
  mtest <- lmerTest::lmer(Reaction ~ Days + (Days | Subject), data = sleepstudy)

  expect_equal(
    eta_squared(m),
    eta_squared(mtest)
  )
})


## tidymodels -------------------
test_that("ets_squared | tidymodels", {
  skip_on_cran()
  skip_if_not_installed("parsnip")
  skip_if_not_installed("base", minimum_version = "3.6.1")

  set.seed(123)
  mod_lm <- parsnip::linear_reg(engine = "lm", mode = "regression")
  mod_lm <- parsnip::fit(mod_lm, mpg ~ am + vs, data = mtcars)

  set.seed(123)
  tidy_lm <- eta_squared(mod_lm)
  lm_lm <- eta_squared(lm(mpg ~ am + vs, data = mtcars))

  expect_equal(tidy_lm, lm_lm, tolerance = 0.001)
})


## GAMs -------------------
test_that("ets_squared | gam", {
  skip_on_cran()
  skip_if_not_installed("mgcv")

  set.seed(2) ## simulate some data...
  dat <- mgcv::gamSim(1, n = 400, dist = "normal", scale = 2, verbose = FALSE)
  b <- mgcv::gam(y ~ x0 + s(x1) + s(x2) + t2(x1, x2) + s(x3), data = dat)

  expect_error(out <- eta_squared(b), regexp = NA)
  expect_warning(eta_squared(b), regexp = NA)
  expect_output(print(out), "Type III")
})

## rms -------------------
test_that("ets_squared | rms", {
  skip_on_cran()
  skip_if_not_installed("rms")
  data("mtcars")

  b <- rms::ols(mpg ~ cyl + am, data = mtcars)
  expect_error(out <- eta_squared(b), regexp = NA)
  expect_output(print(out), "Type II")

  skip_if_not_installed("car")
  skip_if_not_installed("base", minimum_version = "3.6.1")
  b_lm <- car::Anova(lm(mpg ~ cyl + am, data = mtcars), type = 2L)
  out_lm <- eta_squared(b_lm)
  expect_equal(out[1:2, ], out_lm, ignore_attr = TRUE)
})

# generalized Omega -----------------------------------------------------------
test_that("generalized omega | between (Olejnik & Algina, 2003, Eq. 7)", {
  d <- mtcars
  d$am_f <- factor(d$am)
  d$cyl_f <- factor(d$cyl)
  d$gear_f <- factor(d$gear)
  m <- aov(mpg ~ am_f * cyl_f * gear_f, data = d)

  tab <- as.data.frame(summary(m)[[1]])
  tab$term <- trimws(rownames(tab))
  err <- tab[tab$term == "Residuals", ]
  tab <- tab[tab$term != "Residuals", ]
  MSE <- err[["Mean Sq"]]
  N <- nrow(d)

  # reference: direct transcription of Eq. 7 with explicit variance terms
  ref <- function(observed) {
    SSv <- tab[["Sum Sq"]] - tab$Df * MSE
    is_obs <- Reduce(
      `|`,
      lapply(observed, grepl, x = tab$term),
      logical(nrow(tab))
    )
    pmax(0, SSv / ((!is_obs) * SSv + sum(SSv[is_obs]) + N * MSE))
  }

  res <- omega_squared(m, generalized = "cyl_f", verbose = FALSE)
  expect_equal(res$Omega2_generalized, ref("cyl_f"), tolerance = 1e-10)
  expect_true(all(is.na(c(res$CI_low, res$CI_high))))
  expect_identical(attr(res, "generalized"), "cyl_f")

  res <- omega_squared(m, generalized = c("cyl_f", "gear_f"), verbose = FALSE)
  expect_equal(
    res$Omega2_generalized,
    ref(c("cyl_f", "gear_f")),
    tolerance = 1e-10
  )

  # all manipulated
  res <- omega_squared(m, generalized = TRUE, verbose = FALSE)
  expect_equal(res$Omega2_generalized, ref(character()), tolerance = 1e-10)

  expect_error(
    omega_squared(m, generalized = "nope", verbose = FALSE),
    "Observed variable"
  )

  # defaults unchanged
  expect_true("Omega2_partial" %in% colnames(omega_squared(m, verbose = FALSE)))
  expect_false(anyNA(omega_squared(m, verbose = FALSE)$CI_low))
})

test_that("generalized omega | one-way equals omega", {
  m <- aov(mpg ~ factor(cyl), data = mtcars)
  expect_message(omega_squared(m, generalized = TRUE), "equivalent")
  g <- omega_squared(m, generalized = TRUE, verbose = FALSE)
  expect_equal(
    g,
    omega_squared(m, partial = FALSE, verbose = FALSE),
    ignore_attr = "anova_type"
  )
  expect_false(anyNA(g$CI_low))
})

test_that("generalized omega | all measured equals omega in between designs", {
  d <- mtcars
  d$am_f <- factor(d$am)
  d$cyl_f <- factor(d$cyl)
  m <- aov(mpg ~ am_f * cyl_f, data = d)
  # all effects measured: denominator is total variance, as for omega2
  g <- omega_squared(m, generalized = c("am_f", "cyl_f"), verbose = FALSE)
  o <- omega_squared(m, partial = FALSE, verbose = FALSE)
  expect_equal(g$Omega2_generalized, o$Omega2, tolerance = 1e-8)
})

test_that("generalized omega | repeated measures (Olejnik & Algina, 2003)", {
  skip_if_not_installed("afex")
  data(obk.long, package = "afex")
  d <- aggregate(value ~ id + treatment + phase, data = obk.long, FUN = mean)
  N <- nrow(d)
  strata <- function(model) {
    s <- summary(model)
    out <- lapply(s, function(x) {
      x <- as.data.frame(x[[1]])
      x$term <- trimws(rownames(x))
      x
    })
    stats::setNames(out, sub("Error: ", "", names(s), fixed = TRUE))
  }

  # one-way: (SS_A - df_A MS_AxS) / (SS_T + MS_S)
  m1 <- aov(value ~ phase + Error(id / phase), data = d)
  s1 <- strata(m1)
  SS_S <- s1$id[["Sum Sq"]]
  MS_S <- s1$id[["Mean Sq"]]
  SS_A <- s1$`id:phase`[["Sum Sq"]][1]
  df_A <- s1$`id:phase`$Df[1]
  SS_AS <- s1$`id:phase`[["Sum Sq"]][2]
  MS_AS <- s1$`id:phase`[["Mean Sq"]][2]
  ref1 <- (SS_A - df_A * MS_AS) / (SS_S + SS_A + SS_AS + MS_S)
  g1 <- omega_squared(m1, generalized = TRUE, verbose = FALSE)
  expect_equal(g1$Omega2_generalized, ref1, tolerance = 1e-10)
  expect_true(all(is.na(c(g1$CI_low, g1$CI_high))))
  g1 <- omega_squared(m1, generalized = "phase", verbose = FALSE)
  expect_equal(g1$Omega2_generalized, ref1, tolerance = 1e-10)

  # mixed: treatment (between) x phase (within)
  m2 <- aov(value ~ treatment * phase + Error(id / phase), data = d)
  s2 <- strata(m2)
  MS_SA <- s2$id[["Mean Sq"]][2]
  MS_BSA <- s2$`id:phase`[["Mean Sq"]][3]
  SS_t <- s2$id[["Sum Sq"]][1]
  SS_p <- s2$`id:phase`[["Sum Sq"]][1]
  SS_tp <- s2$`id:phase`[["Sum Sq"]][2]
  SSv_t <- SS_t - s2$id$Df[1] * MS_SA
  SSv_p <- SS_p - s2$`id:phase`$Df[1] * MS_BSA
  SSv_tp <- SS_tp - s2$`id:phase`$Df[2] * MS_BSA
  MS_cells <- (s2$id[["Sum Sq"]][2] + s2$`id:phase`[["Sum Sq"]][3]) /
    (s2$id$Df[2] + s2$`id:phase`$Df[3])

  # Eq. 7, treatment observed
  ref2 <- c(
    SSv_t / (SSv_t + SSv_tp + N * MS_cells),
    SSv_p / (SSv_p + SSv_t + SSv_tp + N * MS_cells),
    SSv_tp / (SSv_t + SSv_tp + N * MS_cells)
  )
  g2 <- omega_squared(m2, generalized = "treatment", verbose = FALSE)
  expect_equal(g2$Omega2_generalized, ref2, tolerance = 1e-10)

  # Eq. 7, phase observed
  ref3 <- c(
    SSv_t / (SSv_t + SSv_p + SSv_tp + N * MS_cells),
    SSv_p / (SSv_p + SSv_tp + N * MS_cells),
    SSv_tp / (SSv_p + SSv_tp + N * MS_cells)
  )
  g3 <- omega_squared(m2, generalized = "phase", verbose = FALSE)
  expect_equal(g3$Omega2_generalized, ref3, tolerance = 1e-10)

  # all manipulated, within factor B with K levels and N_s subjects:
  # (SS_B - df_B MS_BxS/A) / (SS_B + N_s MS_S/A + (N_s - 1)(K - 1) MS_BxS/A)
  Ns <- nlevels(d$id)
  K <- nlevels(d$phase)
  g4 <- omega_squared(m2, generalized = TRUE, verbose = FALSE)
  expect_equal(
    g4$Omega2_generalized[2],
    SSv_p / (SS_p + Ns * MS_SA + (Ns - 1) * (K - 1) * MS_BSA),
    tolerance = 1e-10
  )
  expect_true(all(is.na(c(g4$CI_low, g4$CI_high))))

  # all observed equals (non-partial) Omega squared
  m3 <- aov(
    value ~ treatment * gender * phase * hour + Error(id / (phase * hour)),
    data = obk.long
  )
  expect_equal(
    omega_squared(
      m3,
      generalized = c("treatment", "gender", "phase", "hour"),
      verbose = FALSE
    )$Omega2_generalized,
    omega_squared(m3, partial = FALSE, verbose = FALSE)$Omega2,
    tolerance = 1e-10
  )

  # between-subjects designs: aovlist gives the same values as aov
  d_b <- aggregate(value ~ id + treatment + gender, data = obk.long, FUN = mean)
  m_aov <- aov(value ~ treatment * gender, data = d_b)
  m_strata <- aov(value ~ treatment * gender + Error(id), data = d_b)
  g_aov <- omega_squared(m_aov, generalized = "gender", verbose = FALSE)
  g_strata <- omega_squared(m_strata, generalized = "gender", verbose = FALSE)
  expect_equal(
    g_strata$Omega2_generalized,
    g_aov$Omega2_generalized,
    tolerance = 1e-10
  )
})

test_that("generalized omega | afex", {
  skip_if_not_installed("afex")
  set.seed(42)
  d <- expand.grid(id = factor(1:12), time = factor(1:3))
  d$group <- factor(as.integer(d$id) > 6)
  d$y <- rnorm(36) + as.integer(d$time) + as.integer(d$group) + rnorm(12)[d$id]

  a <- suppressMessages(afex::aov_car(
    y ~ group * time + Error(id / time),
    data = d,
    observed = "group"
  ))
  m <- aov(y ~ group * time + Error(id / time), data = d)
  # observed variables are taken from the afex model
  expect_equal(
    omega_squared(a, generalized = TRUE, verbose = FALSE)$Omega2_generalized,
    omega_squared(m, generalized = "group", verbose = FALSE)$Omega2_generalized,
    tolerance = 1e-10
  )
})

test_that("generalized effect sizes use partial CIs for equivalent terms", {
  m <- aov(mpg ~ factor(am) * factor(cyl), data = mtcars)
  additive <- aov(mpg ~ factor(am) + factor(cyl), data = mtcars)
  estimators <- list(Eta2 = eta_squared, Omega2 = omega_squared)

  for (name in names(estimators)) {
    estimate <- estimators[[name]]
    partial <- estimate(m, alternative = "two.sided", verbose = FALSE)
    warnings <- testthat::capture_warnings(
      estimate(m, generalized = TRUE, alternative = "two.sided")
    )
    expect_false(any(grepl("generalized", warnings, fixed = TRUE)))
    generalized <- estimate(
      m,
      generalized = TRUE,
      alternative = "two.sided",
      verbose = FALSE
    )

    expect_equal(
      generalized[[paste0(name, "_generalized")]],
      partial[[paste0(name, "_partial")]],
      tolerance = 1e-10
    )
    expect_equal(generalized$CI_low, partial$CI_low, tolerance = 1e-10)
    expect_equal(generalized$CI_high, partial$CI_high, tolerance = 1e-10)
    expect_identical(attr(generalized, "alternative"), "two.sided")

    partial <- estimate(additive, alternative = "two.sided", verbose = FALSE)
    warnings <- testthat::capture_warnings(
      estimate(additive, generalized = "cyl", alternative = "two.sided")
    )
    expect_identical(sum(grepl("generalized", warnings, fixed = TRUE)), 1L)
    generalized <- estimate(
      additive,
      generalized = "cyl",
      alternative = "two.sided",
      verbose = FALSE
    )
    expect_equal(
      generalized[[paste0(name, "_generalized")]][2L],
      partial[[paste0(name, "_partial")]][2L],
      tolerance = 1e-10
    )
    expect_equal(
      generalized$CI_low,
      c(NA_real_, partial$CI_low[2L]),
      tolerance = 1e-10
    )
    expect_equal(
      generalized$CI_high,
      c(NA_real_, partial$CI_high[2L]),
      tolerance = 1e-10
    )
    expect_identical(attr(generalized, "alternative"), "two.sided")
  }
})

test_that("generalized effect sizes use partial CIs in one between-subjects stratum", {
  d <- transform(mtcars, cyl_f = factor(cyl), am_f = factor(am))
  d$id <- factor(seq_len(nrow(d)))
  one <- aov(mpg ~ cyl_f + Error(id), data = d)
  additive <- aov(mpg ~ cyl_f + am_f + Error(id), data = d)

  partial <- omega_squared(one, alternative = "two.sided", verbose = FALSE)
  warnings <- testthat::capture_warnings(
    omega_squared(one, generalized = "cyl_f", alternative = "two.sided")
  )
  expect_false(any(grepl("generalized", warnings, fixed = TRUE)))
  generalized <- omega_squared(
    one,
    generalized = "cyl_f",
    alternative = "two.sided",
    verbose = FALSE
  )
  expect_equal(
    generalized$Omega2_generalized,
    partial$Omega2_partial,
    tolerance = 1e-10
  )
  expect_equal(generalized$CI_low, partial$CI_low, tolerance = 1e-10)
  expect_equal(generalized$CI_high, partial$CI_high, tolerance = 1e-10)

  partial <- eta_squared(additive, alternative = "two.sided", verbose = FALSE)
  generalized <- eta_squared(
    additive,
    generalized = TRUE,
    alternative = "two.sided",
    verbose = FALSE
  )
  expect_equal(
    generalized$Eta2_generalized,
    partial$Eta2_partial,
    tolerance = 1e-10
  )
  expect_equal(generalized$CI_low, partial$CI_low, tolerance = 1e-10)
  expect_equal(generalized$CI_high, partial$CI_high, tolerance = 1e-10)

  generalized <- omega_squared(additive, generalized = TRUE, verbose = FALSE)
  expect_true(all(is.na(c(generalized$CI_low, generalized$CI_high))))
})

test_that("generalized | CIs are NA with one warning", {
  m <- aov(mpg ~ factor(am) * factor(cyl), data = mtcars)
  for (f in list(eta_squared, omega_squared)) {
    w <- testthat::capture_warnings(f(m, generalized = "cyl"))
    expect_identical(sum(grepl("generalized", w, fixed = TRUE)), 1L)
    res <- f(m, generalized = "cyl", verbose = FALSE)
    expect_true(all(is.na(c(res$CI_low, res$CI_high))))
    expect_null(attr(res, "alternative"))
    expect_no_warning(f(m, generalized = "cyl", ci = NULL, verbose = FALSE))
  }

  # no generalized Epsilon squared: partial Epsilon squared keeps its CI
  expect_identical(
    cohens_f(m, method = "epsilon", generalized = "cyl", verbose = FALSE),
    cohens_f(m, method = "epsilon", verbose = FALSE)
  )

  # maov: one warning for all responses
  fit <- aov(cbind(mpg, disp) ~ factor(am) * factor(cyl), data = mtcars)
  w <- testthat::capture_warnings(eta_squared(fit, generalized = "cyl"))
  expect_identical(sum(grepl("generalized", w, fixed = TRUE)), 1L)
  res <- eta_squared(fit, generalized = "cyl", verbose = FALSE)
  expect_identical(attr(res, "generalized"), "cyl")

  # one-way: generalized equals non-generalized, which keeps its CI
  m1 <- aov(mpg ~ factor(cyl), data = mtcars)
  expect_message(eta_squared(m1, generalized = TRUE), "equivalent")
  e1 <- eta_squared(m1, generalized = TRUE, verbose = FALSE)
  expect_equal(
    e1,
    eta_squared(m1, partial = FALSE, verbose = FALSE),
    ignore_attr = "anova_type"
  )
  expect_false(anyNA(e1$CI_low))
})

test_that("cohens_f(method = 'omega') forwards generalized", {
  d <- mtcars
  d$am_f <- factor(d$am)
  d$cyl_f <- factor(d$cyl)
  m <- aov(mpg ~ am_f * cyl_f, data = d)
  o <- omega_squared(m, generalized = "cyl_f", verbose = FALSE)
  f2 <- cohens_f_squared(
    m,
    method = "omega",
    generalized = "cyl_f",
    verbose = FALSE
  )
  expect_equal(
    f2$Cohens_f2,
    o$Omega2_generalized / (1 - o$Omega2_generalized),
    tolerance = 1e-10
  )
})

# Type I warning (#526) ---------------------------------------------------
test_that("warn for Type I SS with multiple terms", {
  m <- lm(mpg ~ wt + hp, data = mtcars)
  expect_warning(eta_squared(m), "Type I")
  expect_warning(eta_squared(m), "car::Anova()", fixed = TRUE)
  expect_warning(eta_squared(m), "afex::aov_car()", fixed = TRUE)

  # Other ESs
  expect_warning(omega_squared(m), "Type I")
  expect_warning(epsilon_squared(m), "Type I")
  expect_warning(cohens_f(m), "Type I")
  expect_warning(eta_squared(stats::anova(m)), "Type I")
  expect_no_warning(eta_squared(m, verbose = FALSE))

  # one term: type does not matter
  expect_no_warning(eta_squared(lm(mpg ~ wt, data = mtcars)))

  # Type II / III
  skip_if_not_installed("car")
  expect_no_warning(eta_squared(car::Anova(m, type = 2)))
  expect_no_warning(eta_squared(car::Anova(m, type = 3)))
})

test_that("Type I warning text and aovlist (#526)", {
  df <- data.frame(
    y = c(1, 3, 2, 5, 4, 6, 3, 7, 5, 8, 6, 9),
    A = gl(2, 1, 12),
    B = gl(3, 2, 12),
    id = gl(4, 3)
  )
  m_aovlist <- aov(y ~ A + B + Error(id), data = df) # aovllist
  expect_warning(eta_squared(m_aovlist), "Type I")
  expect_warning(eta_squared(m_aovlist), "afex::aov_car()", fixed = TRUE)
  expect_no_warning(eta_squared(m_aovlist, verbose = FALSE))
})

test_that("Adjust non-partial lower CI (#770)", {
  m <- aov(len ~ supp * factor(dose), data = ToothGrowth)

  es1 <- eta_squared(m, partial = FALSE, verbose = FALSE)
  es2 <- eta_squared(
    m,
    partial = FALSE,
    alternative = "two.sided",
    verbose = FALSE
  )

  expect_equal(es1$CI_low[-2], es2$CI_low[-2])
  expect_equal(es1$CI_low[-2], es1[[2]][-2] / 10)
  expect_gt(es1$CI_low[2], es2$CI_low[2])

  set.seed(1)
  d <- expand.grid(id = factor(1:20), time = factor(1:5))
  d$y <- rnorm(20, sd = 5)[d$id] + 0.2 * as.numeric(d$time) + rnorm(100)
  m <- aov(y ~ time + Error(id / time), data = d) # time: F(4, 76) = 3.20, p = .017

  es3 <- eta_squared(m, partial = FALSE, alternative = "two.sided")
  expect_equal(es3$CI_low, 0)
  expect_equal(es3$CI_high, 0)
})
