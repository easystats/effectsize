test_that("common language effect sizes have consistent plotting classes", {
  skip_on_cran()
  x <- mtcars$mpg[mtcars$am == 0]
  y <- mtcars$mpg[mtcars$am == 1]
  results <- list(
    p_superiority(x, y, ci = NULL),
    cohens_u1(x, y, ci = NULL),
    cohens_u2(x, y, ci = NULL),
    cohens_u3(x, y, ci = NULL),
    p_overlap(x, y, ci = NULL),
    wmw_odds(x, y, ci = NULL),
    vd_a(x, y, ci = NULL),
    p_superiority(x, y, ci = NULL, parametric = FALSE),
    cohens_u2(x, y, ci = NULL, parametric = FALSE),
    cohens_u3(x, y, ci = NULL, parametric = FALSE),
    p_overlap(x, y, ci = NULL, parametric = FALSE)
  )

  for (result in results) {
    expect_identical(
      class(result)[1:2],
      c("effectsize_table", "see_effectsize_table")
    )
    expect_identical(anyDuplicated(class(result)), 0L)
  }
})
