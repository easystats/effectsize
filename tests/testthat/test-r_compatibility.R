test_that("no function calls `...names()`, which base R has only since 4.1.0", {
  # effectsize supports R >= 4.0
  ns <- asNamespace("effectsize")
  calls_fn <- vapply(
    ls(ns, all.names = TRUE),
    function(f) {
      fn <- get(f, envir = ns)
      is.function(fn) && "...names" %in% all.names(body(fn))
    },
    logical(1)
  )
  expect_identical(names(calls_fn)[calls_fn], character(0))
})
