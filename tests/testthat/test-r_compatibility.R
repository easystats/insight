test_that("no function calls `%||%`, which base R has only since 4.4.0", {
  # insight supports R >= 4.0 and does not define its own `%||%`
  ns <- asNamespace("insight")
  skip_if(exists("%||%", envir = ns, inherits = FALSE))
  calls_op <- vapply(
    ls(ns, all.names = TRUE),
    function(f) {
      fn <- get(f, envir = ns)
      is.function(fn) && "%||%" %in% all.names(body(fn))
    },
    logical(1)
  )
  expect_identical(names(calls_op)[calls_op], character(0))
})
