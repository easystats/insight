test_that("get_varcov() methods without `vcov` argument warn about `vcov`", {
  ns <- asNamespace("insight")
  methods <- ls(ns, pattern = "^get_varcov[.]")
  missing <- Filter(
    function(m) {
      f <- get(m, envir = ns)
      calls <- all.names(body(f))
      # methods with a `vcov` argument handle it, methods that forward to
      # another `get_varcov()` method rely on its handling
      !"vcov" %in% names(formals(f)) &&
        !".check_get_varcov_dots" %in% calls &&
        !any(grepl("^get_varcov", calls))
    },
    methods
  )
  expect_identical(missing, character(0))
})
