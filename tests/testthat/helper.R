# Variant for plot snapshots that differ between operating systems. Linux
# snapshots live in `_snaps/linux/`, all others in `_snaps/windows`. Calling one
# `expect_doppelganger()` per plot with this variant keeps the snapshot names
# the same on every OS, so a local test run does not delete the snapshots of
# the other OS.
snapshot_variant <- function() {
  switch(Sys.info()[["sysname"]], Linux = "linux", Windows = "windows", "mac")
}

# Skips the test (or the rest of the file, when called at top level) if a
# model fit fails. On the Windows runner, rstan fails to compile Stan models
# and leaves its output sink open, which breaks every later `sink()` call in
# the session. Sinks opened inside `expr` are therefore closed on error.
skip_if_fit_failed <- function(expr) {
  n_sinks <- sink.number()
  suppressWarnings(
    tryCatch(
      expr,
      error = function(e) {
        while (sink.number() > n_sinks) {
          try(sink(), silent = TRUE)
        }
        testthat::skip(sprintf("Fitting model failed: %s", conditionMessage(e)))
      }
    )
  )
}
