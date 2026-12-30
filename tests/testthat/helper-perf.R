skip_if_not_perf <- function() {
  testthat::skip_if_not(
    identical(Sys.getenv("SASONR_PERF_TESTS"), "true"),
    "performance tests run only with SASONR_PERF_TESTS=true"
  )
}
