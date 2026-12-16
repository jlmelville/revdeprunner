library(testthat)
library(revdeprunner)

results <- test_check("revdeprunner")

timing_file <- Sys.getenv("REVDEPRUNNER_TEST_TIMINGS")
if (nzchar(timing_file)) {
  timings <- as.data.frame(results)[c("file", "test", "real")]
  write.csv(timings, timing_file, row.names = FALSE)
}
