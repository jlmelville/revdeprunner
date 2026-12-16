# Keep the full ranking in the log and a short table in the job summary.
timings <- read.csv(file.path(Sys.getenv("RUNNER_TEMP"), "test-timings.csv"))
timings <- timings[order(timings$real, decreasing = TRUE), ]
write.csv(timings, row.names = FALSE)

slowest <- head(timings, 20L)
writeLines(
  c(
    "### Slowest tests",
    "",
    "| Seconds | File | Test |",
    "| ---: | --- | --- |",
    sprintf("| %.2f | %s | %s |", slowest$real, slowest$file, slowest$test)
  ),
  Sys.getenv("GITHUB_STEP_SUMMARY")
)
