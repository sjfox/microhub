# Run the full test suite from the repo root: Rscript run_tests.R
# tests/testthat/helper-load-app.R loads the app code the tests need.
library(testthat)
results <- test_dir("tests/testthat", reporter = "summary", stop_on_failure = FALSE)
df <- as.data.frame(results)
failed <- sum(df$failed) + sum(df$error)
cat(sprintf("\n%d expectations, %d failed, %d test blocks errored\n",
  sum(df$nb), sum(df$failed), sum(df$error)))
if (failed > 0) quit(status = 1)
