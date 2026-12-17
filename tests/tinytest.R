if (requireNamespace("tinytest", quietly = TRUE)) {
  # R CMD check runs here with the tarball's tests beside this script.
  testdir <- normalizePath("tinytest", mustWork = TRUE)
  results <- tinytest::test_package("tinyard", testdir = testdir)
  if (!length(results)) stop("No tinyard tests ran.", call. = FALSE)
  results
} else {
  message("Skipping tinyard tests: suggested package 'tinytest' is not installed.")
}
