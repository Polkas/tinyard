artifact_data <- data.frame(
  arm = factor(c(rep("A", 4L), rep("B", 5L), NA),
    levels = c("B", "A", "Empty")
  ),
  score = c(2, 2, 2, NA, 1, 4, 8, 11, 15, 999),
  response = factor(c("Yes", "No", NA, "No", "Yes", "Yes", "Yes", "No",
    "Yes", "No"
  ), levels = c("Yes", "No", "Unused")),
  record_id = paste0("raw-record-sentinel-", seq_len(10L))
)
artifact_vars <- c("score", "response")
artifact_labels <- c(score = "Baseline score", response = "Response")
artifact_tests <- c(score = "t.test", response = "fisher.test")
artifact <- analyze_summary(artifact_data,
  by = "arm", include = artifact_vars, label = artifact_labels,
  overall = TRUE, p = TRUE, test = artifact_tests
)
expect_false(grepl("raw-record-sentinel-",
  rawToChar(serialize(artifact, NULL, ascii = TRUE)), fixed = TRUE
))

reloaded <- local({
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(artifact, path)
  readRDS(path)
})
expect_identical(reloaded, artifact)

expect_artifact_body <- function(actual, expected) {
  actual <- actual$table_body
  expected <- expected$table_body
  expect_true(setequal(names(actual), names(expected)))
  # Match display columns by ID, but check the rendered row order as-is.
  expect_identical(as.list(actual[names(expected)]), as.list(expected))
}

legacy <- tbl_summary(artifact_data,
  by = "arm", include = artifact_vars, label = artifact_labels
) |>
  add_overall() |>
  add_p(test = artifact_tests)
full_view <- tbl_from_analysis(reloaded)
expect_identical(full_view$table_body, legacy$table_body)
expect_identical(full_view$meta, legacy$meta)
# Hand-edited artifacts without a supported kind or nonmissing flag error.
no_kind <- reloaded
no_kind$kind <- NULL
expect_error(tbl_from_analysis(no_kind), pattern = "analysis\\$kind")
bad_kind <- reloaded
bad_kind$kind <- "survival"
expect_error(tbl_from_analysis(bad_kind), pattern = "analysis\\$kind")
no_nonmissing <- reloaded
no_nonmissing$nonmissing <- NULL
expect_error(tbl_from_analysis(no_nonmissing), pattern = "nonmissing")
bad_nonmissing <- reloaded
bad_nonmissing$nonmissing <- c(TRUE, FALSE)
expect_error(tbl_from_analysis(bad_nonmissing), pattern = "nonmissing")
qc <- compare_ard(reloaded$ard, legacy$ard, tolerance = 1e-10)
expect_identical(unname(vapply(qc, nrow, integer(1))), c(0L, 0L, 0L))

# Same saved analysis, now a narrower view with a different statistic,
# label, precision and missing-row policy, without the computed extras.
quartile_view <- function(x) {
  tbl_from_analysis(x,
    include = "score", label = c(score = "Lower quartile"),
    statistic = "{q25}", digits = 3, missing = "no",
    overall = FALSE, p = FALSE
  )
}
quartiles <- quartile_view(reloaded)
expect_artifact_body(quartiles, tbl_summary(artifact_data,
  by = "arm", include = "score", label = c(score = "Lower quartile"),
  statistic = "{q25}", digits = 3, missing = "no"
))

# Independent QC: only non-missing arms are eligible; Welch uses observed
# scores, and Fisher also drops unused arm and response levels.
eligible <- artifact_data[!is.na(artifact_data$arm), ]
a <- eligible$score[eligible$arm == "A"]
b <- eligible$score[eligible$arm == "B"]
fisher_data <- droplevels(eligible[!is.na(eligible$response), ])
reference_p <- c(
  score = stats::t.test(b, a, var.equal = FALSE)$p.value,
  response = stats::fisher.test(
    table(fisher_data$response, fisher_data$arm)
  )$p.value
)
p_rows <- subset(reloaded$ard, context == "test" & stat_name == "p.value")
expect_true(setequal(p_rows$variable, names(reference_p)))
expect_true(all(abs(p_rows$stat_value - reference_p[p_rows$variable]) <= 1e-10))

score_groups <- list(A = a, B = b, Empty = numeric(), Overall = c(a, b))
for (arm in names(score_groups)) {
  values <- score_groups[[arm]]
  observed <- values[!is.na(values)]
  rows <- subset(reloaded$ard,
    variable == "score" & context == "variable" & group_level == arm
  )
  stats <- stats::setNames(rows$stat_value, rows$stat_name)
  expect_equal(unname(stats[c("N", "n", "n_miss")]),
    c(length(values), length(observed), sum(is.na(values)))
  )
  expect_identical(is.na(stats[["mean"]]), !length(observed))
  if (length(observed)) {
    expect_true(abs(stats[["mean"]] - mean(observed)) <= 1e-10)
    expect_true(abs(stats[["q25"]] -
      stats::quantile(observed, 0.25, type = 2, names = FALSE)) <= 1e-10)
  }
}

# Deliberately move rows across groups, contexts and statistics.
shuffled <- reloaded
idx <- seq_len(nrow(shuffled$ard))
shuffled$ard <- shuffled$ard[c(rev(idx[idx %% 2L == 0L]), idx[idx %% 2L == 1L]), ]
expect_artifact_body(tbl_from_analysis(shuffled), full_view)
expect_artifact_body(quartile_view(shuffled), quartiles)

# A missing result key is different from an existing result whose value is NA.
incomplete <- reloaded
required <- with(incomplete$ard, which(
  group_var == "arm" & group_level == "B" & variable == "score" &
    context == "variable" & stat_name == "mean"
))
expect_identical(length(required), 1L)
incomplete$ard <- incomplete$ard[-required, ]
expect_error(tbl_from_analysis(incomplete, statistic = list(score = "{mean}")),
  pattern = "missing required statistic `mean`")

no_extras <- analyze_summary(artifact_data, by = "arm", include = "score")
expect_error(tbl_from_analysis(no_extras, overall = TRUE),
  pattern = "`overall` results were not computed")
expect_error(tbl_from_analysis(no_extras, p = TRUE),
  pattern = "`p` results were not computed")
expect_error(add_p(full_view), pattern = "requires source data")

wrong_group_n <- reloaded
wrong_group_n$groups$n[[1L]] <- wrong_group_n$groups$n[[1L]] + 1L
expect_error(tbl_from_analysis(wrong_group_n),
  pattern = "group counts do not agree with ARD")
category_only <- analyze_summary(artifact_data, by = "arm",
  include = "response", overall = TRUE)
wrong_category_n <- category_only
wrong_category_n$groups$n[[1L]] <- wrong_category_n$groups$n[[1L]] + 1L
expect_error(tbl_from_analysis(wrong_category_n),
  pattern = "group counts do not agree with ARD")
wrong_overall_n <- reloaded
wrong_overall_n$ard$stat_value[wrong_overall_n$ard$group_level == "Overall" &
  wrong_overall_n$ard$variable == "score" &
  wrong_overall_n$ard$stat_name == "N"] <- 999
expect_error(tbl_from_analysis(wrong_overall_n),
  pattern = "group counts do not agree with ARD")
future <- reloaded
future$version <- future$version + 1L
expect_error(tbl_from_analysis(future), pattern = "supported result")

# A treatment named "Overall" is a different result key from pooled results.
# "variable" is also a valid categorical level, separate from missing counts.
literal <- data.frame(
  arm = c("Overall", "Control", "Control"),
  category = c("variable", "variable", NA_character_),
  empty = rep(NA_character_, 3L)
)
literal_analysis <- analyze_summary(literal, by = "arm", overall = TRUE)
literal_view <- tbl_from_analysis(literal_analysis, missing = "always")
literal_legacy <- add_overall(tbl_summary(literal, by = "arm", missing = "always"))
expect_identical(literal_view$table_body, literal_legacy$table_body)
expect_identical(literal_view$table_body$stat_0, c("", "2 (100.0%)", "1", "", "3"))

# Zero source records can still produce keyed ARD for declared groups.
zero_records <- data.frame(arm = factor(character(), levels = c("A", "B")),
  score = numeric(), category = character())
zero_artifact <- analyze_summary(zero_records, by = "arm", overall = TRUE, n = TRUE)
zero_view <- tbl_from_analysis(zero_artifact, missing = "always")
zero_direct <- tbl_summary(zero_records, by = "arm", missing = "always") |>
  add_overall() |>
  add_n()
expect_true(methods::validObject(zero_view))
expect_identical(zero_view$table_body, zero_direct$table_body)
expect_identical(as.numeric(zero_view$meta$Ns), c(0, 0, 0))
expect_true(all(subset(zero_view$ard, stat_name == "n_miss")$stat_value == 0))
expect_true(all(is.na(subset(zero_view$ard, stat_name == "p_miss")$stat_value)))
expect_true(all(c("score", "category") %in% zero_view$ard$variable))

# Omitted display columns do not excuse missing metadata for stored keys.
hidden_tests <- reloaded
hidden_tests$tests <- hidden_tests$test_stats <- NULL
expect_error(tbl_from_analysis(hidden_tests, p = FALSE), "not described by summary metadata")
hidden_pooled <- reloaded
hidden_pooled$overall <- FALSE
expect_error(tbl_from_analysis(hidden_pooled, overall = FALSE), "not described by summary metadata")

# print() gives a short summary and returns the analysis invisibly.
printed <- capture.output(visible <- withVisible(print(artifact)))
expect_false(visible$visible)
expect_identical(visible$value, artifact)
expect_true(length(printed) <= 10L)
expect_true(any(grepl("Kind: +summary", printed)))
expect_true(any(grepl("By: +arm", printed)))
expect_true(any(grepl("B (N = 5), A (N = 4), Empty (N = 0)", printed, fixed = TRUE)))
expect_true(any(grepl("Variables: +score, response", printed)))
expect_true(any(grepl(paste0("ARD rows: +", nrow(artifact$ard)), printed)))
expect_true(any(grepl(paste0("tinyard ", packageVersion("tinyard")), printed, fixed = TRUE)))
expect_stdout(print(analyze_ae(adae, by = "TRT01A", subject = "USUBJID",
  soc = "AEBODSYS", pt = "AEDECOD", population = adsl[adsl$SAFFL == "Y", ])),
  "Kind: +ae")
