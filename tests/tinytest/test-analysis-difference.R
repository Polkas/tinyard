contrast_data <- data.frame(
  arm = factor(c(rep("Active", 4L), rep("Control", 5L), NA),
    levels = c("Active", "Control", "Empty")),
  score = c(5, 6, 12, NA, 1, 3, 5, 6, NA, 999),
  response = factor(c("Yes", "Yes", "No", NA, "No", "Yes", "No", "No",
    "Yes", "Yes"), levels = c("Yes", "No", "Unused")),
  record_id = paste0("contrast-source-sentinel-", seq_len(10L))
)
contrast_vars <- c("score", "response")
contrast_test <- c(score = "t.test", response = "fisher.test")
contrast_level <- 0.9
contrast_ref <- "Control" # Not the first arm.

contrast_analysis <- analyze_summary(contrast_data,
  by = "arm", include = contrast_vars, n = TRUE, overall = TRUE, p = TRUE,
  test = contrast_test, difference = TRUE, reference = contrast_ref,
  conf.level = contrast_level
)

# The saved ARD must contain numeric results keyed by contrast, variable,
# category and statistic, not formatted cells or positions in the table.
contrast_value <- function(ard, group, var, ctx, stats) {
  vapply(stats, function(stat) {
    rows <- which(ard$group_var == "arm" & ard$group_level == group &
      is.na(ard$strata_var) & is.na(ard$strata_level) & ard$variable == var &
      ard$context == ctx & ard$stat_name == stat)
    expect_identical(length(rows), 1L)
    ard$stat_value[rows]
  }, numeric(1), USE.NAMES = FALSE)
}
contrast_stats <- c("estimate", "conf.low", "conf.high", "conf.level")
contrast_ard <- contrast_analysis$ard
expect_true(is.data.frame(contrast_ard) && is.numeric(contrast_ard$stat_value))
expect_true(all(vapply(contrast_ard[names(contrast_ard) != "stat_value"],
  is.character, logical(1))))

eligible <- contrast_data[!is.na(contrast_data$arm), ]
active <- eligible[eligible$arm == "Active", ]
control <- eligible[eligible$arm == "Control", ]
welch <- stats::t.test(active$score, control$score,
  var.equal = FALSE, conf.level = contrast_level)
expect_equal(
  contrast_value(contrast_ard, "Active vs Control", "score", "difference",
    contrast_stats),
  c(welch$estimate[[1L]] - welch$estimate[[2L]], welch$conf.int, contrast_level),
  tolerance = 1e-10
)

# Wald intervals use the observed responses in each arm, not header Ns.
active_resp <- active$response[!is.na(active$response)]
control_resp <- control$response[!is.na(control$response)]
for (category in levels(eligible$response)) {
  p1 <- mean(active_resp == category)
  p0 <- mean(control_resp == category)
  half <- stats::qnorm((1 + contrast_level) / 2) *
    sqrt(p1 * (1 - p1) / length(active_resp) +
      p0 * (1 - p0) / length(control_resp))
  expect_equal(
    contrast_value(contrast_ard, "Active vs Control", "response",
      paste0("difference:", category), contrast_stats),
    c(100 * (p1 - p0 + c(0, -half, half)), contrast_level),
    tolerance = 1e-10
  )
}
# An existing empty-arm contrast is not a missing key (or a zero estimate).
expect_equal(contrast_value(contrast_ard, "Empty vs Control", "response",
  "difference:Unused", contrast_stats), c(NA_real_, NA_real_, NA_real_, 0.9))

# The Newcombe selection and its method label survive saving and rendering.
newcombe_analysis <- analyze_summary(contrast_data, by = "arm",
  include = contrast_vars, difference = TRUE, reference = contrast_ref,
  conf.level = contrast_level, method = "newcombe")
expect_identical(newcombe_analysis$contrasts$columns$diff_1$method, "newcombe")
newcombe_saved <- local({
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(newcombe_analysis, path)
  readRDS(path)
})
newcombe_view <- tbl_from_analysis(newcombe_saved)
newcombe_wilson <- function(n, N) {
  z <- qnorm(1 - (1 - contrast_level) / 2)
  p <- n / N
  center <- (p + z^2 / (2 * N)) / (1 + z^2 / N)
  half <- z * sqrt(p * (1 - p) / N + z^2 / (4 * N^2)) /
    (1 + z^2 / N)
  c(p = p, low = max(0, center - half), high = min(1, center + half))
}
active_w <- newcombe_wilson(2, 3)
control_w <- newcombe_wilson(2, 5)
delta <- active_w[["p"]] - control_w[["p"]]
hybrid_reference <- 100 * c(
  delta,
  delta - sqrt((active_w[["p"]] - active_w[["low"]])^2 +
    (control_w[["high"]] - control_w[["p"]])^2),
  delta + sqrt((active_w[["high"]] - active_w[["p"]])^2 +
    (control_w[["p"]] - control_w[["low"]])^2)
)
expect_equal(
  contrast_value(newcombe_saved$ard, "Active vs Control", "response",
    "difference:Yes", contrast_stats),
  c(hybrid_reference, contrast_level), tolerance = 1e-10
)
expect_identical(
  newcombe_saved$ard$stat_label[
    newcombe_saved$ard$context == "difference:Yes" &
      newcombe_saved$ard$stat_name == "estimate"
  ][[1L]],
  "Newcombe hybrid score risk difference (percentage points)"
)
expect_true(any(grepl("Newcombe hybrid score",
  newcombe_view$meta$footnotes, fixed = TRUE)))

legacy_contrast <- function(include = contrast_vars, label = NULL,
                            statistic = NULL, digits = NULL,
                            missing = "ifany", difference_digits = NULL) {
  tbl_summary(contrast_data, by = "arm", include = include, label = label,
    statistic = statistic, digits = digits, missing = missing) |>
    add_n() |>
    add_overall() |>
    add_p(test = contrast_test[include]) |>
    add_difference(reference = contrast_ref, conf.level = contrast_level,
      digits = difference_digits)
}
expect_contrast_parity <- function(actual, expected) {
  expect_identical(actual$table_body, expected$table_body)
  expect_identical(actual$meta, expected$meta)
  qc <- compare_ard(actual$ard, expected$ard, tolerance = 1e-10)
  expect_identical(unname(vapply(qc, nrow, integer(1))), c(0L, 0L, 0L))
}

# Round-trip the deliberately permuted artifact, then render without input.
saved_contrast <- local({
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  shuffled <- contrast_analysis
  idx <- seq_len(nrow(shuffled$ard))
  shuffled$ard <- shuffled$ard[c(rev(idx[idx %% 2L == 0L]), idx[idx %% 2L == 1L]), ]
  saveRDS(shuffled, path)
  readRDS(path)
})
contrast_view <- tbl_from_analysis(saved_contrast)
expect_contrast_parity(contrast_view, legacy_contrast())
for (object in list(saved_contrast, contrast_view)) {
  expect_false(grepl("contrast-source-sentinel-",
    rawToChar(serialize(object, NULL, ascii = TRUE)), fixed = TRUE))
}
expect_error(add_p(contrast_view), pattern = "requires source data")

pooled_counts <- subset(contrast_ard, is.na(group_var) &
  group_level == "Overall" & context == "variable" & stat_name == "n_nonmiss")
expected_counts <- colSums(!is.na(eligible[contrast_vars]))
expect_equal(setNames(pooled_counts$stat_value, pooled_counts$variable)[contrast_vars],
  expected_counts)
body <- contrast_view$table_body
expect_identical(body$n,
  ifelse(body$row_type == "label", as.character(expected_counts[body$variable]), ""))
expect_identical(contrast_view$meta$headers[["stat_0"]],
  sprintf("Overall\n(N = %d)", nrow(eligible)))

templates <- list(score = c(Median = "{median}", Range = "{min}, {max}"),
  response = "{n}/{N}")
contrast_digits <- c(estimate = 3, conf.low = 2, conf.high = 4)
for (vars in list(rev(contrast_vars), "score")) {
  display <- list(include = vars, label = c(score = "Endpoint score"),
    statistic = templates[vars], digits = 2, missing = "no",
    difference_digits = contrast_digits)
  rendered <- do.call(tbl_from_analysis, c(list(analysis = saved_contrast), display))
  expect_contrast_parity(rendered, do.call(legacy_contrast, display))
  expect_identical(unique(rendered$table_body$variable), vars)
}

hidden <- tbl_from_analysis(saved_contrast, n = FALSE, difference = FALSE)
expect_false(any(c("n", "diff_1", "diff_3") %in% names(hidden$table_body)))
expect_false(any(hidden$ard$stat_name == "n_nonmiss" |
  startsWith(hidden$ard$context, "difference")))

incomplete_contrast <- saved_contrast
required <- with(incomplete_contrast$ard, which(group_var == "arm" &
  group_level == "Active vs Control" & variable == "response" &
  context == "difference:Yes" & stat_name == "conf.high"))
expect_identical(length(required), 1L)
incomplete_contrast$ard <- incomplete_contrast$ard[-required, ]
expect_error(tbl_from_analysis(incomplete_contrast),
  pattern = "[Mm]issing.*(statistic|result|key|contrast)")
expect_error(tbl_from_analysis(incomplete_contrast, include = "score",
  difference = FALSE), "missing required statistic `conf.high`")

no_contrast_metadata <- saved_contrast
no_contrast_metadata$contrasts <- NULL
expect_error(tbl_from_analysis(no_contrast_metadata), "not described by summary metadata")
expect_error(tbl_from_analysis(no_contrast_metadata, include = "score",
  difference = FALSE), "not described by summary metadata")
partial_metadata <- saved_contrast
partial_metadata$contrasts$columns[[1L]] <- NULL
expect_error(tbl_from_analysis(partial_metadata, difference = FALSE),
  "difference metadata")
wrong_conf <- saved_contrast
wrong_conf$contrasts$columns[[1L]]$conf.level <- 0.8
expect_error(tbl_from_analysis(wrong_conf, difference = FALSE),
  "confidence levels do not match")
wrong_comparison <- saved_contrast
wrong_comparison$contrasts$columns[[1L]]$comparison <- "Unknown"
expect_error(tbl_from_analysis(wrong_comparison, difference = FALSE),
  "metadata for difference column")

# These are literal response levels and arm labels, not ARD namespaces
# or delimiters to split. Legacy version 1 Wald lists lacked $method.
literal_data <- data.frame(
  arm = rep(c("A vs B", "B vs C"), each = 5L),
  response = rep(c("", "variable", "difference", "difference:literal", "test"), 2L),
  unobserved = NA_character_
)
literal_diff <- analyze_summary(literal_data, by = "arm", difference = TRUE,
  reference = "B vs C")
legacy_wald <- literal_diff
legacy_wald$contrasts$columns[[1L]]$method <- NULL
literal_tab <- tbl_from_analysis(legacy_wald)
expect_identical(literal_tab, tbl_from_analysis(literal_diff))
expect_identical(literal_tab$table_body, add_difference(
  tbl_summary(literal_data, by = "arm"), reference = "B vs C")$table_body)
expect_true(all(c("difference:", "difference:variable", "difference:difference",
  "difference:difference:literal", "difference:test") %in% literal_tab$ard$context))
expect_true(all(literal_tab$table_body$diff_1[
  literal_tab$table_body$variable == "unobserved"] == ""))
expect_identical(tbl_from_analysis(legacy_wald, include = "unobserved")$
  table_body$diff_1, c("", ""))

no_contrasts <- analyze_summary(contrast_data, by = "arm",
  include = contrast_vars, n = TRUE)
expect_identical(tbl_from_analysis(no_contrasts)$table_body,
  add_n(tbl_summary(contrast_data, by = "arm", include = contrast_vars))$table_body)
expect_error(tbl_from_analysis(no_contrasts, difference = TRUE),
  pattern = "difference.*not computed")
expect_error(tbl_from_analysis(analyze_summary(contrast_data, by = "arm",
  include = contrast_vars), n = TRUE), pattern = "n.*not computed")
expect_error(analyze_summary(contrast_data, by = "arm",
  include = "response", method = "newcombe"),
  pattern = "method.*require.*difference")
