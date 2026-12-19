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

contrast_ard <- ard_summary(contrast_data,
  by = "arm", variables = contrast_vars, n = TRUE, overall = TRUE, p = TRUE,
  test = contrast_test, difference = TRUE, reference = contrast_ref,
  conf.level = contrast_level, method = "wald"
)

# The reference arm is flagged in the group design rows.
reference_rows <- subset(contrast_ard, context == "design:group" &
  stat_name == "reference")
expect_identical(setNames(reference_rows$stat_value, reference_rows$group1_level),
  c(Active = 0, Control = 1, Empty = 0))

# The saved ARD must contain numeric results keyed by contrast, variable,
# category and statistic, not formatted cells or positions in the table.
contrast_value <- function(ard, group, var, ctx, stats) {
  vapply(stats, function(stat) {
    rows <- which(ard$group1 == "arm" & ard$group1_level == group &
      ard$variable == var &
      ard$context == ctx & ard$stat_name == stat)
    expect_identical(length(rows), 1L)
    ard$stat_value[rows]
  }, numeric(1), USE.NAMES = FALSE)
}
contrast_stats <- c("estimate", "conf.low", "conf.high", "conf.level")
expect_true(is.data.frame(contrast_ard) && is.numeric(contrast_ard$stat_value))
expect_true(all(vapply(contrast_ard[names(contrast_ard) != "stat_value"],
  is.character, logical(1))))

eligible <- contrast_data[!is.na(contrast_data$arm), ]
active <- eligible[eligible$arm == "Active", ]
control <- eligible[eligible$arm == "Control", ]
welch <- stats::t.test(active$score, control$score,
  var.equal = FALSE, conf.level = contrast_level)
expect_equal(
  contrast_value(contrast_ard, "Active", "score", "difference",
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
    contrast_value(contrast_ard, "Active", "response",
      paste0("difference:", category), contrast_stats),
    c(100 * (p1 - p0 + c(0, -half, half)), contrast_level),
    tolerance = 1e-10
  )
}
# An existing empty-arm contrast is not a missing key (or a zero estimate).
expect_equal(contrast_value(contrast_ard, "Empty", "response",
  "difference:Unused", contrast_stats), c(NA_real_, NA_real_, NA_real_, 0.9))

# The Newcombe selection and its method label survive saving and rendering.
newcombe_ard <- ard_summary(contrast_data, by = "arm",
  variables = contrast_vars, difference = TRUE, reference = contrast_ref,
  conf.level = contrast_level, method = "newcombe")
newcombe_saved <- local({
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(newcombe_ard, path)
  readRDS(path)
})
newcombe_view <- tbl_summary(newcombe_saved)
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
  contrast_value(newcombe_saved, "Active", "response",
    "difference:Yes", contrast_stats),
  c(hybrid_reference, contrast_level), tolerance = 1e-10
)
expect_identical(
  newcombe_saved$stat_label[
    newcombe_saved$context == "difference:Yes" &
      newcombe_saved$stat_name == "estimate"
  ][[1L]],
  "Newcombe hybrid score risk difference (percentage points)"
)
expect_true(any(grepl("Newcombe hybrid score",
  newcombe_view$meta$footnotes, fixed = TRUE)))

# Displaying a subset of a saved ARD matches computing only that subset.
contrast_flags <- list(by = "arm", n = TRUE, overall = TRUE, p = TRUE,
  difference = TRUE, reference = contrast_ref, conf.level = contrast_level,
  method = "wald")
direct_contrast <- function(variables = contrast_vars, label = NULL, ...) {
  ard <- do.call(ard_summary, c(list(contrast_data, variables = variables,
    label = label, test = contrast_test[variables]), contrast_flags))
  tbl_summary(ard, ...)
}
expect_contrast_parity <- function(actual, expected) {
  expect_identical(actual$table_body, expected$table_body)
  expect_identical(actual$meta, expected$meta)
  qc <- compare_ard(actual$ard, expected$ard, tolerance = 1e-10)
  expect_true(qc$ok)
}

# Round-trip the deliberately permuted ARD, then render without input data.
saved_contrast <- local({
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  idx <- seq_len(nrow(contrast_ard))
  saveRDS(contrast_ard[c(rev(idx[idx %% 2L == 0L]), idx[idx %% 2L == 1L]), ],
    path)
  readRDS(path)
})
contrast_view <- tbl_summary(saved_contrast)
expect_contrast_parity(contrast_view, tbl_summary(contrast_ard))
expect_identical(names(contrast_view$table_body), c("variable", "row_type",
  "label", "n", "stat_0", "stat_1", "stat_2", "stat_3", "p.value", "diff_1",
  "diff_3"))
expect_identical(contrast_view$table_body$diff_1[1:2], c("3.9 (-1.8, 9.7)", ""))
expect_true(any(grepl("Wald", contrast_view$meta$footnotes)))
expect_true(any(grepl("90% CI", contrast_view$meta$footnotes, fixed = TRUE)))
for (object in list(saved_contrast, contrast_view)) {
  expect_false(grepl("contrast-source-sentinel-",
    rawToChar(serialize(object, NULL, ascii = TRUE)), fixed = TRUE))
}

pooled_counts <- subset(contrast_ard, is.na(group1) &
  is.na(group1_level) & context == "variable" & stat_name == "n_nonmiss")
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
  display <- list(statistic = templates[vars], digits = 2, missing = "no",
    difference_digits = contrast_digits)
  rendered <- do.call(tbl_summary, c(list(saved_contrast, variables = vars,
    label = c(score = "Endpoint score")), display))
  expect_contrast_parity(rendered, do.call(direct_contrast,
    c(list(variables = vars, label = c(score = "Endpoint score")), display)))
  expect_identical(unique(rendered$table_body$variable), vars)
}

hidden <- tbl_summary(saved_contrast, n = FALSE, difference = FALSE)
expect_false(any(c("n", "diff_1", "diff_3") %in% names(hidden$table_body)))
expect_false(any(hidden$ard$stat_name == "n_nonmiss" |
  startsWith(hidden$ard$context, "difference")))
expect_error(tbl_summary(saved_contrast, difference = FALSE,
  difference_digits = 2), "`difference_digits` requires")

required <- with(saved_contrast, which(group1 == "arm" &
  group1_level == "Active" & variable == "response" &
  context == "difference:Yes" & stat_name == "conf.high"))
expect_identical(length(required), 1L)
incomplete_contrast <- saved_contrast[-required, ]
expect_error(tbl_summary(incomplete_contrast),
  pattern = "missing required statistic `conf.high`")
expect_error(tbl_summary(incomplete_contrast, variables = "score",
  difference = FALSE), "missing required statistic `conf.high`")

# Contrast rows need a reference group in the design rows.
no_reference <- saved_contrast[saved_contrast$stat_name != "reference", ]
expect_error(tbl_summary(no_reference), "not described by its design rows")
wrong_conf <- saved_contrast
wrong_conf$stat_value[wrong_conf$stat_name == "conf.level" &
  wrong_conf$group1_level %in% "Active"] <- 0.8
expect_error(tbl_summary(wrong_conf, difference = FALSE),
  "share one confidence level")

# These are literal response levels and arm labels, not ARD namespaces
# or delimiters to split.
literal_data <- data.frame(
  arm = rep(c("A:B", "difference:C"), each = 5L),
  response = rep(c("", "variable", "difference", "difference:literal", "test"), 2L),
  unobserved = NA_character_
)
literal_diff <- ard_summary(literal_data, by = "arm", difference = TRUE,
  reference = "difference:C")
# A separator in an arm label does not alter the stored arm selector.
literal_vs <- ard_summary(transform(literal_data, arm = sub(":", " vs ", arm,
  fixed = TRUE)), by = "arm", difference = TRUE)
expect_identical(unique(subset(literal_vs,
  startsWith(context, "difference:") & stat_name == "estimate")$group1_level),
  "difference vs C")
literal_tab <- tbl_summary(literal_diff)
expect_true(all(c("difference:", "difference:variable", "difference:difference",
  "difference:difference:literal", "difference:test") %in% literal_tab$ard$context))
expect_true(all(literal_tab$table_body$diff_1[
  literal_tab$table_body$variable == "unobserved"] == ""))
expect_identical(tbl_summary(literal_diff, variables = "unobserved")$
  table_body$diff_1, c("", ""))

# Without `reference`, the first arm is the comparator.
first_ref <- ard_summary(contrast_data, by = "arm", variables = "score",
  difference = TRUE)
expect_identical(subset(first_ref, stat_name == "reference" &
  stat_value == 1)$group1_level, "Active")
expect_identical(subset(first_ref, context == "difference" &
  stat_name == "estimate")$group1_level, c("Control", "Empty"))

no_contrasts <- ard_summary(contrast_data, by = "arm",
  variables = contrast_vars, n = TRUE)
expect_false("reference" %in% no_contrasts$stat_name)
expect_error(tbl_summary(no_contrasts, difference = TRUE),
  pattern = "`difference` results were not computed")
expect_error(tbl_summary(ard_summary(contrast_data, by = "arm",
  variables = contrast_vars), n = TRUE), pattern = "`n` results were not computed")
expect_error(ard_summary(contrast_data, by = "arm",
  variables = "response", method = "newcombe"),
  pattern = "method.*require.*difference")
expect_error(ard_summary(contrast_data, variables = "response", difference = TRUE),
  pattern = "grouping column")
