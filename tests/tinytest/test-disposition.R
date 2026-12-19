library(tinyard)

d <- data.frame(
  id = paste0("s", 1:6),
  arm = factor(c("A", "A", "A", "B", "B", "B"), levels = c("A", "B", "C")),
  sex = factor(c("F", "F", "M", "F", "M", "M")),
  site = c("1", "1", "2", "1", NA, "2"),
  status = factor(c("COMPLETED", "DISCONTINUED", "DISCONTINUED", NA,
    "COMPLETED", "DISCONTINUED"), levels = c("COMPLETED", "DISCONTINUED")),
  reason = c("", "AE", NA, "", "", "AE"),
  safety = c("Y", "N", NA, "Y", "Y", "N")
)
ard <- ard_disposition(d, by = "arm", subject = "id", status = "status",
  reason = "reason", reason_for = "DISCONTINUED",
  flags = c("Safety" = "safety"), overall = TRUE)

value <- function(x, context, label, arm, stat) {
  order <- x[x$context == context & x$stat_name == "order" &
    x$stat_label == label, , drop = FALSE]
  x$stat_value[x$variable == order$variable & x$context == context &
    x$stat_name == stat & x$group1_level %in% arm]
}
expect_identical(value(ard, "disposition:status", "DISCONTINUED", "A", "n"), 2)
expect_identical(value(ard, "disposition:status", "DISCONTINUED", "A", "N"), 3)
expect_equal(value(ard, "disposition:status", "DISCONTINUED", "A", "p"),
  100 * 2 / 3)
expect_identical(value(ard, "disposition:reason", "AE", "A", "N"), 2)
expect_identical(value(ard, "disposition:reason", "AE", "A", "p"), 50)
expect_identical(value(ard, "disposition:reason", "(Missing)", "A", "p"), 50)
expect_identical(value(ard, "disposition:reason", "AE", "B", "p"), 100)
expect_identical(value(ard, "disposition:status", "(Missing)", "B", "n"), 1)
expect_identical(value(ard, "disposition:flag_missing", "Missing", "A", "n"), 1)
expect_identical(value(ard, "disposition:reason", "AE", "C", "n"), 0)
expect_identical(value(ard, "disposition:reason", "AE", "C", "N"), 0)
expect_identical(value(ard, "disposition:reason", "AE", "C", "p"), NA_real_)
expect_identical(value(ard, "disposition:status", "DISCONTINUED", NA, "n"), 3)
expect_identical(value(ard, "disposition:status", "DISCONTINUED", NA, "p"), 50)
expect_equal(value(ard, "disposition:reason", "AE", NA, "p"), 200 / 3)

# Declared but unobserved reason levels remain visible with zero counts.
factor_reason <- d
factor_reason$reason <- factor(factor_reason$reason,
  levels = c("", "AE", "OTHER"))
factor_ard <- ard_disposition(factor_reason, by = "arm", subject = "id",
  status = "status", reason = "reason", reason_for = "DISCONTINUED")
expect_identical(value(factor_ard, "disposition:reason", "OTHER", "A", "n"), 0)
expect_identical(value(factor_ard, "disposition:reason", "OTHER", "A", "N"), 2)

tab <- tbl_disposition(ard)
expect_true(any(grepl("NE", tab$table_body$result_3, fixed = TRUE)))
expect_true(all(c("result_1", "result_2", "result_3", "result_4") %in%
  names(tab$table_body)))
expect_true(nrow(trace_ard(tab)) > 0L)
expect_identical(read_ard_csv({
  path <- tempfile(fileext = ".csv")
  write_ard_csv(ard, path)
  path
}), ard)
unlink(path)
expect_identical(tbl_disposition(readRDS({
  path <- tempfile(fileext = ".rds")
  saveRDS(ard, path)
  path
})), tab)
unlink(path)

# Independent counts and denominators across joint groups and strata.
joint <- ard_disposition(d, by = c("arm", "sex"), strata = "site",
  subject = "id", status = "status", reason = "reason",
  reason_for = "DISCONTINUED", overall = TRUE)
joint_tab <- tbl_disposition(joint)
expect_true(nrow(trace_ard(joint_tab)) > 0L)
picked <- joint[joint$context == "disposition:status" &
  joint$stat_name == "n" & joint$stat_label == "n" &
  joint$group1_level %in% "A" & joint$group2_level %in% "F" &
  joint$strata1_level %in% "1", ]
disc_id <- joint$variable[joint$context == "disposition:status" &
  joint$stat_name == "order" & joint$stat_label == "DISCONTINUED"][[1L]]
expect_identical(picked$stat_value[picked$variable == disc_id],
  as.double(sum(d$arm == "A" & d$sex == "F" & !is.na(d$site) &
    d$site == "1" & !is.na(d$status) & d$status == "DISCONTINUED")))
expect_true(any(is.na(joint$strata1_level) & joint$strata1 == "site"))

# The fixed builder is the equivalent generic cell map plus its footnote.
single <- ard_disposition(d, subject = "id", status = "status")
order <- single[single$context == "disposition:status" &
  single$stat_name == "order", ]
rows <- data.frame(variable = order$variable, context = order$context,
  label = order$stat_label, template = "{n} ({p}%)", digits = 1,
  row_type = "term")
cells <- data.frame(row = seq_len(nrow(rows)), column = "result_1", blank = FALSE)
hand <- tbl_from_ard(single, rows, cells = cells,
  column_labels = c(result_1 = "Overall")) |>
  add_footnote(paste(
    "n (%). Status and flag percentages use the input population;",
    "reason percentages use subjects with the corresponding status.",
    "NE: denominator is zero."))
expect_identical(tbl_disposition(single), hand)

expect_error(ard_disposition(rbind(d, d[1, ]), subject = "id", status = "status"),
  "unique row per subject")
expect_error(ard_disposition(transform(d, arm = replace(arm, 1, NA)),
  by = "arm", subject = "id", status = "status"), "Grouping values")
expect_error(ard_disposition(d, subject = "id", status = "status",
  reason = "reason"), "both `reason` and `reason_for`")
expect_error(ard_disposition(d, subject = "id", status = "status",
  reason = "reason", reason_for = "NOT A STATUS"), "status values")
expect_error(ard_disposition(transform(d, safety = "UNKNOWN"), subject = "id",
  status = "status", flags = "safety"), "Y, N, or missing")
expect_error(tbl_disposition(d), "ard_disposition")
expect_error(tbl_disposition(ard_summary(d, by = "arm", variables = "status")),
  "ard_disposition")
expect_error(tbl_disposition(ard, digits = -1), "digits")
