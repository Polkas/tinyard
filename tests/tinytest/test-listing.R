library(tinyard)

# Inner groups restart when an outer key changes. A key that reappears
# later is shown again; other columns are never suppressed.
records <- data.frame(
  Subject = c("02", "02", "02", "01", "01", "02", NA, NA, ""),
  Visit = factor(c("Day 1", "Day 1", "Day 2", "Day 2", "Day 2",
    "Day 2", "Day 2", "Day 2", "Day 2")),
  Record = 9:1,
  label = rep("  Result", 9),
  variable = as.Date("2026-01-01") + 0:8,
  row_type = c(rep("Observed", 8), NA)
)
source <- records
listing <- tbl_listing(records, group_by = c("Subject", "Visit"))
expect_true(methods::validObject(listing))
expect_identical(records, source)
expect_identical(listing$ard, data.frame())
expect_identical(names(listing$table_body), names(records))
expect_identical(listing$table_body$Subject,
  c("02", "", "", "01", "", "02", "", "", ""))
expect_identical(listing$table_body$Visit,
  c("Day 1", "", "Day 2", "Day 2", "", "Day 2", "Day 2", "", "Day 2"))
expect_identical(listing$table_body$Record, as.character(records$Record))
expect_identical(listing$table_body$label, records$label)
expect_identical(listing$table_body$variable, as.character(records$variable))
expect_identical(listing$table_body$row_type, c(rep("Observed", 8), ""))
expect_identical(tbl_listing(records)$table_body$Visit,
  as.character(records$Visit))
expect_identical(
  tbl_listing(records, c("Visit", "Subject"))$table_body$Subject[3L],
  "02"
)
# Compare original values, not formatted strings.
close <- c(1, 1 + .Machine$double.eps, 1 + .Machine$double.eps)
expect_identical(
  tbl_listing(data.frame(Key = close), "Key")$table_body$Key,
  c("1", "1", "")
)
expect_identical(tbl_listing(data.frame(`Data value` = 1, check.names = FALSE))$table_body,
  data.frame(`Data value` = "1", check.names = FALSE))

decorated <- listing |>
  modify_header(Subject = "Subject ID") |>
  modify_spanning_header(Identifiers = c("Subject", "Visit")) |>
  add_title("Visit listing") |>
  add_footnote("Source: visit records.")
expect_true(methods::validObject(decorated))
expect_identical(decorated$table_body, listing$table_body)
expect_identical(decorated$ard, listing$ard)
expect_identical(listing$meta$titles, character())
expect_identical(unname(listing$meta$headers["Subject"]), "Subject")
named_x <- tbl_listing(data.frame(x = 1)) |> modify_header(x = "ID")
expect_identical(named_x$meta$headers[["x"]], "ID")
expect_error(modify_header(listing, Subject = "Subject (N = {N})"),
  "population count")
expect_error(trace_ard(listing), "listing has no ARD")
expect_error(tbl_stack(listing), "listing has no ARD")

before_render <- decorated
expect_true(methods::is(as_tinytable(decorated), "tinytable"))
plain <- paste(capture.output(methods::show(decorated)), collapse = "\n")
expect_true(any(grepl("A B C", capture.output(methods::show(
  tbl_listing(data.frame(Value = "A\tB\nC"))
)), fixed = TRUE)))
expect_true(grepl("Subject ID", plain, fixed = TRUE))
rtf <- as_rtf(decorated)
scientific_rtf <- as_rtf(tbl_listing(data.frame(Value = c(1e5, 1.5))))
expect_true(grepl("1e+05\\cell", scientific_rtf, fixed = TRUE))
expect_true(grepl("\\tab 1\\tab .5\\cell", scientific_rtf, fixed = TRUE))
timed <- tbl_listing(data.frame(
  Started = as.POSIXct(c("2024-03-01 00:00:00", "2024-03-01 08:15:00", NA),
    tz = "UTC"),
  Elapsed = as.difftime(c(0, 1.5, NA), units = "hours")
))
expect_identical(timed$table_body$Started,
  c("2024-03-01 00:00:00 UTC", "2024-03-01 08:15:00 UTC", ""))
expect_identical(timed$table_body$Elapsed, c("0 hours", "1.5 hours", ""))
for (text in c("Visit listing", "Subject ID", "Source: visit records.",
  "Identifiers", "  Result", "02\\cell")) {
  expect_true(grepl(text, rtf, fixed = TRUE), info = text)
}
rtf_path <- tempfile(fileext = ".rtf")
expect_identical(as_rtf(decorated, file = rtf_path), rtf_path)
expect_true(file.exists(rtf_path))
unlink(rtf_path)
if (requireNamespace("flextable", quietly = TRUE)) {
  ft <- flextable::as_flextable(decorated)
  expect_true(inherits(ft, "flextable"))
  expect_identical(flextable::nrow_part(ft, "body"), nrow(records))
  row_id <- tbl_listing(data.frame(.row_id = "001", .tinyard_row_id = "002"))
  html <- as.character(flextable::htmltools_value(flextable::as_flextable(row_id)))
  expect_true(grepl(".row_id", html, fixed = TRUE))
  expect_true(grepl("001", html, fixed = TRUE))
  expect_true(grepl("002", html, fixed = TRUE))
}
expect_identical(decorated, before_render)
expect_error(as_rtf(tbl_listing(data.frame(Value = 1.25, Other = "x")),
  col_widths = c(.1501, 1)), "wider than its")
md <- tinytable::save_tt(as_tinytable(tbl_listing(data.frame(
  Item = c("ALPHA\tBETA", "ALPHA\rBETA"), ID = "MARKER"))), "markdown")
expect_false(grepl("ALPHA[\t\r]BETA", md))
expect_true(grepl("ALPHA BETA", md, fixed = TRUE))

empty <- tbl_listing(records[FALSE, "Subject", drop = FALSE], "Subject")
expect_true(methods::validObject(empty))
expect_identical(dim(empty$table_body), c(0L, 1L))
expect_true(grepl("No data", as_rtf(empty), fixed = TRUE))
expect_true(methods::is(as_tinytable(empty), "tinytable"))
if (requireNamespace("flextable", quietly = TRUE)) {
  empty_ft <- flextable::as_flextable(empty)
  expect_identical(flextable::nrow_part(empty_ft, "body"), 1L)
  expect_true(grepl("No data", flextable::htmltools_value(empty_ft), fixed = TRUE))
}

expect_error(tbl_listing(list(A = 1)), "data frame")
expect_error(tbl_listing(data.frame()), "uniquely named columns")
expect_error(tbl_listing(setNames(data.frame(A = 1, B = 2), c("A", "A"))),
  "uniquely named columns")
expect_error(tbl_listing(data.frame(A = I(list(1:2)))), "atomic vectors")
expect_error(tbl_listing(data.frame(A = I(matrix(1:2, nrow = 1)))),
  "atomic vectors")
for (bad in list("UNKNOWN", c("Subject", "Subject"), NA_character_, 1)) {
  expect_error(tbl_listing(records, bad), "group_by.*distinct columns")
}
expect_error(methods::initialize(listing, ard = data.frame(x = 1)),
  "listing cannot have ARD")

# Key columns: moved left, optional stable sort, labels, na_str.
keyed <- data.frame(Value = c(3, NA, 1, 2), Arm = c("B", "A", "B", "A"),
  Site = factor(c("x", "y", "x", NA), levels = c("y", "x")))
attr(keyed$Arm, "label") <- "Treatment arm"
sorted <- tbl_listing(keyed, c("Arm", "Site"), sort = TRUE, na_str = "-")
expect_identical(names(sorted$table_body), c("Arm", "Site", "Value"))
expect_identical(unname(sorted$meta$headers), c("Treatment arm", "Site", "Value"))
expect_identical(sorted$table_body$Arm, c("A", "", "B", ""))
expect_identical(sorted$table_body$Site, c("y", "-", "x", ""))
expect_identical(sorted$table_body$Value, c("-", "2", "3", "1"))
expect_identical(tbl_listing(keyed, "Arm")$table_body$Value, c("3", "", "1", "2"))
expect_identical(names(tbl_listing(keyed, "Site")$table_body),
  c("Site", "Value", "Arm"))
expect_error(tbl_listing(keyed, sort = NA), "sort")
expect_error(tbl_listing(keyed, na_str = NA_character_), "na_str")

# Formatting is column-specific and grouping compares unformatted keys.
numeric_listing <- tbl_listing(data.frame(
  Key = c(1.001, 1.002, 1.002), Value = c(1e5, 1.25, NA_real_)),
  group_by = "Key", digits = c(Key = 2, Value = 2), na_str = "Missing")
expect_identical(numeric_listing$table_body$Key, c("1.00", "1.00", ""))
expect_identical(numeric_listing$table_body$Value,
  c("100000.00", "1.25", "Missing"))
for (bad in list(c(2), c(Value = -1), c(Value = 1.5),
  c(Value = 16), c(unknown = 2), c(Value = NA_real_),
  c(Value = 2, Value = 3))) {
  expect_error(tbl_listing(data.frame(Value = 1), digits = bad), "digits")
}
expect_error(tbl_listing(data.frame(Value = "1"), digits = c(Value = 2)),
  "unclassed numeric")

# Page breaks are controlled by the reader; repeating every key makes
# continuation rows self-identifying regardless of their page position.
repeat_listing <- tbl_listing(data.frame(
  Subject = c("ID-01", "ID-01", "ID-01"),
  Visit = c("V1", "V1", "V2"), Value = 1:3),
  c("Subject", "Visit"))
default_rtf <- as_rtf(repeat_listing, decimal = FALSE)
repeat_rtf <- as_rtf(repeat_listing, decimal = FALSE, repeat_keys = TRUE)
count_text <- function(text, needle) {
  length(gregexpr(needle, text, fixed = TRUE)[[1L]][
    gregexpr(needle, text, fixed = TRUE)[[1L]] > 0L])
}
expect_equal(count_text(default_rtf, "ID-01\\cell"), 1L)
expect_equal(count_text(repeat_rtf, "ID-01\\cell"), 3L)
expect_equal(count_text(repeat_rtf, "V1\\cell"), 2L)
expect_identical(repeat_listing$table_body$Subject, c("ID-01", "", ""))
expect_error(as_rtf(repeat_listing, repeat_keys = NA), "repeat_keys")
expect_true(nzchar(as_rtf(tbl_listing(data.frame(A = "x")), repeat_keys = TRUE)))
old_listing <- repeat_listing
old_listing@state$keys <- NULL
expect_true(methods::validObject(old_listing))
expect_error(as_rtf(old_listing, repeat_keys = TRUE), "rebuild")

# Wider listing content receives more space; explicit widths still win.
width_listing <- tbl_listing(data.frame(
  Description = "A much longer description for the listing", ID = "A"))
width_rtf <- as_rtf(width_listing, decimal = FALSE)
edges <- as.integer(sub(".*\\\\cellx([0-9]+).*", "\\1",
  grep("\\\\cellx", strsplit(width_rtf, "\n")[[1L]], value = TRUE)[1:2]))
expect_true(edges[1L] > diff(edges))
manual_rtf <- as_rtf(width_listing, col_widths = c(1, 2), decimal = FALSE)
manual_edges <- as.integer(sub(".*\\\\cellx([0-9]+).*", "\\1",
  grep("\\\\cellx", strsplit(manual_rtf, "\n")[[1L]], value = TRUE)[1:2]))
expect_equal(manual_edges, c(1440L, 4320L))
