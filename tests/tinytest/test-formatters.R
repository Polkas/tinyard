# Statistic templates and precision, exercised through tbl_summary() cells.
# y has N = 4, n = 3, n_miss = 1, p_miss = 25, mean = 2.25 and sd = 1.25.
cell <- function(template, digits = NULL, y = c(1, 3.5, 2.25, NA)) {
  if (!is.null(digits)) digits <- list(y = digits)
  tab <- tbl_summary(ard_summary(data.frame(y = y)), statistic = list(y = template),
    digits = digits
  )
  tab$table_body$stat_1[[1L]]
}

expect_identical(
  cell("{N}: {n} ({p_miss}%); missing = {n_miss}"),
  "4: 3 (25.0%); missing = 1"
)
expect_identical(cell("{mean} ({sd}); {n} / {n}"), "2.3 (1.3); 3 / 3")
expect_identical(cell("{n}/{mean}/{sd}", 2L), "3/2.25/1.25")
expect_identical(cell("{n}/{mean}/{p_miss}", c(mean = 2)), "3/2.25/25.0")
expect_identical(cell("{n}/{mean}/{p_miss}", c(n = 1, p_miss = 0)), "3.0/2.3/25")
expect_identical(cell("\u00b5 {n}{p_miss}"), "\u00b5 325.0")
expect_identical(cell("Mean\n({mean})"), "Mean\n(2.3)")
expect_identical(cell("plain text"), "plain text")

# Doubled braces are literal, as in glue.
expect_identical(cell("{{n}}"), "{n}")
expect_identical(cell("{{{n}}}"), "{3}")
expect_identical(cell("{n}}}"), "3}")
expect_identical(cell("{{}}"), "{}")

for (template in c(
  "{", "}", "{n", "n}", "{}", "{ n }", "{n}}", "{{n}",
  "{unknown}}"
)) {
  expect_error(cell(template), "Malformed statistic placeholder")
}
expect_error(
  cell("{mean} {unknown} {unknown}"),
  "unknown statistic\\(s\\): unknown\\. Available: N, n,"
)
for (template in list(NA_character_, character(), 1)) {
  expect_error(cell(template), "`statistic` for `y`")
}
for (digits in list(
  -1, 0.5, NA_real_, Inf, "1", c(1, 2), numeric(),
  c(n = 1, mean = NA_real_), c(n = 1, n = 2)
)) {
  expect_error(cell("{n}", digits), "`digits` for `y`")
}

# Clinical rounding is half away from zero on the decimal value; sprintf()
# alone rounds the binary value (half to even for exact ties).
rounded <- function(x, digits) {
  mapply(function(x, d) cell("{mean}", c(mean = d), x), x, digits)
}
x <- c(
  2.675, 1.005, 0.125, 2.25, 58.5, -2.5, -0.04, 0.15, 1234567.125,
  2.6749999, 0.5, 1.45
)
expect_identical(
  rounded(x, c(2, 2, 2, 1, 0, 0, 1, 1, 2, 2, 0, 1)),
  c(
    "2.68", "1.01", "0.13", "2.3", "59", "-3", "0.0", "0.2",
    "1234567.13", "2.67", "1", "1.5"
  )
)
expect_identical(
  rounded(c(NA, NaN, 0), 1),
  c("NE", "NE", "0.0")
)

expect_equal(round5(c(2.25, -2.25, 2.675, -25), c(1, 1, 2, -1)),
  c(2.3, -2.3, 2.68, -30))
expect_identical(round5(c(NA_real_, NaN, Inf), 1), c(NA_real_, NaN, Inf))
expect_identical(round5(1234567890123456), 1234567890123456)
expect_error(round5(structure(15, class = "integer64")), "unclassed")
expect_error(round5(2.25, 0.5), "`digits`")
local({
  old <- options(tinyard.round_type = "even")
  on.exit(options(old))
  ard <- ard_summary(data.frame(y = 2.25))
  render_mean <- function() {
    tbl_summary(ard, statistic = list(y = "{mean}"))$table_body$stat_1[[1L]]
  }
  expect_identical(render_mean(), "2.2")
  options(tinyard.round_type = "round5")
  expect_identical(render_mean(), "2.3")
  expect_equal(ard$stat_value[ard$stat_name == "mean"], 2.25)
  options(tinyard.round_type = NA_character_)
  expect_error(render_mean(), "tinyard.round_type")
})

# options(tinyard.missing) relabels missing results in every builder and
# output format; the ARD keeps numeric NA.
arm_data <- data.frame(
  arm = factor(c("A", "A", "B", "B"), levels = c("A", "B", "C")),
  score = c(10, 12, NA, NA)
)
old_options <- options(tinyard.missing = "n/a")
missing_ard <- ard_summary(arm_data, by = "arm", variables = "score",
  difference = TRUE, reference = "A")
missing_tab <- tbl_summary(missing_ard, difference = TRUE)
missing_rtf <- tempfile(fileext = ".rtf")
as_rtf(missing_tab, missing_rtf)
options(old_options)
score_row <- missing_tab$table_body$variable == "score" &
  missing_tab$table_body$row_type != "missing"
expect_identical(
  unlist(missing_tab$table_body[score_row, c("stat_2", "stat_3")],
    use.names = FALSE),
  c("n/a (n/a)", "n/a (n/a)")
)
expect_identical(unique(missing_tab$table_body$diff_2[score_row]), "n/a")
expect_true(any(grepl("n/a (n/a)", readLines(missing_rtf), fixed = TRUE)))
expect_false(any(grepl("\\bNE\\b", unlist(missing_tab$table_body))))
expect_true(all(is.na(missing_ard$stat_value[
  missing_ard$group1_level == "C" & missing_ard$stat_name == "mean"])))
expect_identical(rounded(NA_real_, 1), "NE")
old_options <- options(tinyard.missing = NA_character_)
expect_error(rounded(NA_real_, 1), "tinyard.missing")
options(old_options)
