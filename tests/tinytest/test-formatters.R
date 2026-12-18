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
