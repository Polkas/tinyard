library(tinyard)

render <- function(x, output) {
  paste(tinytable::save_tt(x, output), collapse = "\n")
}

trial <- data.frame(
  arm = factor(rep(c("Placebo", "Active"), each = 4),
    levels = c("Placebo", "Active")
  ),
  sex = factor(c("F", "M", NA, "F", "M", "M", "F", "F")),
  base = c(50, 54, 47, 52, 49, 55, 51, 46),
  chg = c(-1.2, 0.4, -0.8, 0.1, -3.1, -2.2, -3.8, -2.9)
)
tab <- tbl_summary(ard_summary(trial, by = "arm", variables = c("sex", "base")),
  missing = "ifany"
) |>
  add_footnote("Percentages exclude missing values.")
rows <- tab$table_body$row_type

# Core contract, no modelsummary needed: as_tinytable() returns a native
# tinytable that upstream rbind2() binds to any plain tinytable.
plain <- tinytable::tt(data.frame(
  term = c("Active vs Placebo", "Num.Obs."),
  m1 = c("-2.3", "8"), m2 = c("-2.1", "8")
))
display <- as_tinytable(tab, caption = "Trial")
expect_true(methods::is(display, "tinytable"))
expect_equal(ncol(display), ncol(plain))
# tinytable::rbind2() needs data.table, which tinyard only suggests.
if (requireNamespace("data.table", quietly = TRUE)) {
  bound <- tinytable::rbind2(display, plain, use_names = FALSE, headers = FALSE)
  expect_true(methods::is(bound, "tinytable"))
  expect_equal(nrow(bound), length(rows) + nrow(plain))
  expect_true(grepl("Active vs Placebo", render(bound, "html"), fixed = TRUE))
}

spanned <- tbl_summary(ard_summary(data.frame(
  arm = "Trial\nArm", site = c("A", "B"), age = c(42, 43)
), by = c("arm", "site"), variables = "age"))
expect_true(grepl("Trial<br>Arm", render(as_tinytable(spanned), "html"), fixed = TRUE))

# The summary ARD matches the ARD recomputed from the raw data.
ref <- rbind(
  ard_categorical(trial, "arm", variables = "sex"),
  ard_continuous(trial, "arm", variables = "base")
)
keys <- c("group1", "group1_level", "variable", "context", "stat_name")
hit <- merge(ref, tab$ard, by = keys, suffixes = c(".ref", ".tab"))
expect_equal(nrow(hit), nrow(ref))
expect_equal(hit$stat_value.tab, hit$stat_value.ref)

if (!requireNamespace("modelsummary", quietly = TRUE)) {
  exit_file("modelsummary not installed")
}

fits <- list(
  Unadjusted = stats::lm(chg ~ arm, trial),
  ANCOVA = stats::lm(chg ~ arm + base, trial)
)
models <- modelsummary::modelsummary(
  fits,
  output = "tinytable", statistic = "conf.int",
  coef_omit = "Intercept", gof_map = "nobs",
  coef_rename = c(armActive = "Active vs Placebo"),
  notes = "Model note."
)
expect_equal(ncol(models), ncol(display))

combined <- tinytable::rbind2(display, models,
  use_names = FALSE, headers = TRUE
)
expect_true(methods::is(combined, "tinytable"))
expect_equal(nrow(combined), length(rows) + 1L + nrow(models))
expect_equal(ncol(combined), 3L)

styled <- combined |>
  tinytable::style_tt(i = c(0, length(rows) + 1L), bold = TRUE) |>
  tinytable::style_tt(i = which(rows == "label"), j = 1, bold = TRUE) |>
  tinytable::group_tt(j = list("Treatment arms" = 2:3)) |>
  tinytable::format_tt(i = 0, j = 1:3, linebreak = "\n") |>
  tinytable::format_tt(
    i = 0, j = 1:3, output = "markdown",
    fn = function(x) gsub("\n", " ", x)
  )

html <- render(styled, "html")
expect_true(all(vapply(
  c(
    "Trial", "Treatment arms", "Placebo<br>(N = 4)", "Active vs Placebo",
    "ANCOVA", "Percentages exclude missing values.", "Model note."
  ),
  grepl, logical(1),
  x = html, fixed = TRUE
)))

md <- render(styled, "markdown")
expect_true(all(vapply(
  c(
    "Table: Trial", "| Treatment arms", "**Placebo (N = 4)**", "**sex**",
    "**ANCOVA**", "Percentages exclude missing values.", "Model note."
  ),
  grepl, logical(1),
  x = md, fixed = TRUE
)))
# Every Markdown grid line starts with a border, so headers did not split it.
lines <- strsplit(md, "\n", fixed = TRUE)[[1]]
lines <- lines[nzchar(lines) & !startsWith(lines, "Table:")]
expect_true(all(grepl("^[+|]", lines)))
