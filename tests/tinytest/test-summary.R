demog <- data.frame(
  ARM = factor(rep(c("Placebo", "Active"), each = 5L),
    levels = c("Placebo", "Active")
  ),
  AGE = c(55, 62, 42, 51, NA, 61, 58, 64, 77, 65),
  AGEGR1 = factor(c("A", "B", "A", "A", NA, "B", "A", "B", "B", "B")),
  SEX = factor(c("F", "F", "M", "F", "M", "F", "M", "M", "F", "M")),
  RACE = factor(c("B", "A", "C", "A", "C", "B", "A", "C", "B", "A")),
  BMIBL = c(21, 20, 25, 30, 21, 24, 21, 29, NA, 30)
)
outside <- demog[1L, ]
outside$ARM <- NA
outside$AGE <- Inf
base <- tbl_summary(rbind(demog, outside),
  by = "ARM",
  label = c(AGE = "Age (years)"),
  statistic = list(AGE = "{median} ({q25}, {q75})"),
  digits = list(AGE = c(median = 0, q25 = 1, q75 = 0))
)
full <- base |>
  add_overall(last = TRUE) |>
  add_n() |>
  add_p() |>
  modify_header(stat_0 = "All ({N})") |>
  add_footnote("Safety population fixture")

expect_true(methods::is(full, "tinyard"))
expect_identical(full$meta$headers[["stat_0"]], "All (10)")
expect_false("stat_0" %in% names(base$table_body))
expect_identical(full$table_body$stat_1[1L], "53 (46.5, 59)")
expect_identical(full$table_body$n[1L], "9")
expect_identical(full$table_body$stat_0[2L], "1")
expect_identical(length(full$meta$footnotes), 3L)

ard <- full$ard
p <- ard[which(ard$context == "test" & ard$stat_name == "p.value"), ]
reference <- vapply(p$variable, function(v) {
  if (is.numeric(demog[[v]])) {
    stats::t.test(demog[[v]] ~ demog$ARM)$p.value
  } else {
    stats::fisher.test(table(demog[[v]], demog$ARM))$p.value
  }
}, numeric(1), USE.NAMES = FALSE)
expect_equal(p$stat_value, reference, tolerance = 1e-10)
expect_equal(
  ard$stat_value[which(is.na(ard$group_var) & ard$variable == "AGE" &
    ard$stat_name == "mean")],
  mean(demog$AGE, na.rm = TRUE),
  tolerance = 1e-10
)
expect_true(is.numeric(ard$stat_value))
expect_error(modify_header(full, n = "N = {N}"), "population count")
expect_error(add_overall(full), "already been added")

missing_all <- tbl_summary(data.frame(x = c(NA_character_, NA_character_)))
expect_identical(missing_all$table_body$stat_1, c("", "2"))

miss_data <- data.frame(
  arm = factor(c("A", "A", "B", NA), levels = c("A", "B", "Empty")),
  response = factor(c("variable", NA, "variable", NA))
)
with_missing <- tbl_summary(miss_data, by = "arm")
without_missing <- tbl_summary(miss_data, by = "arm", missing = "no")
expect_identical(with_missing$ard, without_missing$ard)
expect_false(any(without_missing$table_body$row_type == "missing"))
missing_pct <- subset(without_missing$ard, stat_name == "p_miss")
expect_identical(missing_pct$stat_value, c(50, 0, NA_real_))
expect_identical(without_missing$table_body$stat_1[2L], "1 (100.0%)")

# The public builders validate only the records and variables being analyzed.
measurements <- data.frame(
  arm = c("A", "A", "A", "A", NA, "B"),
  score = c(0, 0, NA, NaN, Inf, -Inf),
  unused = Inf,
  eligible = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE)
)
expect_error(tbl_summary(measurements, by = "arm", include = "score"),
  "`score` must be finite.*use NA"
)
expect_error(analyze_summary(measurements, by = "arm", include = "score"),
  "`score` must be finite.*use NA"
)
filtered <- tbl_summary(subset(measurements, eligible),
  by = "arm", include = "score", missing = "no",
  statistic = "{N}/{n}/{n_miss}: {mean} ({mean_ci_low}, {mean_ci_high})"
)
expect_identical(filtered$table_body$stat_1, "4/2/2: 0.0 (NA, NA)")

# Statistics, digits, and types.
dat <- data.frame(
  arm = c("A", "A", "B", "B", "B"),
  age = c(40.25, 50, 61, 62, NA),
  grade = c(3, 1, 2, 1, 10),
  flag = c(TRUE, FALSE, TRUE, NA, TRUE),
  sex = c("M", "F", "F", "M", "F")
)
attr(dat$grade, "label") <- "Toxicity grade"
cells <- function(x, variable) {
  rows <- x$table_body[x$table_body$variable == variable, ]
  rows[, c("label", "stat_1", "stat_2")]
}

default <- tbl_summary(dat, by = "arm")
default_age <- tbl_summary(dat, include = "age")
expect_identical(
  tbl_summary(dat, include = "age", statistic = NULL)$table_body,
  default_age$table_body
)
expect_error(
  tbl_summary(dat, include = "age", statistic = character()),
  "`statistic` must be `NULL` or a non-empty value"
)
expect_error(
  tbl_summary(dat, include = "age",
    statistic = stats::setNames(character(), character())),
  "`statistic` must be `NULL` or a non-empty value"
)
expect_error(
  tbl_summary(dat, include = "age", statistic = list()),
  "`statistic` must be `NULL` or a non-empty value"
)
expect_identical(
  default@state$continuous,
  c(age = TRUE, grade = TRUE, flag = FALSE, sex = FALSE)
)
expect_identical(cells(default, "age")$stat_1, c("45.1 (6.9)", "0"))
expect_identical(
  cells(default, "flag")$label,
  c("flag", "FALSE", "TRUE", "Missing")
)
expect_identical(
  cells(default, "flag")$stat_2,
  c("", "0 (0.0%)", "2 (100.0%)", "1")
)
expect_identical(cells(default, "sex")$label, c("sex", "F", "M"))

# Label attributes survive dropping records with a missing arm.
labelled <- data.frame(arm = c("A", NA), x = c(1, 2))
attr(labelled$x, "label") <- "X label"
expect_identical(tbl_summary(labelled, by = "arm")$table_body$label, "X label")
own <- tbl_summary(labelled, by = "arm", label = list(x = "Own"))
expect_identical(own$table_body$label, "Own")

# Numeric codes as categories: numeric level order and the label survive.
typed <- tbl_summary(dat,
  by = "arm", include = c("grade", "age"),
  type = c(grade = "categorical")
)
expect_identical(
  cells(typed, "grade")$label,
  c("Toxicity grade", "1", "2", "3", "10")
)
expect_identical(
  cells(typed, "grade")$stat_2,
  c("", "1 (33.3%)", "1 (33.3%)", "0 (0.0%)", "1 (33.3%)")
)
expect_identical(typed@state$continuous, c(grade = FALSE, age = TRUE))
expect_identical(cells(add_overall(typed), "grade"), cells(typed, "grade"))
overall <- add_overall(typed)$table_body
expect_identical(
  overall$stat_0[overall$variable == "grade"],
  c("", "2 (40.0%)", "1 (20.0%)", "1 (20.0%)", "1 (20.0%)")
)
expect_true(is.na(subset(add_p(typed)$ard, variable == "grade" &
  stat_name == "statistic")$stat_value))
common <- tbl_summary(dat, include = c("grade", "sex"), type = "categorical")
expect_identical(common@state$continuous, c(grade = FALSE, sex = FALSE))

# A scalar `digits` leaves counts whole; named digits override any statistic.
fmt <- tbl_summary(dat,
  include = c("age", "sex"),
  statistic = list(age = "{n}: {mean} [{min}-{max}]"),
  digits = list(age = 2, sex = c(n = 1, p = 0))
)
expect_identical(fmt$table_body$stat_1[1L], "4: 53.31 [40.25-62.00]")
expect_identical(
  fmt$table_body$stat_1[fmt$table_body$label == "F"],
  "3.0 (60%)"
)
shared <- tbl_summary(dat,
  include = c("age", "sex"), statistic = "{n}/{N}",
  digits = 0
)
expect_identical(shared$table_body$stat_1, c("4/5", "1", "", "3/5", "2/5"))

# Several templates give one row each, labelled by name or by statistic.
stacked <- tbl_summary(dat,
  by = "arm", include = "age", missing = "no",
  statistic = list(age = c("{n}", "{mean} ({sd})",
    Range = "{min}, {max}"
  ))
)
expect_identical(
  stacked$table_body$row_type,
  c("label", "level", "level", "level")
)
expect_identical(
  stacked$table_body$label,
  c("age", "n", "Mean (SD)", "Range")
)
expect_identical(
  stacked$table_body$stat_1,
  c("", "2", "45.1 (6.9)", "40.3, 50.0")
)
expect_identical(
  add_overall(stacked)$table_body$stat_0,
  c("", "4", "53.3 (10.3)", "40.3, 62.0")
)
expect_identical(add_n(stacked)$table_body$n, c("4", "", "", ""))
named <- tbl_summary(dat,
  include = "age",
  statistic = list(age = c(Median = "{median}"))
)
expect_identical(named$table_body$label, c("age", "Median", "Missing"))
expect_identical(named$table_body$stat_1, c("", "55.5", "1"))
expect_error(
  tbl_summary(dat,
    include = "sex",
    statistic = list(sex = c("{n}", "{p}"))
  ),
  "`statistic` for `sex` must be one unnamed string"
)
expect_error(
  tbl_summary(dat,
    include = "age",
    statistic = list(age = c("{n}", NA))
  ),
  "`statistic` for `age` must be one non-missing string"
)
dates <- data.frame(
  d = as.Date("2024-01-01") + 0:1,
  t = as.POSIXct("2024-01-01", tz = "UTC") + 0:1,
  w = as.difftime(1:2, units = "days")
)
for (v in names(dates)) {
  expect_error(
    tbl_summary(dates, include = v),
    sprintf("`%s` is a date, time, or duration", v)
  )
}

# Templates and digits are checked against the variable's statistics, even
# when a categorical variable has no observed level to render.
all_na <- data.frame(x = c(NA_character_, NA_character_), y = c(NA, 1))
expect_error(
  tbl_summary(all_na, statistic = list(x = "{mean}")),
  "`statistic` for `x` uses unknown statistic\\(s\\): mean"
)
expect_error(
  tbl_summary(all_na, statistic = "{n} ({sd})"),
  "`statistic` for `x`.*Available: n, N, p"
)
expect_error(
  tbl_summary(all_na, statistic = list(y = "{mean")),
  "Malformed statistic placeholder in `statistic` for `y`"
)
expect_error(
  tbl_summary(all_na, statistic = list(y = 1)),
  "`statistic` for `y` must be a character vector of templates"
)
expect_error(
  tbl_summary(all_na, digits = list(y = c(mean = 1, sdd = 2))),
  "`digits` for `y` uses unknown statistic\\(s\\): sdd"
)
expect_error(tbl_summary(all_na, digits = list(y = -1)), "`digits` for `y`")
expect_error(
  tbl_summary(all_na, digits = c(mean = 1)),
  "`digits` must be named by included variables or"
)
expect_error(
  tbl_summary(all_na, type = c(x = "continuous")),
  "`type` for `x` can be \"continuous\" only for a numeric"
)
expect_error(
  tbl_summary(all_na, type = c(y = "dichotomous")),
  "`type` for `y` must be \"continuous\" or \"categorical\""
)
expect_error(
  tbl_summary(all_na, type = "categorical", label = "Y"),
  "`label` must be named by included variables\\."
)
expect_error(tbl_summary(all_na, label = c(y = NA)), "label for `y`")
expect_error(tbl_summary(all_na, missing = "sometimes"), "should be one of")
expect_error(tbl_summary(all_na, include = "z"), "`include` must name")
expect_error(tbl_summary(all_na, include = character()), "`include` must")
expect_error(tbl_summary(all_na, by = "z"), "`by` must name")
expect_error(tbl_summary(as.list(all_na)), "`data` must be a data.frame")
expect_error(tbl_summary(all_na, by = "x"), "no non-missing treatment groups")
expect_identical(
  tbl_summary(all_na, statistic = "{n}")$table_body$stat_1,
  c("", "2", "1", "1")
)
# Every continuous ARD statistic is a valid template placeholder.
cont_stats <- unique(ard_continuous(all_na, variables = "y")$stat_name)
expect_identical(
  tbl_summary(all_na,
    include = "y",
    statistic = paste0("{", cont_stats, "}", collapse = " ")
  )$table_body$stat_1[[1L]],
  "2 1 1 50.0 1.0 NA NA NA 1.0 1.0 1.0 0.0 1.0 1.0 NA 1.0"
)
# Registry statistics are template placeholders with registry labels.
pk <- tbl_summary(demog,
  by = "ARM", include = "BMIBL",
  statistic = list(BMIBL = c(
    "{geo_mean}", "{cv}",
    "{mean} ({sd})"
  )),
  digits = list(BMIBL = c(geo_mean = 2))
)
bmi <- demog$BMIBL[demog$ARM == "Active" & !is.na(demog$BMIBL)]
expect_identical(
  pk$table_body$label[2:4],
  c("Geometric mean", "CV (%)", "Mean (SD)")
)
expect_identical(
  pk$table_body$stat_2[2:3],
  c(
    sprintf("%.2f", exp(mean(log(bmi)))),
    sprintf("%.1f", 100 * sd(bmi) / mean(bmi))
  )
)
expect_error(
  tbl_summary(demog, include = "AGE", statistic = "{gmean}"),
  "Available: .*cv, geo_mean"
)

pop <- data.frame(
  id = c(1:4, 1L),
  arm = factor(c("A", "A", "B", "B", "A"),
    levels = c("A", "B", "Empty")
  )
)
events <- data.frame(id = c(1L, 1L), soc = "Skin", pt = "Rash")
ae <- tbl_ae(events, "arm", "id", "soc", "pt", pop)
expect_identical(ae$table_body$row_type, c("label", "label", "level"))
expect_identical(ae$table_body$label, c("Any adverse event", "Skin", "Rash"))
expect_identical(ae$table_body$stat_1, rep("1 (50.0%)", 3L))
expect_identical(ae$table_body$stat_3, rep("0", 3L))
expect_true(all(is.na(ae$ard$stat_value[ae$ard$group_level == "Empty" &
  ae$ard$stat_name == "p"])))
empty <- data.frame(
  arm = factor(c("A", "A", "B"), levels = c("A", "B")),
  sex = factor(c("F", "M", NA))
)
expect_identical(
  tbl_summary(empty, by = "arm")$table_body$stat_2[2:3],
  c("0", "0")
)
# An empty arm has a zero count but no defined continuous statistic.
empty_y <- data.frame(arm = factor(c("A", "A"), levels = c("A", "B")), y = 1:2)
expect_identical(
  tbl_summary(empty_y, "arm", "y",
    statistic = list(y = c("{n}", "{mean} ({sd})"))
  )$table_body$stat_2,
  c("", "0", "NA (NA)")
)
expect_identical(unname(ae$meta$Ns), c(2L, 2L, 0L))
expect_identical(ae$ard, ard_ae(events, "arm", "id", "soc", "pt", pop))
no_events <- tbl_ae(events[FALSE, ], "arm", "id", "soc", "pt", pop)
expect_identical(no_events$table_body$label, "Any adverse event")
expect_identical(no_events$table_body$stat_1, "0 (0.0%)")

labs <- data.frame(
  id = c(1L, 3L, 3L), test = c("ALT", "ALT", "AST"),
  base = 5, post = c(15, 5, 15)
)
labs$test <- factor(labs$test, levels = c("AST", "ALT"))
shift <- tbl_lab_shift(
  labs, pop, "arm", "id", "test", "base", "post",
  c(-Inf, 10, Inf), c("Normal", "High")
)
normal_high <- shift$table_body$label == "Normal -> High"
expect_identical(
  shift$table_body$stat_1[normal_high],
  c("0 (0.0%)", "1 (50.0%)")
)
expect_identical(
  shift$table_body$stat_2[normal_high],
  c("1 (50.0%)", "0 (0.0%)")
)
parameter_labels <- shift$table_body$row_type == "label"
expect_identical(shift$table_body$label[parameter_labels], c("AST", "ALT"))
expect_identical(shift$table_body$stat_3[parameter_labels], c("", ""))

# Cells join the ARD on context, not on ARD row order or display position.
analysis <- analyze_lab_shift(
  labs, pop, "arm", "id", "test", "base",
  "post", c(-Inf, 10, Inf), c("Normal", "High")
)
new_context <- paste(analysis$rows$variable, analysis$rows$label, sep = "::")
rekeyed <- analysis
rekeyed$ard$context <- new_context[match(
  analysis$ard$context,
  analysis$rows$context
)]
rekeyed$ard <- rekeyed$ard[rev(seq_len(nrow(rekeyed$ard))), , drop = FALSE]
rekeyed$rows$context <- new_context
rekeyed <- tbl_from_analysis(rekeyed)
stat_cols <- c("stat_1", "stat_2", "stat_3")
expect_identical(
  rekeyed$table_body[stat_cols],
  shift$table_body[stat_cols]
)

# Default include skips ADaM date columns such as TRTSDT.
dated <- tinyard::tbl_summary(adsl[c("TRT01A", "AGE", "TRTSDT")],
  by = "TRT01A"
)
expect_identical(unique(dated$table_body$variable), "AGE")
