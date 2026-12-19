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
display <- list(
  statistic = list(AGE = "{median} ({q25}, {q75})"),
  digits = list(AGE = c(median = 0, q25 = 1, q75 = 0))
)
base_ard <- ard_summary(rbind(demog, outside),
  by = "ARM", label = c(AGE = "Age (years)")
)
base <- do.call(tbl_summary, c(list(base_ard), display))
full_ard <- ard_summary(rbind(demog, outside),
  by = "ARM", label = c(AGE = "Age (years)"),
  overall = TRUE, n = TRUE, p = TRUE
)
full <- do.call(tbl_summary, c(list(full_ard, overall_last = TRUE), display)) |>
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
  ard$stat_value[which(is.na(ard$group1) & ard$variable == "AGE" &
    ard$stat_name == "mean")],
  mean(demog$AGE, na.rm = TRUE),
  tolerance = 1e-10
)
expect_true(is.numeric(ard$stat_value))
expect_error(modify_header(full, n = "N = {N}"), "population count")
expect_identical(
  names(full$table_body),
  c("variable", "row_type", "label", "n", "stat_1", "stat_2", "stat_0",
    "p.value")
)

missing_all <- tbl_summary(ard_summary(
  data.frame(x = c(NA_character_, NA_character_))
))
expect_identical(missing_all$table_body$stat_1, c("", "2"))

miss_data <- data.frame(
  arm = factor(c("A", "A", "B", NA), levels = c("A", "B", "Empty")),
  response = factor(c("variable", NA, "variable", NA))
)
miss_ard <- ard_summary(miss_data, by = "arm")
with_missing <- tbl_summary(miss_ard)
without_missing <- tbl_summary(miss_ard, missing = "no")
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
expect_error(ard_summary(measurements, by = "arm", variables = "score"),
  "`score` must be finite.*use NA"
)
filtered <- ard_summary(subset(measurements, eligible),
  by = "arm", variables = "score"
) |>
  tbl_summary(missing = "no",
    statistic = "{N}/{n}/{n_miss}: {mean} ({mean_ci_low}, {mean_ci_high})"
  )
expect_identical(filtered$table_body$stat_1, "4/2/2: 0.0 (NE, NE)")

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

default <- tbl_summary(ard_summary(dat, by = "arm"))
age_ard <- ard_summary(dat, variables = "age")
default_age <- tbl_summary(age_ard)
expect_identical(
  tbl_summary(age_ard, statistic = NULL)$table_body,
  default_age$table_body
)
expect_error(
  tbl_summary(age_ard, statistic = character()),
  "`statistic` must be `NULL` or a non-empty value"
)
expect_error(
  tbl_summary(age_ard,
    statistic = stats::setNames(character(), character())),
  "`statistic` must be `NULL` or a non-empty value"
)
expect_error(
  tbl_summary(age_ard, statistic = list()),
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
labelled_ard <- ard_summary(labelled, by = "arm")
expect_identical(tbl_summary(labelled_ard)$table_body$label, "X label")
own <- tbl_summary(labelled_ard, label = list(x = "Own"))
expect_identical(own$table_body$label, "Own")
expect_identical(
  tbl_summary(ard_summary(labelled, by = "arm", label = list(x = "Own")))$table_body,
  own$table_body
)

# Numeric codes as categories: numeric level order and the label survive.
typed_ard <- ard_summary(dat,
  by = "arm", variables = c("grade", "age"),
  type = c(grade = "categorical"), overall = TRUE, p = TRUE
)
typed <- tbl_summary(typed_ard, overall = FALSE, p = FALSE)
expect_identical(
  cells(typed, "grade")$label,
  c("Toxicity grade", "1", "2", "3", "10")
)
expect_identical(
  cells(typed, "grade")$stat_2,
  c("", "1 (33.3%)", "1 (33.3%)", "0 (0.0%)", "1 (33.3%)")
)
expect_identical(typed@state$continuous, c(grade = FALSE, age = TRUE))
typed_overall <- tbl_summary(typed_ard, p = FALSE)
expect_identical(cells(typed_overall, "grade"), cells(typed, "grade"))
overall <- typed_overall$table_body
expect_identical(
  overall$stat_0[overall$variable == "grade"],
  c("", "2 (40.0%)", "1 (20.0%)", "1 (20.0%)", "1 (20.0%)")
)
expect_identical(nrow(subset(typed_ard, variable == "grade" &
  stat_name == "statistic")), 0L)
common <- tbl_summary(ard_summary(dat, variables = c("grade", "sex"),
  type = "categorical"))
expect_identical(common@state$continuous, c(grade = FALSE, sex = FALSE))

# A scalar `digits` leaves counts whole; named digits override any statistic.
age_sex <- ard_summary(dat, variables = c("age", "sex"))
fmt <- tbl_summary(age_sex,
  statistic = list(age = "{n}: {mean} [{min}-{max}]"),
  digits = list(age = 2, sex = c(n = 1, p = 0))
)
expect_identical(fmt$table_body$stat_1[1L], "4: 53.31 [40.25-62.00]")
expect_identical(
  fmt$table_body$stat_1[fmt$table_body$label == "F"],
  "3.0 (60%)"
)
shared <- tbl_summary(age_sex, statistic = "{n}/{N}", digits = 0)
expect_identical(shared$table_body$stat_1, c("4/5", "1", "", "3/5", "2/5"))

# Several templates give one row each, labelled by name or by statistic.
stacked_statistic <- list(age = c("{n}", "{mean} ({sd})",
  Range = "{min}, {max}"
))
stacked_ard <- ard_summary(dat, by = "arm", variables = "age",
  overall = TRUE, n = TRUE)
stacked <- tbl_summary(stacked_ard, missing = "no",
  statistic = stacked_statistic, overall = FALSE, n = FALSE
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
stacked_all <- tbl_summary(stacked_ard, missing = "no",
  statistic = stacked_statistic)
expect_identical(
  stacked_all$table_body$stat_0,
  c("", "4", "53.3 (10.3)", "40.3, 62.0")
)
expect_identical(stacked_all$table_body$n, c("4", "", "", ""))
named <- tbl_summary(age_ard,
  statistic = list(age = c(Median = "{median}"))
)
expect_identical(named$table_body$label, c("age", "Median", "Missing"))
expect_identical(named$table_body$stat_1, c("", "55.5", "1"))
expect_error(
  tbl_summary(age_sex,
    variables = "sex",
    statistic = list(sex = c("{n}", "{p}"))
  ),
  "`statistic` for `sex` must be one unnamed string"
)
expect_error(
  tbl_summary(age_ard,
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
    ard_summary(dates, variables = v),
    sprintf("`%s` is a date, time, or duration", v)
  )
}

# Templates and digits are checked against the variable's statistics, even
# when a categorical variable has no observed level to render.
all_na <- data.frame(x = c(NA_character_, NA_character_), y = c(NA, 1))
all_na_ard <- ard_summary(all_na)
expect_error(
  tbl_summary(all_na_ard, statistic = list(x = "{mean}")),
  "`statistic` for `x` uses unknown statistic\\(s\\): mean"
)
expect_error(
  tbl_summary(all_na_ard, statistic = "{n} ({sd})"),
  "`statistic` for `x`.*Available: n, N, p"
)
expect_error(
  tbl_summary(all_na_ard, statistic = list(y = "{mean")),
  "Malformed statistic placeholder in `statistic` for `y`"
)
expect_error(
  tbl_summary(all_na_ard, statistic = list(y = 1)),
  "`statistic` for `y` must be a character vector of templates"
)
expect_error(
  tbl_summary(all_na_ard, digits = list(y = c(mean = 1, sdd = 2))),
  "`digits` for `y` uses unknown statistic\\(s\\): sdd"
)
expect_error(tbl_summary(all_na_ard, digits = list(y = -1)), "`digits` for `y`")
expect_error(
  tbl_summary(all_na_ard, digits = c(mean = 1)),
  "`digits` must be named by included variables or"
)
expect_error(
  ard_summary(all_na, type = c(x = "continuous")),
  "`type` for `x` can be \"continuous\" only for a numeric"
)
expect_error(
  ard_summary(all_na, type = c(y = "dichotomous")),
  "`type` for `y` must be \"continuous\" or \"categorical\""
)
expect_error(
  ard_summary(all_na, type = "categorical", label = "Y"),
  "`label` must be named by included variables\\."
)
expect_error(ard_summary(all_na, label = c(y = NA)), "label for `y`")
expect_error(tbl_summary(all_na_ard, missing = "sometimes"), "should be one of")
expect_error(ard_summary(all_na, variables = "z"), "`variables` must name")
expect_error(ard_summary(all_na, variables = character()), "`variables` must")
expect_error(ard_summary(all_na, by = "z"), "`by` must name")
expect_error(ard_summary(as.list(all_na)), "`data` must be a data.frame")
expect_error(ard_summary(all_na, by = "x"), "no non-missing treatment groups")
expect_identical(
  tbl_summary(all_na_ard, statistic = "{n}")$table_body$stat_1,
  c("", "2", "1", "1")
)
# Every continuous ARD statistic is a valid template placeholder.
cont_stats <- unique(ard_continuous(all_na, variables = "y")$stat_name)
expect_identical(
  tbl_summary(all_na_ard,
    variables = "y",
    statistic = paste0("{", cont_stats, "}", collapse = " ")
  )$table_body$stat_1[[1L]],
  "2 1 1 50.0 1.0 NE NE NE 1.0 1.0 1.0 0.0 1.0 1.0 NE 1.0"
)
# Registry statistics are template placeholders with registry labels.
pk <- tbl_summary(ard_summary(demog, by = "ARM", variables = "BMIBL"),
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
  tbl_summary(ard_summary(demog, variables = "AGE"), statistic = "{gmean}"),
  "Available: .*cv, geo_mean"
)

pop <- data.frame(
  id = c(1:4, 1L),
  arm = factor(c("A", "A", "B", "B", "A"),
    levels = c("A", "B", "Empty")
  )
)
events <- data.frame(id = c(1L, 1L), soc = "Skin", pt = "Rash")
ae <- tbl_ae(ard_ae(events, pop, by = "arm", subject = "id", soc = "soc", pt = "pt"))
expect_identical(ae$table_body$row_type, c("label", "label", "level"))
expect_identical(ae$table_body$label, c("Any adverse event", "Skin", "Rash"))
expect_identical(ae$table_body$stat_1, rep("1 (50.0%)", 3L))
expect_identical(ae$table_body$stat_3, rep("0", 3L))
expect_true(all(is.na(ae$ard$stat_value[ae$ard$group1_level == "Empty" &
  ae$ard$stat_name == "p"])))
empty <- data.frame(
  arm = factor(c("A", "A", "B"), levels = c("A", "B")),
  sex = factor(c("F", "M", NA))
)
expect_identical(
  tbl_summary(ard_summary(empty, by = "arm"))$table_body$stat_2[2:3],
  c("0", "0")
)
# An empty arm has a zero count but no defined continuous statistic.
empty_y <- data.frame(arm = factor(c("A", "A"), levels = c("A", "B")), y = 1:2)
expect_identical(
  tbl_summary(ard_summary(empty_y, "arm", variables = "y"),
    statistic = list(y = c("{n}", "{mean} ({sd})"))
  )$table_body$stat_2,
  c("", "0", "NE (NE)")
)
expect_identical(unname(ae$meta$Ns), c(2L, 2L, 0L))
expect_identical(ae$ard, subset(ard_ae(events, pop, by = "arm", subject = "id", soc = "soc", pt = "pt"),
  stat_name %in% c("n", "p", "N") & !is.na(group1_level) &
  startsWith(context, "ae:")))
no_events <- tbl_ae(ard_ae(events[FALSE, ], pop, by = "arm", subject = "id", soc = "soc", pt = "pt"))
expect_identical(no_events$table_body$label, "Any adverse event")
expect_identical(no_events$table_body$stat_1, "0 (0.0%)")

labs <- data.frame(
  id = c(1L, 3L, 3L), test = c("ALT", "ALT", "AST"),
  base = 5, post = c(15, 5, 15)
)
labs$test <- factor(labs$test, levels = c("AST", "ALT"))
shift_ard <- ard_lab_shift(
  labs, pop, by = "arm", subject = "id", parameter = "test",
  baseline = "base", post_baseline = "post",
  breaks = c(-Inf, 10, Inf), categories = c("Normal", "High")
)
shift <- tbl_lab_shift(shift_ard)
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
rows <- subset(shift_ard, stat_name == "order" & is.na(group1))
new_context <- paste0("shift:", rows$variable, "::", rows$stat_label)
rekeyed <- shift_ard
use <- startsWith(rekeyed$context, "shift:")
rekeyed$context[use] <- new_context[match(rekeyed$context[use], rows$context)]
rekeyed <- rekeyed[rev(seq_len(nrow(rekeyed))), , drop = FALSE]
rekeyed <- tbl_lab_shift(rekeyed)
stat_cols <- c("stat_1", "stat_2", "stat_3")
expect_identical(
  rekeyed$table_body[stat_cols],
  shift$table_body[stat_cols]
)

# Default include skips ADaM date columns such as TRTSDT.
dated <- tinyard::tbl_summary(tinyard::ard_summary(
  adsl[c("TRT01A", "AGE", "TRTSDT")], by = "TRT01A"
))
expect_identical(unique(dated$table_body$variable), "AGE")

# A by level literally named "Overall" cannot share a header with the pooled
# column; the ARD itself stays valid and the pooled column can be dropped.
clash <- data.frame(arm = rep(c("Overall", "A", "B"), each = 4),
  sex = rep(c("F", "M"), 6))
clash_ard <- ard_summary(clash, by = "arm", variables = "sex", overall = TRUE)
expect_error(tbl_summary(clash_ard), "Overall")
expect_error(tbl_summary(clash_ard, overall = TRUE), "duplicate the pooled")
clash_tbl <- tbl_summary(clash_ard, overall = FALSE)
expect_false("stat_0" %in% names(clash_tbl$table_body))
