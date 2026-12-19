# Statistical UAT findings: interval defaults, p-value bounds, missing terms,
# and the mean confidence level. Every number is checked against base R.
near <- function(actual, reference) {
  expect_true(all(abs(actual - reference) <= 1e-10))
}
diff_stats <- c("estimate", "conf.low", "conf.high")
# Newcombe hybrid score from two independent prop.test() Wilson intervals.
newcombe_ref <- function(n1, N1, n0, N0, level = 0.95) {
  w1 <- stats::prop.test(n1, N1, conf.level = level, correct = FALSE)$conf.int
  w0 <- stats::prop.test(n0, N0, conf.level = level, correct = FALSE)$conf.int
  p1 <- n1 / N1
  p0 <- n0 / N0
  100 * (p1 - p0 + c(0, -sqrt((p1 - w1[1])^2 + (w0[2] - p0)^2),
    sqrt((w1[2] - p1)^2 + (p0 - w0[1])^2)))
}
value_of <- function(ard, group, context, stat) {
  v <- ard$stat_value[ard$group1_level %in% group & ard$context == context &
    ard$stat_name == stat]
  expect_identical(length(v), 1L)
  v
}

# S1. Categorical risk differences default to Newcombe: a sparse 0/30 vs
# 0/29 row keeps a positive-width interval instead of Wald's (0, 0).
sparse <- data.frame(
  arm = rep(c("A", "B"), c(30L, 29L)),
  y = factor(rep("No", 59L), levels = c("Yes", "No"))
)
s1 <- ard_summary(sparse, by = "arm", difference = TRUE)
est <- vapply(diff_stats, function(s) value_of(s1, "B", "difference:Yes",
  s), numeric(1))
near(est, newcombe_ref(0, 29, 0, 30))
expect_true(est[["conf.low"]] < 0 && est[["conf.high"]] > 0)
expect_identical(
  s1$stat_label[s1$context == "difference:Yes" & s1$stat_name == "estimate"],
  "Newcombe hybrid score risk difference (percentage points)"
)
s1_tab <- tbl_summary(s1)
expect_false(any(grepl("(0.0, 0.0)", s1_tab$table_body$diff_2, fixed = TRUE)))
expect_true(any(grepl("Newcombe", s1_tab$meta$footnotes, fixed = TRUE)))
# Wald remains available on request, with its documented zero width here.
s1_wald <- ard_summary(sparse, by = "arm", difference = TRUE, method = "wald")
expect_identical(vapply(diff_stats, function(s) {
  value_of(s1_wald, "B", "difference:Yes", s)
}, numeric(1)), c(estimate = 0, conf.low = 0, conf.high = 0))
# Continuous differences are unchanged (Welch).
cont <- data.frame(arm = rep(c("A", "B"), each = 4L), x = c(1, 3, 4, 8, 2, 2, 5, 9))
cd <- ard_summary(cont, by = "arm", difference = TRUE)
welch <- t.test(cont$x[5:8], cont$x[1:4])
near(vapply(diff_stats, function(s) value_of(cd, "B", "difference", s),
  numeric(1)), c(diff(rev(welch$estimate)), welch$conf.int))

# AE differences default to Newcombe on subject incidence vs population N.
pop <- data.frame(id = 1:59, arm = rep(c("A", "B"), c(30L, 29L)))
ae <- data.frame(id = c(1, 2, 31), soc = c("S", "S", "S"), pt = c("a", "b", "a"))
ae_ard <- ard_ae(ae, pop, by = "arm", subject = "id", soc = "soc", pt = "pt", difference = TRUE)
pt_b <- "ae:pt:1:S1:b"
near(vapply(diff_stats, function(s) {
  value_of(ae_ard, "B", paste0("difference:", pt_b), s)
}, numeric(1)), newcombe_ref(0, 29, 1, 30))
near(vapply(diff_stats, function(s) {
  value_of(ae_ard, "B", "difference:ae:any", s)
}, numeric(1)), newcombe_ref(1, 29, 2, 30))
expect_true(any(grepl("Newcombe", tbl_ae(ae_ard)$meta$footnotes,
  fixed = TRUE)))
ae_wald <- ard_ae(ae, pop, by = "arm", subject = "id", soc = "soc", pt = "pt", difference = TRUE,
  method = "wald")
expect_true(any(grepl("Wald", tbl_ae(ae_wald)$meta$footnotes, fixed = TRUE)))
# 0/29 vs 0/30 is still estimable with positive width.
none <- ard_ae(ae[ae$pt == "b", ], pop, by = "arm", subject = "id", soc = "soc", pt = "pt",
  difference = TRUE)
lim <- vapply(c("conf.low", "conf.high"), function(s) {
  value_of(none, "B", paste0("difference:", pt_b), s)
}, numeric(1))
expect_true(lim[[1]] < 0 && lim[[2]] > 0)

# S2. Explicit p-value digits keep the display bounds.
p_ard <- data.frame(
  variable = paste0("v", 1:6), variable_label = "p",
  context = "test", stat_name = "p.value", stat_label = "p-value",
  stat_value = c(1e-20, 0.9995, 0.0495, 0.00099, 0.5, 1),
  fmt_fn = "pvalue", stringsAsFactors = FALSE
)
p_cells <- function(digits) {
  rows <- data.frame(variable = p_ard$variable, label = p_ard$variable,
    template = "{p.value}", context = "test", digits = digits)
  tab <- tbl_from_ard(p_ard, rows, column_labels = "p")
  tab$table_body[[names(tab$meta$headers)[2L]]]
}
expect_identical(p_cells(NA_real_),
  c("<0.001", ">0.999", "0.050", "<0.001", "0.500", ">0.999"))
expect_identical(p_cells(3),
  c("<0.001", ">0.999", "0.050", "<0.001", "0.500", ">0.999"))
expect_identical(p_cells(4),
  c("<0.0001", "0.9995", "0.0495", "0.0010", "0.5000", ">0.9999"))
expect_identical(p_cells(2),
  c("<0.01", ">0.99", "0.05", "<0.01", "0.50", ">0.99"))
# Other p-value consumers share the same rule.
expect_identical(tinyard:::.tlg_pvalue(1e-20), "<0.001")
expect_identical(tinyard:::.tlg_pvalue(0.9995), ">0.999")
expect_identical(tinyard:::.tlg_pvalue(0.0495, 4), "0.0495")
# tbl_summary() can show four decimals through pvalue_fun.
two <- data.frame(arm = rep(c("A", "B"), each = 6L),
  x = c(1, 2, 3, 4, 5, 6, 3, 5, 6, 7, 8, 9))
tested <- ard_summary(two, by = "arm", p = TRUE, test = "student")
p_raw <- t.test(x ~ arm, two, var.equal = TRUE)$p.value
near(value_of(tested, NA, "test", "p.value"), p_raw)
four <- function(p) {
  if (p < 1e-4) "<0.0001" else if (p > 0.9999) ">0.9999" else
    sprintf("%.4f", p)
}
expect_identical(sub(" \\[[0-9]+\\]$", "",
  tbl_summary(tested, pvalue_fun = four)$table_body$p.value[[1L]]),
  sprintf("%.4f", p_raw))

# N4a. A record with a class but no term gets a "(Missing)" term row: the
# subjects with any record in that class whose term is missing.
mp_pop <- data.frame(id = 1:6, arm = rep(c("A", "B"), each = 3L))
mp <- data.frame(
  id = c(1, 1, 2, 4, 4, 5, 6),
  soc = c("S", "S", "S", "S", "T", NA, "T"),
  pt = c("x", NA, NA, "x", NA, NA, "y")
)
mp_ard <- ard_ae(mp, mp_pop, by = "arm", subject = "id", soc = "soc", pt = "pt", sort = "frequency")
mp_tab <- tbl_ae(mp_ard)
expect_identical(mp_tab$table_body$label,
  c("Any adverse event", "S", "x", "(Missing)", "T", "y", "(Missing)"))
for (s in c("S", "T")) {
  ctx <- sprintf("ae:pt:1:%s-", s)
  for (arm in c("A", "B")) {
    ids <- unique(mp$id[mp$soc %in% s & is.na(mp$pt)])
    expected <- sum(mp_pop$arm[mp_pop$id %in% ids] == arm)
    expect_identical(value_of(mp_ard, arm, ctx, "n"), as.numeric(expected))
    expect_identical(value_of(mp_ard, arm, ctx, "N"), 3)
  }
}
# Class counts are unchanged and every class subject appears in a term row.
expect_identical(value_of(mp_ard, "A", "ae:soc:1:S", "n"), 2)
expect_identical(value_of(mp_ard, "B", "ae:soc:1:T", "n"), 2)
# Missing class: any-event only, no missing-term row.
expect_false(any(grepl("^ae:pt:-", mp_ard$context)))
# A literal "(Missing)" term is never merged with missing terms.
clash <- transform(mp, pt = ifelse(id == 6, "(Missing)", pt))
clash_tab <- tbl_ae(ard_ae(clash, mp_pop, by = "arm", subject = "id", soc = "soc", pt = "pt"))
expect_identical(clash_tab$table_body$label,
  c("Any adverse event", "S", "x", "(Missing) [NA]", "T", "(Missing)",
    "(Missing) [NA]"))
# No missing terms: no extra rows.
expect_identical(tbl_ae(ard_ae(mp[!is.na(mp$pt), ], mp_pop, by = "arm", subject = "id",
  soc = "soc", pt = "pt"))$table_body$label,
  c("Any adverse event", "S", "x", "T", "y"))

# N4b. conf.level sets the mean t interval and its stored label.
ci_data <- data.frame(arm = rep(c("A", "B"), each = 5L),
  v = c(1, 2, 4, 7, 11, 3, 3, 5, 8, NA))
for (level in c(0.8, 0.9, 0.99)) {
  cc <- ard_continuous(ci_data, "arm", variables = "v", conf.level = level)
  for (arm in c("A", "B")) {
    x <- ci_data$v[ci_data$arm == arm]
    ref <- t.test(x, conf.level = level)$conf.int
    near(c(value_of(cc, arm, "variable", "mean_ci_low"),
      value_of(cc, arm, "variable", "mean_ci_high")), ref)
  }
  expect_identical(unique(cc$stat_label[cc$stat_name == "mean_ci_low"]),
    sprintf("Mean %s%% CI lower", format(100 * level)))
}
default_ci <- ard_continuous(ci_data, "arm", variables = "v")
expect_identical(unique(default_ci$stat_label[
  default_ci$stat_name == "mean_ci_high"]), "Mean 95% CI upper")
near(c(value_of(default_ci, "A", "variable", "mean_ci_low"),
  value_of(default_ci, "A", "variable", "mean_ci_high")),
  t.test(ci_data$v[1:5])$conf.int)
for (bad in list(1, 0, NA_real_, c(0.9, 0.95), "0.9")) {
  expect_error(ard_continuous(ci_data, "arm", variables = "v", conf.level = bad),
    "conf.level")
  expect_error(ard_summary(ci_data, by = "arm", conf.level = bad),
    "conf.level")
}
# ard_summary(): conf.level no longer needs difference = TRUE and labels
# stacked tbl_summary() rows.
sum90 <- ard_summary(ci_data, by = "arm", conf.level = 0.9)
near(c(value_of(sum90, "B", "variable", "mean_ci_low"),
  value_of(sum90, "B", "variable", "mean_ci_high")),
  t.test(ci_data$v[6:10], conf.level = 0.9)$conf.int)
stacked <- tbl_summary(sum90,
  statistic = list(v = c("{mean}", "{mean_ci_low}, {mean_ci_high}")))
expect_identical(stacked$table_body$label[3L],
  "Mean 90% CI lower, Mean 90% CI upper")
# With differences, the same level applies to both intervals.
both <- ard_summary(ci_data, by = "arm", difference = TRUE, conf.level = 0.9)
expect_identical(value_of(both, "B", "difference", "conf.level"), 0.9)
near(value_of(both, "A", "variable", "mean_ci_low"),
  t.test(ci_data$v[1:5], conf.level = 0.9)$conf.int[1])
