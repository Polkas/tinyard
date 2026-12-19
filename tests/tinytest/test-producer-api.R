# Consistent producer API: argument names, defaults, and comparison labels.

pop <- data.frame(id = sprintf("s%d", 1:6),
  arm = rep(c("A", "B vs C"), each = 3L), fu = c(1, 2, 1, 2, 1, 1))
ae <- data.frame(id = c("s1", "s4"), soc = "Skin", pt = "Rash")

# ard_person_time() takes `data` like every other producer.
pt_ard <- ard_person_time(data = ae, population = pop, by = "arm",
  subject = "id", follow_up = "fu", follow_up_unit = "years")
expect_identical(pt_ard,
  ard_person_time(ae, pop, by = "arm", subject = "id",
    follow_up = "fu", follow_up_unit = "years"))
expect_error(ard_person_time(list(), pop, subject = "id", follow_up = "fu",
  follow_up_unit = "years"), "`data` must be a data.frame")

# ard_ae(): population follows data positionally; strata follows `by`.
expect_identical(
  ard_ae(ae, pop, by = "arm", subject = "id", soc = "soc", pt = "pt"),
  ard_ae(ae, by = "arm", subject = "id", soc = "soc", pt = "pt",
    population = pop)
)

# " vs " can be part of an arm key; display labels still name the reference.
expect_silent(ard_ae(ae, pop, by = "arm", subject = "id", soc = "soc",
  pt = "pt"))
ae_diff <- ard_ae(ae, pop, by = "arm", subject = "id", soc = "soc",
  pt = "pt", difference = TRUE)
expect_identical(unique(subset(ae_diff,
  startsWith(context, "difference:"))$group1_level), "B vs C")
expect_identical(tbl_ae(ae_diff)$meta$headers[["diff_2"]],
  "Difference (95% CI)\nB vs C vs A")
dat <- data.frame(arm = pop$arm, x = c(1, 2, 3, 2, 3, 4),
  y = c("a", "b", "a", "b", "b", "a"))
expect_silent(ard_summary(dat, by = "arm", variables = c("x", "y")))
summary_diff <- ard_summary(dat, by = "arm", variables = c("x", "y"),
  difference = TRUE)
expect_identical(unique(subset(summary_diff, context == "difference" |
  startsWith(context, "difference:"))$group1_level), "B vs C")
expect_identical(tbl_summary(summary_diff)$meta$headers[["diff_2"]],
  "Difference (95% CI)\nB vs C vs A")
anc_diff <- ard_ancova(dat, by = "arm", response = "x")
expect_identical(unique(subset(anc_diff,
  context == "ancova:difference")$group1_level), "B vs C")
expect_true("Difference vs A (SE)" %in% tbl_ancova(anc_diff)$table_body$label)

# ard_ancova(): `by` is required; optional `strata` follows `by`.
anc <- data.frame(arm = rep(c("A", "B"), each = 4L),
  y = c(1, 2, 3, 4, 3, 4, 6, 5), base = c(1, 2, 2, 3, 1, 2, 3, 3))
expect_identical(ard_ancova(anc, by = "arm", response = "y",
  covariates = "base"),
  ard_ancova(anc, response = "y", by = "arm", strata = NULL,
    covariates = "base"))
expect_error(ard_ancova(anc, response = "y"), "`by` must name the treatment")

# ard_lab_shift(): default categories.
lab_pop <- data.frame(id = sprintf("p%d", 1:4), arm = c("A", "A", "B", "B"))
lab <- data.frame(id = lab_pop$id, param = "ALT",
  base = c("NORMAL", "HIGH", "", "NORMAL"),
  post = c("HIGH", "HIGH", "NORMAL", "LOW"))
shift_rows <- function(x) {
  unique(x$variable_label[x$context != "design:group" &
    startsWith(x$context, "shift:")])
}
explicit <- ard_lab_shift(lab, lab_pop, by = "arm", subject = "id",
  parameter = "param", baseline = "base", post_baseline = "post",
  categories = c("HIGH", "LOW", "NORMAL"))
expect_identical(ard_lab_shift(lab, lab_pop, by = "arm", subject = "id",
  parameter = "param", baseline = "base", post_baseline = "post"),
  explicit) # sorted unique non-blank values
fct <- lab
lvl <- c("LOW", "NORMAL", "HIGH", "VERY HIGH")
fct$base <- factor(fct$base, c("", lvl[1:3]))
fct$post <- factor(fct$post, lvl)
expect_identical(ard_lab_shift(fct, lab_pop, by = "arm", subject = "id",
  parameter = "param", baseline = "base", post_baseline = "post"),
  ard_lab_shift(fct, lab_pop, by = "arm", subject = "id", parameter = "param",
    baseline = "base", post_baseline = "post",
    categories = lvl)) # union of levels in level order, blank level dropped
expect_error(ard_lab_shift(transform(lab, base = 1, post = 2), lab_pop,
  by = "arm", subject = "id", parameter = "param", baseline = "base",
  post_baseline = "post", breaks = c(0, 1, 3)), "`categories`")
empty <- lab
empty$base <- empty$post <- NA_character_
expect_error(ard_lab_shift(empty, lab_pop, by = "arm", subject = "id",
  parameter = "param", baseline = "base", post_baseline = "post"),
  "Supply `categories`")

# column_labels accept column keys or the display IDs used by modify_header().
anc_tbl <- tbl_ancova(ard_ancova(anc, by = "arm", response = "y",
  covariates = "base"),
  column_labels = c(result_2 = "Active"))
expect_identical(unname(anc_tbl$meta$headers[c("result_1", "result_2")]),
  c("A", "Active"))
expect_identical(
  tbl_ancova(ard_ancova(anc, by = "arm", response = "y",
    covariates = "base"),
    column_labels = c(B = "Active"))$meta$headers,
  anc_tbl$meta$headers)
expect_error(tbl_ancova(ard_ancova(anc, by = "arm", response = "y",
  covariates = "base"),
  column_labels = c(result_3 = "x")), "column keys \\(A, B\\) or display column IDs \\(result_1, result_2\\)")
expect_error(tbl_ancova(ard_ancova(anc, by = "arm", response = "y",
  covariates = "base"),
  column_labels = c(B = "x", result_2 = "y")), "column_labels")
ok_pop <- transform(pop, arm = rep(c("A", "B"), each = 3L))
pt_tbl <- tbl_person_time(ard_person_time(ae, ok_pop, by = "arm",
  subject = "id", follow_up = "fu", follow_up_unit = "years"),
  column_labels = c(result_1 = "Arm A"))
expect_identical(unname(pt_tbl$meta$headers[["result_1"]]), "Arm A")
fit <- stats::lm(y ~ arm, anc)
expect_identical(
  tbl_model(ard_model(fit), column_labels = c(result_3 = "P"))$meta$headers,
  tbl_model(ard_model(fit), column_labels = c(p.value = "P"))$meta$headers)
expect_identical(unname(tbl_model(ard_model(fit),
  column_labels = c(result_3 = "P"))$meta$headers[["result_3"]]), "P")
