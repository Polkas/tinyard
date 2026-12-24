library(tinyard)

# Fixed-layout wrappers equal hand-written tbl_from_ard() calls.

wk8 <- adqs[adqs$EFFFL == "Y" & adqs$PARAMCD == "ADASCOG" &
  adqs$AVISIT == "Week 8" & adqs$ANL02FL == "Y", ]
arms <- levels(wk8$TRT01P)
ancova_ard <- ard_ancova(wk8, by = "TRT01P", response = "CHG",
  covariates = "BASE",
  reference = "Placebo")
ancova_notes <- c(
  paste("LS mean: least-squares mean from an analysis of covariance;",
    "categorical covariate levels are weighted equally."),
  paste("Differences are versus the reference arm; 95% CI and two-sided",
    "p-values use Student t with the residual degrees of freedom, without",
    "multiplicity adjustment.")
)

# tbl_ancova(): the established clinical-tables vignette layout.
ancova_rows <- data.frame(variable = "CHG",
  label = c("n", "LS mean (SE)", "95% CI",
    "Difference vs Placebo (SE)", "95% CI", "p-value"),
  template = c("{n}", "{estimate} ({std.error})", "({conf.low}, {conf.high})",
    "{estimate} ({std.error})", "({conf.low}, {conf.high})", "{p.value}"),
  context = rep(c("ancova:lsmean:equal", "ancova:difference"), each = 3L),
  digits = c(NA, 2, 2, 2, 2, NA), row_type = "level",
  stringsAsFactors = FALSE
)
difference <- rep(rep(c(FALSE, TRUE), each = 3L), 3L)
arm <- rep(arms, each = 6L)
column <- rep(paste0("result_", seq_along(arms)), each = 6L)
blank <- difference & arm == "Placebo"
ancova_cells <- data.frame(row = rep(1:6, 3L), column = column,
  group1 = ifelse(blank, NA_character_, "TRT01P"),
  group1_level = ifelse(blank, NA_character_, arm),
  blank = blank, stringsAsFactors = FALSE
)
by_hand <- tbl_from_ard(ancova_ard, ancova_rows,
  column_labels = stats::setNames(arms, unique(column)), cells = ancova_cells) |>
  add_footnote(ancova_notes)
wrapped <- tbl_ancova(ancova_ard)
expect_identical(wrapped, by_hand)
expect_identical(wrapped$table_body$label, ancova_rows$label)
expect_identical(wrapped$table_body$result_1[4:6], rep("", 3L))
expect_identical(wrapped@meta$footnotes, ancova_notes)

# The vignette's hand-built version (default headers, expand.grid cells)
# gives the same display body.
vignette_cells <- expand.grid(row = 1:6, column = arms,
  stringsAsFactors = FALSE)
diff_rows <- ancova_rows$context[vignette_cells$row] == "ancova:difference"
vignette_cells$blank <- diff_rows & vignette_cells$column == "Placebo"
vignette_cells$group1 <- ifelse(vignette_cells$blank, NA_character_,
  "TRT01P")
vignette_cells$group1_level <- ifelse(vignette_cells$blank, NA_character_,
  vignette_cells$column)
vignette <- tbl_from_ard(ancova_ard, ancova_rows[c("variable", "context",
  "label", "template", "digits")], cells = vignette_cells)
expect_identical(wrapped$table_body, vignette$table_body)
expect_identical(wrapped$ard, vignette$ard)

# digits and column labels; unnamed arms keep their label.
relabelled <- tbl_ancova(ancova_ard, digits = 1,
  column_labels = c(Placebo = "PBO"))
expect_identical(unname(relabelled@meta$headers),
  c("Characteristic", "PBO", arms[-1L]))
expect_identical(relabelled$table_body$result_1[2L],
  sprintf("%.1f (%.1f)",
    subset(ancova_ard, context == "ancova:lsmean:equal" &
      group1_level == "Placebo" & stat_name == "estimate")$stat_value,
    subset(ancova_ard, context == "ancova:lsmean:equal" &
      group1_level == "Placebo" & stat_name == "std.error")$stat_value))
expect_identical(tbl_ancova(ancova_ard, digits = 1,
  column_labels = c(result_1 = "PBO"))@meta$headers, relabelled@meta$headers)
expect_error(tbl_ancova(ancova_ard, column_labels = c(Active = "A")),
  "column_labels")
expect_error(tbl_ancova(ancova_ard, digits = 1.5), "digits")

# The reference comes from the stored design rows, not from labels: a
# different reference arm moves the blank column.
high_ref <- ard_ancova(wk8, by = "TRT01P", response = "CHG",
  covariates = "BASE",
  reference = "Xanomeline High Dose")
high_tab <- tbl_ancova(high_ref)
expect_identical(high_tab$table_body$label[4L],
  "Difference vs Xanomeline High Dose (SE)")
expect_identical(high_tab$table_body$result_3[4:6], rep("", 3L))
expect_true(all(nzchar(high_tab$table_body$result_1)))
no_reference <- high_ref[!(high_ref$context == "design:group" &
  high_ref$stat_name == "reference"), ]
expect_error(tbl_ancova(no_reference), "no reference arm")
expect_error(tbl_ancova(high_ref[high_ref$context != "design:group", ]),
  "ard_ancova")

# Visit strata with descriptive rows; proportional weights in the footnote.
observed <- adqs[adqs$EFFFL == "Y" & adqs$PARAMCD == "ADASCOG" &
  adqs$AVISITN > 0 & adqs$ANL01FL == "Y", ]
by_visit <- ard_ancova(observed, by = "TRT01P", response = "CHG",
  strata = "AVISIT", covariates = "BASE",
  reference = "Placebo", describe = c(Baseline = "BASE"),
  weights = "proportional")
# Each stratum block is the table of that stratum fitted alone, under a
# "column: level" heading, with one extra footnote for the separate fits.
visit_tab <- tbl_ancova(by_visit)
visits <- subset(by_visit, context == "design:strata")$strata1_level
body <- visit_tab$table_body
heads <- which(body$variable == "AVISIT")
expect_identical(body$label[heads], paste("AVISIT:", visits))
visit_cells <- trace_ard(visit_tab)
for (i in seq_along(visits)) {
  alone <- tbl_ancova(ard_ancova(observed[observed$AVISIT == visits[[i]], ],
    by = "TRT01P", response = "CHG", covariates = "BASE",
    reference = "Placebo", describe = c(Baseline = "BASE"),
    weights = "proportional"))
  end <- if (i < length(heads)) heads[[i + 1L]] - 1L else nrow(body)
  block <- body[(heads[[i]] + 1L):end, ]
  rownames(block) <- NULL
  expected <- alone$table_body
  expected$label <- paste0(strrep("\u00a0", 4L), expected$label)
  expect_identical(block, expected)
  shown <- visit_cells$row > heads[[i]] & visit_cells$row <= end
  expect_true(all(visit_cells$strata1_level[shown] == visits[[i]]))
}
expect_identical(visit_tab@meta$footnotes, c(alone@meta$footnotes,
  "A separate ANCOVA model is fitted within each stratum."))

# Descriptive rows without visits use variable headings.
described <- ard_ancova(wk8, by = "TRT01P", response = "CHG",
  covariates = "BASE",
  reference = "Placebo", describe = c(Baseline = "BASE"))
expect_identical(tbl_ancova(described)$table_body$label[1:4],
  c("Baseline", "n", "Mean (SD)", "Analysis of covariance"))

# tbl_model(): terms in order; estimate, CI, p-value columns.
fit <- stats::lm(BMIBL ~ TRT01P + AGE, data = adsl[adsl$ITTFL == "Y", ])
model_ard <- ard_model(fit, conf.level = 0.9)
terms <- names(stats::coef(fit))
term_labels <- c("(Intercept)", "TRT01P: Xanomeline Low Dose",
  "TRT01P: Xanomeline High Dose", "AGE")
n <- length(terms)
model_cells <- data.frame(row = rep(seq_len(n), 3L),
  column = rep(c("estimate", "ci", "p.value"), each = n),
  blank = FALSE,
  template = rep(c("{estimate}", "({conf.low}, {conf.high})", "{p.value}"),
    each = n),
  digits = rep(c(2, 2, NA), each = n), stringsAsFactors = FALSE)
model_hand <- tbl_from_ard(model_ard,
  data.frame(variable = terms, label = term_labels, template = "{estimate}",
    context = "model:coefficient:response:student-t", digits = NA_real_,
    row_type = "term"),
  column_labels = c(estimate = "Estimate", ci = "90% CI",
    p.value = "p-value"),
  stub_label = "Term", cells = model_cells) |>
  add_footnote(paste("Linear regression coefficients; 90% CI uses Student t",
    "with the residual degrees of freedom."))
expect_identical(tbl_model(model_ard), model_hand)
expect_identical(tbl_model(model_ard)$table_body$label, term_labels)

logit <- stats::glm(I(AGE >= 75) ~ SEX + BMIBL, family = stats::binomial(),
  data = adsl)
logit_ard <- ard_model(logit)
logit_terms <- names(stats::coef(logit))
m <- length(logit_terms)
logit_cells <- model_cells[model_cells$row <= m, ]
logit_cells$digits <- rep(c(3, 3, NA), each = m)
rownames(logit_cells) <- NULL
logit_hand <- tbl_from_ard(logit_ard,
  data.frame(variable = logit_terms, label = c("(Intercept)", "SEX: M", "BMIBL"),
    template = "{estimate}",
    context = "model:coefficient:log-odds:wald-normal", digits = NA_real_,
    row_type = "term"),
  column_labels = c(estimate = "Log odds", ci = "95% CI",
    p.value = "p-value"),
  stub_label = "Term", cells = logit_cells) |>
  add_footnote(paste("Logistic regression coefficients on the log-odds",
    "scale (not odds ratios); 95% CI: Wald interval using the normal",
    "distribution."))
expect_identical(tbl_model(logit_ard, digits = 3,
  column_labels = c(estimate = "Log odds")), logit_hand)
expect_identical(unname(tbl_model(logit_ard)@meta$headers[2L]),
  "Estimate (log-odds)")
expect_error(tbl_model(model_ard[model_ard$context != "design:variable", ]),
  "term order")
expect_error(tbl_model(rbind(model_ard, subset(logit_ard,
  startsWith(context, "model:coefficient")))), "one `ard_model\\(\\)`")

# tbl_person_time(): groups as columns from the design rows.
pop <- data.frame(id = c("a", "b", "c", "d"),
  arm = factor(c("A", "A", "B", "B"), levels = c("B", "A")),
  time = c(1, 2, 5, 2))
ev <- data.frame(id = c("a", "a", "c"))
pt_ard <- ard_person_time(ev, pop, by = "arm", subject = "id",
  follow_up = "time", follow_up_unit = "years")
pt_cells <- data.frame(row = rep(1:6, 2L), column = rep(c("B", "A"),
  each = 6L), group1 = "arm", group1_level = rep(c("B", "A"), each = 6L),
  blank = FALSE, stringsAsFactors = FALSE)
pt_hand <- tbl_from_ard(pt_ard,
  data.frame(variable = "event",
    label = c("N", "Subjects with event", "Event records",
      "Person-time (years)", "Incidence rate (per 100 person-years)",
      "95% CI"),
    template = c("{N}", "{subjects_with_event}", "{events}",
      "{person_time}", "{rate}", "({rate_ci_low}, {rate_ci_high})"),
    context = "person_time", digits = c(NA, NA, NA, 1, 1, 1),
    row_type = "term"),
  column_labels = c(B = "Arm B", A = "A"), cells = pt_cells) |>
  add_footnote(c(
    paste("Subjects with event count each subject once; event records",
      "count every record. Rate: event records divided by summed",
      "person-time."),
    "95% CI: exact (Garwood) Poisson interval for the event count."
  ))
pt_tab <- tbl_person_time(pt_ard, digits = 1, column_labels = c(B = "Arm B"))
expect_identical(pt_tab, pt_hand)
expect_identical(pt_tab$table_body$result_2[5L], "66.7")

# Ungrouped person-time uses the single "Overall" column.
overall <- tbl_person_time(ard_person_time(ev, pop, subject = "id",
  follow_up = "time", follow_up_unit = "days"))
expect_identical(unname(overall@meta$headers), c("Characteristic", "Overall"))
expect_identical(overall$table_body$label[5L],
  "Incidence rate (per person-days)")
old <- pt_ard[pt_ard$stat_name != "conf.level", ]
expect_error(tbl_person_time(old), "conf.level")

# Raw data and ARDs from other engines name the right engine.
expect_error(tbl_ancova(wk8), "`ard_ancova\\(\\)`")
expect_error(tbl_model(fit), "`ard_model\\(\\)`")
expect_error(tbl_person_time(pop), "`ard_person_time\\(\\)`")
expect_error(tbl_ancova(model_ard), "no `ard_ancova\\(\\)` results")
expect_error(tbl_model(ancova_ard), "no `ard_model\\(\\)` results")
expect_error(tbl_person_time(ancova_ard), "no `ard_person_time\\(\\)` results")
expect_error(tbl_model(ard_continuous(adsl, variables = "AGE")),
  "ard_model")

# Wrappers only display: every shown result keeps full precision.
expect_true(all(wrapped$ard$stat_value %in% ancova_ard$stat_value))
expect_identical(names(formals(tbl_ancova)), c("ard", "digits",
  "column_labels"))
expect_identical(names(formals(tbl_model)), c("ard", "digits",
  "column_labels"))
expect_identical(names(formals(tbl_person_time)), c("ard", "digits",
  "column_labels"))

# Stored visit and describe orders, not ARD row order, fix the layout.
two_described <- ard_ancova(observed, by = "TRT01P", response = "CHG",
  strata = "AVISIT", covariates = "BASE", reference = "Placebo",
  describe = c(Baseline = "BASE", Value = "AVAL"))
reversed <- two_described[rev(seq_len(nrow(two_described))), ]
expect_identical(tbl_ancova(reversed)$table_body,
  tbl_ancova(two_described)$table_body)
expect_identical(tbl_ancova(reversed)$table_body$label[c(1:2, 5L)],
  c("AVISIT: Week 4", paste0(strrep("\u00a0", 4L), c("Baseline", "Value"))))
single <- ard_ancova(wk8, by = "TRT01P", response = "CHG",
  covariates = "BASE",
  reference = "Placebo", describe = c(Value = "AVAL", Baseline = "BASE"))
expect_identical(tbl_ancova(single[rev(seq_len(nrow(single))), ])$table_body,
  tbl_ancova(single)$table_body)
expect_identical(tbl_ancova(single)$table_body$label[c(1L, 4L)],
  c("Value", "Baseline"))
set.seed(20261219)
shuffled <- two_described[sample(nrow(two_described)), ]
expect_identical(tbl_ancova(shuffled)$table_body,
  tbl_ancova(two_described)$table_body)
strata_rows <- subset(two_described, context == "design:strata")
expect_identical(strata_rows$strata1_level, c("Week 4", "Week 8"))
expect_identical(strata_rows$stat_value, c(1, 2))
expect_identical(subset(single, context == "design:variable")$variable,
  c("AVAL", "BASE"))
