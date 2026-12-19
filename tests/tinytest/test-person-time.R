pt_value <- function(x, arm, stat) {
  level <- if ("group1_level" %in% names(x)) x$group1_level else
    rep(NA_character_, nrow(x))
  x$stat_value[x$context == "person_time" & level %in% arm &
    x$stat_name == stat]
}

label_pop <- data.frame(id = 1:3, arm = factor(c("", "Z", "result_2"),
  levels = c("", "Z", "result_2")), time = 1:3)
label_ard <- ard_person_time(label_pop, label_pop, by = "arm", subject = "id",
  follow_up = "time", follow_up_unit = "days")
label_table <- tbl_person_time(label_ard, column_labels = c(result_2 = "Second"))
expect_identical(unname(label_table$meta$headers[-1L]), c("", "Second", "result_2"))
expect_identical(trace_ard(label_table)$group1_level[1L], "")
expect_pt_schema <- function(x, grouped = TRUE) {
  groups <- if (grouped) c("group1", "group1_level") else character()
  expect_identical(names(x), c(
    groups, "variable",
    "variable_label", "context", "stat_name", "stat_label", "stat_value",
    "fmt_fn"
  ))
  expect_identical(
    unname(vapply(x, typeof, "")),
    c(rep("character", length(groups) + 5L), "double", "character")
  )
  expect_identical(anyDuplicated(x[intersect(c(
    groups,
    "variable", "context", "stat_name"
  ), names(x))]), 0L)
  expect_false(anyNA(x[c("variable", "context", "stat_name")]))
}

# The exposure population—not the event-only records—sets arm N and
# denominators. Each row is an event; subject incidence deduplicates subjects.
pop <- data.frame(
  id = c("a", "b", "c", "d"),
  arm = factor(c("A", "A", "B", "C"),
    levels = c("A", "B", "C", "Empty")
  ),
  time = c(1, 2, 5, 2)
)
ev <- data.frame(
  id = c("a", "a", "c"),
  arm = factor(c("A", "A", "B"), levels = levels(pop$arm))
)
res <- ard_person_time(ev, pop, by = "arm", subject = "id",
  follow_up = "time", follow_up_unit = "years")
expect_pt_schema(res)
results <- res[res$context == "person_time", ]
expect_identical(unique(results$stat_name), c(
  "events", "subjects_with_event", "N", "person_time", "rate",
  "rate_ci_low", "rate_ci_high", "conf.level"
))
expect_identical(unique(results$group1_level), levels(pop$arm))
expect_identical(results$variable, rep("event", nrow(results)))
expect_identical(pt_value(res, "A", "conf.level"), 0.95)
# Layout rows: group order and population N in factor-level order, no
# reference group.
design <- res[res$context == "design:group", ]
expect_identical(nrow(results) + nrow(design), nrow(res))
expect_identical(unique(design$group1_level), levels(pop$arm))
expect_identical(unique(design$stat_name), c("order", "N"))
expect_identical(design$stat_value[design$stat_name == "N"], c(2, 1, 1, 0))
expect_identical(pt_value(res, "A", "events"), 2)
expect_identical(pt_value(res, "A", "subjects_with_event"), 1)
expect_identical(pt_value(res, "A", "N"), 2)
expect_identical(pt_value(res, "A", "person_time"), 3)
expect_identical(pt_value(res, "B", "events"), 1)
expect_identical(pt_value(res, "B", "subjects_with_event"), 1)
expect_identical(pt_value(res, "B", "N"), 1)
expect_identical(pt_value(res, "B", "person_time"), 5)
expect_identical(pt_value(res, "C", "events"), 0)
expect_identical(pt_value(res, "C", "subjects_with_event"), 0)
expect_identical(pt_value(res, "C", "person_time"), 2)
expect_identical(pt_value(res, "C", "rate"), 0)
expect_identical(pt_value(res, "C", "rate_ci_low"), 0)
expect_true(is.finite(pt_value(res, "C", "rate_ci_high")))
expect_identical(pt_value(res, "Empty", "N"), 0)
expect_identical(pt_value(res, "Empty", "person_time"), 0)
expect_identical(pt_value(res, "Empty", "rate"), NA_real_)
expect_identical(pt_value(res, "Empty", "rate_ci_low"), NA_real_)
expect_identical(pt_value(res, "Empty", "rate_ci_high"), NA_real_)
expect_true(all(grepl("per 100 person-years", res$stat_label[
  res$stat_name %in% c("rate", "rate_ci_low", "rate_ci_high")
])))

# Independent Garwood exact Poisson reference on unrounded count/exposure.
poisson_reference <- function(k, exposure, multiplier = 100, level = 0.95) {
  alpha <- 1 - level
  c(
    k / exposure * multiplier,
    if (k == 0) 0 else
      0.5 * qchisq(alpha / 2, 2 * k) / exposure * multiplier,
    0.5 * qchisq(1 - alpha / 2, 2 * (k + 1)) /
      exposure * multiplier
  )
}
for (arm in c("A", "B", "C")) {
  k <- pt_value(res, arm, "events")
  time <- pt_value(res, arm, "person_time")
  expect_equal(
    c(pt_value(res, arm, "rate"),
      pt_value(res, arm, "rate_ci_low"),
      pt_value(res, arm, "rate_ci_high")),
    poisson_reference(k, time),
    tolerance = 1e-10
  )
}

# One record is one event, including repeated identical records; unit is
# carried in the statistic label and multiplier is explicit for non-years.
days <- ard_person_time(
  data.frame(id = character()), pop[pop$arm == "A", ],
  subject = "id", follow_up = "time", follow_up_unit = "days"
)
expect_identical(pt_value(days, NA_character_, "events"), 0)
expect_identical(pt_value(days, NA_character_, "rate"), 0)
expect_true(any(grepl("per person-days", days$stat_label)))
scaled <- ard_person_time(ev, pop, by = "arm", subject = "id",
  follow_up = "time", follow_up_unit = "days", rate_multiplier = 10,
  rate_unit = "per 10 person-days", conf.level = 0.90)
expect_equal(pt_value(scaled, "A", "rate"), 20 / 3)
expect_true(any(grepl("Exact Poisson 90.0% CI lower", scaled$stat_label)))
expect_true(any(grepl("per 10 person-days", scaled$stat_label)))

# Unstratified rate uses the whole supplied population.
overall <- ard_person_time(ev, pop, subject = "id", follow_up = "time",
  follow_up_unit = "years")
expect_false(any(grepl("^group", names(overall))))
expect_pt_schema(overall, grouped = FALSE)
expect_identical(pt_value(scaled, "A", "conf.level"), 0.9)
expect_identical(pt_value(overall, NA_character_, "events"), 3)
expect_identical(pt_value(overall, NA_character_, "subjects_with_event"), 2)
expect_identical(pt_value(overall, NA_character_, "N"), 4)
expect_identical(pt_value(overall, NA_character_, "person_time"), 10)

# Empty input population is a valid zero-row result for a grouped analysis.
empty <- ard_person_time(
  data.frame(id = character()),
  data.frame(id = character(), arm = character(), time = numeric()),
  by = "arm", subject = "id", follow_up = "time",
  follow_up_unit = "days"
)
expect_pt_schema(empty)
expect_identical(nrow(empty), 0L)

# Validation: unique subjects, positive finite time, membership, and
# treatment/group consistency are explicit rather than inferred.
expect_error(ard_person_time(ev, rbind(pop, pop[1, ]), by = "arm", subject = "id",
  follow_up = "time", follow_up_unit = "years"), "one non-missing row")
for (bad_time in list(0, -1, NA_real_, Inf)) {
  bad_pop <- pop
  bad_pop$time[[1L]] <- bad_time
  expect_error(ard_person_time(ev, bad_pop, by = "arm", subject = "id",
    follow_up = "time", follow_up_unit = "years"), "positive finite")
}
expect_error(ard_person_time(data.frame(id = "unknown"), pop, subject = "id",
  follow_up = "time", follow_up_unit = "years"), "present in `population`")
expect_error(ard_person_time(data.frame(id = "a", arm = "B"), pop, by = "arm",
  subject = "id", follow_up = "time", follow_up_unit = "years"),
  "must agree")
expect_error(ard_person_time(ev, transform(pop, arm = replace(arm, 1, NA)),
  by = "arm", subject = "id", follow_up = "time",
  follow_up_unit = "years"), "cannot be missing")
expect_error(ard_person_time(ev, pop, subject = "id", follow_up = "time",
  follow_up_unit = "years", rate_multiplier = 0), "rate_multiplier")
expect_error(ard_person_time(ev, pop, subject = "id", follow_up = "time",
  follow_up_unit = "years", conf.level = 1), "conf.level")

# A finite extreme multiplier leaves the point estimate and lower limit
# finite but overflows the exact upper limit; identify the group/statistic.
extreme <- data.frame(id = "extreme", arm = "Extreme", time = 2)
one_event <- data.frame(id = "extreme")
expect_error(ard_person_time(one_event, extreme, by = "arm",
  subject = "id", follow_up = "time", follow_up_unit = "days",
  rate_multiplier = .Machine$double.xmax),
  "The `rate_ci_high` is not finite for group `Extreme`")

# Multiple by columns are one joint comparison grouping. Declared factor
# levels retain empty combinations; population rows set N and exposure.
joint_pop <- data.frame(
  id = 1:4,
  arm = factor(c("A", "A", "B", "B"), levels = c("B", "A")),
  site = factor(c("West", "West", "East", "West"),
    levels = c("East", "West")),
  time = c(1, 2, 3, 4)
)
joint_events <- data.frame(
  id = c(1L, 1L, 3L, 4L),
  arm = factor(c("A", "A", "B", "B"), levels = levels(joint_pop$arm)),
  site = factor(c("West", "West", "East", "West"),
    levels = levels(joint_pop$site))
)
joint <- ard_person_time(joint_events, joint_pop, by = c("arm", "site"),
  subject = "id", follow_up = "time", follow_up_unit = "days")
joint_rows <- function(x, stat) {
  subset(x, context == "person_time" & stat_name == stat)
}
joint_n <- joint_rows(joint, "N")
expect_identical(joint_n$group1, rep("arm", 4L))
expect_identical(joint_n$group2, rep("site", 4L))
expect_identical(joint_n$group1_level, c("B", "B", "A", "A"))
expect_identical(joint_n$group2_level, c("East", "West", "East", "West"))
expect_identical(joint_n$stat_value, c(1, 1, 0, 2))
expect_identical(joint_rows(joint, "person_time")$stat_value, c(3, 4, 0, 3))
expect_identical(joint_rows(joint, "events")$stat_value, c(1, 1, 0, 2))
expect_identical(joint_rows(joint, "subjects_with_event")$stat_value, c(1, 1, 0, 1))
expect_false(any(joint$context == "design:by"))

# Character components contribute only combinations observed in population,
# and are ordered deterministically rather than by input row order.
character_pop <- data.frame(
  id = c("x", "y"), arm = c("B", "A"), site = c("z", "a"),
  time = c(2, 1)
)
character_joint <- ard_person_time(data.frame(id = character()),
  character_pop, by = c("arm", "site"), subject = "id",
  follow_up = "time", follow_up_unit = "days")
character_n <- joint_rows(character_joint, "N")
expect_identical(character_n$group1_level, c("A", "B"))
expect_identical(character_n$group2_level, c("a", "z"))
expect_identical(character_n$stat_value, c(1, 1))

# Event records with supplied joint grouping columns must match the subject's
# population assignment; partial component columns are rejected.
bad_joint_events <- joint_events
bad_joint_events$arm[[1L]] <- "B"
expect_error(ard_person_time(bad_joint_events, joint_pop,
  by = c("arm", "site"), subject = "id", follow_up = "time",
  follow_up_unit = "days"), "must agree")
expect_error(ard_person_time(data.frame(id = 1L, arm = "B"), joint_pop,
  by = c("arm", "site"), subject = "id", follow_up = "time",
  follow_up_unit = "days"), "All `by` columns must be present")
expect_error(ard_person_time(joint_events, joint_pop,
  by = c("arm", "arm"), subject = "id", follow_up = "time",
  follow_up_unit = "days"), "distinct columns")

# Strata: each stratum equals the analysis of its own subjects.
st_pop <- data.frame(id = 1:6, arm = rep(c("A", "B"), 3L),
  site = factor(c("N", "N", "N", "S", "S", "S"), levels = c("S", "N")),
  time = c(1, 2, 3, 4, 5, 6))
st_ev <- data.frame(id = c(1L, 1L, 4L, 6L))
st_pt <- ard_person_time(st_ev, st_pop, by = "arm", strata = "site",
  subject = "id", follow_up = "time", follow_up_unit = "years")
expect_identical(subset(st_pt, context == "design:strata")$strata1_level,
  c("S", "N"))
for (s in levels(st_pop$site)) {
  p <- st_pop[st_pop$site == s, ]
  one <- ard_person_time(st_ev[st_ev$id %in% p$id, , drop = FALSE], p,
    by = "arm", subject = "id", follow_up = "time",
    follow_up_unit = "years")
  got <- st_pt[st_pt$strata1_level %in% s & st_pt$context != "design:strata",
    setdiff(names(st_pt), c("strata1", "strata1_level"))]
  rownames(got) <- NULL
  expect_equal(got, one)
}
st_tab <- tbl_person_time(st_pt)
expect_identical(st_tab$table_body$label[st_tab$table_body$row_type ==
  "label"], c("site: S", "site: N"))
