pop <- data.frame(
  id = seq_len(22L),
  arm = factor(rep(rep(c("A", "Overall"), c(3L, 8L)), 2L),
    levels = c("A", "Overall", "Empty")),
  site = rep(c("X", "Y"), each = 11L), region = "East"
)
ev <- data.frame(
  id = c(1L, 1L, 1L, 8L, 3L, 4:6, 4:6, 7L, 12L, 15L),
  soc = factor(c(rep("Skin", 4L), "Other", rep("Skin", 6L),
    "Other", "Skin", "Skin"), levels = c("Other", "Skin", "Unused")),
  pt = factor(c("Zeta", "Zeta", "Alpha", "Rare", NA, rep("Zeta", 3L),
    rep("Alpha", 3L), "Low", "Rare", "Zeta"),
    levels = c("Rare", "Zeta", "Alpha", "Low")),
  grade = factor(c(1L, 2L, NA, rep(1L, 11L)), levels = 1:2)
)
build <- function(..., data = ev, population = pop[pop$site == "X", ],
                  by = "arm") {
  ard_ae(data[data$id %in% population$id, ], population, by = by,
    subject = "id", soc = "soc", pt = "pt", sort = "frequency", ...)
}
order_rows <- function(ard) {
  subset(ard, stat_name == "order" & startsWith(context, "ae:"))
}

# Equal frequency uses the existing factor order; the arm named "Overall"
# is a real treatment group. The missing-term row qualifies in arm A.
full <- build(grade = "grade", difference = TRUE)
cut <- build(grade = "grade", difference = TRUE, min_pct = 100 / 3)
expect_identical(full, build(grade = "grade", difference = TRUE, min_pct = NULL))
expect_identical(tbl_ae(full)$table_body, tbl_ae(full, min_pct = NULL)$table_body)
labels <- order_rows(cut)$stat_label
expect_identical(labels[!grepl(":grade:", order_rows(cut)$context)],
  c("Any adverse event", "Skin", "Zeta", "Alpha", "Other", "(Missing)"))
expect_identical(sum(grepl(":grade:", order_rows(cut)$context)), 18L)
expect_equal(order_rows(cut)$stat_value, seq_along(labels))
shown <- tbl_ae(full, min_pct = 100 / 3)
expect_identical(shown$table_body, tbl_ae(cut)$table_body)
expect_identical(shown$ard, tbl_ae(cut)$ard)
expect_identical(tbl_ae(cut, min_pct = 0)$table_body, shown$table_body)
expect_true("Rare" %in% tbl_ae(full)$table_body$label)
expect_identical(tbl_ae(build(min_pct = 100))$table_body$label,
  "Any adverse event")
all_a <- transform(ev[ev$id == 1L, ], pt = "Always")
expect_identical(tbl_ae(build(data = all_a, population = pop[1L, ],
  min_pct = 100))$table_body$label, c("Any adverse event", "Skin", "Always"))
expect_false("Unused" %in% tbl_ae(build(min_pct = 0))$table_body$label)
expect_identical(tbl_ae(build(data = ev[FALSE, ], min_pct = 0))$table_body$label,
  "Any adverse event")

# Incidence is based on unique subjects and full population denominators,
# before display rounding. Filtering never changes the retained results.
skin <- "ae:soc:4:Skin"
zeta <- "ae:pt:4:Skin4:Zeta"
get_p <- function(x, ctx, arm) {
  subset(x, context == ctx & group1_level %in% arm & stat_name == "p")$stat_value
}
expect_equal(get_p(cut, zeta, "A"), 100 / 3)
expect_equal(get_p(cut, zeta, "Overall"), 100 * 3 / 8)
expect_equal(get_p(cut, skin, "Overall"), 100 * 4 / 8)
expect_true(all(is.na(get_p(cut, zeta, "Empty"))))
expect_identical(
  tbl_ae(full, min_pct = 33.34)$table_body$label,
  tbl_ae(build(grade = "grade", difference = TRUE, min_pct = 33.34))$table_body$label
)
expect_false("Other" %in% tbl_ae(full, min_pct = 33.34)$table_body$label)
expect_true("Other" %in% tbl_ae(full, min_pct = 33.32)$table_body$label)
retained <- full[full$context %in% shown$ard$context &
  full$stat_name != "order", , drop = FALSE]
rownames(retained) <- NULL
expect_identical(shown$ard, retained)

# An empty arm cannot qualify a PT on the display side, even if its
# percentage was populated in an externally edited ARD.
bad_empty <- full
i <- bad_empty$group1_level %in% "Empty" & bad_empty$stat_name == "p"
bad_empty$stat_value[i] <- 100
expect_identical(tbl_ae(bad_empty, min_pct = 100)$table_body$label,
  tbl_ae(full, min_pct = 100)$table_body$label)

# Each stratum selects its own terms. Joint groups, differences, and cell
# trace keys survive a CSV round trip of the unfiltered or filtered ARD.
strat <- function(...) {
  build(population = pop, by = c("arm", "region"), strata = "site",
    difference = TRUE, reference = c("A", "East"), ...)
}
all_sites <- strat()
filtered <- strat(min_pct = 100 / 3)
orders <- order_rows(filtered)
expect_identical(orders$stat_label[orders$strata1_level == "Y"],
  c("Any adverse event", "Skin", "Rare"))
expect_true("Zeta" %in% orders$stat_label[orders$strata1_level == "X"])
view <- tbl_ae(all_sites, min_pct = 100 / 3)
expect_identical(view$table_body, tbl_ae(filtered)$table_body)
expect_identical(trace_ard(view), trace_ard(tbl_ae(filtered)))
expect_true(all(trace_ard(view)$group2_level == "East"))
expect_false(any(grepl("Rare", trace_ard(view)$context[
  trace_ard(view)$strata1_level == "X"], fixed = TRUE)))
path <- tempfile(fileext = ".csv")
write_ard_csv(all_sites, path)
restored <- tbl_ae(read_ard_csv(path), min_pct = 100 / 3)
expect_identical(restored$table_body, view$table_body)
expect_equal(trace_ard(restored), trace_ard(view))
write_ard_csv(filtered, path)
expect_identical(tbl_ae(read_ard_csv(path))$table_body, view$table_body)
unlink(path)

for (invalid in list(-1, 101, Inf, NA_real_, c(0, 1), "5", TRUE, numeric())) {
  expect_error(build(min_pct = invalid), "min_pct")
  expect_error(tbl_ae(full, min_pct = invalid), "min_pct")
}
expect_error(build(by = NULL, min_pct = 0), "requires.*by")
expect_error(tbl_ae(build(by = NULL), min_pct = 0), "requires.*treatment")
empty <- transform(pop[FALSE, ], arm = character())
expect_error(build(population = empty, min_pct = 0), "declare factor levels")
empty$arm <- factor(character(), levels = "A")
empty_table <- tbl_ae(build(population = empty, min_pct = 0))
expect_identical(empty_table$table_body$label, "Any adverse event")
expect_equal(empty_table$meta$Ns[[1L]], 0)
