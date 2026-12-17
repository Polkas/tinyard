# Graded adverse event tables nest maximum-grade rows under each term.
pop <- data.frame(id = 1:4, arm = c("A", "A", "B", "B"))
ev <- data.frame(
  id = c(1L, 1L, 2L, 3L, 3L), soc = "Skin",
  pt = c("Rash", "Itch", "Rash", "Rash", "Rash"),
  grade = factor(
    c(
      "Grade 1", "Grade 3", "Grade 2", NA,
      "Grade 2"
    ),
    levels = c("Grade 1", "Grade 2", "Grade 3")
  )
)
tab <- tbl_ae(ev, "arm", "id", "soc", "pt", pop, grade = "grade")
built <- analyze_ae(
  ev, "arm", "id", "soc", "pt", pop, "levels",
  "grade"
)
expect_identical(tab$ard, built$ard)
expect_identical(tab$ard, ard_ae(ev, "arm", "id", "soc", "pt", pop,
  grade = "grade"
))
body <- tab$table_body
is_grade <- built$rows$row_type == "grade"
expect_identical(
  body$row_type,
  ifelse(built$rows$row_type %in% c("any", "soc"), "label",
    "level"
  )
)
indent <- strrep("\u00a0", 4L)
expect_identical(
  body$label[is_grade],
  paste0(indent, built$rows$label[is_grade])
)
expect_identical(body$label[!is_grade], built$rows$label[!is_grade])
# Subject 3 has a missing and a grade 2 Rash record: maximum is grade 2.
rash <- "ae:pt:4:Skin4:Rash"
cells <- body$stat_2[match(
  paste0(rash, ":grade:", c("7:Grade 2", "-")),
  built$rows$context
)]
expect_identical(cells, c("1 (50.0%)", "0 (0.0%)"))
expect_identical(body$stat_1[match(
  paste0(rash, ":grade:7:Grade 1"),
  built$rows$context
)], "1 (50.0%)")
# Ungraded tables are unchanged by the new argument.
expect_identical(
  tbl_ae(ev, "arm", "id", "soc", "pt", pop),
  tbl_ae(ev, "arm", "id", "soc", "pt", pop, grade = NULL)
)
expect_false(any(grepl("\u00a0", tbl_ae(
  ev, "arm", "id", "soc", "pt",
  pop
)$table_body$label)))

# Categorical ADaM shift (BNRIND -> ANRIND) reconciles with table().
lev <- c("LOW", "NORMAL", "HIGH")
lb <- data.frame(
  id = c("a", "b", "c", "d"), arm = "A", par = "ALT",
  BNRIND = c("NORMAL", "LOW", "HIGH", "NORMAL"),
  ANRIND = c("HIGH", "NORMAL", "", "NORMAL")
)
pop <- data.frame(id = c("a", "b", "c", "d", "e"), arm = "A")
cat_shift <- tinyard::ard_lab_shift(lb,
  by = "arm", subject = "id",
  parameter = "par", baseline = "BNRIND",
  post_baseline = "ANRIND",
  categories = lev, population = pop
)
n <- subset(cat_shift, stat_name == "n")$stat_value
manual <- table(factor(lb$BNRIND, lev), factor(lb$ANRIND, lev))
# Baseline-major cells; the 4th category of each axis is "Missing".
expect_equal(matrix(n, 4, byrow = TRUE)[1:3, 1:3], unclass(manual),
  check.attributes = FALSE
)
expect_identical(n[c(12, 16)], c(1, 1)) # blank ANRIND; subject e absent
expect_error(
  tinyard::ard_lab_shift(transform(lb, ANRIND = "ABNORMAL"),
    by = "arm", subject = "id",
    parameter = "par", baseline = "BNRIND",
    post_baseline = "ANRIND",
    categories = lev, population = pop
  ),
  "ABNORMAL"
)
