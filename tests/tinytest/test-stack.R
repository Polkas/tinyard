stack_data <- data.frame(
  arm = factor(rep(c("A", "B"), each = 4)),
  age = c(42, 51, 56, 60, 48, 57, 61, 66),
  sex = factor(c("F", "M", "F", "M", "M", "F", "F", "M")),
  done = factor(c("Yes", "No", "Yes", "Yes", "Yes", "Yes", "No", "Yes"))
)

fixed_group_table <- function(levels, variable) {
  values <- data.frame(arm = "A", sex = factor(c("F", "M"), levels),
    mean = c(1, 2))
  ard <- ard_custom(values, by = c("arm", "sex"), variable = variable,
    stats = "mean")
  tbl_from_ard(ard, data.frame(variable, label = variable, context = "custom",
    template = "{mean}"), by = c("arm", "sex"),
    column_labels = c("First", "Second"))
}
expect_error(tbl_stack(fixed_group_table(c("F", "M"), "x"),
  fixed_group_table(c("M", "F"), "y")), "different group tuple.*result_1")
demo_ard <- ard_summary(stack_data, by = "arm", variables = c("age", "sex"),
  n = TRUE)
demo <- tbl_summary(demo_ard, n = FALSE) |>
  modify_spanning_header(Treatment = c("stat_1", "stat_2")) |>
  add_title("Table 1") |>
  add_footnote("Safety population.")
dispo_ard <- ard_summary(stack_data, by = "arm", variables = "done",
  n = TRUE, p = TRUE)
dispo <- tbl_summary(dispo_ard, n = FALSE, p = FALSE) |>
  modify_spanning_header(Treatment = c("stat_1", "stat_2")) |>
  add_title(c("Table 1", "Disposition")) |>
  add_footnote(c("Safety population.", "Completed study."))

stacked <- demo |> tbl_stack(dispo)
expect_true(methods::is(stacked, "tinyard"))
expect_true(methods::validObject(stacked))
expect_identical(names(formals(tbl_stack)), "...")
expect_true("tbl_stack" %in% getNamespaceExports("tinyard"))

expect_identical(
  stacked$table_body,
  `rownames<-`(rbind(demo$table_body, dispo$table_body), NULL)
)
expect_identical(
  stacked$ard,
  `rownames<-`(rbind(demo$ard, dispo$ard), NULL)
)
expect_identical(stacked$meta$headers, demo$meta$headers)
expect_identical(stacked$meta$alignments, demo$meta$alignments)
expect_identical(stacked$meta$spanners, demo$meta$spanners)
expect_identical(stacked$meta$Ns, demo$meta$Ns)
expect_identical(stacked$meta$titles, c("Table 1", "Disposition"))
expect_identical(
  stacked$meta$footnotes,
  c("Safety population.", "Completed study.")
)
expect_identical(tbl_stack(demo)$table_body, demo$table_body)
expect_identical(do.call(tbl_stack, list(demo, dispo)), stacked)

# Inputs are unchanged, and later display verbs apply to the stack.
expect_identical(demo$meta$titles, "Table 1")
titled <- add_title(stacked, "Listing")
expect_identical(titled$ard, stacked$ard)
expect_identical(titled$meta$titles, c("Table 1", "Disposition", "Listing"))

# Column order follows the first table.
display <- function(x, ard, ...) {
  tbl_summary(ard, ...) |>
    modify_spanning_header(Treatment = c("stat_1", "stat_2")) |>
    add_title(x$meta$titles) |>
    add_footnote(x$meta$footnotes)
}
with_n <- display(dispo, dispo_ard, p = FALSE)
reordered <- display(demo, demo_ard)
expect_identical(
  names(tbl_stack(reordered, with_n)$table_body),
  c(
    "variable", "row_type", "label", "n", "stat_1",
    "stat_2"
  )
)

# Incompatible inputs fail clearly.
expect_error(tbl_stack(), "one or more tinyard objects")
expect_error(tbl_stack(demo, stack_data), "one or more tinyard objects")
expect_error(
  tbl_stack(demo, display(dispo, dispo_ard, n = FALSE)),
  "Table 2 has display columns label, stat_1, stat_2, p.value"
)
expect_error(
  tbl_stack(demo, tbl_summary(ard_summary(stack_data, variables = "done"))),
  "Table 2 has display columns"
)
fewer <- tbl_summary(ard_summary(stack_data[-1L, ], by = "arm",
  variables = "done"))
expect_error(tbl_stack(demo, fewer), "Table 2 has column Ns that differ")
relabelled <- modify_header(dispo, stat_1 = "Arm A")
expect_error(
  tbl_stack(demo, relabelled),
  "Table 2 has column headers that differ from table 1: `stat_1` is \"Arm A\" in table 2",
  fixed = TRUE
)
expect_error(tbl_stack(demo, relabelled), "modify_header()", fixed = TRUE)
unspanned <- tbl_summary(dispo_ard, n = FALSE, p = FALSE)
expect_error(
  tbl_stack(demo, unspanned),
  "Table 2 has spanning headers (none), but table 1 has",
  fixed = TRUE
)
respanned <- modify_spanning_header(unspanned, Arms = c("stat_1", "stat_2"))
expect_error(
  tbl_stack(dispo, respanned),
  "\"Arms\" over stat_1, stat_2",
  fixed = TRUE
)
expect_error(tbl_stack(dispo, respanned), "modify_spanning_header()",
  fixed = TRUE)
# Only the differing columns are named, with escaped header values.
saf <- adsl[adsl$SAFFL == "Y", ]
age_tbl <- tbl_summary(ard_summary(saf, by = "TRT01A", variables = "AGE"))
ae_tbl <- tbl_ae(ard_ae(adae, saf, by = "TRT01A", subject = "USUBJID",
  soc = "AEBODSYS", pt = "AEDECOD"))
stack_msg <- tryCatch(tbl_stack(age_tbl, ae_tbl),
  error = conditionMessage)
expect_true(grepl("`label` is \"System Organ Class\\n", stack_msg, fixed = TRUE))
expect_true(grepl("in table 1", stack_msg, fixed = TRUE))
expect_false(grepl("`stat_1`", stack_msg, fixed = TRUE))

# "[k] " footnotes are reserved for p-value markers that tbl_stack() renumbers.
expect_error(add_footnote(demo, "[1] Source: CRF."),
  "reserved for p-value test markers",
  fixed = TRUE
)
# Every line of a multi-line footnote is checked.
expect_error(add_footnote(demo, "Source\n[1] Fake test"),
  "reserved for p-value test markers", fixed = TRUE)
expect_error(add_footnote(demo, "Source\r\n[2] Fake test"),
  "reserved for p-value test markers", fixed = TRUE)
expect_error(add_footnote(demo, c("Source", "Note\r[3] Fake test")),
  "reserved for p-value test markers", fixed = TRUE)
expect_identical(
  add_footnote(demo, "Source\nSee [1] below.")$meta$footnotes,
  c("Safety population.", "Source\nSee [1] below.")
)
expect_identical(
  add_footnote(demo, "Source [1]: CRF.")$meta$footnotes,
  c("Safety population.", "Source [1]: CRF.")
)
expect_error(
  tbl_stack(demo, dispo, demo),
  paste(
    "Tables 1 and 3 both contain the ARD result (group1 = \"arm\",",
    "group1_level = \"A\",",
    "variable = \"age\""
  ),
  fixed = TRUE
)

# A missing group variable and an actual column named "NA" are distinct keys.
pooled <- tbl_summary(ard_summary(stack_data, variables = "age"))
na_group <- stack_data
na_group[["NA"]] <- "Overall"
grouped <- tbl_summary(ard_summary(na_group, by = "NA", variables = "age"))
expect_identical(
  tbl_stack(pooled, grouped)$ard,
  bind_ard(pooled$ard, grouped$ard)
)

p_age <- tbl_summary(ard_summary(stack_data, by = "arm", variables = "age",
  p = TRUE))
p_sex <- tbl_summary(ard_summary(stack_data, by = "arm", variables = "sex",
  p = TRUE, test = "fisher.test"
))
# Markers are renumbered so every cell points at its own test.
p_both <- tbl_stack(p_age, p_sex)
expect_true(methods::validObject(p_both))
expect_identical(
  p_both$meta$footnotes,
  c(
    "[1] Welch Two Sample t-test",
    "[2] Fisher's Exact Test for Count Data"
  )
)
p_cells <- p_both$table_body$p.value
expect_identical(
  p_cells[p_both$table_body$row_type == "label"],
  c(
    p_age$table_body$p.value,
    sub("[1]", "[2]", p_sex$table_body$p.value[1L],
      fixed = TRUE
    )
  )
)
expect_identical(p_both$ard, `rownames<-`(rbind(p_age$ard, p_sex$ard), NULL))
expect_identical(
  p_sex$meta$footnotes,
  "[1] Fisher's Exact Test for Count Data"
)

# Identical tests share one marker; plain notes keep their positions.
p_wt <- tbl_summary(ard_summary(transform(stack_data, wt = age / 2),
  by = "arm", variables = "wt", p = TRUE
)) |>
  add_footnote("Weight in kg.")
expect_identical(
  p_wt$meta$footnotes,
  c("[1] Welch Two Sample t-test", "Weight in kg.")
)
p_three <- tbl_stack(p_sex, p_wt, p_age)
expect_identical(
  p_three$meta$footnotes,
  c(
    "[1] Fisher's Exact Test for Count Data",
    "[2] Welch Two Sample t-test", "Weight in kg."
  )
)
marks <- sub(
  ".* \\[([0-9]+)\\]$", "\\1",
  p_three$table_body$p.value[p_three$table_body$row_type ==
    "label"]
)
expect_identical(marks, c("1", "2", "2"))
expect_true(grepl("[2] Welch", as_rtf(p_three), fixed = TRUE))
expect_true(methods::validObject(tbl_stack(p_age,
  tbl_summary(dispo_ard, n = FALSE))))

# Safety and summary blocks stack when their populations agree.
ae <- data.frame(
  USUBJID = c("1", "5"), arm = c("A", "B"),
  AEBODSYS = "Skin", AEDECOD = "Rash"
)
pop <- data.frame(USUBJID = as.character(1:8), arm = stack_data$arm)
ae_tbl <- ard_ae(ae,
  by = "arm", subject = "USUBJID", soc = "AEBODSYS",
  pt = "AEDECOD", population = pop
) |>
  tbl_ae() |>
  modify_header(label = demo$meta$headers[["label"]]) |>
  modify_spanning_header(Treatment = c("stat_1", "stat_2"))
mixed <- tbl_stack(demo, ae_tbl)
expect_true(methods::validObject(mixed))
expect_identical(
  nrow(mixed$table_body),
  nrow(demo$table_body) + nrow(ae_tbl$table_body)
)

# Rendering reads the display only and leaves the ARD untouched.
ard_before <- stacked$ard
tt <- as_tinytable(stacked)
expect_true(methods::is(tt, "tinytable"))
expect_identical(nrow(tt@data), nrow(stacked$table_body))
rtf <- as_rtf(stacked)
expect_true(is.character(rtf) && length(rtf) == 1L)
expect_true(grepl("Disposition", rtf, fixed = TRUE))
expect_true(grepl("Completed study.", rtf, fixed = TRUE))
expect_identical(stacked$ard, ard_before)
