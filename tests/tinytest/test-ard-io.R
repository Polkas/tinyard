# bind_ard(), write_ard_csv(), read_ard_csv(), and the ARD schema contract.
expect_true(all(c("bind_ard", "write_ard_csv", "read_ard_csv") %in%
  getNamespaceExports("tinyard")))

# Mixed depth is padded to the union of pair columns before matching keys.
plain <- data.frame(variable = "x", variable_label = "X", context = "c",
  stat_name = "n", stat_label = "Count", stat_value = 1, fmt_fn = "integer")
joint <- cbind(group1 = "arm", group1_level = "A",
  group2 = "sex", group2_level = "F", plain)
stratified <- cbind(strata1 = "site", strata1_level = "North",
  strata2 = "age", strata2_level = NA_character_, plain)
padded <- bind_ard(joint, plain, stratified)
expect_identical(names(padded), c(names(joint)[1:4],
  names(stratified)[1:4], names(plain)))
expect_identical(padded$group2_level, c("F", NA, NA))
expect_identical(padded$strata2, c(NA, NA, "age"))
expect_identical(bind_ard(padded, plain), padded)
expect_identical(bind_ard(plain[0L, ], padded[0L, ]), padded[0L, ])
expect_error(bind_ard(padded, transform(plain, stat_value = 1 + .Machine$double.eps)),
  "1 result key.*group2 = NA.*ARDs 1 and 2.*differs in stat_value")
expect_error(bind_ard(transform(plain, stat_value = NA_real_),
  transform(plain, stat_value = NaN)), "differs in stat_value")
expect_error(bind_ard(joint, joint[-4L]), "Invalid ARD 2")
expect_error(write_ard_csv(plain[names(plain) != "fmt_fn"], tempfile()), "Invalid `ard`")

round_trip <- function(ard) {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  expect_identical(write_ard_csv(ard, path), path)
  read_ard_csv(path)
}
expect_identical(round_trip(plain), plain)
expect_identical(round_trip(padded), padded)
expect_identical(round_trip(padded[0L, ]), padded[0L, ])

io_saf <- adsl[adsl$SAFFL == "Y", ]
io_lb <- adlb[adlb$AVISITN > 0, ]
io_ae <- ard_ae(adae, population = io_saf, by = "TRT01A",
  subject = "USUBJID", soc = "AEBODSYS", pt = "AEDECOD",
  difference = TRUE)
io_lab <- ard_lab_shift(io_lb, population = io_saf, by = "TRT01A",
  subject = "USUBJID", parameter = "PARAMCD", baseline = "BNRIND",
  post_baseline = "ANRIND", categories = c("LOW", "NORMAL", "HIGH"),
  post_rule = "max")

# --- bind_ard(): shared layout rows de-duplicate; tables rebuild ----------
bound <- bind_ard(io_ae, io_lab)
shared <- merge(io_ae, io_lab)
expect_true(nrow(shared) > 0L)
expect_true(all(shared$variable == "design"))
expect_identical(nrow(bound), nrow(io_ae) + nrow(io_lab) - nrow(shared))
expect_identical(names(bound), names(io_ae))
expect_identical(anyDuplicated(bound[c("group1", "group1_level",
  "variable", "context", "stat_name")]), 0L)
expect_identical(tbl_ae(bound)$table_body, tbl_ae(io_ae)$table_body)
expect_identical(tbl_ae(bound)$meta, tbl_ae(io_ae)$meta)
expect_identical(tbl_lab_shift(bound)$table_body,
  tbl_lab_shift(io_lab)$table_body)
expect_identical(bind_ard(io_ae), `rownames<-`(io_ae, NULL))
expect_identical(bind_ard(io_ae, io_ae), bind_ard(io_ae))
expect_identical(do.call(bind_ard, list(io_lab, io_ae))[0L, ], io_ae[0L, ])

# A different population changes the group N: an error naming the key.
other <- io_lab
n_row <- which(other$variable == "design" & other$stat_name == "N")[[1L]]
other$stat_value[n_row] <- other$stat_value[n_row] + 1
expect_error(bind_ard(io_ae, other), paste0(
  "1 result key.*stat_name = \"N\"\\) in ARDs 1 and 2 \\(differs in ",
  "stat_value\\).*separate ARDs"))
relabel <- io_ae
relabel$stat_label[1L] <- "Patients"
expect_error(bind_ard(io_ae, relabel), "differs in stat_label")

# Distinct component tuples can share the same readable joint label;
# they are no longer a key collision.
collision_left <- ard_continuous(data.frame(
  first = "A / B", second = "C", value = 3
), by = c("first", "second"), variables = "value")
collision_right <- ard_continuous(data.frame(
  first = "A", second = "B / C", value = 3
), by = c("first", "second"), variables = "value")
expect_identical(bind_ard(collision_left, collision_right),
  rbind(collision_left, collision_right))
expect_error(bind_ard(), "one or more ARDs")
expect_error(bind_ard(io_ae, adsl), "Invalid ARD 2")
expect_error(bind_ard(tbl_ae(io_ae)), "tinyard table")

# --- independent QC of the bound ARD ---------------------------------------
# AE: subjects with any event and per SOC, deduplicated in base R.
ae_subjects <- unique(adae[adae$USUBJID %in% io_saf$USUBJID,
  c("USUBJID", "AEBODSYS")])
ae_ref <- function(ids) {
  as.vector(table(factor(io_saf$TRT01A[io_saf$USUBJID %in% ids],
    levels = sort(unique(io_saf$TRT01A), method = "radix"))))
}
any_n <- subset(bound, context == "ae:any" & stat_name == "n")
expect_identical(any_n$stat_value, as.numeric(ae_ref(ae_subjects$USUBJID)))
soc <- sort(unique(ae_subjects$AEBODSYS), method = "radix")[[1L]]
context_part <- function(x) {
  x <- enc2utf8(x)
  ifelse(is.na(x), "-", paste0(nchar(x, type = "bytes"), ":", x))
}
soc_n <- subset(bound, context == paste0("ae:soc:",
  context_part(soc)) & stat_name == "n")
expect_identical(soc_n$stat_value,
  as.numeric(ae_ref(ae_subjects$USUBJID[ae_subjects$AEBODSYS == soc])))
ae_terms <- unique(adae[adae$USUBJID %in% io_saf$USUBJID &
  !is.na(adae$AEBODSYS), c("USUBJID", "AEBODSYS", "AEDECOD")])
term <- ae_terms$AEDECOD[ae_terms$AEBODSYS == soc][[1L]]
term_n <- subset(bound, context == paste0("ae:pt:", context_part(soc),
  context_part(term)) & stat_name == "n")
expect_identical(term_n$stat_value, as.numeric(ae_ref(ae_terms$USUBJID[
  ae_terms$AEBODSYS == soc & context_part(ae_terms$AEDECOD) == context_part(term)
])))
pop_n <- subset(bound, variable == "design" & stat_name == "N")
expect_identical(pop_n$stat_value,
  as.numeric(table(io_saf$TRT01A)[pop_n$group1_level]))

# Lab shift: every subject x parameter in one transition, base R.
cats <- c("LOW", "NORMAL", "HIGH")
blank_na <- function(x) ifelse(is.na(x) | !nzchar(x), NA_character_, x)
grid <- expand.grid(USUBJID = io_saf$USUBJID,
  PARAMCD = sort(unique(io_lb$PARAMCD), method = "radix"),
  stringsAsFactors = FALSE)
key <- paste(grid$USUBJID, grid$PARAMCD)
rec <- split(io_lb, paste(io_lb$USUBJID, io_lb$PARAMCD))
pick <- function(k, col, f) {
  x <- blank_na(rec[[k]][[col]])
  x <- x[!is.na(x)]
  if (is.null(rec[[k]]) || !length(x)) NA_character_ else f(x)
}
grid$base <- vapply(key, pick, "", col = "BNRIND", f = function(x) x[[1L]])
grid$post <- vapply(key, pick, "", col = "ANRIND",
  f = function(x) cats[max(match(x, cats))])
grid$arm <- io_saf$TRT01A[match(grid$USUBJID, io_saf$USUBJID)]
grid$context <- paste0("shift:", context_part(grid$PARAMCD),
  context_part(grid$base), context_part(grid$post))
counts <- aggregate(list(stat_value = rep(1, nrow(grid))),
  grid[c("arm", "PARAMCD", "context")], sum)
lab_n <- subset(bound, startsWith(context, "shift:") & stat_name == "n")
lab_qc <- data.frame(group1 = "TRT01A", group1_level = as.character(counts$arm),
  variable = counts$PARAMCD, context = counts$context, stat_name = "n",
  stat_value = counts$stat_value)
qc <- compare_ard(lab_n[lab_n$stat_value > 0, ], lab_qc)
expect_true(qc$ok)
# Unobserved transitions are zero, not missing, and reconcile to N.
expect_false(anyNA(lab_n$stat_value))
totals <- aggregate(stat_value ~ group1_level + variable, lab_n, sum)
expect_identical(totals$stat_value,
  as.numeric(table(io_saf$TRT01A)[totals$group1_level]))

# --- write_ard_csv() / read_ard_csv(): lossless round trip -----------------
fit <- stats::lm(AGE ~ TRT01A, data = io_saf)
producers <- list(
  continuous = ard_continuous(io_saf, by = "TRT01A", variables = "AGE"),
  categorical = ard_categorical(io_saf, by = "TRT01A", variables = "AGEGR1",
    strata = "SEX", include_na = TRUE),
  summary = ard_summary(io_saf, by = "TRT01A", variables = c("AGE", "SEX"),
    overall = TRUE, p = TRUE, n = TRUE, difference = TRUE),
  ae = io_ae,
  ae_grade = ard_ae(adae, population = io_saf, by = "TRT01A",
    subject = "USUBJID", soc = "AEBODSYS", pt = "AEDECOD", grade = "AESEV"),
  lab = io_lab,
  bound = bound,
  model = ard_model(fit)
)
for (name in names(producers)) {
  ard <- producers[[name]]
  expect_identical(round_trip(ard), `rownames<-`(ard, NULL), info = name)
}
expect_identical(tbl_ae(round_trip(bound))$table_body,
  tbl_ae(io_ae)$table_body)
saved_summary <- round_trip(producers$summary)
expect_identical(tbl_summary(saved_summary)$table_body,
  tbl_summary(producers$summary)$table_body)
expect_identical(round_trip(io_ae[0L, ]), io_ae[0L, ])

# Exact doubles, non-finite values, and missing versus literal text.
edge <- data.frame(
  group1 = c("arm", "arm", NA, rep("arm", 10L)),
  group1_level = c("NA", NA, NA, "", "q\"uo,te\nline", "\u00e9", "A", rep("B", 6L)),
  strata1 = c(rep(NA_character_, 7L), rep("site", 6L)),
  strata1_level = c(rep(NA_character_, 7L), "1", "2", "3", "4", "5", NA),
  variable = "x", variable_label = c(NA, "NA", "", rep("l", 10L)),
  context = c(rep("c1", 6L), "c2", rep("c3", 6L)),
  stat_name = "s", stat_label = "S",
  stat_value = c(1e9 / 3, Inf, -Inf, NaN, NA, 100 / 29, -0.1,
    .Machine$double.xmax, 5e-324, 2^-1074 * 3, 1e300 / 7, 0.1 + 0.2,
    -1e-300 / 3),
  fmt_fn = "decimal")
back <- round_trip(edge)
expect_identical(back, edge)
expect_true(is.nan(back$stat_value[[4L]]) && !is.nan(back$stat_value[[5L]]))
expect_identical(back$group1_level[1:2], c("NA", NA))
expect_identical(back$variable_label[1:3], c(NA, "NA", ""))

# An arm literally named "NA" survives and still rebuilds its table.
na_arm <- transform(io_saf, ARM = ifelse(TRT01A == "Placebo", "NA", TRT01A))
na_ard <- ard_summary(na_arm, by = "ARM", variables = "AGE")
expect_true("NA" %in% na_ard$group1_level)
expect_identical(round_trip(na_ard), na_ard)
expect_identical(tbl_summary(round_trip(na_ard))$table_body,
  tbl_summary(na_ard)$table_body)

# File format: quoted text, empty missing, unquoted numbers.
path <- tempfile(fileext = ".csv")
write_ard_csv(edge[1:2, ], path)
lines <- readLines(path, encoding = "UTF-8")
expect_identical(lines[[2L]], paste0("\"arm\",\"NA\",,,\"x\",,\"c1\",",
  "\"s\",\"S\",333333333.3333333,\"decimal\""))
expect_true(startsWith(lines[[3L]], "\"arm\",,,,\"x\",\"NA\","))
# utils::write.csv() output of an ARD is also readable.
utils::write.csv(io_lab, path, row.names = FALSE)
expect_identical(read_ard_csv(path)[names(io_lab) != "stat_value"],
  io_lab[names(io_lab) != "stat_value"])
writeLines(c(paste(names(edge), collapse = ","), "a,b"), path)
expect_error(read_ard_csv(path), "Row 2 of `file`.*has 2 fields")
writeLines("a,b", path)
expect_error(read_ard_csv(path), "header is not an ARD")
writeLines(paste(c("group_var", "group_level", "strata_var", "strata_level",
  names(edge)[5:11]), collapse = ","), path)
expect_error(read_ard_csv(path), "legacy ARD header.*regenerate")
writeLines(paste(names(edge)[c(2L, 1L, 3:11)], collapse = ","), path)
expect_error(read_ard_csv(path), "header is not an ARD.*wrong order")
writeLines(paste(names(edge)[-2L], collapse = ","), path)
expect_error(read_ard_csv(path), "header is not an ARD")
writeLines(c(paste(names(edge), collapse = ","),
  "a,b,,,x,,c,s,,oops,d"), path)
expect_error(read_ard_csv(path), "not numeric in row 2: \"oops\"")
writeLines(c(paste(names(edge), collapse = ","),
  "a,b,,,x,,c,s,,1,d", "a,b,,,x,,c,s,,2,d"), path)
expect_error(read_ard_csv(path), "must be unique")
writeLines("\"unterminated", path)
expect_error(read_ard_csv(path), "not valid CSV")
unlink(path)
expect_error(read_ard_csv(path), "existing CSV file")
expect_error(write_ard_csv(adsl, tempfile()), "Invalid `ard`")

# --- error messages name the problem ---------------------------------------
expect_error(tbl_ae(io_ae[c(2L, 1L, 3:ncol(io_ae))]), "wrong order")
expect_error(tbl_ae(io_ae[names(io_ae) != "fmt_fn"]), "missing fmt_fn")
expect_error(tbl_ae(cbind(io_ae, extra = 1)), "unexpected extra")
expect_error(tbl_ae(transform(io_ae, stat_label = factor(stat_label))),
  "character vectors.*stat_label")
expect_error(tbl_ae(transform(io_ae, stat_value = as.character(stat_value))),
  "numeric stat_value vector")
expect_error(tbl_ae(rbind(io_ae, io_ae[5L, ])),
  "must be unique.*group1 = \"TRT01A\"")
expect_error(tbl_ae(io_lab), "no AE layout rows.*full ARD returned by `ard_ae\\(\\)`")
expect_error(tbl_lab_shift(io_ae),
  "no lab shift layout rows.*full ARD returned by `ard_lab_shift\\(\\)`")
expect_error(tbl_ae(io_ae[io_ae$variable != "design", ]),
  "no group design rows; pass the full ARD returned by `ard_ae\\(\\)`")
expect_error(tbl_ae(list()), "pass the full ARD returned by `ard_ae\\(\\)`")
bad_fmt <- ard_summary(io_saf, by = "TRT01A", variables = "AGE")
bad_fmt$fmt_fn[bad_fmt$stat_name == "mean"] <- "pct"
expect_error(tbl_summary(bad_fmt),
  "statistic\\(s\\) mean: pct. Supported formats: integer, percent, decimal, pvalue")
bad_conf <- io_ae
bad_conf$stat_value[bad_conf$stat_name == "conf.level"] <- 1.5
expect_error(tbl_ae(bad_conf), "conf.level")
