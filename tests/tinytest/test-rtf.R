rtf_data <- data.frame(
  arm = factor(c("A", "B", "A", "B")),
  response = factor(c("Yes", "No", NA, "Yes")),
  age = c(42, 33, 38, 48)
)
rtf_label <- paste0("Literal {brace} \\ path caf\u00e9 \uff21 \U0001f600")
rtf_ard <- ard_summary(rtf_data,
  by = "arm",
  label = list(response = rtf_label),
  n = TRUE
)
rtf_fixture <- tbl_summary(rtf_ard, missing = "ifany", n = FALSE)
rtf_fixture <- modify_header(rtf_fixture, stat_1 = "Arm A\r\nCount\t1")
rtf_fixture <- add_footnote(rtf_fixture, "Note {one} \\ fin")

rtf <- as_rtf(rtf_fixture,
  orientation = "portrait", font_size = 10.5,
  col_widths = c(2.5, 1, 1.5)
)
rtf_has <- function(text, token) grepl(token, text, fixed = TRUE)
rtf_count <- function(text, token) {
  sum(gregexpr(token, text, fixed = TRUE)[[1L]] > 0L)
}
rtf_control <- function(text, word) {
  grepl(paste0("\\\\", word, "(?![A-Za-z])"), text, perl = TRUE)
}
rtf_boundaries <- function(text) {
  hits <- regmatches(text, gregexpr("\\\\cellx[0-9]+", text))[[1L]]
  as.integer(substring(hits, 7L))
}
rtf_rows <- function(text) {
  strsplit(text, "\\trowd", fixed = TRUE)[[1L]][-1L]
}
flat_ard <- ard_custom(data.frame(variable = c("first", "second"), mean = c(1, 2)),
  variable = ~variable, stats = "mean")
flat_table <- tbl_from_ard(flat_ard, data.frame(variable = c("first", "second"),
  label = c("First", "Second"), template = "{mean}", context = "custom"))
expect_identical(rtf_control(rtf_rows(as_rtf(flat_table)), "trkeepfollow"),
  c(TRUE, FALSE, FALSE))
rtf_balanced <- function(text) {
  # Consume escape pairs before counting structural braces; a literal
  # backslash followed by the end of a group is not an escaped brace.
  tokens <- regmatches(text, gregexpr("\\\\[\\\\{}]|[{}]", text))[[1L]]
  depth <- cumsum(ifelse(tokens == "{", 1L, ifelse(tokens == "}", -1L, 0L)))
  length(depth) > 0L && all(depth >= 0L) && tail(depth, 1L) == 0L
}

expect_true(startsWith(rtf, "{\\rtf1\\ansi\\deff0\\uc1"))
expect_true(rtf_balanced(rtf))
expect_true(all(as.integer(charToRaw(rtf)) < 128L))
expect_true(rtf_has(rtf, paste0(
  "Literal \\{brace\\} \\\\ path caf\\u233?",
  " \\u-223? \\u-10179?\\u-8704?"
)))
expect_true(rtf_has(rtf, "Arm A\\line Count\\tab 1\\cell"))
expect_true(rtf_has(rtf, "\\paperw12240\\paperh15840"))
expect_false(rtf_has(rtf, "\\landscape"))
expect_true(rtf_has(rtf, "\\f0\\fs21"))
expect_true(rtf_has(rtf, "\\qc"))
expect_true(rtf_has(rtf, "\\ql"))
expect_true(rtf_has(rtf, "\\li180"))

rows <- rtf_rows(rtf)
expect_equal(rtf_count(rtf, "\\trhdr"), 1L)
expect_true(rtf_has(rows[1L], "\\trhdr"))
expect_true(all(rtf_control(rows, "trkeep")))
# Page footnotes do not chain to the final row; separate blocks are not chained.
expect_identical(
  rtf_control(rows, "trkeepfollow"),
  c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE)
)
expect_identical(
  rtf_has(rows, "\\keepn"),
  c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE)
)
expect_true(rtf_has(rows[1L], "\\trgaph108"))
expect_equal(rtf_count(rows[1L], "\\clvertalb"), 3L)
expect_false(rtf_has(rows[2L], "\\clvertalb"))
top_edge <- "\\clbrdrt\\brdrs\\brdrw10"
bottom_edge <- "\\clbrdrb\\brdrs\\brdrw10"
expect_equal(rtf_count(rows[1L], top_edge), 3L)
expect_equal(rtf_count(rows[1L], bottom_edge), 3L)
expect_equal(rtf_count(tail(rows, 1L), bottom_edge), 3L)
expect_equal(rtf_count(rtf, "\\brdrs"), 9L)
expect_equal(rtf_count(rtf, "\\clbrdrl\\brdrnil"), 18L)
expect_equal(rtf_count(rtf, "\\clbrdrr\\brdrnil"), 18L)
expect_true(rtf_has(rtf, paste0(
  "{\\footer\n\\pard\\plain\\ql\\f0\\fs21 Note \\{one\\} \\\\ fin\\par\n",
  "\\pard\\plain\\qr\\f0\\fs21\\sb120 Page ",
  "{\\field{\\*\\fldinst PAGE}{\\fldrslt ?}} of ",
  "{\\field{\\*\\fldinst NUMPAGES}{\\fldrslt ?}}\\par}\n\\trowd"
)))
table_notes <- as_rtf(rtf_fixture,
  orientation = "portrait", font_size = 10.5,
  col_widths = c(2.5, 1, 1.5), footnotes = "table"
)
expect_true(rtf_control(tail(rtf_rows(table_notes), 1L), "trkeepfollow"))
expect_true(rtf_has(table_notes, paste0(
  "\\row\n\\pard\\plain\\keep\\sb120",
  "\\f0\\fs21 Note \\{one\\} \\\\ fin\\par\n}"
)))
expect_true(all(vapply(rows, function(row) {
  identical(rtf_boundaries(row), c(3600L, 5040L, 7200L))
}, logical(1L))))

# Titles repeat on every page in a centred page header group; objects
# without titles (NULL or empty) emit no header group.
expect_false(rtf_has(rtf, "\\header"))
untitled <- rtf_fixture
untitled@meta["titles"] <- list(NULL)
expect_identical(as_rtf(untitled), as_rtf(rtf_fixture))
titled <- rtf_fixture
titled@meta$titles <- c("Table 14.1.1", "Demographics {ITT} \\ caf\u00e9")
titled_rtf <- as_rtf(titled,
  orientation = "portrait", font_size = 10.5,
  col_widths = c(2.5, 1, 1.5)
)
expect_true(rtf_balanced(titled_rtf))
title_header <- paste0(
  "{\\header\n\\pard\\plain\\qc\\f0\\fs21 Table 14.1.1\\par\n",
  "\\pard\\plain\\qc\\f0\\fs21 Demographics \\{ITT\\} ",
  "\\\\ caf\\u233?\\par}\n{\\footer"
)
expect_true(rtf_has(titled_rtf, paste0("\\margb1080\n", title_header)))
expect_true(rtf_balanced(sub("\n{\\footer", "", title_header, fixed = TRUE)))
expect_equal(rtf_count(titled_rtf, "\\header"), 1L)
expect_equal(rtf_count(titled_rtf, "Table 14.1.1"), 1L)
expect_equal(rtf_count(titled_rtf, "Demographics"), 1L)
expect_false(rtf_has(titled_rtf, "\\keepn\\f0\\fs21 Table"))
# Removing the header group restores the untitled document exactly.
expect_identical(
  sub(title_header, "{\\footer", titled_rtf, fixed = TRUE),
  rtf
)
expect_identical(rtf_rows(titled_rtf), rows)

spanned_fixture <- tbl_summary(rtf_ard, missing = "ifany") |>
  modify_header(stat_1 = "Arm A\r\nCount\t1") |>
  add_footnote("Note {one} \\ fin")
spanned_fixture@meta$spanners <- list(
  "Treatment {arms}" = c("stat_1", "stat_2")
)
expect_true(methods::validObject(spanned_fixture))
spanned <- as_rtf(spanned_fixture, col_widths = c(2.5, 1, 1, 1.5))
spanned_rows <- rtf_rows(spanned)
expect_true(rtf_balanced(spanned))
expect_equal(rtf_count(spanned, "\\trhdr"), 2L)
expect_true(all(rtf_has(spanned_rows[1:2], "\\trhdr")))
expect_true(rtf_has(spanned_rows[1L], "Treatment \\{arms\\}\\cell"))
expect_true(rtf_has(spanned_rows[2L], "\\qr"))
expect_equal(rtf_boundaries(spanned_rows[1L]), c(3600L, 5040L, 6480L, 8640L))
expect_equal(rtf_boundaries(spanned_rows[2L]), c(3600L, 5040L, 6480L, 8640L))
# Rule above the spanners, underline across the merged cells, and a rule
# under the column headers.
expect_equal(rtf_count(spanned_rows[1L], top_edge), 4L)
spanner_cells <- grep("\\cellx", strsplit(spanned_rows[1L], "\n")[[1L]],
  value = TRUE, fixed = TRUE
)
expect_identical(rtf_has(spanner_cells, bottom_edge), c(FALSE, FALSE, TRUE, TRUE))
expect_true(rtf_has(spanner_cells[3L], "\\clmgf"))
expect_true(rtf_has(spanner_cells[4L], "\\clmrg"))
expect_equal(rtf_count(spanned_rows[2L], top_edge), 0L)
expect_equal(rtf_count(spanned_rows[2L], bottom_edge), 4L)
expect_equal(rtf_count(tail(spanned_rows, 1L), bottom_edge), 4L)
expect_equal(rtf_count(spanned, "\\brdrs"), 14L)

header_only <- spanned_fixture
header_only@table_body <- header_only@table_body[0L, ]
header_rows <- rtf_rows(as_rtf(header_only))
expect_equal(length(header_rows), 3L)
expect_equal(rtf_count(header_rows[1L], top_edge), 4L)
expect_equal(rtf_count(header_rows[2L], bottom_edge), 4L)
expect_true(rtf_control(header_rows[2L], "trkeepfollow"))
expect_true(rtf_has(header_rows[3L], "No data"))
no_notes <- header_only
no_notes@meta$footnotes <- character()
expect_false(rtf_control(tail(rtf_rows(as_rtf(no_notes)), 1L), "trkeepfollow"))

# Style the characteristic column, not the first cell or the entire
# label row (which can also contain counts and summary statistics).
reordered <- rtf_fixture
ids <- c("stat_1", "label", "stat_2")
reordered@table_body <- reordered@table_body[c("variable", "row_type", ids)]
reordered@meta$headers <- reordered@meta$headers[ids]
expect_true(methods::validObject(reordered))
reordered_rows <- rtf_rows(as_rtf(reordered))
expect_equal(rtf_count(reordered_rows[2L], "\\b "), 1L)
expect_true(rtf_has(reordered_rows[2L], "\\ql\\keepn\\b Literal"))
expect_true(rtf_has(reordered_rows[3L], "\\ql\\keepn\\li180 No"))
expect_false(rtf_has(reordered_rows[3L], "\\qc\\keepn\\li180"))

controls <- add_footnote(rtf_fixture, paste0("a", intToUtf8(c(1L, 127L)), "b"))
expect_true(rtf_has(as_rtf(controls), "a\\u1?\\u127?b\\par"))

# Oversized inputs are scaled without overflow; cells narrower than their
# padding are rejected instead of producing unreadable columns.
wide <- as_rtf(rtf_fixture, col_widths = c(1e308, 1e308, 1e308))
expect_true(rtf_has(wide, "\\paperw15840\\paperh12240\\landscape"))
expect_true(all(vapply(rtf_rows(wide), function(row) {
  ends <- rtf_boundaries(row)
  length(ends) == 3L && all(diff(c(0L, ends)) > 0L) && max(ends) == 13680L
}, logical(1L))))
expect_error(as_rtf(rtf_fixture, col_widths = c(1e308, 1e-100, 1e308)),
  "wider than its")
expect_error(as_rtf(rtf_fixture, col_widths = c(1, 0, 1)), "positive finite")
expect_error(as_rtf(rtf_fixture, col_widths = c(1, Inf, 1)), "positive finite")
expect_error(as_rtf(rtf_fixture, col_widths = 1), "one positive finite")
expect_error(as_rtf(rtf_fixture, font_size = Inf), "font_size")
bad_text <- "a\xffb"
Encoding(bad_text) <- "UTF-8"
expect_error(as_rtf(add_footnote(rtf_fixture, bad_text)), "valid UTF-8")

rtf_path <- tempfile(fileext = ".rtf")
rtf_written <- withVisible(as_rtf(rtf_fixture,
  file = rtf_path,
  orientation = "portrait", font_size = 10.5,
  col_widths = c(2.5, 1, 1.5)
))
expect_false(rtf_written$visible)
expect_identical(rtf_written$value, rtf_path)
expect_identical(paste(readLines(rtf_path), collapse = "\n"), rtf)

# Multiple header tiers and 30 four-row blocks: exercise repeat and
# keep-with-next markup at likely page boundaries, plus reader text import.
long_data <- data.frame(arm = c("A", "B"))
block_names <- sprintf("Variable%03d", seq_len(30L))
for (variable in block_names) {
  long_data[[variable]] <- factor(c("First", "Last"),
    levels = c("First", "Middle", "Last")
  )
}
long_fixture <- add_footnote(tbl_summary(ard_summary(long_data, by = "arm")),
  "Final note")
long_fixture@meta$spanners <- spanned_fixture@meta$spanners
long_rtf <- as_rtf(long_fixture, orientation = "portrait", font_size = 12)
long_rows <- rtf_rows(long_rtf)
expect_true(rtf_balanced(long_rtf))
expect_identical(which(rtf_control(long_rows, "trhdr")), 1:2)
expect_equal(length(long_rows), 122L)
expect_true(all(rtf_control(long_rows, "trkeep")))
expect_identical(
  rtf_control(long_rows, "trkeepfollow"),
  c(
    TRUE, TRUE, rep(c(TRUE, TRUE, TRUE, FALSE), 29L),
    TRUE, TRUE, TRUE, FALSE
  )
)
# A multi-page table still has one header group, so titles repeat on
# every page without changing the table rows.
long_titled <- long_fixture
long_titled@meta$titles <- "Table 14.1.2 Long {listing}"
long_titled_rtf <- as_rtf(long_titled,
  orientation = "portrait",
  font_size = 12
)
expect_true(rtf_balanced(long_titled_rtf))
expect_equal(rtf_count(long_titled_rtf, "{\\header"), 1L)
expect_true(rtf_has(long_titled_rtf, paste0(
  "{\\header\n\\pard\\plain\\qc\\f0\\fs24 ",
  "Table 14.1.2 Long \\{listing\\}\\par}\n{\\footer"
)))
expect_identical(rtf_rows(long_titled_rtf), long_rows)

# Decimal alignment: numeric statistic cells get one decimal tab per
# column; labels, blanks, and dashes keep their alignment.
rtf_tab <- function(text) {
  hits <- regmatches(text, regexpr("\\\\tqr\\\\tx[0-9]+", text))
  as.integer(sub(".*tx", "", hits))
}
rtf_cells <- function(row) {
  lines <- strsplit(row, "\n", fixed = TRUE)[[1L]]
  lines[endsWith(lines, "\\cell")]
}
body_cells <- lapply(rows[-1L], rtf_cells)
expect_false(any(rtf_has(vapply(body_cells, `[`, "", 1L), "\\tqr")))
expect_identical(
  rtf_has(vapply(body_cells, `[`, "", 2L), "\\tqr"),
  c(FALSE, TRUE, TRUE, TRUE, TRUE)
)
expect_true(rtf_has(body_cells[[1L]][2L], "\\qc\\keepn \\cell"))
expect_true(rtf_has(body_cells[[3L]][2L], "\\tab 1\\tab  (100.0%)\\cell"))
expect_false(any(rtf_has(rtf_cells(rows[1L]), "\\tqr")))
# One tab per column, inside the cell's text area (cells 1.0 and 1.5 in).
stat_tabs <- lapply(2:3, function(j) {
  unlist(lapply(body_cells, function(cells) rtf_tab(cells[j])))
})
expect_true(all(lengths(lapply(stat_tabs, unique)) == 1L))
expect_true(stat_tabs[[1L]][1L] < 1440L - 216L)
expect_true(stat_tabs[[2L]][1L] < 2160L - 216L)
# Without decimal tabs the previous centred output is reproduced exactly.
plain <- as_rtf(rtf_fixture,
  orientation = "portrait", font_size = 10.5,
  col_widths = c(2.5, 1, 1.5), decimal = FALSE
)
expect_false(rtf_has(plain, "\\tqr"))
expect_identical(gsub(
  "\\\\ql\\\\tqr\\\\tx[0-9]+\\\\tx[0-9]+((\\\\keepn)?)\\\\tab ([<>+0-9-]+)\\\\tab ",
  "\\\\qc\\1 \\3", rtf
), plain)
expect_error(as_rtf(rtf_fixture, decimal = NA), "decimal")

p_fixture <- rtf_fixture
p_fixture@table_body$p.value <- c(
  "", "<0.001", ">0.999", "0.023[1]",
  "\u2014"
)
p_fixture@meta$headers <- c(p_fixture@meta$headers, p.value = "p-value")
p_fixture@meta$alignments <- c(p_fixture@meta$alignments, p.value = "c")
expect_true(methods::validObject(p_fixture))
p_rtf <- as_rtf(p_fixture)
expect_true(rtf_balanced(p_rtf))
p_cells <- vapply(rtf_rows(p_rtf)[-1L], function(row) rtf_cells(row)[4L], "")
expect_identical(
  rtf_has(p_cells, "\\tqr"),
  c(FALSE, TRUE, TRUE, TRUE, FALSE)
)
expect_true(rtf_has(p_cells[2L], "\\tab <0\\tab .001\\cell"))
expect_true(rtf_has(p_cells[4L], "\\tab 0\\tab .023[1]\\cell"))
expect_true(rtf_has(p_cells[5L], "\\qc \\u8212?\\cell"))
expect_identical(length(unique(unlist(lapply(p_cells, rtf_tab)))), 1L)

textutil <- Sys.which("textutil")
if (nzchar(textutil)) {
  read_rtf <- function(path) {
    system2(textutil, c("-convert", "txt", "-stdout", shQuote(path)),
      stdout = TRUE, stderr = TRUE
    )
  }
  decoded <- read_rtf(rtf_path)
  expect_null(attr(decoded, "status"))
  expect_true(any(rtf_has(decoded, rtf_label)))
  decoded_text <- gsub("\u2028", "\n", paste(decoded, collapse = "\n"),
    fixed = TRUE
  )
  expect_true(rtf_has(decoded_text, "Arm A\nCount\t1"))
  table_notes_path <- tempfile(fileext = ".rtf")
  as_rtf(rtf_fixture, file = table_notes_path, footnotes = "table")
  expect_true(any(rtf_has(read_rtf(table_notes_path), "Note {one} \\ fin")))
  unlink(table_notes_path)

  long_path <- tempfile(fileext = ".rtf")
  as_rtf(long_fixture,
    file = long_path, orientation = "portrait",
    font_size = 12, footnotes = "table"
  )
  long_decoded <- read_rtf(long_path)
  expect_null(attr(long_decoded, "status"))
  decoded_rows <- grep("Variable[0-9]{3}", long_decoded, value = TRUE)
  expect_identical(
    sub(".*(Variable[0-9]{3}).*", "\\1", decoded_rows),
    block_names
  )
  expect_true(rtf_has(
    tail(long_decoded[nzchar(trimws(long_decoded))], 1L),
    "Final note"
  ))
  unlink(long_path)
}
unlink(rtf_path)

# Heading rows stay with the more indented row after them: a system organ
# class with its first preferred term, a term with its grade rows, and a
# stratum heading with its first block row. The last row of each block, and
# of the table, does not chain to the next heading.
rtf_keep <- function(x) rtf_control(rtf_rows(as_rtf(x)), "trkeepfollow")[-1L]
keep_saf <- adsl[adsl$SAFFL == "Y", ]
keep_ae <- tbl_ae(ard_ae(adae, keep_saf, by = "TRT01A", subject = "USUBJID",
  soc = "AEBODSYS", pt = "AEDECOD"))
keep_body <- keep_ae@table_body
keep <- rtf_keep(keep_ae)
soc <- which(keep_body$variable == "AEBODSYS")
expect_true(all(keep[soc]))
expect_true(all(!keep[soc[-1L] - 1L]))
expect_false(keep[nrow(keep_body)])
keep_grade <- tbl_ae(ard_ae(adae, keep_saf, by = "TRT01A", subject = "USUBJID",
  soc = "AEBODSYS", pt = "AEDECOD", grade = "AESEV"))
grade_body <- keep_grade@table_body
keep <- rtf_keep(keep_grade)
heads <- which(grade_body$variable != "AESEV")
expect_true(all(keep[heads]))
expect_true(all(!keep[heads[-1L] - 1L]))
expect_false(keep[nrow(grade_body)])
expect_true(any(!keep))
keep_data <- data.frame(arm = rep(c("A", "B"), each = 6L),
  p = rep(c("X", "Y"), 6L), s = rep(c("u", "v", "w"), 4L),
  g = rep(c("m", "n"), 6L), x = 1:12)
keep_strata <- tbl_summary(ard_summary(keep_data, by = "arm",
  strata = c("p", "s"), variables = c("x", "g")))
strata_body <- keep_strata@table_body
keep <- rtf_keep(keep_strata)
stratum <- grep(": ", strata_body$label, fixed = TRUE)
expect_true(all(keep[stratum]))
expect_true(all(!keep[setdiff(stratum[-1L] - 1L, stratum)]))
expect_false(keep[nrow(strata_body)])
keep_obs <- adqs[adqs$EFFFL == "Y" & adqs$PARAMCD == "ADASCOG" &
  adqs$AVISITN > 0 & adqs$ANL01FL == "Y", ]
keep_ancova <- tbl_ancova(ard_ancova(keep_obs, by = "TRT01P",
  strata = "AVISIT", response = "CHG", covariates = "BASE",
  reference = "Placebo", describe = c(Baseline = "BASE")), digits = 1)
ancova_body <- keep_ancova@table_body
keep <- rtf_keep(keep_ancova)
visit <- grep("^[ \u00a0]*AVISIT: ", ancova_body$label)
expect_true(length(visit) > 1L)
expect_true(all(keep[visit]))
expect_true(all(!keep[visit[-1L] - 1L]))
expect_false(keep[nrow(ancova_body)])
