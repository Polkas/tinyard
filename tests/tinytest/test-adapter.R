library(tinyard)

has_pandoc <- nzchar(Sys.which("pandoc"))
has_docx <- nzchar(Sys.which(Sys.getenv("R_ZIPCMD", "zip"))) ||
  requireNamespace("zip", quietly = TRUE)
if (identical(Sys.getenv("TINYARD_REQUIRE_DOCX"), "true") && !has_docx) {
  stop("DOCX tests require a system zip command or the R package 'zip'.",
    call. = FALSE
  )
}
nbsp <- "\u00a0"
at_home <- tinytest::at_home()

has_text <- function(text, expected) {
  all(vapply(expected, grepl, logical(1), x = text, fixed = TRUE))
}
render <- function(x, output) {
  paste(tinytable::save_tt(x, output), collapse = "\n")
}
docx_xml <- function(x) {
  path <- tempfile(fileext = ".docx")
  dir <- tempfile()
  on.exit(unlink(c(path, dir), recursive = TRUE))
  tinytable::save_tt(x, path)
  utils::unzip(path, files = "word/document.xml", exdir = dir)
  paste(readLines(file.path(dir, "word/document.xml"),
    warn = FALSE,
    encoding = "UTF-8"
  ), collapse = "")
}
# Word line breaks read as spaces in the extracted text.
docx_text <- function(xml) {
  gsub("[[:space:]]+", " ", gsub("<[^>]+>", "", gsub("<w:br/>", " ", xml,
    fixed = TRUE
  )))
}
docx_indented <- function(xml, text) {
  grepl(paste0(
    "<w:ind w:left=\"[1-9][0-9]*\"/>(?:(?!</w:p>).)*",
    "<w:t[^>]*>", text, "</w:t>"
  ), xml, perl = TRUE)
}
pandoc_html <- function(md) {
  path <- tempfile(fileext = ".md")
  on.exit(unlink(path))
  writeLines(enc2utf8(md), path, useBytes = TRUE)
  paste(system2("pandoc", c("-f", "markdown", "-t", "html", shQuote(path)),
    stdout = TRUE
  ), collapse = " ")
}
data <- data.frame(
  ARM = factor(rep(c("Placebo", "Active"), each = 3),
    levels = c("Placebo", "Active")
  ),
  SEX = factor(c("Female", "Male", NA, "Female", "Female", "Male"))
)
base <- tbl_summary(ard_summary(data, by = "ARM", label = c(SEX = "Sex")))
base <- add_footnote(base, "Missing values are shown separately.")
meta <- base$meta
meta$alignments <- c(stat_2 = "r", label = "l", stat_1 = "c")
x <- modify_spanning_header(
  methods::new("tinyard",
    table_body = base$table_body, ard = base$ard,
    meta = meta
  ),
  "Treatment arms" = c("stat_1", "stat_2")
)
before <- list(x$table_body, x$ard)
out <- as_tinytable(x,
  caption = "Subject demographics",
  notes = "Additional note: age < 18.", rownames = FALSE
)

expect_true(methods::is(out, "tinytable"))
expect_identical(list(x$table_body, x$ard), before)
expect_error(as_tinytable(x, rownames = TRUE), "does not display row names")
expect_error(as_tinytable(list()), "tinyard")

# HTML: content and notes survive rendering, and internal fields stay hidden.
html <- render(out, "html")
expect_true(has_text(html, c(
  "Subject demographics", "Placebo", "Active", "Treatment arms",
  "Female", "Missing", "Missing values are shown separately.",
  "Additional note: age &lt; 18."
)))
expect_false(grepl("row_type|stat_[12]", html))
if (at_home) {
  expect_true(has_text(html, c(
    "<caption>Subject demographics</caption>",
    "Placebo<br>(N = 3)", "Active<br>(N = 3)", ">Female</td>", ">Missing</td>",
    "font-weight: bold", "padding-left: 1em", "text-align: left",
    "text-align: center", "text-align: right"
  )))
  expect_true(grepl("colspan=['\"]?2[^>]*>Treatment arms</th>", html))
}

# Every backend retains the note text; exact serialized styles are checked at
# home because their representations can vary across package/tool versions.
latex <- render(out, "latex")
expect_true(has_text(latex, c(
  "Missing values are shown separately.", "Additional note: age < 18."
)))
typst <- render(out, "typst")
expect_true(has_text(typst, c(
  "Treatment arms", "Missing values are shown separately.",
  "Additional note: age \\< 18."
)))
if (at_home) {
  expect_true(has_text(latex, c(
    "{Placebo\\\\(N = 3)}", "font=\\bfseries", "preto={\\hspace{1em}}",
    "={c=2}", "Treatment arms", "note{"
  )))
  expect_true(has_text(typst, c(
    "Placebo \\ (N \\= 3)", "bold: true", "indent: 1em", "colspan: 2"
  )))
}

# Markdown retains table content and notes without exposing internal fields.
md <- render(out, "markdown")
expect_true(has_text(md, c(
  "Placebo", "Active", "Treatment arms", "Sex", "Female", "Missing",
  "Missing values are shown separately.", "Additional note: age < 18.",
  "Subject demographics"
)))
expect_false(grepl("row_type|stat_[12]", md))
if (at_home) {
  expect_true(has_text(md, c(
    "**Placebo (N = 3)**", "**Active (N = 3)**", "**Treatment arms**",
    "**Sex**", paste0(strrep(nbsp, 4), "Female"),
    paste0(strrep(nbsp, 4), "Missing"), "Table: Subject demographics"
  )))
}

if (has_docx) {
  xml <- docx_xml(out)
  text <- docx_text(xml)
  expect_true(has_text(text, c(
    "Placebo (N = 3)", "Active (N = 3)",
    "Missing values are shown separately.", "Additional note: age &lt; 18."
  )))
  expect_false(grepl("row_type|stat_[12]", xml))
  if (at_home) {
    expect_true(grepl(
      paste0(
        '<w:gridSpan w:val="2"[[:space:]]*/>',
        "(?:(?!</w:tc>).)*<w:t[^>]*>Treatment arms</w:t>"
      ),
      xml,
      perl = TRUE
    ))
    expect_true(grepl(paste0(
      "<w:b\\b[^>]*>(?:(?!</w:rPr>).)*</w:rPr>\\s*",
      "<w:t[^>]*>Sex</w:t>"
    ), xml, perl = TRUE))
    expect_true(docx_indented(xml, "Female"))
    expect_true(grepl(paste0(
      '<w:jc w:val="right"/>', "(?:(?!</w:tc>).)*",
      "<w:t[^>]*>Active</w:t>(?:(?!</w:tc>).)*",
      "<w:br/>(?:(?!</w:tc>).)*<w:t[^>]*>\\(N = 3\\)</w:t>"
    ), xml, perl = TRUE))
    expect_true(grepl(paste0(
      "<w:b\\b[^>]*/></w:rPr>\\s*",
      "<w:t[^>]*>Treatment arms</w:t>"
    ), xml, perl = TRUE))
  }
}

# Literal text survives every format; Markdown escapes are checked by Pandoc.
path <- "C:\\Lab\\*"
tricky <- c(
  "<b>x</b>", "a_b_", "*bold*", "[1]", "# of subjects", "-",
  "1. Mild", "2^3^", "$5$", "@key", "a|b", "&amp;", "x---y"
)
lit <- tbl_summary(ard_summary(
  data.frame(
    ARM = c("Placebo", "Active <18"), SEX = c(path, NA),
    LAB = factor(tricky[1:2], levels = tricky)
  ),
  by = "ARM", label = c(SEX = "<Grade>", LAB = "Lab")
), missing = "always")
lit <- add_footnote(lit, "Eligibility: <Grade> &lt; **N/A**")
lit_out <- as_tinytable(
  lit,
  caption = "Eligibility <Grade>",
  notes = list(a = list(i = 1, j = 2, text = paste("Source:", path)))
)
literal_note <- "Eligibility: &lt;Grade&gt; &amp;lt; **N/A**"

expect_true(has_text(render(lit_out, "html"), c(
  "Eligibility &lt;Grade&gt;", "Active &lt;18", "&lt;Grade&gt;",
  path, literal_note, paste("Source:", path)
)))
lit_md <- render(lit_out, "markdown")
expect_true(has_text(lit_md, c(
  "Active <18 (N = 1)", "**\\<Grade>**",
  "C:\\\\Lab\\\\\\*", "Table: Eligibility"
)))

if (has_pandoc) {
  lit_html <- pandoc_html(lit_md)
  escaped <- vapply(tricky, function(s) {
    s <- gsub("&", "&amp;", s, fixed = TRUE)
    gsub(">", "&gt;", gsub("<", "&lt;", s, fixed = TRUE), fixed = TRUE)
  }, character(1))
  expect_true(has_text(lit_html, c(
    "&lt;Grade&gt;", path, literal_note, "Source:", "Eligibility"
  )))
  if (at_home) {
    expect_true(has_text(lit_html, c(
      "<strong>&lt;Grade&gt;</strong>", paste0(nbsp, path, "</td>"),
      paste0(strrep(nbsp, 4), escaped), paste("<sup>a</sup> Source:", path),
      "Eligibility &lt;Grade&gt;"
    )))
    expect_false(grepl(
      "<(em|code|ul|ol|h1|cite|sup>3|span class=\"math)",
      lit_html
    ))
  }
}

if (has_docx) {
  text <- docx_text(docx_xml(lit_out))
  expect_true(has_text(text, c(
    "Eligibility &lt;Grade&gt;",
    "Active &lt;18 (N = 1)", path, literal_note,
    paste("Source:", path)
  )))
}

raw <- as_tinytable(lit, escape = FALSE, caption = "<em>Eligibility</em>")
raw_html <- render(raw, "html")
raw_md <- render(raw, "markdown")
expect_true(has_text(raw_html, "<em>Eligibility</em>"))
expect_true(has_text(raw_md, "<em>Eligibility</em>"))
if (at_home) expect_true(has_text(raw_md, "**<Grade>**"))

# Header-only displays render a blank body row rather than NA.
empty <- methods::new("tinyard",
  table_body = base$table_body[0, ], ard = base$ard, meta = base$meta
)
empty_md <- render(as_tinytable(empty), "markdown")
expect_true(has_text(empty_md, "Placebo"))
expect_false(grepl("NA", empty_md, fixed = TRUE))
if (at_home) expect_true(has_text(empty_md, "**Placebo (N = 3)**"))

# Titles become the caption unless one is supplied.
titled <- add_title(base, c("Table 14.1.1", "Demographics <ITT>"))
titled_html <- render(as_tinytable(titled), "html")
titled_md <- render(as_tinytable(titled), "markdown")
expect_true(has_text(titled_html, c("Table 14.1.1", "Demographics &lt;ITT&gt;")))
expect_true(has_text(titled_md, c("Table 14.1.1", "Demographics", "\\<ITT>")))
own_md <- render(as_tinytable(titled, caption = "Own"), "markdown")
expect_true(has_text(own_md, "Own"))
if (at_home) {
  expect_true(has_text(titled_html,
    "<caption>Table 14.1.1<br>Demographics &lt;ITT&gt;"
  ))
  expect_true(has_text(titled_md,
    "Table: Table 14.1.1 Demographics \\<ITT>"
  ))
  expect_true(has_text(own_md, "Table: Own"))
}

# In knitr documents, tables are embedded as markup rather than echoed text.
if (requireNamespace("knitr", quietly = TRUE)) {
  embedded <- knitr::knit_print(tbl_summary(ard_summary(adsl, variables = "AGE")))
  expect_inherits(embedded, "knit_asis")
}

# Footnotes render as separate notes in every format.
noted <- add_footnote(base, c("One.", "[b] Two.", "Three."))
noted_out <- as_tinytable(noted)
noted_tex <- render(noted_out, "latex")
expect_true(has_text(noted_tex, c("One.", "[b] Two.", "Three.")))
noted_typst <- render(noted_out, "typst")
expect_true(has_text(noted_typst, c("One.", "Two.", "Three.")))
noted_md <- render(noted_out, "markdown")
md_lines <- strsplit(noted_md, "\n", fixed = TRUE)[[1]]
note_lines <- vapply(c("One.", "[b] Two.", "Three."), function(note) {
  formatted <- if (identical(note, "[b] Two.")) "\\[b\\] Two." else note
  sum(grepl(formatted, md_lines, fixed = TRUE))
}, integer(1L))
expect_identical(unname(note_lines), c(1L, 1L, 1L))
expect_true(has_text(render(noted_out, "html"), c("One.", "[b] Two.", "Three.")))
expect_true(has_text(noted_md, c("One.", "\\[b\\] Two.", "Three.")))
if (at_home) expect_false(grepl("\\\\[", noted_tex, fixed = TRUE))
if (has_pandoc) {
  expect_true(has_text(pandoc_html(noted_md), c(
    "One.", "[b] Two.", "Three."
  )))
}
if (has_docx) {
  noted_text <- docx_text(docx_xml(as_tinytable(add_title(noted, "Table 1"))))
  expect_true(has_text(noted_text, c("Table 1", "One.", "[b] Two.", "Three.")))
  if (at_home) {
    noted_xml <- docx_xml(as_tinytable(add_title(noted, "Table 1")))
    paragraphs <- regmatches(
      noted_xml, gregexpr("<w:p[ >].*?</w:p>", noted_xml)
    )[[1]]
    paragraphs <- trimws(gsub("<[^>]+>", "", paragraphs))
    expect_true(all(c("Table 1", "One.", "[b] Two.", "Three.") %in%
      sub("^Table 1: ", "", paragraphs)))
  }
}

# Leading spaces in stratified labels become indent levels.
strat <- data.frame(
  ARM = rep(c("Placebo", "Active"), 4),
  VISIT = rep(c("Week 1", "Week 2"), each = 4),
  SEX = factor(c("F", "M", "F", "F", "M", "M", "F", "M"))
)
strat_tbl <- tbl_summary(ard_summary(strat, by = "ARM", strata = "VISIT",
  variables = "SEX"))
strat_out <- as_tinytable(strat_tbl)
strat_html <- render(strat_out, "html")
expect_true(has_text(strat_html, c("VISIT: Week 1", "SEX", "F", "M")))
strat_md <- render(strat_out, "markdown")
expect_true(has_text(strat_md, c("VISIT: Week 1", "SEX", "F", "M")))
expect_identical(strat_tbl$table_body, tbl_summary(ard_summary(strat,
  by = "ARM", strata = "VISIT", variables = "SEX"))$table_body)
if (at_home) {
  expect_false(grepl(paste0(">[ ", nbsp, "]+(VISIT|SEX|F|M)<"), strat_html))
  expect_true(has_text(strat_html, c(
    "padding-left: 1em", "padding-left: 2em"
  )))
  expect_true(has_text(render(strat_out, "latex"), c(
    "preto={\\hspace{1em}}", "preto={\\hspace{2em}}"
  )))
  expect_true(has_text(strat_md, c(
    "**VISIT: Week 1**", paste0(strrep(nbsp, 4), "**SEX**"),
    paste0(strrep(nbsp, 8), "F")
  )))
}

# Levels directly under a stratum heading are indented one level, not two.
week8 <- advs[advs$AVISIT == "Week 8", ]
anc_out <- as_tinytable(tbl_ancova(ard_ancova(week8,
  by = "TRT01A", response = "AVAL", strata = "PARAMCD", covariates = "BASE"
)))
anc_html <- render(anc_out, "html")
expect_true(has_text(anc_html, c("PARAMCD: DIABP", "LS mean (SE)")))
if (at_home) {
  expect_true(has_text(anc_html, "padding-left: 1em"))
  expect_false(grepl("padding-left: 2em", anc_html, fixed = TRUE))
  expect_true(has_text(render(anc_out, "markdown"),
    paste0(" ", strrep(nbsp, 4), "LS mean (SE)")))
}
