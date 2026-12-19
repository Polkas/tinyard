library(tinyard)

has_pandoc <- nzchar(Sys.which("pandoc"))
native_docx <- utils::packageVersion("tinytable") >= "0.20.0"
has_docx <- if (native_docx) {
  nzchar(Sys.which(Sys.getenv("R_ZIPCMD", "zip")))
} else {
  has_pandoc && requireNamespace("pandoc", quietly = TRUE)
}
if (identical(Sys.getenv("TINYARD_REQUIRE_DOCX"), "true") && !has_docx) {
  requirement <- if (native_docx) "a system zip command" else {
    "the R package 'pandoc' and Pandoc on PATH"
  }
  stop("DOCX tests require ", requirement, ".", call. = FALSE)
}
nbsp <- "\u00a0"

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
# tinytable < 0.20 indents with NBSPs; later versions use paragraph indents.
docx_indented <- function(xml, text) {
  grepl(paste0(strrep(nbsp, 4), text), xml, fixed = TRUE) ||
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

# HTML: multiline headers, spanner, bold labels, indentation, alignment.
html <- render(out, "html")
expect_true(has_text(html, c(
  "<caption>Subject demographics</caption>",
  "Placebo<br>(N = 3)", "Active<br>(N = 3)", ">Female</td>", ">Missing</td>",
  "font-weight: bold", "padding-left: 1em", "text-align: left",
  "text-align: center", "text-align: right"
)))
expect_true(grepl("colspan=['\"]?2[^>]*>Treatment arms</th>", html))
expect_true(grepl(
  paste0(
    "Missing values are shown separately\\.",
    "[\\s\\S]*Additional note: age &lt; 18\\."
  ),
  html,
  perl = TRUE
))
expect_false(grepl("row_type|stat_[12]", html))

# LaTeX and Typst use the same public styles.
latex <- render(out, "latex")
expect_true(has_text(latex, c(
  "{Placebo\\\\(N = 3)}", "font=\\bfseries", "preto={\\hspace{1em}}",
  "={c=2}", "Treatment arms", "note{"
)))
typst <- render(out, "typst")
expect_true(has_text(typst, c(
  "Placebo \\ (N \\= 3)", "bold: true", "indent: 1em", "colspan: 2",
  "Treatment arms", "Missing values are shown separately."
)))

# Markdown: one-line headers, bold labels, NBSP indentation, all notes.
md <- render(out, "markdown")
expect_true(has_text(md, c(
  "**Placebo (N = 3)**", "**Active (N = 3)**", "**Treatment arms**",
  "**Sex**", paste0(strrep(nbsp, 4), "Female"),
  paste0(strrep(nbsp, 4), "Missing"),
  "Missing values are shown separately.", "Additional note: age < 18.",
  "Table: Subject demographics"
)))
expect_false(grepl("row_type|stat_[12]", md))

if (has_docx) {
  xml <- docx_xml(out)
  text <- docx_text(xml)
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
  expect_true(has_text(text, c(
    "Placebo (N = 3)", "Active (N = 3)",
    "Missing values are shown separately.", "Additional note: age &lt; 18."
  )))
  expect_true(docx_indented(xml, "Female"))
  expect_false(grepl("row_type|stat_[12]", xml))
  if (native_docx) {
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
  "<caption>Eligibility &lt;Grade&gt;</caption>", "Active &lt;18<br>(N = 1)",
  ">&lt;Grade&gt;</td>", paste0(">", path, "</td>"), literal_note,
  paste("Source:", path)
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
    "<strong>&lt;Grade&gt;</strong>", paste0(nbsp, path, "</td>"),
    paste0(strrep(nbsp, 4), escaped), literal_note,
    paste("<sup>a</sup> Source:", path), "Eligibility &lt;Grade&gt;"
  )))
  expect_false(grepl(
    "<(em|code|ul|ol|h1|cite|sup>3|span class=\"math)",
    lit_html
  ))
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
expect_true(has_text(render(raw, "html"), "<caption><em>Eligibility</em>"))
expect_true(has_text(render(raw, "markdown"), c(
  "Table: <em>Eligibility</em>",
  "**<Grade>**"
)))

# Header-only displays render a blank body row rather than NA.
empty <- methods::new("tinyard",
  table_body = base$table_body[0, ], ard = base$ard, meta = base$meta
)
empty_md <- render(as_tinytable(empty), "markdown")
expect_true(has_text(empty_md, "**Placebo (N = 3)**"))
expect_false(grepl("NA", empty_md, fixed = TRUE))

# Titles become the caption unless one is supplied.
titled <- add_title(base, c("Table 14.1.1", "Demographics <ITT>"))
expect_true(has_text(
  render(as_tinytable(titled), "html"),
  "<caption>Table 14.1.1<br>Demographics &lt;ITT&gt;"
))
expect_true(has_text(
  render(as_tinytable(titled), "markdown"),
  "Table: Table 14.1.1 Demographics \\<ITT>"
))
expect_true(has_text(render(
  as_tinytable(titled, caption = "Own"),
  "markdown"
), "Table: Own"))

# In knitr documents, tables are embedded as markup rather than echoed text.
if (requireNamespace("knitr", quietly = TRUE)) {
  embedded <- knitr::knit_print(tbl_summary(ard_summary(adsl, variables = "AGE")))
  expect_inherits(embedded, "knit_asis")
}
