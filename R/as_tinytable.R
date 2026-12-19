#' Render a clinical table
#'
#' Convert a clinical table to a native \pkg{tinytable} object, export it to
#' Rich Text Format, or, when \pkg{flextable} is installed, convert it to a
#' \pkg{flextable} object.
#'
#' @param x A \code{\linkS4class{tinyard}} object.
#' @param ... Additional arguments passed to \code{\link[tinytable]{tt}}.
#'   \code{caption} defaults to the table titles, one per line. Supplied
#'   \code{notes} follow the table's footnotes. \code{escape} defaults to
#'   \code{TRUE}; row names are not displayed. The \pkg{flextable} method
#'   takes no further arguments.
#' @param multipage If \code{TRUE}, use multipage LaTeX and Typst table
#'   themes in \code{as_tinytable()}; if \code{FALSE}, leave their default
#'   themes unchanged.
#' @param file Optional path for the RTF file. If \code{NULL}, return the
#'   document text.
#' @param orientation Page orientation, either landscape or portrait.
#' @param font_size Font size in points, from 0.5 to 72.
#' @param col_widths Optional positive numeric column widths in inches, one
#'   per displayed column. \code{NULL} chooses widths automatically.
#'   Widths exceeding the printable page width are scaled to fit. Each cell
#'   has 0.075 inch padding on each side.
#' @param decimal If \code{TRUE}, align numeric body cells by the units
#'   digit of their first number; if \code{FALSE}, keep the column alignments.
#' @param footnotes RTF footnote placement: \code{"page"} repeats them in the
#'   page footer (the default); \code{"table"} places them after the table.
#' @details \code{as_tinytable()} maps the display to public \pkg{tinytable} styles:
#' headers and spanning headers are bold, label rows are bold, and level and
#' missing rows are indented. Columns use the table's alignments. Titles become
#' the caption, and footnotes become table notes. The numeric results and
#' display rows are not modified. Use \code{\link[tinytable]{save_tt}} to export
#' to other supported formats.
#'
#' Header line breaks are kept in HTML, LaTeX, Typst, and native Word output;
#' title line breaks are kept in HTML and native Word output. Markdown joins
#' header and title lines with spaces, indents with non-breaking spaces, and,
#' when \code{escape = TRUE}, backslash-escapes Markdown syntax. It does not
#' carry column alignment.
#'
#' To write a Word document, pass a \code{.docx} file path to
#' \code{\link[tinytable]{save_tt}}. With \pkg{tinytable} 0.20.0 or later, the
#' editable table preserves merged headers, bold, indentation, and alignment.
#' Markdown syntax is literal by default in native Word tables.
#' Standalone export uses a system \code{zip} command or the optional
#' \pkg{zip} package, not Pandoc. In 0.19.0, DOCX is converted from Markdown
#' using the optional \pkg{pandoc} package and a Pandoc executable; it keeps
#' merged headers but inherits the Markdown layout and loses spanner bold.
#'
#' \code{as_flextable()} is a method for
#' \code{\link[flextable]{as_flextable}}, available once \pkg{flextable} is
#' loaded; \pkg{tinyard} does not import it. It applies the same styles as
#' \code{as_tinytable()}, with a rule under spanned columns only. Titles become
#' the caption, and footnotes become footer lines. Use it to reach
#' \pkg{flextable} outputs or page layouts built on them, such as
#' \pkg{gridify}.
#'
#' \code{as_rtf()} writes native Rich Text Format (RTF 1.9) on US Letter
#' paper with 0.75 inch margins. Titles, if any, are centred paragraphs
#' in the page header, so they repeat on every page. The table has a rule
#' above the column headers, a rule below them, and a rule after the last
#' row, with no vertical lines.
#' Spanning headers are underlined. Header rows are marked to repeat on
#' each page (\verb{\trhdr}). Rows are not split across pages
#' (\verb{\trkeep}), and readers are asked to keep each variable's label
#' with its level and missing rows. With \code{footnotes = "table"}, the
#' last row is also kept with the footnotes. A right-aligned "Page X of Y" footer uses RTF
#' page fields; readers that do not update fields show placeholder
#' numbers.
#'
#' With \code{decimal = TRUE}, body cells outside the label column that
#' start with a number, optionally after \code{<} or \code{>} (for example
#' \code{"12 (13.9\%)"}, \code{"40.5 (10.6)"}, \code{"<0.001"}, or
#' \code{"0.023[1]"}), use a right-aligned tab for the integer part and a
#' following left-aligned tab for the remainder. The tab position is
#' estimated from the font size so that the widest aligned text is centred
#' within the cell where possible. Blank cells,
#' dashes, and headers keep the column alignment. All text is escaped, and
#' non-ASCII characters are written as
#' Unicode escapes. Text must be valid UTF-8.
#' @returns \code{as_tinytable()} returns a native \pkg{tinytable} object.
#' \code{as_flextable()} returns a \pkg{flextable} object.
#' \code{as_rtf()} returns a character string if \code{file} is \code{NULL}, or
#' the output path invisibly otherwise.
#' @examples
#' itt <- adsl[adsl$ITTFL == "Y", ]
#' tab <- ard_summary(itt,
#'   by = "TRT01A",
#'   variables = c("AGE", "AGEGR1", "SEX", "RACE", "BMIBL"),
#'   label = c(
#'     AGE = "Age (years)", AGEGR1 = "Age group",
#'     SEX = "Sex", RACE = "Race",
#'     BMIBL = "BMI (kg/m\u00b2)"
#'   ),
#'   overall = TRUE, p = TRUE
#' ) |>
#'   tbl_summary() |>
#'   add_title(c(
#'     "Table 14.1.1",
#'     "Demographic and Baseline Characteristics",
#'     "Intent-to-Treat Population"
#'   )) |>
#'   add_footnote("Source: ADSL.")
#'
#' as_tinytable(tab)
#'
#' # Landscape RTF: label column 2.5 in, five 1.4 in columns (9.5 in usable)
#' path <- tempfile(fileext = ".rtf")
#' as_rtf(tab, file = path, col_widths = c(2.5, rep(1.4, 5)))
#' unlink(path)
#'
#' if (requireNamespace("flextable", quietly = TRUE)) {
#'   flextable::as_flextable(tab)
#' }
#'
#' # Return the document text, keeping column alignments
#' rtf <- as_rtf(tab,
#'   orientation = "portrait", font_size = 8,
#'   decimal = FALSE
#' )
#' @rdname render
#' @order 1
#' @export
as_tinytable <- function(x, ..., multipage = TRUE) {
  multipage <- .tlg_flag(multipage, "multipage")
  display <- .tlg_display(x)
  body <- display$body
  columns <- names(body)
  row_type <- display$row_type
  # tinytable requires a body row; an empty table shows one "No data" row.
  if (!nrow(body)) {
    body[1L, ] <- ""
    body$label <- .tlg_no_data
    row_type <- "term"
  }
  names(body) <- gsub("\r\n?", "\n", display$headers)

  args <- list(...)
  if (!is.null(args[["rownames"]]) && !isFALSE(args[["rownames"]])) {
    stop("`as_tinytable()` does not display row names.", call. = FALSE)
  }
  args$rownames <- FALSE
  if (is.null(args[["caption"]]) && length(display$titles)) {
    args$caption <- paste(display$titles, collapse = "\n")
  }
  if (is.null(args[["escape"]])) {
    args$escape <- TRUE
  }
  args$notes <- .tlg_tt_notes(display$footnotes, args[["notes"]])
  out <- do.call(tinytable::tt, c(list(body), args))

  label <- match("label", columns)
  labels <- which(row_type == "label")
  nested <- which(row_type %in% c("level", "missing"))
  out <- tinytable::style_tt(
    out,
    j = seq_along(columns),
    align = paste(display$alignments, collapse = "")
  )
  out <- tinytable::style_tt(out, i = 0, bold = TRUE)
  if (length(display$spanners)) {
    spans <- lapply(display$spanners, match, table = columns)
    out <- tinytable::group_tt(out, j = spans)
    out <- tinytable::style_tt(out, i = "groupj", bold = TRUE)
    out <- tinytable::format_tt(out, i = "groupj", linebreak = "\n", output = "html")
  }
  if (length(labels)) {
    out <- tinytable::style_tt(out, i = labels, j = label, bold = TRUE)
  }
  if (length(nested)) {
    out <- tinytable::style_tt(out, i = nested, j = label, indent = 1)
  }

  # Naming `j` keeps tinytable from also passing notes to the linebreak
  # formatter, which drops them from Markdown output.
  out <- tinytable::format_tt(out,
    i = 0, j = seq_along(columns),
    linebreak = "\n"
  )
  out <- tinytable::format_tt(out,
    i = "caption", linebreak = "\n",
    output = "html"
  )
  # The Markdown grid is also the Pandoc source for DOCX in tinytable 0.19.
  # Pandoc drops leading spaces, so indent with non-breaking spaces instead.
  # Each `fn` formats the original cell text, so the indent call must escape.
  escape <- isTRUE(args[["escape"]])
  markdown <- function(text) {
    if (escape) {
      text <- .tlg_escape_markdown(text)
    }
    gsub("\n", " ", text, fixed = TRUE)
  }
  everything <- seq_along(columns)
  out <- tinytable::format_tt(out, i = 0, j = everything,
    output = "markdown", fn = markdown)
  out <- tinytable::format_tt(out, j = everything, output = "markdown",
    fn = markdown)
  for (part in c("caption", if (length(display$spanners)) "groupj")) {
    out <- tinytable::format_tt(out, i = part, output = "markdown",
      fn = markdown)
  }
  if (length(nested)) {
    out <- tinytable::format_tt(
      out,
      i = nested, j = label, output = "markdown",
      fn = function(text) paste0(strrep("\u00a0", 4L), markdown(text))
    )
  }
  if (length(args$notes)) {
    # The combined footnote uses separate paragraphs in Markdown and line
    # breaks in the other renderers, including native Word.
    out <- tinytable::format_tt(out, i = "notes", linebreak = "\n",
      output = c("html", "latex", "typst"))
    out <- tinytable::format_tt(out, i = "notes", output = "markdown",
      fn = function(text) {
        if (escape) text <- .tlg_escape_markdown(text)
        gsub("\n", "\n\n", text, fixed = TRUE)
      })
  }
  if (multipage) {
    # Long tables break across pages with their header rows repeated.
    out <- tinytable::theme_latex(out, multipage = TRUE,
      rowhead = 1L + as.integer(length(display$spanners) > 0L))
    out <- tinytable::theme_typst(out, multipage = TRUE)
  }
  out
}

#' Display text for a table with no body rows.
#' @noRd
.tlg_no_data <- "No data"

# tinytable 0.19 keys unnamed notes by runs of spaces, which TeX collapses,
# so LaTeX keeps only two of three or more notes. All unnamed notes are
# therefore joined into one note, one line per note; named notes (with
# superscript markers) follow unchanged.
#' Combine table footnotes and supplied notes for tinytable.
#' @noRd
.tlg_tt_notes <- function(footnotes, notes) {
  if (is.character(notes)) {
    notes <- as.list(notes)
  }
  if (!is.null(notes) && !is.list(notes)) {
    stop("`notes` must be a character vector or a list.", call. = FALSE)
  }
  ids <- names(notes)
  if (is.null(ids)) ids <- rep("", length(notes))
  plain <- !nzchar(ids) & vapply(notes, function(note) {
    is.character(note) && length(note) == 1L && !is.na(note)
  }, logical(1L))
  text <- c(unname(footnotes), unlist(notes[plain], use.names = FALSE))
  text <- gsub("\r\n?", "\n", text)
  c(if (length(text)) list(paste(text, collapse = "\n")), notes[!plain])
}

# Backslash escapes for Pandoc Markdown, kept minimal so that console output
# stays readable: `<`, `&`, `_`, and `-` are escaped only where Pandoc would
# parse them, and block markers only at the start of a cell.
#' Escape Markdown punctuation that Pandoc would interpret.
#' @noRd
.tlg_escape_markdown <- function(text) {
  text <- gsub("([][\\\\`*|~^$@])", "\\\\\\1", text, perl = TRUE)
  text <- gsub("(<(?=[[:alpha:]/!?])|&(?=#?[[:alnum:]]+;)|-(?=-))",
    "\\\\\\1", text,
    perl = TRUE
  )
  text <- gsub("(?<![[:alnum:]])_|_(?![[:alnum:]])", "\\\\_", text,
    perl = TRUE
  )
  text <- sub("^([#>]|[-+](?=\\s|$))", "\\\\\\1", text, perl = TRUE)
  sub("^(\\(?(?:[[:digit:]]+|[[:alpha:]]|[ivxlcdmIVXLCDM]+))([.)])(?=\\s|$)",
    "\\1\\\\\\2", text,
    perl = TRUE
  )
}
