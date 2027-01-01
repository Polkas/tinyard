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
#' @param repeat_keys For RTF listings, repeat grouping values on every row
#'   when \code{TRUE}, so they remain visible after automatic page breaks.
#'   The default \code{FALSE} retains duplicate suppression. Other table
#'   types do not support \code{TRUE}.
#' @details \code{as_tinytable()} maps the display to public \pkg{tinytable} styles:
#' headers and spanning headers are bold, label rows are bold, and level and
#' missing rows are indented. Leading spaces in labels, such as stratum blocks,
#' become indent levels, one below the nearest shallower row. Columns use the
#' table's alignments. Titles become the caption, and each footnote line
#' becomes a table note. The numeric results and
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
#' \code{\link[tinytable]{save_tt}}. DOCX export creates an editable native
#' Word table and preserves merged headers, bold, indentation, and alignment.
#' Markdown syntax is literal by default in native Word tables. Standalone
#' export uses a system \code{zip} command or the optional \pkg{zip} package,
#' not Pandoc.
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
#' RTF readers decide page breaks, so suppressed listing keys are not
#' automatically repeated on continuation pages. Use \code{repeat_keys = TRUE}
#' to show all keys on every row and check the paginated document.
#'
#' With \code{decimal = TRUE}, body cells outside the label column that
#' start with a number, optionally after \code{<} or \code{>} (for example
#' \code{"12 (13.9\%)"}, \code{"40.5 (10.6)"}, \code{"<0.001"}, or
#' \code{"0.023[1]"}), use a right-aligned tab for the integer part and a
#' following left-aligned tab for the remainder. The tab position is
#' estimated from the font size so that the widest aligned text is centred
#' within the cell where possible. Blank cells,
#' dashes, and headers keep the column alignment. For listings, only numeric
#' columns use decimal alignment. All text is escaped, and
#' non-ASCII characters are written as
#' Unicode escapes. Text must be valid UTF-8.
#' @returns \code{as_tinytable()} returns a native \pkg{tinytable} object.
#' \code{as_flextable()} returns a \pkg{flextable} object.
#' \code{as_rtf()} returns a character string if \code{file} is \code{NULL}, or
#' the output path invisibly otherwise.
#' @examples
#' itt <- subset(adsl, ITTFL == "Y")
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
  stub <- display$stub
  # tinytable requires a body row; an empty table shows one "No data" row.
  if (!nrow(body)) {
    body <- .tlg_empty_body(body, stub)
    row_type <- "term"
  }
  # Builders indent stratum blocks and nested labels with leading spaces;
  # HTML, LaTeX, and Typst show them unevenly, so they become indent levels.
  label <- match(stub, columns)
  depth <- integer(nrow(body))
  if (!is.null(stub)) {
    depth <- .tlg_label_depth(body[[stub]])
    body[[stub]] <- sub("^[ \u00a0]+", "", body[[stub]])
  }
  depth <- depth + (row_type %in% c("level", "missing"))
  # Rows are indented one level below their nearest shallower row, so levels
  # directly under a stratum heading are not indented twice.
  open <- 0L
  for (r in seq_along(depth)) {
    open <- c(open[open < depth[[r]]], depth[[r]])
    depth[[r]] <- length(open) - 1L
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

  labels <- which(row_type == "label")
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
  # Pandoc does not bold text that starts with a (no-break) space, so the
  # Markdown indent of a bold label goes outside the emphasis, below.
  outputs <- c("html", "latex", "typst", "docx")
  if (length(labels)) {
    flat <- labels[depth[labels] == 0L]
    if (length(flat)) {
      out <- tinytable::style_tt(out, i = flat, j = label, bold = TRUE)
    }
    if (length(flat) < length(labels)) {
      out <- tinytable::style_tt(out, i = setdiff(labels, flat), j = label,
        bold = TRUE, output = outputs)
    }
  }
  for (level in setdiff(unique(depth), 0L)) {
    out <- tinytable::style_tt(out, i = which(depth == level), j = label,
      indent = level)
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
  # Pandoc Markdown drops leading spaces, so indent with non-breaking spaces.
  # Each `fn` formats the original cell text, so the indent call must escape.
  escape <- isTRUE(args[["escape"]])
  markdown <- function(text) {
    if (is.null(stub)) {
      text <- gsub("\r\n|[\r\n\t]", " ", text)
    }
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
  indent_md <- function(pad, bold) {
    force(pad)
    force(bold)
    function(text) {
      text <- markdown(text)
      paste0(pad, ifelse(bold & nzchar(text), paste0("**", text, "**"), text))
    }
  }
  for (level in setdiff(unique(depth), 0L)) {
    for (bold in c(FALSE, TRUE)) {
      rows <- which(depth == level & (row_type == "label") == bold)
      if (!length(rows)) next
      out <- tinytable::format_tt(
        out,
        i = rows, j = label, output = "markdown",
        fn = indent_md(strrep("\u00a0", 4L * level), bold)
      )
    }
  }
  if (length(args$notes)) {
    out <- tinytable::format_tt(out, i = "notes", output = "markdown",
      fn = function(text) {
        if (escape) text <- .tlg_escape_markdown(text)
        text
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

#' Put an empty-table message in the stub or first listing column.
#' @noRd
.tlg_empty_body <- function(body, stub) {
  body[1L, ] <- ""
  body[[if (is.null(stub)) 1L else stub]] <- .tlg_no_data
  body
}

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
  text <- unlist(strsplit(gsub("\r\n?", "\n", text), "\n", fixed = TRUE))
  text <- text[!is.na(text)]
  if (!length(text)) return(notes[!plain])
  c(as.list(text), notes[!plain])
}

#' Indent levels from leading spaces in labels, four per level.
#' @noRd
.tlg_label_depth <- function(label) {
  lead <- nchar(label) - nchar(sub("^[ \u00a0]+", "", label))
  lead[is.na(lead)] <- 0L
  as.integer((lead + 3L) %/% 4L)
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
