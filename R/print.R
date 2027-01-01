#' @importFrom methods show
#' @rdname tinyard-class
#' @export
methods::setMethod("show", "tinyard", function(object) {
  cat(.tlg_plain_text(object), sep = "\n")
  invisible(NULL)
})

# Console output is plain text, not Markdown: titles, then the column
# headers between rules, the body with nested rows indented, a closing
# rule, and the footnotes.
#' Lay out a table as plain console text.
#' @noRd
.tlg_plain_text <- function(x) {
  display <- .tlg_display(x)
  body <- display$body
  columns <- names(body)
  row_type <- display$row_type
  stub <- display$stub
  if (!nrow(body)) {
    body <- .tlg_empty_body(body, stub)
    row_type <- "term"
  }
  lines <- function(text) strsplit(gsub("\r\n?", "\n", text), "\n")
  nested <- row_type %in% c("level", "missing")
  cell_breaks <- if (is.null(stub)) "\r\n?|[\n\t]" else "\r\n?|\n"
  cells <- lapply(body, function(column) gsub(cell_breaks, " ", column))
  if (!is.null(stub)) {
    cells[[stub]] <- paste0(ifelse(nested, "  ", ""), cells[[stub]])
  }
  headers <- lines(unname(display$headers))
  depth <- max(1L, lengths(headers))
  headers <- lapply(headers, function(h) c(rep("", depth - length(h)), h))
  width <- function(text) nchar(text, type = "width")
  widths <- vapply(seq_along(columns), function(j) {
    max(1L, width(cells[[j]]), width(headers[[j]]))
  }, numeric(1L))
  spanners <- display$spanners
  span <- match(columns, unlist(spanners))
  owner <- rep(seq_along(spanners), lengths(spanners))[span]
  # Widen spanned columns so that each spanner label fits over them.
  for (k in seq_along(spanners)) {
    j <- which(owner == k)
    need <- width(names(spanners)[[k]]) - sum(widths[j]) -
      2L * (length(j) - 1L)
    if (need > 0) widths[j] <- widths[j] + ceiling(need / length(j))
  }
  pad <- function(text, w, align) {
    gap <- pmax(0, w - width(text))
    left <- switch(align, l = 0, r = gap, c = gap %/% 2)
    paste0(strrep(" ", left), text, strrep(" ", gap - left))
  }
  align <- unname(display$alignments)
  row <- function(values, aligns = align) {
    sub(" +$", "", paste(mapply(pad, values, widths, aligns), collapse = "  "))
  }
  total <- sum(widths) + 2L * (length(widths) - 1L)
  rule <- strrep("-", total)
  tier <- character()
  if (length(spanners)) {
    j <- 1L
    labels <- character()
    under <- character()
    while (j <= length(columns)) {
      k <- owner[[j]]
      run <- if (is.na(k)) j else which(owner == k)
      w <- sum(widths[run]) + 2L * (length(run) - 1L)
      text <- if (is.na(k)) "" else names(spanners)[[k]]
      labels <- c(labels, pad(text, w, "c"))
      under <- c(under, strrep(if (is.na(k)) " " else "-", w))
      j <- max(run) + 1L
    }
    tier <- sub(" +$", "", c(paste(labels, collapse = "  "),
      paste(under, collapse = "  ")))
  }
  head <- vapply(seq_len(depth), function(d) {
    row(vapply(headers, `[[`, character(1L), d))
  }, character(1L))
  rows <- vapply(seq_len(nrow(body)), function(i) {
    row(vapply(cells, `[[`, character(1L), i))
  }, character(1L))
  c(display$titles, if (length(display$titles)) "", rule, tier, head, rule,
    rows, rule, display$footnotes)
}

# show() prints to the console; in knitr documents delegate to tinytable's
# knit_print() so HTML, LaTeX and Typst output are embedded, not echoed.
#' @exportS3Method knitr::knit_print
knit_print.tinyard <- function(x, ...) {
  knitr::knit_print(as_tinytable(x), ...)
}
