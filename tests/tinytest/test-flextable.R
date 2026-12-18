exit_if_not(requireNamespace("flextable", quietly = TRUE))
library(tinyard)

trial <- data.frame(
  arm = factor(rep(c("Placebo", "Low", "High"), each = 3),
    levels = c("Placebo", "Low", "High")
  ),
  sex = factor(c("F", "M", NA, "F", "M", "M", "F", "F", "M")),
  age = c(50, 54, 47, 52, 49, 55, 51, 46, 60)
)
tab <- tbl_summary(ard_summary(trial, by = "arm", variables = c("sex", "age"))) |>
  modify_spanning_header(Active = c("stat_2", "stat_3")) |>
  add_title("Table 1") |>
  add_footnote("Source: trial.")
body <- tab$table_body
cols <- setdiff(names(body), c("variable", "row_type"))
ft <- flextable::as_flextable(tab)
expect_true(inherits(ft, "flextable"))

text <- function(part) {
  chunks <- flextable::information_data_chunk(ft)
  chunks <- chunks[chunks$.part == part, ]
  # flextable stores line breaks as "<br>" chunks.
  txt <- sub("^<br>$", "\n", chunks$txt)
  cells <- tapply(txt, list(chunks$.row_id, chunks$.col_id),
    paste,
    collapse = ""
  )
  cells[, cols, drop = FALSE]
}

# Body cells are the display cells unchanged.
expect_equal(unname(text("body")), unname(as.matrix(body[cols])))

# The header has a spanner row over the spanned columns, then the headers.
header <- text("header")
expect_equal(unname(header[2, ]), unname(tab$meta$headers))
expect_equal(unname(header[1, c("stat_2", "stat_3")]), c("Active", "Active"))
expect_equal(flextable::nrow_part(ft, "header"), 2L)

# Footnotes become footer lines, and titles the caption.
expect_equal(unname(text("footer")[, 1]), unname(tab$meta$footnotes))
expect_equal(ft$caption$value, "Table 1")

# Label rows are bold and level/missing rows indented.
labels <- which(body$row_type == "label")
nested <- which(body$row_type %in% c("level", "missing"))
expect_true(all(ft$body$styles$text$bold$data[labels, "label"]))
expect_false(any(ft$body$styles$text$bold$data[nested, "label"]))
padding <- ft$body$styles$pars$padding.left$data[, "label"]
expect_true(min(padding[nested]) > max(padding[labels]))

expect_error(
  flextable::as_flextable(tab, col_keys = "label"),
  "no further arguments"
)

# Label styling follows the column named "label", not the first column.
ids <- setdiff(names(body), c("variable", "row_type", "label"))
moved_meta <- tab$meta
moved_meta$headers <- moved_meta$headers[c(ids, "label")]
moved_meta$alignments <- moved_meta$alignments[c(ids, "label")]
moved <- methods::new("tinyard",
  table_body = body[c("variable", "row_type", ids, "label")],
  ard = tab$ard, meta = moved_meta
)
moved_ft <- flextable::as_flextable(moved)
bold <- moved_ft$body$styles$text$bold$data
expect_true(all(bold[labels, "label"]))
expect_false(any(bold[labels, ids[[1L]]]))
moved_padding <- moved_ft$body$styles$pars$padding.left$data
expect_true(min(moved_padding[nested, "label"]) > max(moved_padding[labels, "label"]))
expect_true(all(moved_padding[nested, ids[[1L]]] == moved_padding[labels[[1L]], ids[[1L]]]))
