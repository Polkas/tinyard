#' Clinical table and analysis results
#'
#' An S4 object that keeps numeric analysis results separate from the table's
#' display data and metadata. Create objects from a saved analysis with
#' \code{\link{tbl_from_analysis}}, from precomputed ARD with
#' \code{\link{tbl_from_ard}}, directly from data with
#' \code{\link{tbl_summary}}, \code{\link{tbl_ae}}, or
#' \code{\link{tbl_lab_shift}}, and combine them with
#' \code{\link{tbl_stack}}.
#'
#' @param x,object A \code{tinyard} object.
#' @param name One of \code{ard}, \code{table_body}, or \code{meta}.
#' @param value Not used; assignment always errors.
#' @slot ard A flat analysis results data frame with numeric
#'   \code{stat_value} entries. Result keys include \code{group_var},
#'   \code{group_level}, \code{strata_var}, \code{strata_level},
#'   \code{variable}, \code{context}, and \code{stat_name}. Unstratified
#'   results have missing values in both stratum fields.
#' @slot table_body A display data frame with \code{variable},
#'   \code{row_type} (\code{label}, \code{level}, or \code{missing}),
#'   \code{label}, and one formatted character column per display column.
#' @slot meta Display metadata: \code{headers}, \code{alignments},
#'   \code{spanners}, \code{footnotes}, \code{titles}, and \code{Ns}.
#' @slot state Internal state used by table verbs; not part of the
#'   public \code{$} interface.
#' @details Each display row must refer to a variable in the ARD unless it
#'   is a heading (a \code{label} row with no nonempty cells outside
#'   \code{label}). This is a variable-level check, not a cell-by-cell
#'   mapping. Direct summaries also validate the structure of the data and
#'   options needed by analysis verbs.
#' @section Methods:
#' \describe{
#'   \item{\code{$}}{Read-only access to \code{ard}, \code{table_body}, and
#'     \code{meta}. Any other name is an error.}
#'   \item{\code{$<-}}{Always errors. Verbs such as
#'     \code{\link{modify_header}} return a new, validated object without
#'     changing their input. S4 slots remain accessible through \code{@}
#'     and \code{slot()}; direct slot edits are not a supported interface.}
#'   \item{\code{show}}{Displays the table via \code{\link{as_tinytable}}.}
#' }
#' @returns \code{$} returns the requested slot: \code{ard} and \code{table_body} are
#' data frames and \code{meta} is a list. \code{$<-} never returns; it signals
#' an error. \code{show} prints the table and invisibly returns \code{NULL}.
#' @examples
#' analysis <- analyze_summary(adsl, by = "TRT01A", include = "AGE")
#' tab <- tbl_from_analysis(analysis)
#' names(tab$meta)
#' head(tab$ard)
#' # The $ interface is read-only: verbs return a new, validated object.
#' try(tab$meta <- list())
#' relabelled <- modify_header(tab, label = "Parameter")
#' identical(relabelled$ard, tab$ard)
#' @seealso \code{\link{add_overall}}, \code{\link{as_rtf}}
#' @rdname tinyard-class
#' @export
methods::setClass(
  "tinyard",
  slots = c(
    table_body = "data.frame", ard = "data.frame", meta = "list",
    state = "list"
  ),
  prototype = list(
    table_body = data.frame(
      variable = character(), row_type = character(), label = character()
    ),
    ard = .ard_schema(),
    meta = list(
      headers = c(label = "Characteristic"), alignments = c(label = "l"),
      spanners = list(), footnotes = character(), titles = character(),
      Ns = numeric()
    ),
    state = list()
  )
)

.tlg_fields <- c("table_body", "ard", "meta")
.tlg_meta_keys <- c(
  "headers", "alignments", "spanners", "footnotes", "titles", "Ns"
)

#' Test for a single non-missing character value.
#' @noRd
.tlg_scalar_text <- function(value) {
  is.character(value) && length(value) == 1L && !is.na(value)
}

#' Require an explicit scalar TRUE or FALSE.
#' @noRd
.tlg_flag <- function(x, arg) {
  if (!isTRUE(x) && !isFALSE(x)) {
    stop(sprintf("`%s` must be TRUE or FALSE.", arg), call. = FALSE)
  }
  x
}

#' Test for a real-valued numeric vector without dimensions.
#' @noRd
.tlg_numeric_vector <- function(x) {
  is.numeric(x) && !is.complex(x) && is.null(dim(x))
}

#' Test for character vectors with the requested NA policy.
#' @noRd
.tlg_text_vector <- function(x, allow_na = FALSE) {
  is.character(x) && is.null(dim(x)) && (allow_na || !anyNA(x))
}

#' Test that nonempty objects have unique, nonempty names.
#' @noRd
.tlg_valid_names <- function(x) {
  ids <- names(x)
  length(x) == 0L ||
    (!is.null(ids) && !anyNA(ids) && all(nzchar(ids)) && !anyDuplicated(ids))
}

#' Return body columns that are rendered, in display order.
#' @noRd
.tlg_display_ids <- function(body) {
  setdiff(names(body), c("variable", "row_type"))
}

#' Return a body validation message, or NULL if valid.
#' @noRd
.tlg_body_problem <- function(body) {
  if (!.tlg_valid_names(body) ||
    !all(c("variable", "row_type", "label") %in% names(body))) {
    return(paste(
      "table_body must have uniquely named columns including",
      "variable, row_type, and label."
    ))
  }
  row_type <- body[["row_type"]]
  if (!(is.character(row_type) || is.factor(row_type)) ||
    !is.null(dim(row_type)) ||
    !all(row_type %in% c("label", "level", "missing"))) {
    return("table_body$row_type must contain only label, level, or missing.")
  }
  text <- body[setdiff(names(body), "row_type")]
  if (!all(vapply(text, .tlg_text_vector, logical(1)))) {
    return(paste(
      "table_body variable and display columns must be",
      "character vectors without missing values."
    ))
  }
  NULL
}

#' Check ARD columns, types, and result-key uniqueness.
#' @noRd
.tlg_ard_problem <- function(ard) {
  schema <- names(.ard_schema())
  if (!identical(names(ard), schema)) {
    return(sprintf(
      "ard must have the ordered columns %s.",
      paste(schema, collapse = ", ")
    ))
  }
  if (!.tlg_numeric_vector(ard[["stat_value"]])) {
    return("ard must have a numeric stat_value vector.")
  }
  if (!all(vapply(ard[setdiff(schema, "stat_value")], .tlg_text_vector,
    logical(1),
    allow_na = TRUE
  ))) {
    return("ard columns other than stat_value must be character vectors.")
  }
  .ard_key_problem(ard)
}

#' Require ARD coverage for rows other than standalone display headings.
#' @noRd
.tlg_display_ard_problem <- function(body, ard) {
  unmatched <- !body$variable %in% ard$variable
  # Empty lab shifts use a heading with no ARD; a stack can retain that row.
  # A label row carrying a formatted result is not a standalone heading.
  heading <- body$row_type == "label"
  for (id in setdiff(.tlg_display_ids(body), "label")) {
    heading <- heading & !nzchar(body[[id]])
  }
  missing <- unique(body$variable[unmatched & !heading])
  if (length(missing)) {
    return(sprintf("Display variables not represented in ARD: %s.",
      paste(shQuote(missing), collapse = ", ")))
  }
  NULL
}

#' Check that spans are ordered, contiguous, and disjoint.
#' @noRd
.tlg_spanners_problem <- function(spanners, ids) {
  if (!is.list(spanners) || is.data.frame(spanners) ||
    !is.null(dim(spanners)) || !.tlg_valid_names(spanners)) {
    return(paste(
      "meta$spanners must be a named list of display column IDs,",
      "or an empty list."
    ))
  }
  # Both renderers draw one header tier with one cell per contiguous span.
  covered <- integer()
  for (span in spanners) {
    positions <- if (.tlg_text_vector(span)) match(span, ids)
    if (!length(positions) || anyNA(positions) || any(diff(positions) != 1L)) {
      return(paste(
        "Each spanner must name consecutive display columns in",
        "display order."
      ))
    }
    if (any(positions %in% covered)) {
      return("Spanners must not overlap.")
    }
    covered <- c(covered, positions)
  }
  NULL
}

#' Check renderer metadata against the display column IDs.
#' @noRd
.tlg_meta_problem <- function(meta, ids) {
  if (!.tlg_valid_names(meta) || !setequal(names(meta), .tlg_meta_keys)) {
    return(sprintf(
      "meta must have exactly the entries %s.",
      paste(.tlg_meta_keys, collapse = ", ")
    ))
  }
  headers <- meta[["headers"]]
  if (!.tlg_text_vector(headers) || !identical(names(headers), ids)) {
    return(paste(
      "meta$headers must be non-missing character labels named",
      "in display column order."
    ))
  }
  alignments <- meta[["alignments"]]
  if (!.tlg_text_vector(alignments) || !.tlg_valid_names(alignments) ||
    !setequal(names(alignments), ids) ||
    !all(alignments %in% c("l", "c", "r"))) {
    return("meta$alignments must assign l, c, or r to each display column.")
  }
  spanners <- .tlg_spanners_problem(meta[["spanners"]], ids)
  if (!is.null(spanners)) {
    return(spanners)
  }
  for (key in c("footnotes", "titles")) {
    if (!.tlg_text_vector(meta[[key]])) {
      return(sprintf(
        "meta$%s must be a character vector without missing values.", key
      ))
    }
  }
  # Overall is not an arm; its N may be supplied only when stat_0 is shown.
  ns <- meta[["Ns"]]
  ns_ids <- as.character(names(ns))
  arm_ids <- grep("^stat_[1-9][0-9]*$", ids, value = TRUE)
  if (!.tlg_numeric_vector(ns) || !.tlg_valid_names(ns) ||
    any(!is.finite(ns) | ns < 0 | ns != floor(ns)) ||
    !identical(ns_ids[ns_ids != "stat_0"], arm_ids) ||
    ("stat_0" %in% ns_ids && !"stat_0" %in% ids)) {
    return(paste(
      "meta$Ns must give a non-negative whole-number N for each",
      "arm in display order."
    ))
  }
  NULL
}

#' Table kinds assigned by tinyard constructors (`state$kind`).
#' @noRd
.tlg_state_kinds <- c("summary", "analysis_summary", "ae", "lab_shift", "stack", "custom")

#' Check the structure of the private verb state.
#' @noRd
.tlg_state_problem <- function(state, body, meta) {
  kind <- state[["kind"]]
  if (is.data.frame(state) || !is.null(dim(state)) || !.tlg_valid_names(state) ||
    (!is.null(kind) && (!.tlg_text_vector(kind) || length(kind) != 1L))) {
    return("state must be a named list whose kind, if any, is one string.")
  }
  if (!is.null(kind) && !kind %in% .tlg_state_kinds) {
    return(paste0("state kind must be one of: ",
      paste(.tlg_state_kinds, collapse = ", "), "."))
  }
  if (identical(kind, "summary")) {
    return(.tlg_summary_state_problem(state, body, meta))
  }
  NULL
}

#' Check direct-summary prerequisites without recomputing its results.
#' @noRd
.tlg_summary_state_problem <- function(state, body, meta) {
  tryCatch({
    fields <- c("data", "by", "include", "continuous", "labels", "statistic",
      "digits", "show_missing")
    if (!all(fields %in% names(state))) {
      .ard_stop("missing fields: %s.",
        paste(setdiff(fields, names(state)), collapse = ", "))
    }
    data <- state$data
    vars <- state$include
    by <- state$by
    .ard_check_data(data, "state$data")
    if (!.tlg_text_vector(vars) || !length(vars) || anyDuplicated(vars) ||
      any(!vars %in% setdiff(names(data), by)) ||
      !identical(unname(vars), unique(body$variable))) {
      .ard_stop("include must identify the displayed non-grouping source columns.")
    }
    flags <- function(x) {
      is.logical(x) && is.null(dim(x)) && !anyNA(x) &&
        identical(names(x), vars)
    }
    if (!flags(state$continuous) || !flags(state$show_missing) ||
      !.tlg_text_vector(state$labels) || !identical(names(state$labels), vars)) {
      .ard_stop("continuous, show_missing and labels must be keyed by include.")
    }
    if (!is.list(state$statistic) || !identical(names(state$statistic), vars) ||
      !is.list(state$digits) || !.tlg_valid_names(state$digits) ||
      any(!names(state$digits) %in% vars)) {
      .ard_stop("statistic and digits must be lists keyed by included variables.")
    }
    groups <- .tlg_groups(data, by)
    arm_ids <- names(meta$Ns)[names(meta$Ns) != "stat_0"]
    if (!length(groups$levels) || anyNA(groups$index) ||
      !identical(as.numeric(groups$n), as.numeric(meta$Ns[arm_ids]))) {
      .ard_stop("eligible source groups must match the displayed arm counts.")
    }
    for (v in vars) {
      column <- .ard_column(data, v, "state$include")
      kind <- if (state$continuous[[v]]) "continuous" else "categorical"
      .tlg_type(column, v, kind)
      .tlg_check_templates(state$statistic[[v]], kind, v)
      .tlg_check_digits(state$digits[[v]])
      .tlg_check_stats(names(state$digits[[v]]), .tlg_summary_stats[[kind]], "`digits`")
    }
    NULL
  }, error = function(e) paste("Invalid direct summary state:", conditionMessage(e)))
}

#' Validate the display, ARD, metadata, and state together.
#' @noRd
methods::setValidity("tinyard", function(object) {
  body <- object@table_body
  ard <- object@ard
  meta <- object@meta
  body_problem <- .tlg_body_problem(body)
  ard_problem <- .tlg_ard_problem(ard)
  meta_problem <- .tlg_meta_problem(meta, .tlg_display_ids(body))
  problems <- c(
    body_problem, ard_problem, meta_problem,
    if (is.null(body_problem) && is.null(ard_problem)) {
      .tlg_display_ard_problem(body, ard)
    },
    if (is.null(body_problem) && is.null(meta_problem)) {
      .tlg_state_problem(object@state, body, meta)
    }
  )
  if (length(problems)) problems else TRUE
})

#' Construct a validated S4 result from display, ARD, and state.
#' @noRd
.new_tinyard <- function(table_body, ard, meta, state = list()) {
  if (is.null(meta[["titles"]])) {
    meta[["titles"]] <- character()
  }
  methods::new(
    "tinyard",
    table_body = table_body, ard = ard, meta = meta, state = state
  )
}

#' Check the table type and, for verbs, the prerequisites of its stored state.
#' @noRd
.tlg_assert <- function(x, check_state = TRUE) {
  if (!methods::is(x, "tinyard")) {
    stop("`x` must be a tinyard object.", call. = FALSE)
  }
  if (check_state) {
    problem <- .tlg_state_problem(x@state, x@table_body, x@meta)
    if (!is.null(problem)) stop(problem, call. = FALSE)
  }
  invisible(x)
}

#' @rdname tinyard-class
#' @export
methods::setMethod("$", "tinyard", function(x, name) {
  if (!name %in% .tlg_fields) {
    stop(sprintf(
      "Unknown tinyard field '%s'; use $%s.", name,
      paste(.tlg_fields, collapse = ", $")
    ), call. = FALSE)
  }
  methods::slot(x, name)
})

#' @rdname tinyard-class
#' @export
methods::setMethod("$<-", "tinyard", function(x, name, value) {
  stop("The tinyard $ interface is read-only; use the table verbs.",
    call. = FALSE
  )
})

# The renderer boundary: adapters read only this view, never the slots.
#' Expose the display rows and metadata without the verb state.
#' @noRd
.tlg_display <- function(x) {
  .tlg_assert(x, check_state = FALSE)
  body <- x@table_body
  meta <- x@meta
  problem <- .tlg_body_problem(body)
  if (is.null(problem)) problem <- .tlg_display_ard_problem(body, x@ard)
  if (!is.null(problem)) .ard_stop("%s", problem)
  ids <- .tlg_display_ids(body)
  list(
    body = body[ids],
    row_type = as.character(body[["row_type"]]),
    headers = meta[["headers"]],
    alignments = meta[["alignments"]][ids],
    spanners = meta[["spanners"]],
    titles = meta[["titles"]],
    footnotes = meta[["footnotes"]]
  )
}
