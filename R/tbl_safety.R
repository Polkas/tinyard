#' Build the display table from safety row descriptors and ARD.
#' @noRd
.tlg_safety_table <- function(ard, rows, groups, kind) {
  meta <- .tlg_meta(groups)
  body <- rows[c("variable", "row_type", "label")]
  row_key <- function(x) .ard_key_fields(x, c("variable", "context"))
  targets <- row_key(rows)
  for (j in seq_along(groups$levels)) {
    arm <- ard[ard$group_level == groups$levels[[j]], , drop = FALSE]
    value <- function(stat) {
      use <- arm[arm$stat_name == stat, , drop = FALSE]
      use$stat_value[match(targets, row_key(use))]
    }
    text <- sprintf(
      "%s (%s%%)", .tlg_format_fixed(value("n"), 0L),
      .tlg_format_fixed(value("p"), 1L)
    )
    text[value("N") %in% 0] <- "0"
    text[is.na(rows$context)] <- ""
    body[[names(meta$Ns)[[j]]]] <- text
  }
  .new_tinyard(body, ard, meta, list(kind = kind))
}

#' Create a safety heading row with no ARD context.
#' @noRd
.tlg_safety_label <- function(variable, label) {
  data.frame(variable,
    context = NA_character_, label, row_type = "label",
    stringsAsFactors = FALSE
  )
}

# Grade rows sit one level below their term; no-break spaces deepen the
# single renderer indent so they also nest visibly under preferred terms.
#' Build adverse event and laboratory shift tables
#'
#' Build display tables and numeric analysis results for subject-level
#' adverse event incidence or laboratory category transitions.
#'
#' @param data A data frame of adverse-event or laboratory records. For
#'   \code{tbl_ae()}, restrict adverse-event records to the treatment-emergent
#'   analysis window before calling the function. For \code{tbl_lab_shift()},
#'   select records and derive baseline and post-baseline values according
#'   to the analysis plan.
#' @param by Name of the treatment grouping column in \code{population}.
#'   Use \code{NULL} for one unstratified safety population. The column
#'   need not be present in \code{data}; if present, it must agree with
#'   the population assignments.
#' @param subject Name of the subject identifier column.
#' @param soc,pt Names of the system organ class and preferred term columns.
#' @param population A safety population data frame containing subject
#'   identifiers and, when supplied, the grouping column.
#' @param parameter Name of the laboratory parameter column.
#' @param baseline,post_baseline Names of the baseline and post-baseline
#'   columns: numeric results with \code{breaks}, or categories such as
#'   ADaM \code{BNRIND} and \code{ANRIND} without.
#' @param breaks Optional numeric endpoints defining laboratory categories;
#'   see \code{\link{ard_lab_shift}}.
#' @param categories Ordered character labels for the laboratory
#'   categories.
#' @param sort Row order for adverse events, by level or by descending
#'   frequency; see \code{\link{ard_ae}}.
#' @param grade Optional name of a grade or severity column. Subjects are
#'   then also counted by their maximum grade within each term; see
#'   \code{\link{ard_ae}}.
#' @param post_rule Rule for selecting among distinct non-missing
#'   post-baseline values for a subject and parameter; see
#'   \code{\link{ard_lab_shift}}.
#' @details Adverse event tables start with an any-event row, then nest preferred
#' term rows under system organ class rows. With \code{grade}, each of
#' these rows is followed by maximum-grade rows, indented one level further
#' with leading no-break spaces. Laboratory shift tables
#' summarize baseline to post-baseline
#' transitions by parameter. Both use unique subjects in \code{population}
#' for each header \code{N} and each cell denominator, including subjects
#' without records. Missing treatment assignments are rejected when
#' \code{by} is supplied. A treatment group with safety subjects but no
#' events has zero incidence for reported adverse event rows; for lab
#' shifts, subjects without records for a represented parameter contribute
#' to the missing-to-missing transition.
#'
#' Both tables retain numeric analysis results separately from the
#' formatted display. Use \code{\link{modify_header}()} and
#' \code{\link{add_footnote}()} to customize the display; \code{add_overall()},
#' \code{add_n()}, and \code{add_p()} are only for \code{\link{tbl_summary}()}.
#' @returns A \code{\linkS4class{tinyard}} object.
#' @examples
#' # Denominators come from the ADSL safety population, not from ADAE
#' saf <- adsl[adsl$SAFFL == "Y", ]
#' ae <- tbl_ae(adae,
#'   by = "TRT01A", subject = "USUBJID", soc = "AEBODSYS",
#'   pt = "AEDECOD", population = saf, grade = "AESEV"
#' )
#' head(ae$table_body)
#' # QC: headache subjects, deduplicated in base R
#' ids <- unique(adae$USUBJID[adae$AEDECOD == "HEADACHE"])
#' n <- subset(ae$ard, stat_name == "n" &
#'   context == "ae:pt:24:NERVOUS SYSTEM DISORDERS8:HEADACHE")
#' stopifnot(n$stat_value == table(saf$TRT01A[saf$USUBJID %in% ids]))
#'
#' # Categorical shift from ADaM BNRIND to the highest post-baseline ANRIND
#' lb <- adlb[adlb$AVISITN > 0, ]
#' shift <- tbl_lab_shift(lb,
#'   population = saf, by = "TRT01A",
#'   subject = "USUBJID", parameter = "PARAMCD",
#'   baseline = "BNRIND", post_baseline = "ANRIND",
#'   categories = c("LOW", "NORMAL", "HIGH"),
#'   post_rule = "max"
#' )
#' subset(shift$table_body, variable == "ALT" & grepl("NORMAL ->", label))
#'
#' # Numeric mode: categorize BASE and AVAL with breaks
#' tbl_lab_shift(lb[lb$PARAMCD == "ALT", ],
#'   population = saf, by = "TRT01A",
#'   subject = "USUBJID", parameter = "PARAMCD",
#'   baseline = "BASE", post_baseline = "AVAL",
#'   breaks = c(-Inf, 34, Inf),
#'   categories = c("<= ULN", "> ULN"),
#'   post_rule = "max"
#' )$table_body
#' @seealso \code{\link{ard_ae}}, \code{\link{ard_lab_shift}},
#'   \code{\link{analyze_ae}}, \code{\link{analyze_lab_shift}}
#' @rdname tbl_safety
#' @export
tbl_ae <- function(data, by = NULL, subject, soc, pt, population,
                   sort = c("levels", "frequency"), grade = NULL) {
  tbl_from_analysis(analyze_ae(data, by, subject, soc, pt, population,
    match.arg(sort), grade))
}

#' Translate AE row types into display roles and indentation.
#' @noRd
.tlg_ae_display_rows <- function(rows) {
  is_grade <- rows$row_type == "grade"
  rows$label[is_grade] <- paste0(strrep("\u00a0", 4L), rows$label[is_grade])
  rows$row_type <- ifelse(rows$row_type %in% c("pt", "grade"), "level",
    "label"
  )
  rows
}

#' @rdname tbl_safety
#' @export
tbl_lab_shift <- function(data, population, by = NULL, subject, parameter,
                          baseline, post_baseline, breaks = NULL, categories,
                          post_rule = NULL) {
  tbl_from_analysis(analyze_lab_shift(data, population, by, subject, parameter,
    baseline, post_baseline, breaks, categories, post_rule))
}

#' Add display headings for lab parameters.
#' @noRd
.tlg_lab_display_rows <- function(rows, parameter) {
  shifts <- rows[c("variable", "context", "label")]
  shifts$row_type <- rep("level", nrow(shifts))
  blocks <- split(shifts, factor(shifts$variable, unique(shifts$variable)))
  rows <- do.call(rbind, lapply(unname(blocks), function(block) {
    rbind(
      .tlg_safety_label(block$variable[[1L]], block$variable[[1L]]),
      block
    )
  }))
  if (is.null(rows)) {
    rows <- .tlg_safety_label(parameter, "No parameters to summarize")
  }
  rows
}
