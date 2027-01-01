#' Build the display table from safety row descriptors and ARD.
#' @noRd
.tlg_safety_table <- function(ard, rows, groups, kind, design = ard) {
  meta <- .tlg_meta(groups)
  meta$headers[["label"]] <- .tlg_safety_stub[[kind]]
  body <- rows[c("variable", "row_type", "label")]
  row_key <- function(x) .ard_key_fields(x, c("variable", "context"))
  targets <- row_key(rows)
  # Every cell with a context shows n and p; headings show nothing.
  shown <- which(!is.na(rows$context))
  maps <- list()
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
    id <- names(meta$Ns)[[j]]
    body[[id]] <- text
    k <- length(shown)
    maps[[j]] <- .tlg_cell_map(rep(shown, each = 2L), id,
      .tlg_analysis_keys(groups$by, rep(groups$levels[[j]], 2L * k),
        rep(rows$variable[shown], each = 2L),
        rep(rows$context[shown], each = 2L), rep(c("n", "p"), k)))
  }
  cells <- do.call(rbind, maps)
  header_groups <- if (length(shown)) cells else data.frame(
    column = names(meta$Ns), group_var = groups$by, group_level = groups$levels
  )
  .new_tinyard(body, ard, .tlg_by_spanners(meta, header_groups, design),
    list(kind = kind, ard_cells = cells))
}

# Default label-column headers name the nesting shown in the rows.
.tlg_safety_stub <- c(
  ae = "System Organ Class\n\u00a0\u00a0\u00a0\u00a0Preferred Term",
  lab_shift = "Parameter\n\u00a0\u00a0\u00a0\u00a0Baseline -> Post-baseline"
)

#' Create a safety heading row with no ARD context.
#' @noRd
.tlg_safety_label <- function(variable, label) {
  data.frame(variable,
    context = NA_character_, label, row_type = "label",
    stringsAsFactors = FALSE
  )
}

#' Display adverse event and laboratory shift tables
#'
#' Lay out subject-level adverse-event incidence computed by [ard_ae()] or
#' laboratory category transitions computed by [ard_lab_shift()]. These
#' functions only format stored results: they need no input records and
#' recompute no statistics.
#'
#' @param ard An analysis results data frame. For `tbl_ae()`, the result of
#'   [ard_ae()]; for `tbl_lab_shift()`, the result of [ard_lab_shift()].
#'   It must keep the group and display-order design rows those functions
#'   add.
#' @param difference Whether to show the treatment differences stored by
#'   `ard_ae(difference = TRUE)`. With `NULL` (the default) they are shown
#'   when present. Requesting differences that were not computed is an
#'   error.
#' @param difference_digits Decimal places for treatment differences: one
#'   nonnegative whole number, or a vector named by `estimate`, `conf.low`,
#'   and `conf.high`. Defaults to one decimal place; for example,
#'   `difference_digits = 4` shows four. `tbl_ae()` shows no p-values.
#' @param min_pct For `tbl_ae()`, the minimum unrounded incidence percentage
#'   (one number from 0 to 100, inclusive) in any treatment group with a
#'   positive population denominator. The default `NULL` does not filter.
#'   A numeric threshold requires treatment groups, not a pooled-only ARD.
#' @details Adverse event tables start with an any-event row, then nest
#'   preferred term rows under system organ class rows. With
#'   `ard_ae(grade = )`, each of these rows is followed by maximum-grade rows,
#'   indented one level further with leading no-break spaces. Laboratory
#'   shift tables show one heading per parameter followed by its baseline to
#'   post-baseline transitions; with no parameters, a single heading reads
#'   `"No parameters to summarize"`.
#'
#'   Cells read `n (p%)` with one decimal place, or `0` when the group has
#'   no safety subjects. Column headers show the safety population `N` of
#'   each group. The label column is headed `"System Organ Class"` over an
#'   indented `"Preferred Term"` for adverse events, and `"Parameter"` over
#'   an indented `"Baseline -> Post-baseline"` for shifts; change it with
#'   `modify_header(label = )`. Row order, row labels, group order and group `N` all come
#'   from the design rows of `ard`, so a saved ARD (for example with
#'   [saveRDS()] or as CSV) rebuilds the same table.
#'   Older stratified AE results that lack a shared set of groups across
#'   strata may not stack; regenerate them with `ard_ae()` to retain the
#'   full population's groups in each stratum.
#'
#'   `tbl_ae(min_pct = )` selects preferred terms from the stored percentages
#'   separately within each stratum, keeping their class rows and the
#'   any-event row, with the grade rows for each retained row. It preserves
#'   the stored order and values, including treatment differences. The table
#'   contains only displayed results, but the input ARD is unchanged. A
#'   display threshold cannot recover terms removed by `ard_ae(min_pct = )`.
#'
#'   Treatment differences appear as one column per non-reference group,
#'   headed `"Difference (95% CI)"` above `"<group> vs <reference>"`, with
#'   cells `"estimate (conf.low, conf.high)"` in percentage points, or
#'   `"NE"` when not estimable. A footnote names the interval method.
#'
#'   Use [modify_header()], [add_title()] and [add_footnote()] to customize
#'   the display.
#' @returns A \code{\linkS4class{tinyard}} object. Its `ard` holds the
#'   displayed results (and differences, when shown) without design rows.
#' @examples
#' # Denominators come from the ADSL safety population, not from ADAE
#' saf <- subset(adsl, SAFFL == "Y")
#' ae_ard <- ard_ae(adae, saf,
#'   by = "TRT01A", subject = "USUBJID", soc = "AEBODSYS",
#'   pt = "AEDECOD", grade = "AESEV"
#' )
#' ae <- tbl_ae(ae_ard)
#' head(ae$table_body)
#' # Display terms with at least 25% incidence in any treatment group
#' frequent <- tbl_ae(ae_ard, min_pct = 25)
#' c(all_rows = nrow(ae$table_body), filtered_rows = nrow(frequent$table_body))
#' # QC: headache subjects, deduplicated in base R
#' ids <- unique(adae$USUBJID[adae$AEDECOD == "HEADACHE"])
#' n <- subset(ae_ard, stat_name == "n" &
#'   context == "ae:pt:24:NERVOUS SYSTEM DISORDERS8:HEADACHE")
#' stopifnot(n$stat_value == table(saf$TRT01A[saf$USUBJID %in% ids]))
#'
#' # Risk differences against placebo, computed with the ARD
#' ard_ae(adae, saf,
#'   by = "TRT01A", subject = "USUBJID", soc = "AEBODSYS",
#'   pt = "AEDECOD",
#'   difference = TRUE, reference = "Placebo"
#' ) |>
#'   tbl_ae()
#'
#' # Categorical shift from ADaM BNRIND to the highest post-baseline ANRIND
#' lb <- subset(adlb, AVISITN > 0)
#' shift <- ard_lab_shift(lb,
#'   population = saf, by = "TRT01A",
#'   subject = "USUBJID", parameter = "PARAMCD",
#'   baseline = "BNRIND", post_baseline = "ANRIND",
#'   categories = c("LOW", "NORMAL", "HIGH"),
#'   post_rule = "max"
#' ) |>
#'   tbl_lab_shift()
#' subset(shift$table_body, variable == "ALT" & grepl("NORMAL ->", label))
#'
#' # Numeric mode: categorize BASE and AVAL with breaks
#' ard_lab_shift(subset(lb, PARAMCD == "ALT"),
#'   population = saf, by = "TRT01A",
#'   subject = "USUBJID", parameter = "PARAMCD",
#'   baseline = "BASE", post_baseline = "AVAL",
#'   breaks = c(-Inf, 34, Inf),
#'   categories = c("<= ULN", "> ULN"),
#'   post_rule = "max"
#' ) |>
#'   tbl_lab_shift()
#' @seealso [ard_ae()], [ard_lab_shift()], [compare_ard()]
#' @rdname tbl_safety
#' @md
#' @export
tbl_ae <- function(ard, difference = NULL, difference_digits = NULL,
                   min_pct = NULL) {
  .ard_ae_check_min_pct(min_pct)
  if (.ard_has_strata(ard)) {
    return(.tlg_by_strata(ard, function(part) {
      tbl_ae(part, difference = difference,
        difference_digits = difference_digits, min_pct = min_pct)
    }, "ard_ae"))
  }
  ard <- .ard_for_engine(ard, "ard_ae")
  design <- .tlg_safety_design(ard, "ard_ae", "tbl_ae")
  rows <- design$rows
  role <- .tlg_ae_roles(rows$context)
  if (anyNA(role) || !identical(role[[1L]], "any")) {
    .tlg_safety_kind_error("ard_ae", "tbl_ae")
  }
  grade <- role == "grade"
  rows$label[grade] <- paste0(strrep("\u00a0", 4L), rows$label[grade])
  rows$row_type <- ifelse(role %in% c("pt", "grade"), "level", "label")
  results <- .tlg_safety_results(ard, design$groups, rows, "ard_ae")
  if (!is.null(min_pct)) {
    keep <- .tlg_ae_threshold(role, results, design$groups, min_pct)
    rows <- rows[keep, , drop = FALSE]
    rownames(rows) <- NULL
    results <- results[results$context %in% rows$context, , drop = FALSE]
  }
  out <- .tlg_safety_table(results, rows, design$groups, "ae", ard)
  out <- .tlg_ae_difference(out, ard, design$groups, difference,
    difference_digits)
  .tlg_wire_table(.tlg_canonical_ard(out, ard), ard)
}

#' @rdname tbl_safety
#' @export
tbl_lab_shift <- function(ard) {
  if (.ard_has_strata(ard)) {
    return(.tlg_by_strata(ard, tbl_lab_shift, "ard_lab_shift"))
  }
  ard <- .ard_for_engine(ard, "ard_lab_shift")
  design <- .tlg_safety_design(ard, "ard_lab_shift", "tbl_lab_shift")
  rows <- design$rows
  if (nrow(rows) == 1L && rows$context == .ard_lab_empty_context) {
    display <- .tlg_safety_label(rows$variable, rows$label)
    return(.tlg_wire_table(.tlg_safety_table(.ard_schema(), display,
      design$groups, "lab_shift", ard), ard))
  }
  if (!all(startsWith(rows$context, "shift:"))) {
    .tlg_safety_kind_error("ard_lab_shift", "tbl_lab_shift")
  }
  results <- .tlg_safety_results(ard, design$groups, rows, "ard_lab_shift")
  rows$row_type <- rep("level", nrow(rows))
  # Each parameter block opens with a heading named by the parameter.
  first <- !duplicated(rows$variable)
  block <- cumsum(first)
  heading <- .tlg_safety_label(rows$variable[first], rows$variable[first])
  display <- rbind(heading, rows[c("variable", "context", "label",
    "row_type")])
  display <- display[order(c(seq_len(sum(first)), block),
    rep(0:1, c(sum(first), nrow(rows)))), , drop = FALSE]
  rownames(display) <- NULL
  out <- .tlg_safety_table(results, display, design$groups, "lab_shift",
    ard)
  .tlg_wire_table(.tlg_canonical_ard(out, ard), ard)
}

#' Signal an ARD of the wrong kind for a safety table.
#' @noRd
.tlg_safety_kind_error <- function(producer, table) {
  .ard_stop(
    "`ard` has no %s layout rows for `%s()`; pass the full ARD returned by `%s()`.",
    if (producer == "ard_ae") "AE" else "lab shift", table, producer
  )
}

#' Validate a safety ARD and read its unstratified group and row design.
#' @noRd
.tlg_safety_design <- function(ard, producer, table) {
  if (!is.data.frame(ard)) {
    .ard_stop(
      "`%s()` displays an ARD data frame; pass the full ARD returned by `%s()`.",
      table, producer)
  }
  ard <- .ard_restore_types(ard)
  problem <- .tlg_ard_problem(ard)
  if (!is.null(problem)) {
    .ard_stop(
      "Invalid `ard` for `%s()`; pass the full ARD returned by `%s()`. %s",
      table, producer, problem)
  }
  groups <- .ard_design_group_info(ard, producer)
  # A combined ARD (bind_ard()) can hold the layout rows of other analyses;
  # keep only the display rows this table kind owns.
  own <- if (producer == "ard_ae") {
    function(context) startsWith(context, "ae:")
  } else {
    function(context) {
      startsWith(context, "shift:") | context == .ard_lab_empty_context
    }
  }
  rows <- .ard_design_order_info(ard, select = own)
  if (!nrow(rows) || any(!is.na(groups$strata_var)) ||
    any(!is.na(rows$strata_var))) {
    .tlg_safety_kind_error(producer, table)
  }
  rows <- data.frame(variable = rows$variable, context = rows$context,
    label = rows$label, stringsAsFactors = FALSE)
  list(
    rows = rows,
    groups = list(
      by = groups$group_var[[1L]], levels = groups$group_level,
      n = as.integer(groups$N),
      reference = groups$reference
    )
  )
}

# A grade context extends its term context with ":grade:" and an encoded
# grade. Encoded components carry their byte length, so no class or term
# context can start with another term's grade prefix.
#' Derive adverse-event row roles (any, soc, pt, grade) from contexts.
#' @noRd
.tlg_ae_roles <- function(context) {
  role <- rep(NA_character_, length(context))
  parent <- NULL
  for (i in seq_along(context)) {
    ctx <- context[[i]]
    if (!is.null(parent) && startsWith(ctx, paste0(parent, ":grade:"))) {
      role[[i]] <- "grade"
      next
    }
    parent <- ctx
    role[[i]] <- if (ctx == "ae:any") {
      "any"
    } else if (startsWith(ctx, "ae:soc:")) {
      "soc"
    } else if (startsWith(ctx, "ae:pt:")) {
      "pt"
    } else {
      NA_character_
    }
  }
  role
}

#' Select AE display rows without recomputing statistics or changing order.
#' @noRd
.tlg_ae_threshold <- function(role, results, groups, min_pct) {
  if (is.na(groups$by)) {
    .ard_stop("`min_pct` requires an ARD with treatment groups.")
  }
  arms <- !is.na(groups$levels) & groups$n > 0L
  pct <- matrix(results$stat_value[results$stat_name == "p"],
    nrow = length(arms), ncol = length(role))
  pt <- which(role == "pt")
  pt <- pt[.ard_ae_qualifies(pct[arms, pt, drop = FALSE], min_pct)]
  # The stored order places each PT in its SOC block and each grade
  # immediately after its parent, possibly following sibling grades.
  i <- seq_along(role)
  soc_parent <- cummax(ifelse(role == "soc", i, 0L))
  term_parent <- cummax(ifelse(role != "grade", i, 0L))
  keep <- role == "any"
  keep[c(pt, soc_parent[pt])] <- TRUE
  grade <- which(role == "grade")
  keep[grade] <- keep[term_parent[grade]]
  keep
}

#' Select n, p and N for every group and display row, checking denominators.
#' @noRd
.tlg_safety_results <- function(ard, groups, rows, producer) {
  stats <- c("n", "p", "N")
  k <- length(groups$levels)
  m <- nrow(rows)
  each <- function(x, times) rep(x, each = times)
  key <- function(group_var, group_level, variable, context, stat) {
    paste0(.ard_key_part(group_var), .ard_key_part(group_level),
      .ard_key_part(variable), .ard_key_part(context), .ard_key_part(stat))
  }
  wanted <- key(groups$by, rep(each(groups$levels, 3L), m),
    each(rows$variable, 3L * k), each(rows$context, 3L * k),
    rep(stats, k * m))
  unstratified <- is.na(ard$strata_var) & is.na(ard$strata_level)
  have <- key(ard$group_var, ard$group_level, ard$variable, ard$context,
    ard$stat_name)
  have[!unstratified] <- NA_character_
  i <- match(wanted, have)
  if (anyNA(i)) {
    .ard_stop("`ard` lacks results for some display rows; recompute it with `%s()`.",
      producer)
  }
  out <- ard[i, , drop = FALSE]
  rownames(out) <- NULL
  .tlg_check_fmt_fn(out)
  n <- out$stat_value[out$stat_name == "n"]
  p <- out$stat_value[out$stat_name == "p"]
  if (anyNA(n) || any(n < 0 | n != trunc(n))) {
    .ard_stop("`ard` counts `n` must be non-negative whole numbers.")
  }
  if (any(p < 0 | p > 100, na.rm = TRUE)) {
    .ard_stop("`ard` percentages `p` must be from 0 to 100 or missing.")
  }
  denominators <- out$stat_value[out$stat_name == "N"]
  if (anyNA(denominators) ||
    any(denominators != rep(rep(groups$n, m)))) {
    .ard_stop("`ard` denominators do not match the group design N.")
  }
  out
}

#' Show the treatment differences stored by `ard_ae(difference = TRUE)`.
#' @noRd
.tlg_ae_difference <- function(x, ard, groups, show, digits) {
  arms <- groups$levels
  reference <- arms[groups$reference]
  contrasts <- if (length(reference)) setdiff(arms, reference)
  diff <- ard[ard$group_var %in% groups$by &
    ard$group_level %in% contrasts &
    startsWith(ard$context, "difference:"), , drop = FALSE]
  available <- length(contrasts) > 0L && nrow(diff) > 0L
  if (is.null(show)) show <- available
  .tlg_flag(show, "difference")
  if (show && !available) {
    .ard_stop(
      "`difference = TRUE` requires an ARD from `ard_ae(difference = TRUE)`."
    )
  }
  if (!show) {
    if (!is.null(digits)) {
      .ard_stop("`difference_digits` requires showing treatment differences.")
    }
    return(x)
  }
  .tlg_check_fmt_fn(diff)
  js <- which(arms != reference)
  columns <- stats::setNames(lapply(contrasts, function(arm) {
    comparison <- sprintf("%s vs %s", .ard_group_label(ard, groups$by, arm),
      .ard_group_label(ard, groups$by, reference))
    rows <- diff[diff$group_level == arm, , drop = FALSE]
    conf <- unique(rows$stat_value[rows$stat_name == "conf.level"])
    label <- unique(rows$stat_label[rows$stat_name == "estimate"])
    if (length(conf) != 1L || length(label) != 1L) {
      .ard_stop("Invalid difference results for `%s` in `ard`.", comparison)
    }
    list(group_var = groups$by, arm = arm, comparison = comparison, conf.level = conf,
      method = if (grepl("Newcombe", label, fixed = TRUE)) "newcombe" else
        "wald", label = label)
  }), paste0("diff_", js))
  first <- columns[[1L]]
  footnotes <- c(categorical = sprintf("Difference: %s with %s%% CI.",
    first$label, format(100 * first$conf.level)))
  .tlg_render_difference(x,
    list(ard = diff, columns = columns, footnotes = footnotes), digits)
}
