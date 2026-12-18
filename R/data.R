#' Synthetic ADaM example datasets
#'
#' Small synthetic CDISC ADaM-style datasets for examples: a subject-level
#' analysis dataset (\code{adsl}), treatment-emergent adverse events
#' (\code{adae}), liver laboratory results (\code{adlb}), vital signs
#' (\code{advs}), cognitive questionnaire scores (\code{adqs}), treatment
#' exposure (\code{adex}), and time to first dermatologic adverse event
#' (\code{adtte}). These simplified examples follow ADaM variable names and
#' carry SAS-style \code{label} attributes; unset character flags are blank
#' strings. They are an internal teaching example, not a validated CDISC
#' submission. They describe no real subjects; \file{data-raw/adam.R} in the
#' source repository regenerates them.
#'
#' @format
#' \describe{
#'   \item{\code{adsl}}{90 subjects, one row each, randomized to
#'     \code{"Placebo"}, \code{"Xanomeline Low Dose"}, and
#'     \code{"Xanomeline High Dose"}. Variables include \code{USUBJID},
#'     \code{SITEID} (three sites), \code{TRT01P}, \code{TRT01A},
#'     \code{TRTSDT} (a date), \code{AGE},
#'     \code{AGEGR1}, \code{SEX}, \code{RACE}, \code{WEIGHTBL},
#'     \code{HEIGHTBL}, \code{BMIBL}, \code{SAFFL}, \code{ITTFL},
#'     \code{RANDFL}, \code{EFFFL}, \code{TRTEDT}, \code{EOSSTT}, and
#'     \code{DCSREAS}. All subjects are randomized and in the ITT population.
#'     Two randomized subjects were never dosed (\code{SAFFL = "N"},
#'     \code{TRTEDT} missing); they have no post-baseline ADAS-Cog record and
#'     are therefore outside the efficacy population (\code{EFFFL = "N"}).
#'     \code{TRTEDT} equals the \code{adex} \code{AENDT}. Five subjects
#'     discontinued (\code{EOSSTT = "DISCONTINUED"}): the two undosed
#'     subjects and three who withdrew after week 4; \code{DCSREAS} is blank
#'     for completers.}
#'   \item{\code{adae}}{One row per treatment-emergent adverse event of a
#'     safety subject, with \code{USUBJID}, \code{TRT01A}, \code{AESEQ},
#'     \code{AEBODSYS}, \code{AEDECOD}, \code{AESEV}, \code{AETOXGR},
#'     \code{AESER}, \code{TRTEMFL}, \code{SAFFL}, and the onset date
#'     \code{ASTDT} with study day \code{ASTDY} (day 1 is \code{TRTSDT};
#'     onsets lie between \code{TRTSDT} and \code{TRTEDT}).}
#'   \item{\code{adlb}}{ALT and AST results for every safety subject at
#'     baseline and weeks 2, 4, and 8, with \code{PARAMCD}, \code{PARAM},
#'     \code{AVISIT}, \code{AVISITN}, \code{AVAL}, \code{BASE}, \code{CHG},
#'     \code{ANRLO}, \code{ANRHI}, \code{ANRIND}, \code{BNRIND},
#'     \code{ABLFL}, and \code{SAFFL}. Missing week 8 indicators are blank
#'     strings, as in SAS transport files.}
#'   \item{\code{advs}}{Systolic and diastolic blood pressure (mmHg) at
#'     baseline and week 8 for every safety subject, keyed by
#'     \code{USUBJID}, \code{PARAMCD}, and \code{AVISITN}. Includes
#'     \code{TRT01A}, \code{SAFFL}, \code{PARAM}, \code{AVISIT}, \code{AVAL},
#'     \code{BASE}, \code{CHG}, and \code{ABLFL}.}
#'   \item{\code{adqs}}{Questionnaire records for ITT subjects with
#'     \code{STUDYID}, \code{USUBJID}, \code{TRT01P}, \code{ITTFL},
#'     \code{EFFFL}, \code{PARAMCD}, \code{PARAM}, \code{PARAMN},
#'     \code{AVISIT}, \code{AVISITN}, \code{ADT}, \code{ADY}, \code{AVAL},
#'     \code{AVALC}, \code{BASE}, \code{CHG}, \code{ABLFL}, \code{DTYPE},
#'     \code{ANL01FL}, \code{ANL02FL}, \code{CRIT1}, and \code{CRIT1FL}.
#'     \code{PARAMCD = "ADASCOG"} (\code{PARAMN = 1}) is the ADAS-Cog 11
#'     total score (0 to 70, lower is better) at Baseline
#'     (\code{AVISITN = 0}), Week 4 (2), and Week 8 (3).
#'     \code{PARAMCD = "CIBIC"} (\code{PARAMN = 2}) is the CIBIC+ global
#'     change rating (1 marked improvement, 4 no change, 7 marked worsening;
#'     text in \code{AVALC}) at Weeks 4 and 8 only, with missing \code{BASE}
#'     and \code{CHG}; it is never imputed. Records select as follows:
#'     \itemize{
#'       \item Observed records have \code{DTYPE = ""}. Four subjects have an
#'         extra unscheduled ADAS-Cog assessment mapped to Week 8; only the
#'         one closest to target day 57 carries \code{ANL01FL = "Y"}.
#'       \item Observed-case analysis: \code{ANL01FL == "Y"}, which marks
#'         exactly one observed record per subject, parameter, and visit.
#'       \item LOCF analysis (ADAS-Cog only): \code{ANL02FL == "Y"}, which
#'         marks exactly one record per subject and visit, the observed record
#'         when one exists, otherwise the \code{DTYPE = "LOCF"} record.
#'       \item Three subjects withdrew after Week 4; they have no observed
#'         Week 8 record but a Week 8 \code{DTYPE = "LOCF"} record carrying
#'         the Week 4 value, date, and day. LOCF records have
#'         \code{ANL01FL = ""}.
#'       \item Combine with a population flag (\code{ITTFL} or
#'         \code{EFFFL}), \code{PARAMCD}, and \code{AVISIT}. The two
#'         \code{EFFFL = "N"} subjects have only a Baseline record.
#'     }
#'     \code{CRIT1 = "ADAS-Cog improvement >= 4 points"} and
#'     \code{CRIT1FL} (\code{"Y"} when \code{CHG <= -4}, else \code{"N"})
#'     are set on post-baseline ADAS-Cog records, observed or LOCF, and blank
#'     elsewhere. \code{ADT = TRTSDT + ADY - 1}.}
#'   \item{\code{adex}}{One treatment-duration record per safety subject,
#'     with \code{TRT01A}, \code{SAFFL}, \code{PARAMCD = "TRTDUR"},
#'     \code{PARAM}, \code{ASTDT}, \code{AENDT}, and \code{AVAL} in days
#'     (inclusive of both dates).}
#'   \item{\code{adtte}}{One record per safety subject for
#'     \code{PARAMCD = "TTDE"}, time to first dermatologic event, with
#'     \code{STUDYID}, \code{USUBJID}, \code{TRT01A}, \code{SAFFL},
#'     \code{SITEID}, \code{AGEGR1}, \code{SEX}, \code{PARAM},
#'     \code{STARTDT} (\code{TRTSDT}), \code{ADT}, \code{AVAL}
#'     (\code{ADT - STARTDT + 1}), \code{AVALU = "DAYS"}, \code{CNSR},
#'     \code{EVNTDESC}, and \code{CNSDTDSC}. An event (\code{CNSR = 0}) is
#'     the earliest \code{adae} onset \code{ASTDT} in
#'     \code{"SKIN AND SUBCUTANEOUS TISSUE DISORDERS"}; other subjects are
#'     censored (\code{CNSR = 1}) at \code{TRTEDT} with
#'     \code{CNSDTDSC = "END OF TREATMENT"}.}
#' }
#' @examples
#' saf <- adsl[adsl$SAFFL == "Y", ]
#' tbl_ae(adae,
#'   by = "TRT01A", subject = "USUBJID", soc = "AEBODSYS",
#'   pt = "AEDECOD", population = saf
#' )
#' @name adam
#' @keywords datasets
"adsl"

#' @rdname adam
#' @format NULL
"adae"

#' @rdname adam
#' @format NULL
"adlb"

#' @rdname adam
#' @format NULL
"advs"

#' @rdname adam
#' @format NULL
"adqs"

#' @rdname adam
#' @format NULL
"adex"

#' @rdname adam
#' @format NULL
"adtte"
