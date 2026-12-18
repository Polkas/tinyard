# Synthetic ADaM-style example data (no real subjects). Run from the package
# root with `Rscript data-raw/adam.R` to regenerate data/*.rda.
set.seed(20261217)

label <- function(data, labels) {
  for (v in names(labels)) attr(data[[v]], "label") <- labels[[v]]
  data
}

arms <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
n <- 90L
usubjid <- sprintf("01-701-%04d", 1000L + seq_len(n))
trt <- rep(arms, length.out = n)
age <- pmin(pmax(round(stats::rnorm(n, 72, 8)), 51), 89)
weight <- round(stats::rnorm(n, 70, 13), 1)
height <- round(stats::rnorm(n, 165, 9), 1)
adsl <- data.frame(
  STUDYID = "TINYARD01",
  USUBJID = usubjid,
  SUBJID = substring(usubjid, 8L),
  SITEID = sample(c("701", "702", "703"), n, TRUE),
  TRT01P = trt,
  TRT01A = trt,
  TRTSDT = as.Date("2014-01-02") + sample(0:300, n, TRUE),
  AGE = age,
  AGEU = "YEARS",
  AGEGR1 = ifelse(age < 65, "<65", ifelse(age <= 80, "65-80", ">80")),
  SEX = sample(c("F", "M"), n, TRUE, c(0.55, 0.45)),
  RACE = sample(
    c(
      "WHITE", "BLACK OR AFRICAN AMERICAN",
      "AMERICAN INDIAN OR ALASKA NATIVE"
    ), n, TRUE,
    c(0.85, 0.12, 0.03)
  ),
  WEIGHTBL = weight,
  HEIGHTBL = height,
  BMIBL = round(weight / (height / 100)^2, 1),
  SAFFL = c(rep("Y", n - 2L), "N", "N"),
  ITTFL = "Y",
  stringsAsFactors = FALSE
)
adsl$TRT01P <- factor(adsl$TRT01P, arms)
adsl$TRT01A <- factor(adsl$TRT01A, arms)
adsl$AGEGR1 <- factor(adsl$AGEGR1, c("<65", "65-80", ">80"))
adsl$WEIGHTBL[3L] <- NA
adsl$BMIBL[3L] <- NA
adsl <- label(adsl, c(
  STUDYID = "Study Identifier", USUBJID = "Unique Subject Identifier",
  SUBJID = "Subject Identifier for the Study", SITEID = "Study Site Identifier",
  TRT01P = "Planned Treatment for Period 01",
  TRT01A = "Actual Treatment for Period 01",
  TRTSDT = "Date of First Exposure to Treatment", AGE = "Age",
  AGEU = "Age Units", AGEGR1 = "Pooled Age Group 1", SEX = "Sex",
  RACE = "Race", WEIGHTBL = "Weight (kg) at Baseline",
  HEIGHTBL = "Height (cm) at Baseline",
  BMIBL = "Body Mass Index (kg/m2) at Baseline",
  SAFFL = "Safety Population Flag", ITTFL = "Intent-To-Treat Population Flag"
))

terms <- data.frame(
  AEBODSYS = c(
    "GENERAL DISORDERS AND ADMINISTRATION SITE CONDITIONS",
    "GENERAL DISORDERS AND ADMINISTRATION SITE CONDITIONS",
    "SKIN AND SUBCUTANEOUS TISSUE DISORDERS",
    "SKIN AND SUBCUTANEOUS TISSUE DISORDERS",
    "SKIN AND SUBCUTANEOUS TISSUE DISORDERS",
    "NERVOUS SYSTEM DISORDERS", "NERVOUS SYSTEM DISORDERS",
    "GASTROINTESTINAL DISORDERS"
  ),
  AEDECOD = c(
    "APPLICATION SITE PRURITUS", "FATIGUE", "PRURITUS",
    "ERYTHEMA", "RASH", "DIZZINESS", "HEADACHE", "DIARRHOEA"
  ),
  stringsAsFactors = FALSE
)
risk <- c(
  Placebo = 0.8, "Xanomeline Low Dose" = 1.6,
  "Xanomeline High Dose" = 2
)
saf <- adsl[adsl$SAFFL == "Y", ]
events <- lapply(seq_len(nrow(saf)), function(i) {
  k <- stats::rpois(1L, risk[[as.character(saf$TRT01A[i])]])
  if (!k) {
    return(NULL)
  }
  data.frame(
    USUBJID = saf$USUBJID[i], TRT01A = saf$TRT01A[i],
    terms[sample(nrow(terms), k, TRUE), ], row.names = NULL
  )
})
adae <- do.call(rbind, events)
adae$TRT01A <- factor(as.character(adae$TRT01A), arms)
adae$AESEQ <- stats::ave(seq_len(nrow(adae)), adae$USUBJID, FUN = seq_along)
adae$AESEV <- factor(
  sample(
    c("MILD", "MODERATE", "SEVERE"), nrow(adae), TRUE,
    c(0.6, 0.3, 0.1)
  ),
  c("MILD", "MODERATE", "SEVERE")
)
adae$AETOXGR <- as.character(as.integer(adae$AESEV))
adae$AESER <- ifelse(adae$AESEV == "SEVERE", "Y", "N")
adae$TRTEMFL <- "Y"
adae$SAFFL <- "Y"
adae <- adae[c(
  "USUBJID", "TRT01A", "AESEQ", "AEBODSYS", "AEDECOD", "AESEV",
  "AETOXGR", "AESER", "TRTEMFL", "SAFFL"
)]
adae <- label(adae, c(
  USUBJID = "Unique Subject Identifier",
  TRT01A = "Actual Treatment for Period 01", AESEQ = "Sequence Number",
  AEBODSYS = "Body System or Organ Class",
  AEDECOD = "Dictionary-Derived Term", AESEV = "Severity/Intensity",
  AETOXGR = "Standard Toxicity Grade", AESER = "Serious Event",
  TRTEMFL = "Treatment Emergent Analysis Flag",
  SAFFL = "Safety Population Flag"
))

params <- data.frame(
  PARAMCD = c("ALT", "AST"),
  PARAM = c(
    "Alanine Aminotransferase (U/L)",
    "Aspartate Aminotransferase (U/L)"
  ),
  ANRLO = c(6, 10), ANRHI = c(34, 36), mean = c(20, 22),
  stringsAsFactors = FALSE
)
visits <- c("Baseline", "Week 2", "Week 4", "Week 8")
adlb <- merge(
  merge(saf[c("USUBJID", "TRT01A")], params),
  data.frame(AVISITN = 0:3, AVISIT = visits)
)
adlb <- adlb[order(adlb$USUBJID, adlb$PARAMCD, adlb$AVISITN), ]
shift <- ifelse(adlb$TRT01A == "Placebo", 0, 5) * (adlb$AVISITN > 0)
adlb$AVAL <- round(stats::rlnorm(nrow(adlb), log(adlb$mean + shift), 0.35), 1)
adlb$ABLFL <- ifelse(adlb$AVISITN == 0, "Y", "")
key <- paste(adlb$USUBJID, adlb$PARAMCD)
adlb$BASE <- adlb$AVAL[adlb$AVISITN == 0][match(
  key,
  key[adlb$AVISITN == 0]
)]
adlb$CHG <- ifelse(adlb$AVISITN > 0, adlb$AVAL - adlb$BASE, NA)
nrind <- function(x, lo, hi) {
  ifelse(x < lo, "LOW", ifelse(x > hi, "HIGH", "NORMAL"))
}
adlb$ANRIND <- nrind(adlb$AVAL, adlb$ANRLO, adlb$ANRHI)
adlb$BNRIND <- nrind(adlb$BASE, adlb$ANRLO, adlb$ANRHI)
missing <- adlb$AVISITN == 3 & seq_len(nrow(adlb)) %% 17L == 0L
adlb$AVAL[missing] <- NA
adlb$CHG[missing] <- NA
adlb$ANRIND[missing] <- ""
adlb$SAFFL <- "Y"
adlb <- adlb[c(
  "USUBJID", "TRT01A", "PARAMCD", "PARAM", "AVISIT", "AVISITN",
  "AVAL", "BASE", "CHG", "ANRLO", "ANRHI", "ANRIND", "BNRIND",
  "ABLFL", "SAFFL"
)]
rownames(adlb) <- NULL
adlb <- label(adlb, c(
  USUBJID = "Unique Subject Identifier",
  TRT01A = "Actual Treatment for Period 01", PARAMCD = "Parameter Code",
  PARAM = "Parameter", AVISIT = "Analysis Visit",
  AVISITN = "Analysis Visit (N)", AVAL = "Analysis Value",
  BASE = "Baseline Value", CHG = "Change from Baseline",
  ANRLO = "Analysis Normal Range Lower Limit",
  ANRHI = "Analysis Normal Range Upper Limit",
  ANRIND = "Analysis Reference Range Indicator",
  BNRIND = "Baseline Reference Range Indicator",
  ABLFL = "Baseline Record Flag", SAFFL = "Safety Population Flag"
))

week8_bds <- function(subjects, paramcd, param, base, week8) {
  i <- rep(seq_len(nrow(subjects)), each = 2L)
  baseline <- rep(c(TRUE, FALSE), nrow(subjects))
  aval <- as.vector(rbind(base, week8))
  label(data.frame(
    subjects[i, ], PARAMCD = paramcd, PARAM = param,
    AVISIT = ifelse(baseline, "Baseline", "Week 8"),
    AVISITN = ifelse(baseline, 0L, 3L),
    AVAL = aval, BASE = base[i],
    CHG = ifelse(baseline, NA_real_, aval - base[i]),
    ABLFL = ifelse(baseline, "Y", ""), row.names = NULL
  ), c(
    PARAMCD = "Parameter Code", PARAM = "Parameter",
    AVISIT = "Analysis Visit", AVISITN = "Analysis Visit (N)",
    AVAL = "Analysis Value", BASE = "Baseline Value",
    CHG = "Change from Baseline", ABLFL = "Baseline Record Flag"
  ))
}

vs_subjects <- saf[c("STUDYID", "USUBJID", "TRT01A", "SAFFL")]
n_saf <- nrow(saf)
sysbp <- round(stats::rnorm(n_saf, 127, 9))
diabp <- sysbp - round(stats::rnorm(n_saf, 50, 5))
advs <- rbind(
  week8_bds(vs_subjects, "SYSBP", "Systolic Blood Pressure (mmHg)",
    sysbp, sysbp + round(stats::rnorm(n_saf, -2, 6))),
  week8_bds(vs_subjects, "DIABP", "Diastolic Blood Pressure (mmHg)",
    diabp, diabp + round(stats::rnorm(n_saf, -1, 4)))
)

itt_subjects <- adsl[adsl$ITTFL == "Y", c("STUDYID", "USUBJID", "TRT01P", "ITTFL")]
n_itt <- nrow(itt_subjects)
score <- pmin(70, pmax(0, round(stats::rnorm(n_itt, 25, 6))))
expected_change <- c(1, 0, -2)[as.integer(itt_subjects$TRT01P)]
week8_score <- pmin(70, pmax(0, score + round(stats::rnorm(n_itt, expected_change, 4))))
week8_score[c(11L, 37L, 78L)] <- NA
adqs <- week8_bds(itt_subjects, "ADASCOG", "ADAS-Cog 11 Total Score",
  score, week8_score)

duration <- 56L - sample(0:16, n_saf, replace = TRUE)
adex <- label(data.frame(
  vs_subjects, PARAMCD = "TRTDUR", PARAM = "Treatment Duration (Days)",
  ASTDT = saf$TRTSDT, AENDT = saf$TRTSDT + duration - 1L,
  AVAL = duration, row.names = NULL
), c(
  PARAMCD = "Parameter Code", PARAM = "Parameter",
  ASTDT = "Analysis Start Date", AENDT = "Analysis End Date",
  AVAL = "Analysis Value"
))

# ---------------------------------------------------------------------------
# Additions. Everything above reproduces the original draws exactly; all new
# randomness comes after this second seed so earlier values never change.
# ---------------------------------------------------------------------------
set.seed(20261218)

# Study day without day 0: day 1 is TRTSDT.
study_date <- function(start, ady) start + ifelse(ady > 0L, ady - 1L, ady)

# ADSL: populations, end of treatment, and disposition ---------------------
dropouts <- adsl$USUBJID[c(11L, 37L, 78L)]
no_post <- adsl$USUBJID[adsl$SAFFL == "N"] # randomized, never dosed
adsl$RANDFL <- "Y"
adsl$EFFFL <- ifelse(adsl$ITTFL == "Y" & !adsl$USUBJID %in% no_post, "Y", "N")
adsl$TRTEDT <- adex$AENDT[match(adsl$USUBJID, adex$USUBJID)]
adsl$EOSSTT <- ifelse(
  adsl$USUBJID %in% c(dropouts, no_post), "DISCONTINUED", "COMPLETED"
)
adsl$DCSREAS <- ""
adsl$DCSREAS[match(dropouts, adsl$USUBJID)] <- c(
  "WITHDRAWAL BY SUBJECT", "LACK OF EFFICACY", "ADVERSE EVENT"
)
adsl$DCSREAS[adsl$USUBJID %in% no_post] <- "WITHDRAWAL BY SUBJECT"
adsl <- label(adsl, c(
  RANDFL = "Randomized Population Flag", EFFFL = "Efficacy Population Flag",
  TRTEDT = "Date of Last Exposure to Treatment",
  EOSSTT = "End of Study Status",
  DCSREAS = "Reason for Discontinuation from Study"
))

# ADAE: onset dates inside each subject's treatment period ------------------
ae_start <- adsl$TRTSDT[match(adae$USUBJID, adsl$USUBJID)]
ae_days <- as.integer(adsl$TRTEDT[match(adae$USUBJID, adsl$USUBJID)] -
  ae_start) + 1L
adae$ASTDY <- vapply(ae_days, function(d) sample.int(d, 1L), integer(1L))
adae$ASTDT <- study_date(ae_start, adae$ASTDY)
adae <- adae[c(setdiff(names(adae), c("ASTDT", "ASTDY")), "ASTDT", "ASTDY")]
adae <- label(adae, c(
  ASTDT = "Analysis Start Date", ASTDY = "Analysis Start Relative Day"
))

# ADQS: ADAS-Cog 11 at baseline, week 4, week 8 plus CIBIC+ -----------------
itt <- adsl[adsl$ITTFL == "Y", ]
completers <- !itt$USUBJID %in% c(dropouts, no_post)
week4_score <- pmin(70, pmax(0, ifelse(
  is.na(week8_score),
  score + round(stats::rnorm(n_itt, expected_change / 2, 3)),
  round((score + week8_score) / 2 + stats::rnorm(n_itt, 0, 2))
)))
week4_day <- 29L + sample(-3:3, n_itt, TRUE)
week8_day <- 57L + sample(-3:3, n_itt, TRUE)
qs_record <- function(i, visit, visitn, ady, aval) {
  data.frame(
    USUBJID = itt$USUBJID[i], AVISIT = visit, AVISITN = visitn,
    ADY = as.integer(ady), AVAL = aval, DTYPE = "",
    stringsAsFactors = FALSE
  )
}
observed <- seq_len(n_itt)
post <- observed[!itt$USUBJID %in% no_post]
week8 <- observed[completers]
# Unscheduled assessments mapped to the week 8 window, farther from target.
extra <- sort(sample(week8, 4L))
extra_day <- 57L + sample(c(-10:-6, 6:10), length(extra), TRUE)
extra_score <- pmin(70, pmax(0, week8_score[extra] +
  sample(c(-2, -1, 1, 2), length(extra), TRUE)))
locf <- match(dropouts, itt$USUBJID)
locf <- qs_record(locf, "Week 8", 3L, week4_day[locf], week4_score[locf])
locf$DTYPE <- "LOCF"
cog <- rbind(
  qs_record(observed, "Baseline", 0L, 1L, score),
  qs_record(post, "Week 4", 2L, week4_day[post], week4_score[post]),
  qs_record(week8, "Week 8", 3L, week8_day[week8], week8_score[week8]),
  locf,
  qs_record(extra, "Week 8", 3L, extra_day, extra_score)
)
unscheduled <- seq_len(nrow(cog)) > nrow(cog) - length(extra)
cog$PARAMCD <- "ADASCOG"
cog$PARAM <- "ADAS-Cog 11 Total Score"
cog$PARAMN <- 1L
cog$AVALC <- ""
cog$BASE <- score[match(cog$USUBJID, itt$USUBJID)]
cog$CHG <- ifelse(cog$AVISITN > 0L, cog$AVAL - cog$BASE, NA_real_)
cog$ABLFL <- ifelse(cog$AVISITN == 0L, "Y", "")
cog$CRIT1 <- ifelse(cog$AVISITN > 0L, "ADAS-Cog improvement >= 4 points", "")
cog$CRIT1FL <- ifelse(cog$AVISITN > 0L, ifelse(cog$CHG <= -4, "Y", "N"), "")

cibic_text <- c(
  "MARKED IMPROVEMENT", "MODERATE IMPROVEMENT", "MINIMAL IMPROVEMENT",
  "NO CHANGE", "MINIMAL WORSENING", "MODERATE WORSENING", "MARKED WORSENING"
)
# CIBIC+ is rated at the scheduled visits only, never imputed.
cibic <- cog[cog$DTYPE == "" & cog$AVISITN > 0L & !unscheduled, ]
cibic_arm <- as.integer(itt$TRT01P[match(cibic$USUBJID, itt$USUBJID)])
cibic$AVAL <- pmin(7, pmax(1, round(
  4 + c(0.3, 0, -0.4)[cibic_arm] + 0.15 * cibic$CHG +
    stats::rnorm(nrow(cibic), 0, 0.8)
)))
cibic$AVALC <- cibic_text[cibic$AVAL]
cibic$PARAMCD <- "CIBIC"
cibic$PARAM <- "CIBIC+ Global Change (1-7)"
cibic$PARAMN <- 2L
cibic$BASE <- NA_real_
cibic$CHG <- NA_real_
cibic$CRIT1 <- ""
cibic$CRIT1FL <- ""

adqs <- rbind(cog, cibic)
adqs <- adqs[order(
  adqs$USUBJID, adqs$PARAMN, adqs$AVISITN, adqs$DTYPE, adqs$ADY
), ]
qs_subject <- match(adqs$USUBJID, adsl$USUBJID)
adqs$ADT <- study_date(adsl$TRTSDT[qs_subject], adqs$ADY)
# ANL01FL: one observed record per subject, parameter, and visit (closest to
# the target day). ANL02FL: the ADAS-Cog LOCF analysis record per visit.
target <- c(1L, NA, 29L, 57L)[adqs$AVISITN + 1L]
qs_key <- paste(adqs$USUBJID, adqs$PARAMCD, adqs$AVISITN, adqs$DTYPE)
closest <- stats::ave(abs(adqs$ADY - target), qs_key, FUN = function(d) {
  seq_along(d) == which.min(d)
})
adqs$ANL01FL <- ifelse(adqs$DTYPE == "" & closest == 1, "Y", "")
adqs$ANL02FL <- ifelse(
  adqs$PARAMCD == "ADASCOG" & closest == 1, "Y", ""
)
adqs <- data.frame(
  STUDYID = "TINYARD01", USUBJID = adqs$USUBJID,
  TRT01P = adsl$TRT01P[qs_subject], ITTFL = adsl$ITTFL[qs_subject],
  EFFFL = adsl$EFFFL[qs_subject],
  adqs[c(
    "PARAMCD", "PARAM", "PARAMN", "AVISIT", "AVISITN", "ADT", "ADY",
    "AVAL", "AVALC", "BASE", "CHG", "ABLFL", "DTYPE", "ANL01FL", "ANL02FL",
    "CRIT1", "CRIT1FL"
  )],
  row.names = NULL, stringsAsFactors = FALSE
)
adqs <- label(adqs, c(
  STUDYID = "Study Identifier", USUBJID = "Unique Subject Identifier",
  TRT01P = "Planned Treatment for Period 01",
  ITTFL = "Intent-To-Treat Population Flag",
  EFFFL = "Efficacy Population Flag", PARAMCD = "Parameter Code",
  PARAM = "Parameter", PARAMN = "Parameter (N)", AVISIT = "Analysis Visit",
  AVISITN = "Analysis Visit (N)", ADT = "Analysis Date",
  ADY = "Analysis Relative Day", AVAL = "Analysis Value",
  AVALC = "Analysis Value (C)", BASE = "Baseline Value",
  CHG = "Change from Baseline", ABLFL = "Baseline Record Flag",
  DTYPE = "Derivation Type", ANL01FL = "Analysis Flag 01 (Observed)",
  ANL02FL = "Analysis Flag 02 (LOCF)", CRIT1 = "Analysis Criterion 1",
  CRIT1FL = "Criterion 1 Evaluation Result Flag"
))

# ADTTE: time to first dermatologic adverse event --------------------------
saf <- adsl[adsl$SAFFL == "Y", ]
skin <- adae[adae$AEBODSYS == "SKIN AND SUBCUTANEOUS TISSUE DISORDERS", ]
skin <- skin[order(skin$USUBJID, skin$ASTDT, skin$AESEQ), ]
first_skin <- skin$ASTDT[match(saf$USUBJID, skin$USUBJID)]
event <- !is.na(first_skin)
adtte <- data.frame(
  STUDYID = saf$STUDYID, USUBJID = saf$USUBJID, TRT01A = saf$TRT01A,
  SAFFL = saf$SAFFL, SITEID = saf$SITEID, AGEGR1 = saf$AGEGR1,
  SEX = saf$SEX, PARAMCD = "TTDE",
  PARAM = "Time to First Dermatologic Event (Days)",
  STARTDT = saf$TRTSDT,
  ADT = saf$TRTEDT, row.names = NULL, stringsAsFactors = FALSE
)
adtte$ADT[event] <- first_skin[event]
adtte$AVAL <- as.numeric(adtte$ADT - adtte$STARTDT) + 1
adtte$AVALU <- "DAYS"
adtte$CNSR <- ifelse(event, 0L, 1L)
adtte$EVNTDESC <- ifelse(event, "DERMATOLOGIC EVENT", "")
adtte$CNSDTDSC <- ifelse(event, "", "END OF TREATMENT")
adtte <- label(adtte, c(
  STUDYID = "Study Identifier", USUBJID = "Unique Subject Identifier",
  TRT01A = "Actual Treatment for Period 01", SAFFL = "Safety Population Flag",
  SITEID = "Study Site Identifier", AGEGR1 = "Pooled Age Group 1",
  SEX = "Sex", PARAMCD = "Parameter Code", PARAM = "Parameter",
  STARTDT = "Time-to-Event Origin Date for Subject", ADT = "Analysis Date",
  AVAL = "Analysis Value", AVALU = "Analysis Value Unit",
  CNSR = "Censor", EVNTDESC = "Event or Censoring Description",
  CNSDTDSC = "Censor Date Description"
))

save(adsl, file = "data/adsl.rda", compress = "xz")
save(adae, file = "data/adae.rda", compress = "xz")
save(adlb, file = "data/adlb.rda", compress = "xz")
save(advs, file = "data/advs.rda", compress = "xz")
save(adqs, file = "data/adqs.rda", compress = "xz")
save(adex, file = "data/adex.rda", compress = "xz")
save(adtte, file = "data/adtte.rda", compress = "xz")
