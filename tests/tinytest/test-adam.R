saf <- adsl[adsl$SAFFL == "Y", ]
itt <- adsl[adsl$ITTFL == "Y", ]

cog <- adqs[adqs$PARAMCD == "ADASCOG", ]
cog_anl <- cog[cog$ANL01FL == "Y", ]
for (inputs in list(list(advs, saf, "TRT01A"), list(cog_anl, itt, "TRT01P"))) {
  records <- inputs[[1L]]
  subjects <- inputs[[2L]]
  arm <- inputs[[3L]]
  expect_false(anyDuplicated(records[c("USUBJID", "PARAMCD", "AVISITN")]) > 0L)
  expect_true(setequal(records$USUBJID, subjects$USUBJID))
  expect_equal(records[[arm]], subjects[[arm]][match(
    records$USUBJID, subjects$USUBJID
  )])
  key <- paste(records$USUBJID, records$PARAMCD)
  bl <- records$ABLFL == "Y"
  expect_equal(as.numeric(records$BASE), records$AVAL[bl][match(key, key[bl])])
  expect_equal(records$CHG[!bl], records$AVAL[!bl] - records$BASE[!bl])
}

plain <- function(x) {
  attr(x, "label") <- NULL
  x
}

# ADSL populations, end of treatment, and disposition.
expect_true(all(adsl$RANDFL == "Y"))
expect_true(all(adsl$EFFFL %in% c("Y", "N")))
post <- cog$USUBJID[cog$AVISITN > 0L & cog$DTYPE == ""]
has_base <- cog$USUBJID[cog$ABLFL == "Y" & !is.na(cog$AVAL)]
expect_identical(plain(adsl$EFFFL), ifelse(
  adsl$ITTFL == "Y" & adsl$USUBJID %in% has_base & adsl$USUBJID %in% post,
  "Y", "N"
))
expect_true(sum(adsl$EFFFL == "N") %in% 2:3)
expect_identical(
  plain(adsl$TRTEDT), plain(adex$AENDT)[match(adsl$USUBJID, adex$USUBJID)]
)
expect_true(all(is.na(adsl$TRTEDT) == (adsl$SAFFL == "N")))
expect_true(all(adsl$EOSSTT %in% c("COMPLETED", "DISCONTINUED")))
expect_identical(adsl$DCSREAS == "", adsl$EOSSTT == "COMPLETED")
expect_true(all(adsl$DCSREAS %in% c(
  "", "ADVERSE EVENT", "LACK OF EFFICACY", "WITHDRAWAL BY SUBJECT"
)))

# ADAE onset inside the treatment period, study day without day 0.
ae_subj <- match(adae$USUBJID, adsl$USUBJID)
expect_true(all(adae$ASTDT >= adsl$TRTSDT[ae_subj]))
expect_true(all(adae$ASTDT <= adsl$TRTEDT[ae_subj]))
expect_equal(plain(adae$ASTDY), as.integer(adae$ASTDT - adsl$TRTSDT[ae_subj]) + 1L)

# ADQS record selection.
for (v in names(adqs)) expect_true(!is.null(attr(adqs[[v]], "label")))
chr <- vapply(adqs, is.character, NA)
expect_false(any(vapply(adqs[chr], anyNA, NA)))
expect_true(all(adqs$DTYPE %in% c("", "LOCF")))
anl <- adqs[adqs$ANL01FL == "Y", ]
expect_true(all(anl$DTYPE == ""))
expect_false(anyDuplicated(anl[c("USUBJID", "PARAMCD", "AVISITN")]) > 0L)
observed_keys <- unique(with(
  adqs[adqs$DTYPE == "", ], paste(USUBJID, PARAMCD, AVISITN)
))
expect_true(setequal(observed_keys, with(anl, paste(USUBJID, PARAMCD, AVISITN))))
dup <- with(cog[cog$DTYPE == "", ], paste(USUBJID, AVISITN))
expect_true(sum(duplicated(dup)) %in% 3:4)
cog_obs <- cog[cog$DTYPE == "", ]
dups <- cog_obs[dup %in% dup[duplicated(dup)], ]
for (d in split(dups, dups$USUBJID)) {
  expect_identical(d$ANL01FL[which.min(abs(d$ADY - 57L))], "Y")
}
expect_equal(plain(adqs$ADT), plain(adsl$TRTSDT)[
  match(adqs$USUBJID, adsl$USUBJID)
] + plain(adqs$ADY) - 1L)
expect_identical(plain(adqs$EFFFL), plain(adsl$EFFFL)[match(adqs$USUBJID, adsl$USUBJID)])

# LOCF only where the observed visit is missing, carrying the last value.
locf <- cog[cog$DTYPE == "LOCF", ]
expect_true(nrow(locf) > 0L)
expect_false(any(paste(locf$USUBJID, locf$AVISITN) %in% dup))
for (i in seq_len(nrow(locf))) {
  prior <- cog[cog$USUBJID == locf$USUBJID[i] & cog$DTYPE == "" &
    cog$AVISITN < locf$AVISITN[i] & cog$ANL01FL == "Y", ]
  last <- prior[which.max(prior$AVISITN), ]
  expect_equal(locf$AVAL[i], last$AVAL)
  expect_equal(locf$ADT[i], last$ADT)
}
expect_identical(sort(unique(locf$USUBJID)), sort(adsl$USUBJID[
  adsl$EOSSTT == "DISCONTINUED" & adsl$EFFFL == "Y"
]))
anl2 <- adqs[adqs$ANL02FL == "Y", ]
expect_true(all(anl2$PARAMCD == "ADASCOG"))
expect_false(anyDuplicated(anl2[c("USUBJID", "AVISITN")]) > 0L)
expect_true(setequal(
  paste(anl2$USUBJID, anl2$AVISITN), paste(cog$USUBJID, cog$AVISITN)
))
expect_true(all(anl2$DTYPE == "" | !paste(anl2$USUBJID, anl2$AVISITN) %in% dup))
expect_false(anyNA(cog$AVAL))

# Responder criterion follows CHG; CIBIC is an ordinal post-baseline rating.
pb <- cog$AVISITN > 0L
expect_identical(plain(cog$CRIT1FL)[pb], ifelse(cog$CHG[pb] <= -4, "Y", "N"))
expect_true(all(cog$CRIT1FL[!pb] == "" & cog$CRIT1[!pb] == ""))
expect_true(all(cog$CRIT1[pb] == "ADAS-Cog improvement >= 4 points"))
cibic <- adqs[adqs$PARAMCD == "CIBIC", ]
expect_true(all(cibic$AVISITN > 0L & cibic$DTYPE == "" & cibic$ABLFL == ""))
expect_true(all(cibic$AVAL %in% 1:7 & cibic$AVALC != ""))
expect_true(all(is.na(cibic$BASE) & is.na(cibic$CHG) & cibic$CRIT1FL == ""))

# ADTTE agrees with ADAE onsets and ADSL treatment dates.
expect_false(anyDuplicated(adtte[c("USUBJID", "PARAMCD")]) > 0L)
expect_true(setequal(adtte$USUBJID, saf$USUBJID))
tte_subj <- match(adtte$USUBJID, adsl$USUBJID)
skin <- adae[adae$AEBODSYS == "SKIN AND SUBCUTANEOUS TISSUE DISORDERS", ]
first <- tapply(skin$ASTDT, skin$USUBJID, min)
onset <- as.Date(as.numeric(first[adtte$USUBJID]), origin = "1970-01-01")
expect_identical(plain(adtte$CNSR), ifelse(is.na(onset), 1L, 0L))
expected_adt <- plain(adsl$TRTEDT)[tte_subj]
expected_adt[!is.na(onset)] <- onset[!is.na(onset)]
expect_equal(plain(adtte$ADT), expected_adt)
expect_equal(plain(adtte$STARTDT), plain(adsl$TRTSDT)[tte_subj])
expect_equal(plain(adtte$AVAL), as.numeric(adtte$ADT - adtte$STARTDT) + 1)
expect_identical(adtte$EVNTDESC == "", adtte$CNSR == 1L)
expect_identical(adtte$CNSDTDSC == "", adtte$CNSR == 0L)

expect_false(anyDuplicated(adex$USUBJID) > 0L)
expect_true(setequal(adex$USUBJID, saf$USUBJID))
expect_equal(as.numeric(adex$AVAL), as.numeric(adex$AENDT - adex$ASTDT) + 1)
