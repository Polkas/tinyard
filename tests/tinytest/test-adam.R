saf <- adsl[adsl$SAFFL == "Y", ]
itt <- adsl[adsl$ITTFL == "Y", ]

for (inputs in list(list(advs, saf, "TRT01A"), list(adqs, itt, "TRT01P"))) {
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

qs8 <- adqs[adqs$AVISIT == "Week 8", ]
expect_true(setequal(qs8$USUBJID, itt$USUBJID))
expect_true(anyNA(qs8$AVAL))
expect_identical(is.na(qs8$AVAL), is.na(qs8$CHG))

expect_false(anyDuplicated(adex$USUBJID) > 0L)
expect_true(setequal(adex$USUBJID, saf$USUBJID))
expect_equal(as.numeric(adex$AVAL), as.numeric(adex$AENDT - adex$ASTDT) + 1)
