library(tinyard)

chrome <- Sys.getenv("CHROME", unset = "google-chrome")
if (!nzchar(Sys.which(chrome)) || !nzchar(Sys.which("ffmpeg"))) {
  stop("Set CHROME to a Chrome or Chromium executable and put ffmpeg on PATH.")
}
figures <- "man/figures"
stopifnot(file.exists(file.path(figures, "tinyard-logo.svg")))
scratch <- tempdir()
assets <- system.file(c("tinytable.js", "tinytable.css"),
  package = "tinytable", mustWork = TRUE
)
stopifnot(all(file.copy(assets, scratch)))

run <- function(command, args) {
  log <- system2(command, args, stdout = TRUE, stderr = TRUE)
  if (!is.null(attr(log, "status"))) {
    stop(command, " failed:\n", paste(log, collapse = "\n"), call. = FALSE)
  }
}

demographics <- ard_summary(adsl[adsl$ITTFL == "Y", ],
  by = "TRT01A", variables = c("AGE", "SEX", "BMIBL"),
  label = c(AGE = "Age (years)", SEX = "Sex", BMIBL = "BMI"),
  overall = TRUE, p = TRUE
) |>
  tbl_summary() |>
  add_title("Demographics") |>
  modify_header(label = "Characteristic")

saf <- adsl[adsl$SAFFL == "Y", ]

# Joint treatment-by-sex groups, stratified by parameter and visit.
vs <- merge(advs[advs$SAFFL == "Y", ], saf[c("USUBJID", "SEX")], by = "USUBJID")
vs <- vs[vs$PARAMCD %in% c("SYSBP", "DIABP"), ]
vs_ard <- ard_continuous(vs[vs$AVISIT == "Week 8", ],
  by = c("TRT01A", "SEX"), variables = c("BASE", "AVAL", "CHG"),
  strata = c("PARAMCD", "AVISIT")
)
params <- c(SYSBP = "Systolic BP (mmHg)", DIABP = "Diastolic BP (mmHg)")
vs_rows <- do.call(rbind, lapply(names(params), function(param) data.frame(
  variable = c("AVAL", "BASE", "AVAL", "CHG"),
  label = c(params[[param]], "Baseline", "Week 8", "Change"),
  template = c("", rep("{mean} ({sd})", 3L)),
  row_type = c("label", "level", "level", "level"),
  strata1 = c(NA, rep("PARAMCD", 3L)),
  strata1_level = c(NA, rep(param, 3L)),
  strata2 = c(NA, rep("AVISIT", 3L)),
  strata2_level = c(NA, rep("Week 8", 3L)),
  digits = 1L
)))
vs_n <- table(saf$TRT01A, saf$SEX)
vitals <- tbl_from_ard(vs_ard, vs_rows, by = c("TRT01A", "SEX"),
  column_labels = sprintf("%s\n(N = %d)",
    rep(c("Female", "Male"), nrow(vs_n)), as.vector(t(vs_n))),
  stub_label = "Mean (SD)"
) |>
  add_title("Blood pressure at Week 8 by treatment and sex") |>
  add_footnote(paste("Joint groups: arm x sex. Strata: parameter and visit.",
    "N = safety subjects per arm and sex."))

safety <- ard_ae(adae[adae$TRTEMFL == "Y", ],
  population = saf, by = "TRT01A", subject = "USUBJID",
  soc = "AEBODSYS", pt = "AEDECOD"
) |>
  tbl_ae() |>
  add_title("Treatment-emergent adverse events") |>
  modify_header(label = "System organ class / preferred term") |>
  add_footnote("n (%) of subjects in the safety population.")

shifts <- ard_lab_shift(adlb[adlb$PARAMCD == "ALT" & adlb$AVISITN > 0, ],
  population = saf, by = "TRT01A", subject = "USUBJID", parameter = "PARAMCD",
  baseline = "BASE", post_baseline = "AVAL", breaks = c(-Inf, 34, Inf),
  categories = c("<= ULN", "> ULN"), post_rule = "max"
) |>
  tbl_lab_shift() |>
  add_title("ALT shifts from baseline") |>
  modify_header(label = "Baseline to highest post-baseline category") |>
  add_footnote("ULN = upper limit of normal (34 U/L in this example).")

frames <- 4L
render <- function(tab, number, domain, population, ink, tint, padding,
                   highlight = NULL, arm_headers = TRUE) {
  if (arm_headers) {
    tab <- modify_header(tab,
      stat_1 = "Placebo\n(N = {N})", stat_2 = "Xanomeline Low\n(N = {N})",
      stat_3 = "Xanomeline High\n(N = {N})"
    )
  }
  rows <- tab$table_body
  display <- as_tinytable(tab) |>
    tinytable::style_tt(i = 0, background = ink, color = "#ffffff") |>
    tinytable::style_tt(i = which(rows$row_type == "label"), background = tint)
  if (!is.null(highlight)) {
    i <- match(highlight, rows$label)
    if (is.na(i)) stop("Missing gallery row: ", highlight)
    display <- tinytable::style_tt(display, i = i, background = "#fff1d2")
  }

  html <- tinytable::save_tt(display, "html")
  html <- gsub('https://[^" ]*/(tinytable\\.(js|css))', "\\1", html)
  css <- '
    body { margin: 0; padding: 18px 26px; color: #17324d; background: var(--tint);
           min-height: 100vh; box-sizing: border-box; display: flex;
           flex-direction: column;
           font: 14px/1.26 system-ui, sans-serif; }
    header { display: flex; justify-content: space-between; align-items: center;
             margin: 0 2px 12px; color: var(--ink); }
    header b { font-size: 19px; letter-spacing: -.03em; }
    header span { font-size: 11px; font-weight: 700; letter-spacing: .10em; }
    .container { background: white; border: 1px solid #d5dfe8;
                 border-radius: 12px; padding: 13px 18px;
                 box-shadow: 0 5px 15px #17324d14; }
    table.tinytable { width: 100% !important; font-variant-numeric: tabular-nums;
      --tt-cell-padding: var(--pad) 8px; --tt-table-margin: 0;
      --tt-font-size-caption: 23px; --tt-caption-align: left;
      --tt-caption-padding: 0 0 11px; --tt-line-color: var(--ink);
      --tt-font-size-footnote: 12px; }
    .tinytable caption { color: var(--ink); font-weight: 750; }
    .tinytable tbody td + td, .tinytable thead th + th { white-space: nowrap; }
    footer { display: flex; justify-content: space-between; margin: auto 2px 0;
             padding-top: 12px; font-size: 12px; color: #41576d; }
  '
  html <- sub("</head>", paste0("<style>", css, "</style></head>"), html, fixed = TRUE)
  html <- sub("<body>", sprintf(paste0(
    '<body style="--ink:%s; --tint:%s; --pad:%dpx">',
    '<header><b>tinyard</b><span>%s &nbsp; / &nbsp; %02d OF %02d</span></header>'
  ), ink, tint, padding, domain, number, frames), html, fixed = TRUE)
  html <- sub("</body>", sprintf(paste0(
    "<footer><span>Synthetic ADaM data</span><span>%s</span></footer></body>"
  ), population), html, fixed = TRUE)
  path <- file.path(scratch, sprintf("frame-%d.html", number))
  png <- sub("\\.html$", ".png", path)
  writeLines(html, path)

  run(chrome, c("--headless", "--disable-background-networking",
    shQuote(paste0("--user-data-dir=", file.path(scratch, "chrome"))),
    "--window-size=840,540", "--force-device-scale-factor=2",
    shQuote(paste0("--screenshot=", png)),
    shQuote(paste0("file://", utils::URLencode(path)))
  ))
  png
}

demographics_png <- render(demographics, 1L, "ADSL / DEMOGRAPHICS",
  "Intent-to-treat population", "#134e4a", "#e7f6f2", padding = 10L)
vitals_png <- render(vitals, 2L, "ADVS / GROUPS AND STRATA",
  "Safety population", "#7c2d12", "#fdf1e8", padding = 3L,
  arm_headers = FALSE)
invisible(render(safety, 3L, "ADAE / ADVERSE EVENTS",
  "Safety population", "#243e67", "#ecf2fb", padding = 2L))
invisible(render(shifts, 4L, "ADLB / LABORATORY SHIFTS",
  "Safety population", "#563b72", "#f3edf8", padding = 6L,
  highlight = "<= ULN -> > ULN"
))

gif <- file.path(scratch, "readme-gallery.gif")
run("ffmpeg", c("-nostdin", "-loglevel", "error", "-y",
  "-framerate", "1/4", "-i", shQuote(file.path(scratch, "frame-%d.png")),
  "-filter_complex",
  shQuote("[0:v]scale=840:-1:flags=lanczos,split[a][b];[a]palettegen[p];[b][p]paletteuse"),
  "-loop", "0", "-final_delay", "400", shQuote(gif)
))
dest <- file.path(figures, c(
  "readme-demographics.png", "readme-groups-strata.png", "readme-gallery.gif"
))
stopifnot(all(file.copy(c(demographics_png, vitals_png, gif),
  dest, overwrite = TRUE
)))
message("Generated ", paste(dest, collapse = ", "))
