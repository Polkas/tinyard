# Reproduce the four tables in the README gallery using synthetic ADaM data.
# To reuse a table, run section 1 in R or source("data-raw/readme-figures.R"),
# then try as_tinytable(demographics). Sourcing does not write images.
#
# To regenerate the images, run these commands from the repository root:
#   R CMD INSTALL .
#   Rscript data-raw/readme-figures.R
# The script replaces the two README PNGs and the GIF in man/figures/.
# Image generation needs Chrome or Chromium and FFmpeg. Set CHROME to the
# browser executable if it is not detected, and put ffmpeg on PATH.

# 1. Build the tables -----------------------------------------------------

library(tinyard)

# Demographics for the intent-to-treat population, with an Overall column.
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
vs <- merge(advs[advs$SAFFL == "Y" & advs$PARAMCD %in% c("SYSBP", "DIABP"), ],
  saf[c("USUBJID", "SEX")], by = "USUBJID")
vs$SEX <- factor(vs$SEX, c("F", "M"), c("Female", "Male"))
vitals <- ard_summary(vs,
  by = c("TRT01A", "SEX"), strata = c("PARAM", "AVISIT"),
  variables = "AVAL", label = c(AVAL = "Mean (SD)")
) |>
  tbl_summary() |>
  add_title("Blood pressure by visit, treatment and sex") |>
  modify_header(label = "Parameter / visit") |>
  add_footnote(paste("Joint groups: arm x sex. Strata: parameter and visit.",
    "N = safety subjects per arm and sex."))

# Treatment-emergent adverse event incidence in the safety population.
adverse_events <- ard_ae(adae[adae$TRTEMFL == "Y", ],
  population = saf, by = "TRT01A", subject = "USUBJID",
  soc = "AEBODSYS", pt = "AEDECOD"
) |>
  tbl_ae() |>
  add_title("Treatment-emergent adverse events") |>
  modify_header(label = "System organ class / preferred term") |>
  add_footnote("n (%) of subjects in the safety population.")

# ALT shift from baseline to the highest post-baseline category.
lab_shifts <- ard_lab_shift(adlb[adlb$PARAMCD == "ALT" & adlb$AVISITN > 0, ],
  population = saf, by = "TRT01A", subject = "USUBJID", parameter = "PARAMCD",
  baseline = "BASE", post_baseline = "AVAL", breaks = c(-Inf, 34, Inf),
  categories = c("<= ULN", "> ULN"), post_rule = "max"
) |>
  tbl_lab_shift() |>
  add_title("ALT shifts from baseline") |>
  modify_header(label = "Baseline to highest post-baseline category") |>
  add_footnote("ULN = upper limit of normal (34 U/L in this example).")

# 2. Style a table for the gallery ---------------------------------------

style_gallery_table <- function(tab, ink, tint, highlight = NULL,
                                arm_headers = TRUE, sections = NULL,
                                plain = NULL) {
  if (arm_headers) {
    tab <- modify_header(tab,
      stat_1 = "Placebo\n(N = {N})", stat_2 = "Xanomeline Low\n(N = {N})",
      stat_3 = "Xanomeline High\n(N = {N})"
    )
  }
  rows <- tab$table_body
  display <- as_tinytable(tab) |>
    tinytable::style_tt(i = 0, background = ink, color = "#ffffff") |>
    tinytable::style_tt(
      i = if (is.null(sections)) which(rows$row_type == "label") else sections,
      background = tint
    )
  if (!is.null(plain)) {
    display <- tinytable::style_tt(display, i = plain, j = 1L, bold = FALSE)
  }
  if (!is.null(highlight)) {
    i <- match(highlight, rows$label)
    if (is.na(i)) stop("Missing gallery row: ", highlight)
    display <- tinytable::style_tt(display, i = i, background = "#fff1d2")
  }
  display
}

# 3. Render screenshots and assemble the GIF ------------------------------

run_command <- function(command, args) {
  log <- system2(command, args, stdout = TRUE, stderr = TRUE)
  if (!is.null(attr(log, "status"))) {
    stop(command, " failed:\n", paste(log, collapse = "\n"), call. = FALSE)
  }
}

render_gallery_frame <- function(display, number, domain, population, ink,
                                 tint, padding, scratch, chrome) {
  html <- tinytable::save_tt(display, "html")
  # Load the installed tinytable assets so screenshots do not need the CDN.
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
  ), ink, tint, padding, domain, number, 4L), html, fixed = TRUE)
  html <- sub("</body>", sprintf(paste0(
    "<footer><span>Synthetic ADaM data</span><span>%s</span></footer></body>"
  ), population), html, fixed = TRUE)
  path <- file.path(scratch, sprintf("frame-%d.html", number))
  png <- sub("\\.html$", ".png", path)
  writeLines(html, path)

  run_command(chrome, c("--headless", "--disable-background-networking",
    shQuote(paste0("--user-data-dir=", file.path(scratch, "chrome"))),
    "--window-size=840,540", "--force-device-scale-factor=2",
    shQuote(paste0("--screenshot=", png)),
    shQuote(paste0("file://", utils::URLencode(path)))
  ))
  png
}

write_readme_figures <- function() {
  figures <- "man/figures"
  if (!file.exists(file.path(figures, "tinyard-logo.svg"))) {
    stop("Run this script from the tinyard repository root.", call. = FALSE)
  }

  chrome <- Sys.getenv("CHROME")
  if (nzchar(chrome)) {
    chrome <- Sys.which(chrome)
  } else {
    candidates <- c(
      Sys.which(c("google-chrome", "chromium", "chromium-browser")),
      "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
      "/Applications/Chromium.app/Contents/MacOS/Chromium"
    )
    chrome <- candidates[file.access(candidates, mode = 1L) == 0L][1L]
  }
  if (is.na(chrome) || !nzchar(chrome)) {
    stop("Install Chrome or Chromium, or set CHROME to its executable.",
      call. = FALSE)
  }
  ffmpeg <- Sys.which("ffmpeg")
  if (!nzchar(ffmpeg)) {
    stop("Install FFmpeg and put ffmpeg on PATH.", call. = FALSE)
  }

  scratch <- tempfile("tinyard-gallery-")
  if (!dir.create(scratch)) {
    stop("Could not create the gallery's temporary directory.", call. = FALSE)
  }
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  assets <- system.file(c("tinytable.js", "tinytable.css"),
    package = "tinytable", mustWork = TRUE)
  if (!all(file.copy(assets, scratch))) {
    stop("Could not copy the tinytable assets.", call. = FALSE)
  }

  save_frame <- function(tab, number, domain, population, ink, tint, padding,
                         ...) {
    display <- style_gallery_table(tab, ink, tint, ...)
    render_gallery_frame(display, number, domain, population, ink, tint,
      padding, scratch, chrome)
  }
  demographics_png <- save_frame(demographics, 1L, "ADSL / DEMOGRAPHICS",
    "Intent-to-treat population", "#134e4a", "#e7f6f2", padding = 10L)
  vitals_png <- save_frame(vitals, 2L, "ADVS / GROUPS AND STRATA",
    "Safety population", "#7c2d12", "#fdf1e8", padding = 3L,
    arm_headers = FALSE,
    sections = which(vitals$table_body$variable == "PARAM"),
    plain = which(vitals$table_body$variable == "AVAL"))
  save_frame(adverse_events, 3L, "ADAE / ADVERSE EVENTS",
    "Safety population", "#243e67", "#ecf2fb", padding = 2L)
  save_frame(lab_shifts, 4L, "ADLB / LABORATORY SHIFTS",
    "Safety population", "#563b72", "#f3edf8", padding = 6L,
    highlight = "<= ULN -> > ULN")

  # Show each frame for four seconds and use a shared palette for the GIF.
  gif <- file.path(scratch, "readme-gallery.gif")
  run_command(ffmpeg, c("-nostdin", "-loglevel", "error", "-y",
    "-framerate", "1/4", "-i", shQuote(file.path(scratch, "frame-%d.png")),
    "-filter_complex",
    shQuote("[0:v]scale=840:-1:flags=lanczos,split[a][b];[a]palettegen[p];[b][p]paletteuse"),
    "-loop", "0", "-final_delay", "400", shQuote(gif)
  ))
  dest <- file.path(figures, c(
    "readme-demographics.png", "readme-groups-strata.png", "readme-gallery.gif"
  ))
  if (!all(file.copy(c(demographics_png, vitals_png, gif), dest,
    overwrite = TRUE))) {
    stop("Could not write the README figures to ", figures, ".", call. = FALSE)
  }
  message("Generated:\n  ", paste(dest, collapse = "\n  "))
}

if (sys.nframe() == 0L) {
  write_readme_figures()
}
