# ==============================================================================
# 10.hfc_dashboard.R
# Clean cooking HFC: Excel dashboard workbook. First sheet "Dashboard" (submission
# counts, progress by stove type, logic flags and usage parameter preview), then
# every output as its own formatted tab. Each dashboard table has a definition
# row under its column names.
#
# Sourced by 1.hfc_main.R after scripts 2-9 (uses hfc_outputs, hfc_constr,
# DASH_FILE, save_current() and the targets in the config).
# Output: DASH_FILE (output_dir/HFC_cleancooking_dashboard.xlsx; the previous
# version is moved to archive_dir)
#
# Author: Tanay (using Claude) · Last modified: 2026-11-04
# ==============================================================================


# ---- 1. Config / constants ---------------------------------------------------

TAB_FIRST  <- c("enumerator_check", "stove_data", "district_data", "village_data",
                "duplicates", "not_reached", "not_consented",
                "checks_summary", "inconsistency_data", "verify_data",
                "usage_params", "duration_data", "outlier_data",
                "desc_stats_data", "desc_cat_data", "stove_use")
DASH_SHEET <- "Dashboard"

st_title   <- openxlsx::createStyle(fontSize = 16, textDecoration = "bold", fontColour = "#1F4E79")
st_section <- openxlsx::createStyle(fontSize = 12, textDecoration = "bold", fontColour = "#1F4E79")
st_note    <- openxlsx::createStyle(fontColour = "#595959", textDecoration = "italic")
st_header  <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#DDEBF7", border = "bottom",
                                    wrapText = TRUE, valign = "top")
st_def     <- openxlsx::createStyle(fontColour = "#595959", textDecoration = "italic", fontSize = 9,
                                    fgFill = "#F2F2F2", wrapText = TRUE, valign = "top")

DEF_PROGRESS <- c(
  treatment = "Preload stove type",
  target = "Households in the preload (sample)",
  total_submissions = "Survey submissions",
  total_completed = "Households with locate = 1, consent = 1 and finish = 1",
  ascent_confirmed = "Completed submissions with ascent_confirm = 1"
)
# ---- 2. Helper functions -----------------------------------------------------

share_pct <- function(n, d) round(if_else(d > 0, 100 * n / d, NA_real_), 1)

write_block <- function(wb, title, df, row, notes = NULL, defs = NULL) {
  openxlsx::writeData(wb, DASH_SHEET, title, startRow = row, startCol = 1)
  openxlsx::addStyle(wb, DASH_SHEET, st_section, rows = row, cols = 1)
  for (nt in notes) {
    row <- row + 1
    openxlsx::writeData(wb, DASH_SHEET, nt, startRow = row, startCol = 1)
    openxlsx::addStyle(wb, DASH_SHEET, st_note, rows = row, cols = 1)
  }
  header_row <- row + 1
  openxlsx::writeData(wb, DASH_SHEET, df[0, ], startRow = header_row, startCol = 1, headerStyle = st_header)
  data_row <- header_row + 1
  if (!is.null(defs)) {
    def_line <- as.data.frame(t(unname(coalesce(defs[names(df)], ""))))
    openxlsx::writeData(wb, DASH_SHEET, def_line, startRow = data_row, startCol = 1, colNames = FALSE)
    openxlsx::addStyle(wb, DASH_SHEET, st_def, rows = data_row, cols = seq_len(ncol(df)), gridExpand = TRUE)
    openxlsx::setRowHeights(wb, DASH_SHEET, rows = data_row, heights = 48)
    data_row <- data_row + 1
  }
  openxlsx::writeData(wb, DASH_SHEET, df, startRow = data_row, startCol = 1, colNames = FALSE, keepNA = FALSE)
  list(next_row = data_row + nrow(df) + 2, data_row = data_row)
}

write_tab <- function(wb, name, df) {
  openxlsx::addWorksheet(wb, name)
  openxlsx::writeData(wb, name, df, headerStyle = st_header, keepNA = FALSE, withFilter = TRUE)
  openxlsx::freezePane(wb, name, firstRow = TRUE)
  openxlsx::setColWidths(wb, name, cols = seq_len(ncol(df)), widths = pmin(pmax(nchar(names(df)), 8) + 2, 40))
}


# ---- 3. Dashboard tables -----------------------------------------------------

run_info <- make_run_info()
hfc_outputs$run_info <- run_info
totals <- tibble(
  target = sum(hfc_outputs$stove_data$target, na.rm = TRUE),
  hh_attempted = n_distinct(hfc_constr$hh_id),
  hh_located = n_distinct(hfc_constr$hh_id[hfc_constr$located]),
  hh_consented = n_distinct(hfc_constr$hh_id[hfc_constr$consented]),
  hh_complete = n_distinct(hfc_constr$hh_id[hfc_constr$complete])
)
submission_days <- n_distinct(hfc_constr$submissiondate, na.rm = TRUE)
submission_totals <- c(
  nrow(hfc_constr),
  sum(hfc_constr$locate %in% "1"),
  sum(hfc_constr$consent %in% "1"),
  sum(hfc_constr$locate %in% "1" & hfc_constr$consent %in% "1" & hfc_constr$finish %in% "1")
)
latest_rows <- hfc_constr[hfc_constr$submissiondate == max(hfc_constr$submissiondate), ]
latest_totals <- c(
  nrow(latest_rows),
  sum(latest_rows$locate %in% "1"),
  sum(latest_rows$consent %in% "1"),
  sum(latest_rows$locate %in% "1" & latest_rows$consent %in% "1" & latest_rows$finish %in% "1")
)
key_rates <- tibble(
  indicator = c("Attempted", "Reached", "Consented", "Completed"),
  definition = c("All valid submissions in the fieldwork window",
                 "Household reached during submission (locate = 1)",
                 "Household reached and consented during submission (locate = 1, consent = 1)",
                 "Household reached, consented, and completed during submission (locate = 1, consent = 1, finish = 1)"),
  daily_average = round(submission_totals / submission_days, 1),
  total = submission_totals,
  latest_day = latest_totals
)

progress_stove    <- hfc_outputs$stove_data |>
  select(treatment, target, total_submissions, total_completed, ascent_confirmed)

noreach_choices <- read_excel(form_path, "choices", col_types = "text", .name_repair = "unique_quiet") |>
  filter(list_name == "noreach") |>
  transmute(code = value, reason = `label:English`)
noreach_codes <- hfc_constr$noreach[hfc_constr$locate %in% "0"]
noreach_block <- noreach_choices |>
  mutate(submissions = map_int(code, \(cd) sum(noreach_codes %in% cd))) |>
  select(-code) |>
  add_row(reason = "No reason recorded", submissions = sum(!noreach_codes %in% noreach_choices$code)) |>
  add_row(reason = "Total not reached (locate = 0)", submissions = length(noreach_codes)) |>
  mutate(pct_of_not_reached = share_pct(submissions, rep(length(noreach_codes), n())))

last_day <- max(hfc_constr$submissiondate)
logic_block <- CHECK_DEFS |>
  mutate(section = paste(if_else(kind == "inconsistent", "Hard check", "Soft check"), row_number()),
         check = paste0("5.hfc_logic: ", check),
         .by = kind) |>
  left_join(hfc_outputs$logic_data |>
              summarise(total = n(), latest_day = sum(submissiondate == last_day), .by = check),
            by = "check") |>
  mutate(across(c(total, latest_day), \(x) coalesce(x, 0L))) |>
  select(section, issue, total, latest_day)
DEF_LOGIC <- c(section = "Hard check: contradictory or implausible response; Soft check: review-worthy response",
               issue = "Logic flag (detail: inconsistency_data or verify_data)", total = "Submissions with this flag",
               latest_day = paste("On submissions of", last_day))

usage_block <- hfc_outputs$usage_params |>
  select(parameter, definition, stove_group, mean) |>
  pivot_wider(names_from = stove_group, values_from = mean) |>
  left_join(hfc_outputs$usage_params |> filter(stove_group == "All") |> select(parameter, n_all = n, ci_low, ci_high),
            by = "parameter")

# ---- 4. Build workbook -------------------------------------------------------

wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, DASH_SHEET, gridLines = FALSE)

openxlsx::writeData(wb, DASH_SHEET, "ASCENT clean cooking usage survey: high-frequency checks", startRow = 1, startCol = 1)
openxlsx::addStyle(wb, DASH_SHEET, st_title, rows = 1, cols = 1)
openxlsx::writeData(wb, DASH_SHEET, startRow = 2, startCol = 1, x = sprintf(
  "%s mode | updated %s | form version %.0f | %d submissions (%s to %s) | %d of %d households complete (%.1f%%)",
  run_info$mode, run_info$run_time, run_info$current_formdef, run_info$submissions,
  run_info$first_submission, run_info$last_submission,
  totals$hh_complete, totals$target, share_pct(totals$hh_complete, totals$target)))
openxlsx::addStyle(wb, DASH_SHEET, st_note, rows = 2, cols = 1)

b <- write_block(wb, "Key rates", key_rates, 4,
                 notes = c("Counts are submission rows; repeated submissions for the same household are included.",
                           paste("latest_day: submissions on", max(hfc_constr$submissiondate), "(the most recent submission date).")))
b <- write_block(wb, "Not reached: reasons", noreach_block, b$next_row,
                 notes = "Submissions with locate = 0. One reason per submission, so the reasons add up to the total.")
b <- write_block(wb, "Progress by stove type", progress_stove, b$next_row, defs = DEF_PROGRESS)
b <- write_block(wb, "Checks", logic_block, b$next_row, defs = DEF_LOGIC)
b <- write_block(wb, "Usage parameters (preliminary, unweighted)", usage_block, b$next_row,
                 notes = c("Consented households, first submission. Means by stove type; CI is for All.",
                           "Monitoring only: report values come from the analysis scripts."))
openxlsx::setColWidths(wb, DASH_SHEET, cols = 1, widths = 34)
openxlsx::setColWidths(wb, DASH_SHEET, cols = 2:5, widths = 28)

tab_order <- c(intersect(TAB_FIRST, names(hfc_outputs)),
               setdiff(names(hfc_outputs), c(TAB_FIRST, "run_info", "logic_data", "logic_summary")))
for (nm in tab_order) {
  sheet_name <- switch(nm,
                       inconsistency_data = "Hard check",
                       verify_data = "Soft check",
                       nm)
  tab_data <- hfc_outputs[[nm]]
  if (nm == "checks_summary") {
    tab_data <- tab_data |>
      mutate(kind = recode(kind, inconsistent = "Hard check", verify = "Soft check")) |>
      select(-check, -section, -pct_of_submissions)
  } else if (nm %in% c("inconsistency_data", "verify_data")) {
    tab_data <- tab_data |> select(-check, -kind)
  }
  write_tab(wb, sheet_name, tab_data)
}
write_tab(wb, "run_info", run_info)


# ---- 5. Export ---------------------------------------------------------------

saved_dash <- save_current(DASH_FILE, \(p) openxlsx::saveWorkbook(wb, p, overwrite = TRUE))

message(sprintf("      dashboard: %s (%d tabs)", basename(saved_dash), length(tab_order) + 2))
