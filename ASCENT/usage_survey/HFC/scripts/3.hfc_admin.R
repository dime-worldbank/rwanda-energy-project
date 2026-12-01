# ==============================================================================
# 3.hfc_admin.R
# Clean cooking HFC: fieldwork progress by village, district and stove type
# (preload stratum), and the list of households not located (the form records
# no reason for not locating a household).
#
# Counts are households (a household counts once, whatever its number of
# submissions), except `submissions`. hh_attempted = hh_complete + hh_not_complete.
# Percentages are numbers 0-100, named <numerator>_of_<denominator>_pct.
#
# Sourced by 1.hfc_main.R after 2.hfc_construct.R.
# Outputs: village_data, district_data, stove_data, not_reached, not_consented
#
# Author: Tanay (using Claude) · Last modified: 2026-11-05 (Yeji: new form structure)
# ==============================================================================


# ---- 1. Helper functions -----------------------------------------------------

pct <- function(n, d) round(if_else(d > 0, 100 * n / d, NA_real_), 1)

hh_status <- function(df) {
  df |>
    summarise(n_sub = n(), is_located = any(located), is_consented = any(consented),
              is_complete = any(complete), .by = hh_id)
}

progress_by <- function(frame, status, by) {
  frame |>
    left_join(status, by = "hh_id") |>
    mutate(across(starts_with("is_"), \(x) coalesce(x, FALSE))) |>
    summarise(target = n(),
              submissions = sum(n_sub, na.rm = TRUE),
              hh_attempted = sum(!is.na(n_sub)),
              hh_located = sum(is_located),
              hh_consented = sum(is_consented),
              hh_complete = sum(is_complete),
              .by = all_of(by)) |>
    mutate(hh_not_complete = hh_attempted - hh_complete,
           attempted_of_target_pct = pct(hh_attempted, target),
           located_of_attempted_pct = pct(hh_located, hh_attempted),
           consented_of_located_pct = pct(hh_consented, hh_located),
           complete_of_attempted_pct = pct(hh_complete, hh_attempted),
           complete_of_target_pct = pct(hh_complete, target),
           .after = hh_complete)
}

by_day <- function(by) {
  hfc_constr |>
    count(across(all_of(by)), submissiondate) |>
    arrange(submissiondate) |>
    mutate(submissiondate = format(submissiondate)) |>
    pivot_wider(names_from = submissiondate, values_from = n, values_fill = 0)
}


# ---- 2. Data loading ---------------------------------------------------------

admin_names <- read_preload("scope_villages.csv") |>
  select(villageid_key, districtid_key, sectorid_key, cellid_key, district_key, sector_key, cell_key, village_key)

hh_frame <- read_preload("household_frame.csv") |>
  distinct(hh_id = householdid_key, villageid_key, stove_type) |>
  mutate(stove_group = unname(STOVE_TYPES[stove_type])) |>
  left_join(admin_names, by = "villageid_key")

status <- hh_status(hfc_constr)

not_in_frame <- setdiff(status$hh_id, hh_frame$hh_id)
if (length(not_in_frame) > 0) warning(length(not_in_frame), " submitted hh_id not in the preload (excluded from progress).")


# ---- 3. Checks: progress -----------------------------------------------------

village_completion_day <- hfc_constr |>
  filter(complete) |>
  count(village, submissiondate) |>
  arrange(submissiondate) |>
  mutate(submissiondate = paste0("completed_", format(submissiondate))) |>
  pivot_wider(names_from = submissiondate, values_from = n, values_fill = 0)

village_treatment <- hh_frame |>
  summarise(treatment_assignment = paste(sort(unique(stove_group)), collapse = "; "),
            .by = villageid_key)

village_data <- progress_by(hh_frame, status, c("districtid_key", "district_key", "sector_key", "cell_key",
                                                 "villageid_key", "village_key")) |>
  transmute(district_name = district_key,
            sector_name = sector_key,
            cell_name = cell_key,
            village_name = village_key,
            village_key = village_key,
            village_id = villageid_key,
            target,
            total_submissions = submissions,
            total_completed = hh_complete,
            completed_of_target_pct = complete_of_target_pct) |>
  left_join(village_treatment, by = c("village_id" = "villageid_key")) |>
  relocate(treatment_assignment, .before = target) |>
  left_join(village_completion_day |> rename(village_id = village), by = "village_id") |>
  select(-village_id) |>
  arrange(district_name, sector_name, cell_name, village_name)

district_data <- progress_by(hh_frame, status, c("districtid_key", "district_key")) |>
  left_join(by_day("district") |> rename(districtid_key = district), by = "districtid_key") |>
  arrange(district_key)

stove_submissions <- hfc_constr |>
  filter(!is.na(stove_group)) |>
  summarise(total_submissions = n(),
            total_completed = sum(complete, na.rm = TRUE),
            ascent_confirmed = sum(ascent_confirm %in% "1", na.rm = TRUE),
            .by = stove_group)

stove_data <- hh_frame |>
  filter(!is.na(stove_group)) |>
  summarise(target = n(), .by = stove_group) |>
  left_join(stove_submissions, by = "stove_group") |>
  mutate(across(c(total_submissions, total_completed, ascent_confirmed), \(x) coalesce(x, 0L))) |>
  transmute(treatment = stove_group, target, total_submissions, total_completed, ascent_confirmed) |>
  arrange(match(treatment, STOVE_TYPES))

district_completion_day <- hfc_constr |>
  filter(complete) |>
  count(district_key, submissiondate) |>
  arrange(submissiondate) |>
  mutate(submissiondate = paste0("completed_", format(submissiondate))) |>
  pivot_wider(names_from = submissiondate, values_from = n, values_fill = 0)

district_data <- district_data |>
  transmute(district_id = districtid_key, district_name = district_key, target,
            total_submissions = submissions,
            total_completed = hh_complete,
            completed_of_target_pct = complete_of_target_pct) |>
  left_join(district_completion_day |> rename(district_name = district_key), by = "district_name")

numeric_columns <- names(district_data)[map_lgl(district_data, is.numeric)]
district_total <- district_data |>
  summarise(across(all_of(numeric_columns), \(x) sum(x, na.rm = TRUE))) |>
  mutate(district_id = NA_character_, district_name = "Total",
         completed_of_target_pct = pct(total_completed, target))
district_data <- bind_rows(district_data, district_total)


# ---- 4. Checks: households not reached and not consented --------------------

not_reached <- hfc_constr |>
  filter(locate %in% "0") |>
  transmute(submission_date = lubridate::as_date(submissiondate),
            KEY, hh_id,
            village_key, cell_key, sector_key, district_key,
            enumerator_code = enumerator,
            enumerator_name = enumerator_key,
            not_reached = noreach,
            comment = noreach_other) |>
  arrange(submission_date, hh_id, KEY)

not_consented <- hfc_constr |>
  filter(located, !consented) |>
  transmute(submission_date = lubridate::as_date(submissiondate),
            KEY, hh_id,
            village_key, cell_key, sector_key, district_key,
            enumerator_code = enumerator,
            enumerator_name = enumerator_key,
            not_consented = consent,
            no_consent_reason) |>
  arrange(submission_date, hh_id, KEY)


# ---- 5. Export ---------------------------------------------------------------

hfc_outputs$village_data  <- village_data
hfc_outputs$district_data <- district_data
hfc_outputs$stove_data    <- stove_data
hfc_outputs$not_reached    <- not_reached
hfc_outputs$not_consented  <- not_consented

message(sprintf("      %d villages, %d of %d target households complete (%.1f%%); %d submissions not reached; %d submissions not consented",
                nrow(village_data), sum(village_data$total_completed), sum(village_data$target),
                100 * sum(village_data$total_completed) / sum(village_data$target),
                nrow(not_reached), nrow(not_consented)))
