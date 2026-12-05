######################################################
### ARCHIVED 
### Purpose: generate preload for the pilot exclusing progress
######################################################

lpg_pilot = lpg_pilot |> mutate(
  pull_stovetype_en = na_if(pull_stovetype_en, ""),
  pull_stovetype_en = coalesce(pull_stovetype_en, pull_stovetype))

lpg_pilot |>
  group_by(pull_stovetype_en) |>
  summarise(
    n_submitted   = n(),
    n_finish  = sum(finish == 1, na.rm = TRUE),
    n_ascent_confirm = sum(ascent_confirm == 1, na.rm = TRUE)
  )

readr::write_csv(lpg_hh, file.path(out_dir, "!NOT_PRELOAD_lpg_hh_already_surveyed.csv"))


# Check the distinct households  
lpg_hh <- lpg_raw |> group_by(hh_id) |> summarise(n= n(), .groups = "drop")
# Check the distinct villages 
lpg_vill <- lpg_raw |> group_by(village) |> summarise(n = n(), .groups = "drop")

out_dir <- "C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/ASCENT_clean_cooking/questionnaires/preload/pilot/11-24-preloads"

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

readr::write_csv(lpg_hh, file.path(out_dir, "!NOT_PRELOAD_lpg_hh_already_surveyed.csv"))

household_head <- read.csv("C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/ASCENT_clean_cooking/questionnaires/preload/pilot/household_head.csv")
stove_type <- read.csv("C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/ASCENT_clean_cooking/questionnaires/preload/pilot/stove_type.csv")
scope_villages <- read.csv("C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/ASCENT_clean_cooking/questionnaires/preload/pilot/scope_villages.csv")

n_distinct(lpg_hh$hh_id)

household_head_filtered <- household_head |>
  mutate(householdid_key = as.character(householdid_key)) |>
  anti_join(lpg_hh, by = join_by(householdid_key == hh_id))

stove_type_filtered <- stove_type |>
  mutate(householdid_key = as.character(householdid_key)) |>
  anti_join(lpg_hh, by = join_by(householdid_key == hh_id))

scope_villages_filtered <- scope_villages |>
  anti_join(lpg_vill, by = join_by(villageid_key == village))

readr::write_csv(household_head_filtered, file.path(out_dir, "household_head.csv"))
readr::write_csv(stove_type_filtered, file.path(out_dir, "stove_type.csv"))
readr::write_csv(scope_villages_filtered, file.path(out_dir, "scope_villages.csv"))

lpg_pilot <- lpg_raw |> filter(phase == "pilot")

# initial inspection 
table(lpg_pilot$locate, useNA = "always") #all-located!
table(lpg_pilot$locate, lpg_pilot$noreach, useNA = "always")
table(lpg_pilot$consent, useNA = "always")
table(lpg_pilot$finish, useNA = "always")
table(lpg_pilot$consent, lpg_pilot$finish, useNA = "always")
