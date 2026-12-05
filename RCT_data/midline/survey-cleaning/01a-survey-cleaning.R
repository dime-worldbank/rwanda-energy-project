################################################################## :)
###      EAQIP MIDLINE (2026) DATA CLEANING MASTER FILE     ######
###
###       Author: Yeji (ykim36@worldbank.org)
###       Date: Dec 04 2026 
################################################################## start!


# ---- 0. Setup ------------------------------------
rm(list = ls())

if (!require("pacman")) install.packages("pacman")

pacman::p_load(
  fixest,
  modelsummary,
  dplyr,
  tidyr,
  readr,
  janitor,
  sandwich,
  writexl,
  readxl,
  here
)

source(here("PATHS.R"))

# ---- 1. Read data ------------------------------------------
## Survey 
rb_raw <- read.csv(file.path(ONEDRIVE, "EAQIP_HFC_shared/datawork/HFC_midline/mop-up-data/REP_readyboard_test_WIDE_261123.csv"))
redeployment_list <- read_excel(file.path(ONEDRIVE, "EAQIP_HFC_shared/datawork/HFC_midline/output/checks/redeployment_list_final.xlsx"))

sample <- read_csv(file.path(ONEDRIVE, "EAQIP_HFC_shared/questionnaires/02-midline/02-CTO-preload/household_head.csv"))

# ---- 2. Date & HHID ------------------------------------------

# Parse date (Korean to English) and keep on & drop pilot data 
parse_ko_datetime <- function(x) {
  x  <- trimws(x)
  pm <- grepl("오후", x)
  am <- grepl("오전", x)
  dt <- as.POSIXct(gsub("\\s*(오전|오후)\\s*", " ", x),
                   format = "%Y. %m. %d %H:%M:%S", tz = "Africa/Kigali")
  h  <- as.integer(format(dt, "%H"))
  dt <- dt + ifelse(pm & h < 12, 12 * 3600, 0)
  dt <- dt - ifelse(am & h == 12, 12 * 3600, 0)
  dt
}

rb_raw <- rb_raw %>%
  mutate(
    SubmissionDate = as.Date(
      sub("^(\\d{4}\\.\\s*\\d{1,2}\\.\\s*\\d{1,2}).*", "\\1", SubmissionDate),
      format = "%Y. %m. %d"
    ),
    across(c(starttime, endtime), parse_ko_datetime)
  ) %>%
  filter(SubmissionDate >= as.Date("2026-10-31")) %>%
  mutate(
    hh_id = as.character(hh_id),
    phase = case_when(
      SubmissionDate <= as.Date("2026-11-13") ~ "main",     # 10-31 to 11-13
      SubmissionDate >= as.Date("2026-11-14") ~ "mop-up"    # 11-20 to 11-23
    )
  )

rb_main <- rb_raw |> filter(phase == "main") # 1973 sample, 1946 submissions
rb_mopup <- rb_raw |> filter(phase == "mop-up") # 204 sample, 200 submissions 

# initial inspection 1946 submissions
table(rb_main$locate, useNA = "always") # 1805 located, 141 not located
table(rb_main$locate, rb_main$nolocate, useNA = "always") # among 141 not located, 70 migrated, 33 passed away, 38 other
table(rb_main$consent, useNA = "always") # among 1805 located, 1786 consented, and 19 not-consented
table(rb_main$consent, rb_main$no_consent_reason, useNA = "always") #refuse to answer(-88) 1, respondent not present(1) 16, privacy concern(3) 1, respondent not interested(4) 1
table(rb_main$finish, useNA = "always") #among 1786 consented, 8 were not able to finish survey

# initial inspection 200 submissions
table(rb_mopup$locate, useNA = "always") # 149 located, 51 not located
table(rb_mopup$locate, rb_mopup$nolocate, useNA = "always") # among 51 not located, 39 migrated, 3 passed away, 9 other
table(rb_mopup$consent, useNA = "always") # among 149 located, 149 consented
table(rb_mopup$finish, useNA = "always") # among located, 149 finished

######################### MAIN ########################################
# ---- 3. Handles Duplicates ------------------------------------------
## Main 
# 1. See the duplicates first (46 dups)
rb_main_dupes = rb_main %>%
  group_by(hh_id) %>%
  filter(n() > 1) %>%
  arrange(hh_id, SubmissionDate) 

# Drop Duplicates
drop_dup_keys <- c(
  # 2026-10-31
  "uuid:b44581db-3a98-4b0b-b79b-d4a35c2c03d0",   # 411705060284
  "uuid:db51c69d-82b0-4557-8d63-3c0c515f2db6",   # 411705060341
  "uuid:bb00dd51-de83-47cc-8f53-3786e8852776",   # 411705060408 (overrides Marthe's note; preload name matches ...845)
  # 2026-11-02
  "uuid:4de1e4d3-f620-4cc6-8910-f93c77485e74",   # 360204060090 (missed by HFC)
  # 2026-11-03
  "uuid:62c7b83f-eb4b-41a5-a6ee-fe156c0cabbb",   # 360204070518
  "uuid:16da0d6d-0f66-4fd8-9bb1-9737183c79e9",   # 321303030263
  # 2026-11-05
  "uuid:b6a662c6-6961-401f-989a-8d91e2730477",   # 320304020262 (both nolocate, mop-up)
  # 2026-11-07
  "uuid:aefbe428-265b-4825-aa85-77e167d63363",   # 310407050235
  "uuid:597ca638-c962-4b9c-9e00-48988718c5b0",   # 320701030185
  "uuid:51afb2ff-4add-4c9e-82b9-6c0247421f44"    # 321101050339 (both nolocate, mop-up)
)

# Mutate hh_id (KEY = new hh_id)
new_ids <- c(
  "uuid:1467ded2-fbc2-4b27-90a1-98fc18f9b16e" = "321206010533",
  "uuid:83283964-694b-400d-8194-ac886facd55f" = "321206020163",
  "uuid:b82a8838-cde6-488e-a39d-0bea009069b8" = "360203040053",
  "uuid:0f48246d-9264-4e9e-933e-469f833e8c92" = "360301020151",
  "uuid:e95348dc-c0bf-4ecb-b19c-8cd662d05f43" = "360204080283",
  "uuid:629621ad-9c6f-4593-9727-a54069137e9d" = "360204070024",
  "uuid:da7c7ac2-ab8d-4240-9032-abf68f72e921" = "360204070530",
  "uuid:0405a778-9f99-4ec4-a58b-e9f59b7850a2" = "360204070743",
  "uuid:e508fd01-fabb-40f7-b0dc-3288d3484978" = "410602050479",
  "uuid:61ff7071-990a-4839-b82a-b164bfb664b2" = "321304020511",
  "uuid:610e957a-8efd-4bdf-ad5d-9281b81ff205" = "320304100081",
  "uuid:8cd08e0d-3b02-4cd9-82bf-f4ba65fa1f07" = "411404010623",
  "uuid:233802cc-e99a-4dde-9a75-5d34b6be0155" = "411404031020"
)

rb_main_distinct <- rb_main %>%
  filter(!KEY %in% c(drop_dup_keys)) %>%
  mutate(hh_id = if_else(KEY %in% names(new_ids), new_ids[KEY], hh_id))

# -----------4. Key filters ------------------------------
n_distinct(rb_main_distinct$hh_id) # Now the obs has 1946--> 1936 unique hhid 
table(locate = rb_main_distinct$locate, useNA = "always") # 1802 located, 134 not located
table(locate = rb_main_distinct$locate, nolocate = rb_main_distinct$nolocate, useNA = "always") # among 134 not located, 68 migrated, 31 passed away, 35 other
table(consent = rb_main_distinct$consent, useNA = "always") # among 1802 located, 1783 consented, 19 non-consented
table(rb_main_distinct$consent, rb_main_distinct$no_consent_reason, useNA = "always") #refuse to answer(-88) 1, respondent not present(1) 16, privacy concern(3) 1, respondent not interested(4) 1
table(finish = rb_main_distinct$finish, useNA = "always") # among 1783 consented, 8 unable to finish 

# -----------5. No Locate ------------------------------
# flag nolocate -77, 1 and a few 3 found from backcheck 
found_3_hhids <- c(
  "321101050339", #261114 backcheck
  "311003010177", #261113 backcheck 
  "311001030043"  #261113 backcheck 
)

rb_main_distinct_label <- rb_main_distinct |> 
  mutate(nolocate_label = case_when(
    nolocate == -77              ~ "nolocate_other",
    nolocate == 1                ~ "nolocate_migrate",
    hh_id %in% found_3_hhids     ~ "nolocate_deceased",
    TRUE                         ~ NA_character_
  ))

rb_main_distinct_label <- rb_main_distinct_label |>
  mutate(nolocate_mopup = as.integer(!is.na(nolocate_label)))

table(rb_main_distinct_label$nolocate_mopup, label = rb_main_distinct_label$nolocate_label, useNA = "always")
# 3 nolocate deceased, 68 nolocate_migrate, 35 nolocate_other 

# -----------6. Hard Check ------------------------------
# Caveat : even if there is more than one hard check issues for the household, there will be only one hard_check label per household 
# This is to prevent when generating hard check list that we don't have duplicate households that have multiple issues 

rb_main_distinct_label <- rb_main_distinct_label |>
  mutate(
    has_meter       = meter_confirm %in% 1,
    has_shs         = shs_confirm %in% 1,
    has_rb_wire     = readyboard_confirm %in% 1 | additional_wire_confirm %in% 1,
    rb_wire_working = readyboard_confirm_working %in% 1 | additional_wire_confirm_working %in% 1,
    uses_grid       = electricity_usage_confirm %in% 1,
    no_grid_use     = electricity_usage_confirm %in% 0,
    home_charge     = if_any(matches("^F2_1_\\d+$"), \(x) x %in% 1),
    
    # Hard checks (consent embedded: questions only asked if consented)
    # Order = priority if a household fails more than one
    hardcheck_label = case_when(
      uses_grid & !has_rb_wire                     ~ "hardcheck_usage_no_device",
      uses_grid & has_rb_wire & !rb_wire_working   ~ "hardcheck_usage_device_not_working",
      home_charge & no_grid_use & !has_shs         ~ "hardcheck_home_charge_no_usage",
      home_charge & !has_meter & !has_shs          ~ "hardcheck_home_charge_no_meter",
      rb_wire_working & no_grid_use                ~ "hardcheck_working_no_usage",
      TRUE                                         ~ NA_character_
    ),
    hardcheck = as.integer(!is.na(hardcheck_label))
  ) |>
  select(-c(has_meter, has_shs, has_rb_wire, rb_wire_working,
            uses_grid, no_grid_use, home_charge))

rb_main_distinct_label |> count(hardcheck_label, sort = TRUE) # total 117 distinct hh with hardcheck

# -----------7. Mop-up (theoretically) ------------------------------

rb_main_distinct_label <- rb_main_distinct_label |>
  unite(mopup_label, nolocate_label, hardcheck_label,
        sep = "; ", na.rm = TRUE, remove = FALSE) |> 
  mutate(mopup_label = na_if(mopup_label, ""),
         mopup       = as.integer(!is.na(mopup_label)))

rb_main_distinct_label |> count(mopup) #1713 without data issue, 223 with issue to follow-up
rb_main_distinct_label |> count(hardcheck) #among 223, 117 is with hard check and 106 with not located 
rb_main_distinct_label |> count(mopup_label) #223 breakdown 

# mopup_label    n
#1     hardcheck_home_charge_no_meter   25
#2     hardcheck_home_charge_no_usage   13
#3 hardcheck_usage_device_not_working   30
#4          hardcheck_usage_no_device   41
#5         hardcheck_working_no_usage    8
#6                  nolocate_deceased    3
#7                   nolocate_migrate   68
#8                     nolocate_other   35
#9                               <NA> 1713

############################# Mopup ##########################################
# ---- 3. Handles Duplicates (Mopup)------------------------------------------
## mopup
rb_mopup_dupes = rb_mopup %>%
  group_by(hh_id) %>%
  filter(n() > 1) %>%
  arrange(hh_id, SubmissionDate) 

# Mop-up duplicates
drop_dup_keys_mopup <- c(
  "uuid:3c36a55b-c2c1-4942-a8ef-652ff3494429",   # 321104020160
  "uuid:63f2f20b-2567-4399-9462-d0891cdf0e30",   # 410101090107
  "uuid:02448186-b72d-45c5-9724-5b535bff0df8"    # 411404011556
)

rb_mopup_distinct <- rb_mopup |>
  filter(!KEY %in% drop_dup_keys_mopup) |>
  mutate(hh_id = as.character(hh_id))

# -----------4. Key filters (Mopup)------------------------------

n_distinct(rb_mopup_distinct$hh_id) # 200 --> 197 submissions
table(rb_mopup_distinct$locate, useNA = "always") # 148 located, 49 not located
table(rb_mopup_distinct$locate, rb_mopup_distinct$nolocate, useNA = "always") # among 49 not located, 37 migrated, 3 passed away, 9 other
table(rb_mopup_distinct$consent, useNA = "always") # among 148 located, 148 consented
table(rb_mopup_distinct$finish, useNA = "always") # among located, 148 finished

# -----------5. No Locate (Mop-up) ------------------------------
# flag nolocate -77, 1 and a few 3 found from backcheck 
# nolocate == 1 split by nolocate_tenant: 1 = tenant, 2 = owner, -88 = not sure
rb_mopup_distinct_label <- rb_mopup_distinct |> 
  mutate(nolocate_label_mopup = case_when(
    nolocate == -77                              ~ "nolocate_other",
    nolocate == 1 & nolocate_tenant == 1         ~ "nolocate_migrate_tenant",
    nolocate == 1 & nolocate_tenant == 2         ~ "nolocate_migrate_owner",
    nolocate == 1 & nolocate_tenant == -88       ~ "nolocate_migrate_notsure",
    nolocate == 1                                ~ "nolocate_migrate_tenant_missing",
    hh_id %in% found_3_hhids                     ~ "nolocate_deceased",
    TRUE                                         ~ NA_character_
  ))

rb_mopup_distinct_label <- rb_mopup_distinct_label |>
  mutate(mopup_nolocate = as.integer(!is.na(nolocate_label_mopup)))

table(rb_mopup_distinct_label$mopup_nolocate, label = rb_mopup_distinct_label$nolocate_label_mopup, useNA = "always")

# Inspect tenant variable (asked if nolocate == 1)
table(nolocate = rb_mopup_distinct_label$nolocate,
      tenant   = rb_mopup_distinct_label$nolocate_tenant, useNA = "always")

#       label
#       nolocate_migrate_notsure nolocate_migrate_owner nolocate_migrate_tenant nolocate_other <NA>
# 0                           0                      0                       0              0  151
# 1                           2                     27                       8              9    0
# <NA>                        0                      0                       0              0    0

# -----------6. Hard Check (Mop-up) ------------------------------
# Caveat : even if there is more than one hard check issues for the household, there will be only one hard_check label per household 
# This is to prevent when generating hard check list that we don't have duplicate households that have multiple issues 

rb_mopup_distinct_label <- rb_mopup_distinct_label |>
  mutate(
    has_meter       = meter_confirm %in% 1,
    has_shs         = shs_confirm %in% 1,
    has_rb_wire     = readyboard_confirm %in% 1 | additional_wire_confirm %in% 1,
    rb_wire_working = readyboard_confirm_working %in% 1 |
      additional_wire_confirm_working %in% 1,
    uses_grid       = electricity_usage_confirm %in% 1,
    no_grid_use     = electricity_usage_confirm %in% 0,
    home_charge     = if_any(matches("^F2_1_\\d+$"), \(x) x %in% 1),
    
    # Hard checks (consent embedded: questions only asked if consented)
    # Order = priority if a household fails more than one
    hardcheck_label_mopup = case_when(
      uses_grid & !has_rb_wire                     ~ "hardcheck_usage_no_device",
      uses_grid & has_rb_wire & !rb_wire_working   ~ "hardcheck_usage_device_not_working",
      home_charge & no_grid_use & !has_shs         ~ "hardcheck_home_charge_no_usage",
      home_charge & !has_meter & !has_shs          ~ "hardcheck_home_charge_no_meter",
      rb_wire_working & no_grid_use                ~ "hardcheck_working_no_usage",
      TRUE                                         ~ NA_character_
    ),
    mopup_hardcheck = as.integer(!is.na(hardcheck_label_mopup))
  ) |>
  select(-c(has_meter, has_shs, has_rb_wire, rb_wire_working,
            uses_grid, no_grid_use, home_charge))

rb_mopup_distinct_label |> count(hardcheck_label_mopup, sort = TRUE)

#                hardcheck_label_mopup   n
# 1                               <NA>  184
# 2 hardcheck_usage_device_not_working  12
# 3          hardcheck_usage_no_device  1
#                                Total  197

# -----------7. Actual Mop-up (redeployment_list vs. Result) ------------------------------
# Base = redeployment list (households redeployment_list for resurvey)

redeployment_list <- redeployment_list |>
  rename(hh_id = householdid_key)

main_info <- rb_main_distinct_label |>
  select(hh_id, 
         main_KEY = KEY, 
         main_flag = mopup_label,
         nolocate_label_main = nolocate_label,
         hardcheck_label_main = hardcheck_label)

# Sanity check for the main_flag and each separate tags matches 
table(flag = main_info$main_flag, nl = main_info$nolocate_label_main, useNA = "always")
table(flag = main_info$main_flag, hc = main_info$hardcheck_label_main, useNA = "always")

mopup_info <- rb_mopup_distinct_label |>
  select(hh_id, 
         mopup_KEY = KEY, 
         mopup_date = SubmissionDate,
         mopup_locate = locate, 
         mopup_nolocate_code = nolocate,
         mopup_consent = consent, 
         mopup_finish = finish,
         nolocate_label_mopup, 
         hardcheck_label_mopup)

sum(!is.na(mopup_info$nolocate_label_mopup)) #46 not located 
sum(!is.na(mopup_info$hardcheck_label_mopup)) #13 remaining hardchecks 

rb_mopup_coverage <- redeployment_list |>
  left_join(main_info, by = "hh_id") |>
  left_join(mopup_info,  by = "hh_id") |>
  mutate(
    main_flag = case_when(
      is.na(main_KEY)  ~ "not_in_main", #should be zero, redeployment households should all be from main survey
      is.na(main_flag) ~ "not_flagged_in_main", #should be zero, if not it's an extraneous survey, keep the main survey entry 
      TRUE             ~ main_flag  
    ),
    surveyed_in_mopup = !is.na(mopup_KEY),
    mopup_result = case_when(
      is.na(mopup_KEY)                  ~ "not_surveyed", #was in redeployment list but not surveyed
      !is.na(nolocate_label_mopup)      ~ paste0(nolocate_label_mopup), # not located in follow up survey, with tenant status
      !mopup_locate %in% 1              ~ paste0("not_located ( ", mopup_nolocate_code, ")"), 
      !mopup_consent %in% 1             ~ "no_consent",
      !mopup_finish %in% 1              ~ "not_finished",
      !is.na(hardcheck_label_mopup)     ~ paste0(hardcheck_label_mopup),
      TRUE                              ~ "resolved"
    ),
    resolved = mopup_result == "resolved"
  )

# Overall result
rb_mopup_coverage |> count(mopup_result, sort = TRUE)

# # A tibble: 9 × 2
# mopup_result                           n
# <chr>                              <int>
# 1 resolved                             135
# 2 nolocate_migrate_owner                27
# 3 hardcheck_usage_device_not_working    12
# 4 nolocate_other                         9
# 5 nolocate_migrate_tenant                8
# 6 not_surveyed                           7
# 7 not_located ( 3)                       3
# 8 nolocate_migrate_notsure               2
# 9 hardcheck_usage_no_device              1
#                      TOTAL             204

####################### FINAL ####################################
# -----------Final combined sample ------------------------------

# Households where mop-up replaces main
## Rule: From rb_mopup_coverage,
## if the 'main_flag' column says not flagged in main (7 such cases), then keep the original KEY and drop the mopup entry
## if the 'surveyed_in_mopup' == FALSE, keep the original KEY and drop the mopup entry
## For the rest, keep the mopup key and drop the original KEY

replace_hh <- rb_mopup_coverage |>
  filter(surveyed_in_mopup == TRUE,
         main_flag != "not_flagged_in_main") |>
  pull(hh_id)

length(replace_hh) #190 entries from mopup 

main_keep  <- rb_main_distinct  |> filter(!hh_id %in% replace_hh) |> mutate(source = "main") #1746
mopup_keep <- rb_mopup_distinct |> filter( hh_id %in% replace_hh) |> mutate(source = "mop-up") #190 

# First join rows of rb_mopup_distinct_label and rb_main_distinct_label = rb_final_distinct
rb_final_distinct <- bind_rows(main_keep, mopup_keep)

# Checks
nrow(rb_final_distinct) #1936
n_distinct(rb_final_distinct$hh_id) # should equal nrow, 1936
rb_final_distinct |> count(source)  # 1746 from main, 190 from mop-up

#--------------Not consented (No recode) --------------------------
table(rb_final_distinct$no_consent_reason, useNA = "always")
#refuse to answer(-88) 1, respondent not present(1) 16, privacy concern(3) 1, respondent not interested(4) 1
#-88    1    3    4 <NA> 
#  1   16    1    1 1917 


#-------------Not finished (Recode) -------------------
#------------After initial merging of final data, Marthe (STT) was requested to inspect the 8 no finish cases
#------------December 4th recoding 

table(rb_final_distinct$finish, rb_final_distinct$conclusion_nofinish)

finish_keys <- c(
  "uuid:11236005-6487-4c4a-b38c-fe91c029c39c",
  "uuid:718bcbd7-87b1-4dbf-9559-04fbc262227e",
  "uuid:c1c4c68b-f0d5-45c3-b551-5c424cb5168e",
  "uuid:d1ee6b73-7e0c-4dd3-b8d2-34701758845b",
  "uuid:23c4d485-fca9-4a09-87db-8b0919b270ea",
  "uuid:5168e1d6-110a-472f-9084-ddf3b5125a3f",
  "uuid:cfec56e8-a87a-4a24-a1a3-c8e2b663baef"
)

nolocate_key <- "uuid:a527e469-b845-4ef3-b9e3-378b02d4f311"

keep_cols <- c(
  "KEY", "SubmissionDate", "starttime", "endtime", "deviceid", "subscriberid", "simid",
  "devicephonenum", "survey_duration", "enumerator",
  "district", "district_specify", "sector", "sector_specify",
  "cell", "cell_specify", "village", "village_specify",
  "hh_id", "stamp_all_1",
  "locate", "nolocate", "nolocate_other", "nolocate_tenant",
  "nolocate_migrate", "nolocate_new_tenant"
)

# Check all keys exist before recoding
sum(c(finish_keys, nolocate_key) %in% rb_final_distinct$KEY)   # should be 8

# Check all keep_cols exist (typos would silently wipe a column)
setdiff(keep_cols, names(rb_final_distinct))                   # should be character(0)

rb_final_distinct_label <- rb_final_distinct |>
  mutate(
    finish              = replace(finish,              KEY %in% finish_keys, 1),
    locate              = replace(locate,              KEY == nolocate_key,  0),
    nolocate            = replace(nolocate,            KEY == nolocate_key,  1),
    nolocate_tenant     = replace(nolocate_tenant,     KEY == nolocate_key, -88),
    nolocate_migrate    = replace(nolocate_migrate,    KEY == nolocate_key,  2),
    nolocate_new_tenant = replace(nolocate_new_tenant, KEY == nolocate_key,  1)
  ) |>
  mutate(.is_nl = KEY == nolocate_key) |>
  mutate(across(-c(all_of(keep_cols), .is_nl), ~ replace(.x, .is_nl, NA))) |>
  select(-.is_nl)

# Verify
sum(rb_final_distinct_label$finish == 0, na.rm = TRUE)               # should be 0
table(rb_final_distinct_label$finish, useNA = "always")              # 1815 finish

# nolocate_key row: non-NA columns should only be keep_cols
rb_final_distinct_label |>
  filter(KEY == nolocate_key) |>
  select(where(~ !all(is.na(.x)))) |>
  names()

# -----------No Locate (Final) ------------------------------
# flag nolocate -77, 1 and a few 3 found from backcheck 
# nolocate == 1 split by nolocate_tenant: 1 = tenant, 2 = owner, -88 = not sure

rb_final_distinct_label <- rb_final_distinct_label |> 
  mutate(nolocate_label = case_when(
    nolocate %in% -77            ~ "nolocate_other",
    nolocate %in% 1 & nolocate_tenant %in% 1       ~ "nolocate_migrate_tenant",
    nolocate %in% 1 & nolocate_tenant %in% 2       ~ "nolocate_migrate_owner",
    nolocate %in% 1                                ~ "nolocate_migrate_status_unknown",
    nolocate %in% 2                                ~ "nolocate_old_age",
    nolocate %in% 3                                ~ "nolocate_deceased",
    TRUE                                           ~ NA_character_
  ),
  nolocate_flag = as.integer(!is.na(nolocate_label)))

table(rb_final_distinct_label$nolocate_flag, label = rb_final_distinct_label$nolocate_label, useNA = "always") #101+ 1(from the nofinish) 
sum(!is.na(rb_final_distinct_label$nolocate_label)) # should be 102

# -----------Hard Check (Recode) ------------------------------
# Caveat : even if there is more than one hard check issues for the household, there will be only one hard_check label per household 
# This is to prevent when generating hard check list that we don't have duplicate households that have multiple issues 
## See the full comment and raw data: 
## Path: C:\Users\wb636130\OneDrive - WBG\Rwanda Energy Project\EAQIP_HFC_shared\datawork\HFC_midline\output\checks\backcheck_2nd_round_for_marthe.xlsx
## https://worldbankgroup-my.sharepoint.com/:x:/r/personal/tbalantrapu_worldbank_org/Documents/Rwanda%20Energy%20Project/EAQIP_HFC_shared/datawork/HFC_midline/output/checks/backcheck_2nd_round_for_marthe.xlsx?d=w6e343335fe544a0299c06f0b25bc014d&csf=1&web=1&e=ljophb

# --- Keys
# One discovery was in eu_keys cases, the meter was broken (not working) but the electricity payment was reported.
# This could be due to the framing of the electricity question (Has the household started using grid electricity?)
# If the household has used electricity eight months ago and if the meter is broken and there was no electricity past 6 months,
# it should be considered not having electricity. 
# so for the households with notes saying they did not have electricity more than half a year, then the electrcity is considered not present.

eu_keys <- c(
  "uuid:ea4ead8d-666e-43c1-8c49-80f16232c933",
  "uuid:e5483d41-1954-41e8-9fb7-bef78ee5cf87",
  "uuid:1137e36c-d3a8-458e-81d5-e4f8d7de1658",
  "uuid:d56c7879-59f4-4965-8553-1215d954e829",
  "uuid:3c6c12c1-418c-49ed-a9ec-e5f48f411bdf",
  "uuid:ac1490ed-72ad-461e-adef-55117a8b7b06",
  "uuid:7a84a9e7-db6f-4fcd-8347-901a1b30e3fa",
  "uuid:26bdb73c-c2f5-4be5-afb6-0c0f3d958319",
  "uuid:69bd7f4d-5eb2-4bfc-a2e3-cb228ae0f9a6",
  "uuid:80ae04c8-a72d-449d-aa79-88c0366b6bb4",
  "uuid:0405a778-9f99-4ec4-a58b-e9f59b7850a2",
  "uuid:692af376-ce4c-45c2-99c9-574b9f7ea404"
)

# Drop cases are more specific. 
# For hardcheck_usage_no_device: regardless of whether the households were reached during backcheck, the data for readyboard and internal wiring is missing.
# we can recode readyboard_confirm == 1 and additional_wire_confirm == 1 BUT this may mean the rest of the payment, installation date details will remain NA 
# Instead of having partial entries, and the rest of section missing (not consistent with the survey coding that did not allow NA),
# decided to drop these entries

drop_keys <- c(
  "uuid:3e0367c4-ca22-43db-a999-6763894474c0", # hhid = 360204070192, hardcheck_usage_no_device (backcheck: not reached)
  "uuid:aa770d9c-3cc5-4957-b0cd-9b221f32993c", # hhid = 360603020190, hardcheck_home_charge_no_meter(backcheck: not reached)
  "uuid:e508fd01-fabb-40f7-b0dc-3288d3484978", # hhid = 410602050479, hardcheck_usage_no_device (backcheck: has working meter, working internal wiring, but data entry is readyboard_confirm = 0 and additional_internal_wiring_confirm = 0)
  "uuid:8cd08e0d-3b02-4cd9-82bf-f4ba65fa1f07"  # hhid = 411404010623, hardcheck_usage_no_device (backcheck: has working meter, working internal wiring, but the data entry is readyboard, additional internal wiring = 0 )
)

rb_working1_key   <- "uuid:85848a05-eb42-4cdc-b0e8-eaa8b8b3dfd6"
wire_working0_key <- "uuid:17d6a793-7795-456d-8abb-4b0893cba202"
wire_working1_key <- "uuid:d71e6857-13fb-4fcc-afc7-3b68e935b56c"
f2_key            <- "uuid:f520ec3b-58e5-46f9-944f-52ea1e30bdab"

all_keys <- c(eu_keys, drop_keys, rb_working1_key, wire_working0_key, wire_working1_key, f2_key)

# --- Check keys exist
length(all_keys)                                         # 20
sum(all_keys %in% rb_final_distinct_label$KEY)           # should be 20
setdiff(all_keys, rb_final_distinct_label$KEY)           # should be character(0)

# --- Recode
rb_final_distinct_tidy <- rb_final_distinct_label |>
  filter(!KEY %in% drop_keys) |>
  mutate(
    electricity_usage_confirm = replace(electricity_usage_confirm, KEY %in% eu_keys, 0),
    across(c(starts_with("electricity_usage_payment"), starts_with("eu_")),
           ~ replace(.x, KEY %in% eu_keys, NA)),
    readyboard_confirm_working      = replace(readyboard_confirm_working,      KEY == rb_working1_key,   1),
    additional_wire_confirm_working = replace(additional_wire_confirm_working, KEY == wire_working0_key, 0),
    additional_wire_confirm_working = replace(additional_wire_confirm_working, KEY == wire_working1_key, 1),
    F2_1_1                          = replace(F2_1_1,                          KEY == f2_key,            2)
  )

# --- Verify NOW should not have hard checks left

rb_final_distinct_tidy <- rb_final_distinct_tidy |>
  mutate(
    has_meter       = meter_confirm %in% 1,
    has_shs         = shs_confirm %in% 1,
    has_rb_wire     = readyboard_confirm %in% 1 | additional_wire_confirm %in% 1,
    rb_wire_working = readyboard_confirm_working %in% 1 |
      additional_wire_confirm_working %in% 1,
    uses_grid       = electricity_usage_confirm %in% 1,
    no_grid_use     = electricity_usage_confirm %in% 0,
    home_charge     = if_any(matches("^F2_1_\\d+$"), \(x) x %in% 1),
    
    # Hard checks (consent embedded: questions only asked if consented)
    # Order = priority if a household fails more than one
    hardcheck_label = case_when(
      uses_grid & !has_rb_wire                     ~ "hardcheck_usage_no_device",
      uses_grid & has_rb_wire & !rb_wire_working   ~ "hardcheck_usage_device_not_working",
      home_charge & no_grid_use & !has_shs         ~ "hardcheck_home_charge_no_usage",
      home_charge & !has_meter & !has_shs          ~ "hardcheck_home_charge_no_meter",
      rb_wire_working & no_grid_use                ~ "hardcheck_working_no_usage",
      TRUE                                         ~ NA_character_
    ),
    hardcheck = as.integer(!is.na(hardcheck_label))
  ) |>
  select(-c(has_meter, has_shs, has_rb_wire, rb_wire_working,
            uses_grid, no_grid_use, home_charge))

table(rb_final_distinct_tidy$hardcheck_label, useNA = "always") # All obs should be NA

# drop non-surveycto columns
## Below columns are created during these cleaning
rb_final_distinct_tidy = rb_final_distinct_tidy |>
  select(-c(source, nolocate_label, nolocate_flag, hardcheck_label, hardcheck))

# -----------Key filters (Final) ------------------------------

n_distinct(rb_final_distinct_tidy$hh_id) # 1932 unique hhid 
table(locate = rb_final_distinct_tidy$locate, useNA = "always") # 1830 located, 102 not located
table(locate = rb_final_distinct_tidy$locate, nolocate = rb_final_distinct_tidy$nolocate, useNA = "always") # among 102 not located, 51 migrated, 34 passed away, 17 other
table(consent = rb_final_distinct_tidy$consent, useNA = "always") # among 1830 located, 1811 consented, 19 non-consented
table(rb_final_distinct_tidy$consent, rb_final_distinct_tidy$no_consent_reason, useNA = "always") #refuse to answer(-88) 1, respondent not present(1) 16, privacy concern(3) 1, respondent not interested(4) 1
table(finish = rb_final_distinct_tidy$finish, useNA = "always") # among 1811 consented, all 1811 finished 

write_xlsx(rb_final_distinct_tidy, file.path(ONEDRIVE, "EAQIP_HFC_shared/datawork/data-cleaning/intermediate/readyboard-survey-tidy-261204.xlsx"))

#---------------SUMMARY-------------------------------------

# Sample has 1973 
# We had to drop 4 
# List of 37 households not interviewed from the sample 

# mopup2_not_surveyed <- sample |>
#   anti_join(rb_final_distinct, by = join_by(householdid_key == hh_id)) |>
#   mutate(reason = "not_surveyed")

# # List of 16 households that said no_consent == "respondents not present" (coded as 1)
# mopup2_respondent_not_present <- sample |>
#   semi_join(rb_main_distinct_label |> filter(no_consent_reason == 1), by = join_by(householdid_key == hh_id)) |>
#   mutate(reason = "respondent_not_present")
# 
# # List of 21 households that was flagged as mopup from main survey but was not in redeployment list
# ## This has several reasons (1) after handling duplicates and recoding households, new households emerged with issues 
# ## (2) VS code generated inconsistent daily list for Nov. 18 flagged households -- did not find exactly why
# rb_main_mopup_flag = rb_main_distinct_label |> filter(mopup == 1) 
# nolocate_missed <- rb_main_mopup_flag |> anti_join(redeployment_list, by = "hh_id") |> filter(nolocate_mopup == 1) |>
#   select(hh_id)
# 
# mopup2_nolocate_missed <- sample |> 
#   semi_join(nolocate_missed, by = join_by(householdid_key == hh_id)) |>
#   mutate(reason = "not_located_previously")
# 
# mopup2_list <- bind_rows(mopup2_not_surveyed,
#                          mopup2_respondent_not_present,
#                          mopup2_nolocate_missed) |> select(-`...1`)
# 
# nrow(mopup2_list)                          # 37 + 16 + 21 = 74 if no overlap
# 
# write_xlsx(mopup2_list,
#            "C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/EAQIP_HFC_shared/datawork/HFC_midline/output/checks/redeployment_list_2nd_round.xlsx")
# 
