##################################################################
###      EAQIP MIDLINE (2026) DATA CLEANING MASTER FILE     ######
###
###       Author: Yeji (ykim36@worldbank.org)
###       Date: Nov 2026 
################################################################## start :3 


rm(list = ls())

# ---- 0–1. Install + load ------------------------------------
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
  readxl
)

# ---- 2. Read data ------------------------------------------
## Survey 
rb_raw <- read.csv("C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/EAQIP_HFC_shared/datawork/HFC_midline/mop-up-data/REP_readyboard_test_WIDE_261123.csv")
redeployment_list <- read_excel("C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/EAQIP_HFC_shared/datawork/HFC_midline/output/checks/redeployment_list_final.xlsx")
sample <- read_csv(
  "C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/EAQIP_HFC_shared/questionnaires/02-midline/02-CTO-preload/household_head.csv",
  col_types = cols(householdid_key = col_character(),
                   household_id    = col_character())
)


# ---- Date & HHID ------------------------------------------

# Parse date and keep on & drop pilot data 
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
      SubmissionDate >= as.Date("2026-11-14") ~ "mop-up"    # 11-14 onward
    )
  )

rb_main <- rb_raw |> filter(phase == "main")
rb_mopup <- rb_raw |> filter(phase == "mop-up")

# initial inspection 1946 submissions
table(rb_main$locate, useNA = "always") # 1805 located, 104 not located
table(rb_main$locate, rb_main$nolocate, useNA = "always") # among 104 not located, 70 migrated, 33 passed away, 38 other
table(rb_main$consent, useNA = "always") # among 1805 located, 1786 consented, and 19 not-consented
table(rb_main$consent, rb_main$no_consent_reason, useNA = "always") #refuse to answer(-88) 1, respondent not present(1) 16, privacy concern(3) 1, respondent not interested(4) 1
table(rb_main$finish, useNA = "always") #among 1786 consented, 8 were not able to finish survey

# initial inspection 200 submissions
table(rb_mopup$locate, useNA = "always") # 149 located, 51 not located
table(rb_mopup$locate, rb_mopup$nolocate, useNA = "always") # among 51 not located, 39 migrated, 3 passed away, 3 other
table(rb_mopup$consent, useNA = "always") # among 149 located, 149 consented
table(rb_mopup$finish, useNA = "always") # among located, 140 finished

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

rb_main_distinct_label |> count(hardcheck_label, sort = TRUE) # total 117 distinct hh with hardcheck

# -----------7. Mop-up (theoretically) ------------------------------

rb_main_distinct_label <- rb_main_distinct_label |>
  unite(mopup_label, nolocate_label, hardcheck_label,
        sep = "; ", na.rm = TRUE, remove = FALSE) |> 
  mutate(mopup_label = na_if(mopup_label, ""),
         mopup       = as.integer(!is.na(mopup_label)))

rb_main_distinct_label |> count(mopup) #1713 without data issue, 223 with issue to follow-up
rb_main_distinct_label |> count(hardcheck) #among 221, 117 is with hard check and 106 with not located 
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

# Migrated: tenant status x other nolocate follow-ups
rb_mopup_distinct_label |>
  filter(nolocate == 1) |>
  count(nolocate_tenant, nolocate_migrate, nolocate_new_tenant)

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
  
rb_mopup_coverage <- redeployment_list |>
  left_join(main_info, by = "hh_id") |>
  left_join(mopup_info,  by = "hh_id") |>
  mutate(
    main_flag = case_when(
      is.na(main_KEY)  ~ "not_in_main",
      is.na(main_flag) ~ "not_flagged_in_main",
      TRUE             ~ main_flag
    ),
    surveyed_in_mopup = !is.na(mopup_KEY),
    mopup_result = case_when(
      is.na(mopup_KEY)                ~ "not_surveyed",
      !is.na(nolocate_label_mopup)      ~ paste0(nolocate_label_mopup),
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

# -----------8. Final combined sample ------------------------------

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

main_keep  <- rb_main_distinct  |> filter(!hh_id %in% replace_hh) |> mutate(source = "main")
mopup_keep <- rb_mopup_distinct |> filter( hh_id %in% replace_hh) |> mutate(source = "mop-up")

# First join rows of rb_mopup_distinct_label and rb_main_distinct_label = rb_final_distinct
rb_final_distinct <- bind_rows(main_keep, mopup_keep)

# Checks
nrow(rb_final_distinct) #1936
n_distinct(rb_final_distinct$hh_id) # should equal nrow, 1936
rb_final_distinct |> count(source)  # 1746 from main, 190 from mop-up

# -----------10. No Locate (Final) ------------------------------
# flag nolocate -77, 1 and a few 3 found from backcheck 
# nolocate == 1 split by nolocate_tenant: 1 = tenant, 2 = owner, -88 = not sure

rb_final_distinct_label <- rb_final_distinct |> 
  mutate(nolocate_label = case_when(
    nolocate %in% -77            ~ "nolocate_other",
    nolocate %in% 1 & nolocate_tenant %in% 1       ~ "nolocate_migrate_tenant",
    nolocate %in% 1 & nolocate_tenant %in% 2       ~ "nolocate_migrate_owner",
    nolocate %in% 1 & nolocate_tenant %in% -88     ~ "nolocate_migrate_status_notsure",
    nolocate %in% 1                                ~ "nolocate_migrate_status_unknown",
    nolocate %in% 3                                ~ "nolocate_deceased",
    TRUE                                           ~ NA_character_
  ),
  nolocate_flag = as.integer(!is.na(nolocate_label)))

table(rb_final_distinct_label$nolocate_flag, label = rb_final_distinct_label$nolocate_label, useNA = "always")

# -----------11. Hard Check (Final) ------------------------------
# Caveat : even if there is more than one hard check issues for the household, there will be only one hard_check label per household 
# This is to prevent when generating hard check list that we don't have duplicate households that have multiple issues 

rb_final_distinct_label <- rb_final_distinct_label |>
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

rb_final_distinct_label |> count(hardcheck_label, sort = TRUE)

# -----------12. Key filters (Final) ------------------------------

n_distinct(rb_final_distinct$hh_id) # 1936 unique hhid 
table(locate = rb_final_distinct$locate, useNA = "always") # 1835 located, 101 not located
table(locate = rb_final_distinct$locate, nolocate = rb_final_distinct$nolocate, useNA = "always") # among 101 not located, 50 migrated, 34 passed away, 17 other
table(consent = rb_final_distinct$consent, useNA = "always") # among 1835 located, 1816 consented, 19 non-consented
table(rb_final_distinct$consent, rb_final_distinct$no_consent_reason, useNA = "always") #refuse to answer(-88) 1, respondent not present(1) 16, privacy concern(3) 1, respondent not interested(4) 1
table(finish = rb_final_distinct$finish, useNA = "always") # among 1783 consented, 8 unable to finish 

write_xlsx(rb_final_distinct_label,
           "C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/EAQIP_HFC_shared/datawork/data-cleaning/intermediate/readyboard-survey-tidy-261125.xlsx")

# ------------- 13. Second mopup ------------------------------------------------------------
# Note: After meeting 11-25, John (Survey Firm) suggested to follow-up with not reached out households
## Since we had two more lists of not reached/confirmed households, made hhid list for potential follow up

# List of 37 households not interviewed from the sample 
mopup2_not_surveyed <- sample |>
  anti_join(rb_final_distinct, by = join_by(householdid_key == hh_id)) |>
  mutate(reason = "not_surveyed")

# List of 16 households that said no_consent == "respondents not present" (coded as 1)
mopup2_respondent_not_present <- sample |>
  semi_join(rb_main_distinct_label |> filter(no_consent_reason == 1), by = join_by(householdid_key == hh_id)) |>
  mutate(reason = "respondent_not_present")

# List of 21 households that was flagged as mopup from main survey but was not in redeployment list
## This has several reasons (1) after handling duplicates and recoding households, new households emerged with issues 
## (2) VS code generated inconsistent daily list for Nov. 18 flagged households -- did not find exactly why
rb_main_mopup_flag = rb_main_distinct_label |> filter(mopup == 1) 
nolocate_missed <- rb_main_mopup_flag |> anti_join(redeployment_list, by = "hh_id") |> filter(nolocate_mopup == 1) |>
  select(hh_id)

mopup2_nolocate_missed <- sample |> 
  semi_join(nolocate_missed, by = join_by(householdid_key == hh_id)) |>
  mutate(reason = "not_located_previously")

mopup2_list <- bind_rows(mopup2_not_surveyed,
                         mopup2_respondent_not_present,
                         mopup2_nolocate_missed) |> select(-`...1`)

nrow(mopup2_list)                          # 37 + 16 + 21 = 74 if no overlap

write_xlsx(mopup2_list,
           "C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/EAQIP_HFC_shared/datawork/HFC_midline/output/checks/redeployment_list_2nd_round.xlsx")

# ---------------------14. Backcheck list (11.25) -------------------------

# List of 20 households flagged as hardcheck for final dataset
marthe_backcheck1 <- rb_final_distinct_label |> filter(!is.na(hardcheck_label)) 
# List of 8 households that were not able to finish 
marthe_backcheck2 <- rb_final_distinct_label |> filter(finish == 0)
marthe_backcheck <- bind_rows(marthe_backcheck1,
                              marthe_backcheck2)

write_xlsx(marthe_backcheck,
           "C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/EAQIP_HFC_shared/datawork/HFC_midline/output/checks/backcheck_2nd_round_for_marthe.xlsx")

