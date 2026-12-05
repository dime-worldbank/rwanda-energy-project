######################################################
########## LPG HFC Cross-check 
######### Author: Yeji Kim (ykim36@wb)
######### Purpose: HFC scripts are generated with VS prompt. 
######### To ensure the checks output are what is intended, make a separate more readable script to check raw numbers

rm(list = ls())

# ---- 0–1. Install + load ------------------------------------
if (!require("pacman")) install.packages("pacman")

pacman::p_load(
  fixest,
  modelsummary,
  dplyr,
  tidyr,
  janitor,
  sandwich,
  lmtest,
  stringr,
  stringi,
  stringdist,
  purrr
)

# ---- 2. Read data ------------------------------------------
lpg_raw <- read.csv("C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/ASCENT_clean_cooking/datawork/HFC/data/LPG operational days and stacking survey_WIDE_261202.csv")

# Preloads 
household_head <- read.csv("C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/ASCENT_clean_cooking/questionnaires/preload/main/261130-preloads/household_head.csv")
stove_type <- read.csv("C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/ASCENT_clean_cooking/questionnaires/preload/main/261130-preloads/stove_type.csv")
scope_villages <- read.csv("C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/ASCENT_clean_cooking/questionnaires/preload/main/261130-preloads/scope_villages.csv")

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

lpg_raw <- lpg_raw %>%
  mutate(
    SubmissionDate = as.Date(
      sub("^(\\d{4}\\.\\s*\\d{1,2}\\.\\s*\\d{1,2}).*", "\\1", SubmissionDate),
      format = "%Y. %m. %d"
    ),
    across(c(starttime, endtime), parse_ko_datetime)
  ) %>%
  filter(SubmissionDate >= as.Date("2026-11-13")) %>%
  mutate(
    hh_id = as.character(hh_id),
    phase = case_when(
SubmissionDate >= as.Date("2026-11-21") & SubmissionDate < as.Date("2026-11-30") ~ "pilot",
SubmissionDate >= as.Date("2026-11-30") ~ "main"
    )
  )

lpg_pilot = lpg_raw |> filter(phase == "pilot")
lpg_main = lpg_raw |> filter(phase == "main")

#---------------MAIN-----------------------------------------

#---------------Key filter checking -------------------------

n_distinct(lpg_main$SubmissionDate) 
nrow(lpg_main)

lpg_main_today  = lpg_main |>
  filter(SubmissionDate == "2026-12-01")
nrow(lpg_main_today)
lpg_main_today |> count(locate)
lpg_main_today |> count(locate, noreach)
lpg_main_today |> count(consent) 
lpg_main_today |> count(consent == 0, no_consent_reason) 
lpg_main_today |> count(consent, finish)
lpg_main_today |> count(finish, conclusion_nofinish)

# ---- 3. Handles Duplicates ------------------------------------------

# 1. See the duplicates
lpg_main = lpg_main %>%
  group_by(hh_id) %>%
  filter(n() > 1) %>%
  arrange(hh_id, SubmissionDate) 

# per district 
lpg_main_sc |> group_by(district) |> summarise(n = n())

#-------------hard checks -------------------------

## Hard Checks
### (1) Collected firewood within last 7 days, but no firewood used reported as own-collected
lpg_main_hc <- lpg_main |>
  mutate(

    # uses firewood but reports no collection nor purchase past 7 days     
    hc1_firewood =
      (fuel_type_1_1 %in% 1 & fuel_own_7d_1_1 %in% 0 & fuel_spend_7d_1_1 %in% 0) |  # stove 1, fuel 1
      (fuel_type_1_2 %in% 1 & fuel_own_7d_1_2 %in% 0 & fuel_spend_7d_1_2 %in% 0) |  # stove 1, fuel 2
      (fuel_type_2_1 %in% 1 & fuel_own_7d_2_1 %in% 0 & fuel_spend_7d_2_1 %in% 0) |  # stove 2, fuel 1
      (fuel_type_2_2 %in% 1 & fuel_own_7d_2_2 %in% 0 & fuel_spend_7d_2_2 %in% 0) |  # stove 2, fuel 2
      (fuel_type_3_1 %in% 1 & fuel_own_7d_3_1 %in% 0 & fuel_spend_7d_3_1 %in% 0) |  # stove 3, fuel 1
      (fuel_type_3_2 %in% 1 & fuel_own_7d_3_2 %in% 0 & fuel_spend_7d_3_2 %in% 0) |  # stove 3, fuel 2
      (fuel_type_4_1 %in% 1 & fuel_own_7d_4_1 %in% 0 & fuel_spend_7d_4_1 %in% 0) |  # stove 4, fuel 1
      (fuel_type_4_2 %in% 1 & fuel_own_7d_4_2 %in% 0 & fuel_spend_7d_4_2 %in% 0)    # stove 4, fuel 2
    
  )

table(lpg_main_hc$hc1_firewood, useNA = "always")

### (2) Received more than 1 stove
# Question introduced in main survey (was all missing in pilot)
lpg_main_hc <- lpg_main_hc |>
  mutate(
    hc2_manystoves = coalesce(number_stoves_received > 1, FALSE)
  )

table(lpg_main_hc$number_stoves_received, useNA = "always")

### (3) Cooking time zero
# Any cooking household member reports 0 hours of cooking in the past week
lpg_main_hc <- lpg_main_hc |>
  mutate(
    hc3_nocooking =
      coalesce(cooking_hours_7d_1 == 0, FALSE) |   # member 1
      coalesce(cooking_hours_7d_2 == 0, FALSE) |   # member 2
      coalesce(cooking_hours_7d_3 == 0, FALSE)     # member 3
  )

### (4) Cooking time too long (>= 35 hours/week = 5 hours/day)
lpg_main_hc <- lpg_main_hc |>
  mutate(
    hc4_longcooking =
      coalesce(cooking_hours_7d_1 >= 35, FALSE) |   # member 1
      coalesce(cooking_hours_7d_2 >= 35, FALSE) |   # member 2
      coalesce(cooking_hours_7d_3 >= 35, FALSE)     # member 3
  )

### (5) Firewood collection time too long (> 21 hours/week = 3 hours/day)
lpg_main_hc <- lpg_main_hc |>
  mutate(
    hc5_firewood =
      coalesce(firewood_hours_7d_1 > 21, FALSE) |   # member 1
      coalesce(firewood_hours_7d_2 > 21, FALSE) |   # member 2
      coalesce(firewood_hours_7d_3 > 21, FALSE) |   # member 3
      coalesce(firewood_hours_7d_4 > 21, FALSE) |   # member 4
      coalesce(firewood_hours_7d_5 > 21, FALSE)     # member 5
  )

### (6) Stove used in past 7 days but reported not working
lpg_main_hc <- lpg_main_hc |>
  mutate(
    hc6_stovenotworking =
      (coalesce(days_used_7d_1 > 0, FALSE) & stove_working_1 %in% 0) |   # stove 1
      (coalesce(days_used_7d_2 > 0, FALSE) & stove_working_2 %in% 0) |   # stove 2
      (coalesce(days_used_7d_3 > 0, FALSE) & stove_working_3 %in% 0)     # stove 3
  )

# Quick summary of all flags so far
lpg_main_hc |>
  summarise(across(starts_with("hc"), \(x) sum(x, na.rm = TRUE)))

#-------------Soft checks --------------------

## Cooking member 
### (1) Only member reported cooking is male  
lpg_main_sc <- lpg_main_hc |>
  mutate(
    sc1_mencook =
      coalesce(cooking_member_gender_1 == 1, TRUE) & # FALSE if female
      coalesce(cooking_member_gender_2 == 1, TRUE) & # FALSE if female
      coalesce(cooking_member_gender_3 == 1, TRUE) & # FALSE if female 
      (!is.na(cooking_member_gender_1) |
       !is.na(cooking_member_gender_2) |
       !is.na(cooking_member_gender_3)) # TRUE if at least one of the column is present 
  )

## Remember & is TRUE when every value is TRUE, | is TRUE if any one of the value is TRUE 
# The first filter will give FALSE if one of the cook is female 
# The first filter will give TRUE if all entries are either male or NA (all entries are non-female)
# Second filter will give FALSE if all three are NA (at least one non-missing and it is TRUE)

# Therefore, if one of them is female FALSE & all present (TRUE) = FALSE
# Also if all are NA, TRUE & FALSE = FALSE 
# it will be flagged TRUE if all non-missing are male 

### (2) if listed cooking member has age under 10 
lpg_main_sc = lpg_main_sc |>
  mutate(
    sc2_youngcook = 
      coalesce(cooking_member_age_1 < 10, FALSE) | 
      coalesce(cooking_member_age_2 < 10, FALSE) | 
      coalesce(cooking_member_age_3 < 10, FALSE)
  ) 

### (3) Survey time too long (> 60 min, consented interviews only)
lpg_main_sc <- lpg_main_sc |>
  mutate(
    sc3_surveytime = consent %in% 1 & coalesce(survey_duration > 3600, FALSE)
  )

### (4) Any roster names are different from hh_head_name 

# Helpers
clean_name <- function(x) {
  x <- x |>
    stri_trans_general("Latin-ASCII") |>
    str_to_lower() |>
    str_replace_all("[^a-z ]", " ") |>
    str_squish()
  x[str_detect(x, "^x+$")] <- NA       # placeholder names like "xxx"
  na_if(x, "")
}

sort_tokens <- function(x) {
  ifelse(is.na(x), NA_character_,
         map_chr(str_split(x, " "), \(t) paste(sort(t), collapse = " ")))
}

# Similarity between two cleaned names (0-1): best of word-order-free JW and word-level match
name_score <- function(a, b) {
  full <- 1 - stringdist(sort_tokens(a), sort_tokens(b), method = "jw", p = 0.1)
  token <- map2_dbl(a, b, \(x, y) {
    if (is.na(x) || is.na(y)) return(NA_real_)
    ty <- str_split_1(y, " ")
    mean(map_dbl(str_split_1(x, " "), \(t) max(1 - stringdist(t, ty, method = "jw", p = 0.1))))
  })
  pmax(full, token, na.rm = TRUE)
}

household_head = household_head |> 
  mutate(hh_id = as.character(householdid_key))

lpg_main_sc <- lpg_main_sc |>
  left_join(household_head |> 
              select(hh_id, hh_head_name), by = "hh_id") |>
  mutate(
    head_clean = clean_name(hh_head_name),
    
    # best match score of head name against roster_name_1 ... roster_name_12
    head_best_score = pick(num_range("roster_name_", 1:12)) |>
      map(\(r) name_score(head_clean, clean_name(r))) |>
      c(na.rm = TRUE) |>
      do.call(what = pmax),
    
    # TRUE = head name not found among roster names
    sc4_namematch = case_when(
      is.na(head_clean)        ~ NA,      # no head name / placeholder
      is.na(head_best_score)   ~ TRUE,    # no roster names recorded
      head_best_score < 0.85   ~ TRUE,
      TRUE                     ~ FALSE
    )
  )

# Quick summary of all soft flags so far
lpg_main_sc |>
  summarise(across(starts_with("sc"), \(x) sum(x, na.rm = TRUE)))

#---------------PILOT---------------------------------------
#---------------Key filter checking -------------------------

n_distinct(lpg_pilot$SubmissionDate) # 4

lpg_pilot |> count(locate == 1) #109 located, 4 not located
lpg_pilot |> count(locate == 0, noreach) # 4: ONE -77, TWO 3, ONE 4 
lpg_pilot |> count(consent) # 107 consented, 2 did not consented, (4 not located)  
lpg_pilot |> count(consent == 0, no_consent_reason) # ONE -88 and ONE 6
lpg_pilot |> count(consent, finish) # 106 finished, 1 not finished 
lpg_pilot |> count(finish, conclusion_nofinish) # ONE 3, 6 NA (4 not located, 2 did not consented)

#-------------hard checks -------------------------

## Hard Checks
### (1) Collected firewood within last 7 days, but no firewood used reported as own-collected
lpg_pilot_hc <- lpg_pilot |>
  mutate(
    # Part A: household collected firewood in last 7 days
    # (assumes members_firewood is filled when someone collected; "" = no one)
    collected_firewood = !is.na(na_if(members_firewood, "")),
    
    # Part B: firewood is a fuel for at least one stove slot
    uses_firewood =
      fuel_type_1_1 %in% 1 |   # stove 1, fuel 1
      fuel_type_1_2 %in% 1 |   # stove 1, fuel 2
      fuel_type_2_1 %in% 1 |   # stove 2, fuel 1
      fuel_type_2_2 %in% 1 |   # stove 2, fuel 2
      fuel_type_3_1 %in% 1 |   # stove 3, fuel 1
      fuel_type_3_2 %in% 1,    # stove 3, fuel 2
    
    # Part C: any firewood slot with own-collected amount > 0
    any_own_firewood =
      (fuel_type_1_1 %in% 1 & coalesce(fuel_own_7d_1_1 > 0, FALSE)) |   # stove 1, fuel 1
      (fuel_type_1_2 %in% 1 & coalesce(fuel_own_7d_1_2 > 0, FALSE)) |   # stove 1, fuel 2
      (fuel_type_2_1 %in% 1 & coalesce(fuel_own_7d_2_1 > 0, FALSE)) |   # stove 2, fuel 1
      (fuel_type_2_2 %in% 1 & coalesce(fuel_own_7d_2_2 > 0, FALSE)) |   # stove 2, fuel 2
      (fuel_type_3_1 %in% 1 & coalesce(fuel_own_7d_3_1 > 0, FALSE)) |   # stove 3, fuel 1
      (fuel_type_3_2 %in% 1 & coalesce(fuel_own_7d_3_2 > 0, FALSE)),    # stove 3, fuel 2
    
    # Hard check: 
    # OK cases (no issue):
    #   collected & uses & own        -> consistent
    #   !collected & uses & !own      -> bought/other firewood, no collection
    #   !collected & !uses & !own     -> no firewood at all
    # Everything else is flagged
    hc1_firewood = !(
      ( collected_firewood &  uses_firewood &  any_own_firewood) |
        (!collected_firewood &  uses_firewood & !any_own_firewood) |
        (!collected_firewood & !uses_firewood & !any_own_firewood)
    )
  )

table(lpg_pilot_hc$hc1_firewood, useNA = "always")

### (2) Received more than 1 stove
# All missing in pilot (question introduced in main survey) -> flag will be all FALSE for now
lpg_pilot_hc <- lpg_pilot_hc |>
  mutate(
    hc2_manystoves = coalesce(number_stoves_received > 1, FALSE)
  )

table(lpg_pilot_hc$number_stoves_received, useNA = "always")

### (3) Cooking time zero
# Any cooking household member reports 0 hours of cooking in the past week
lpg_pilot_hc <- lpg_pilot_hc |>
  mutate(
    hc3_nocooking =
      coalesce(cooking_hours_7d_1 == 0, FALSE) |   # member 1
      coalesce(cooking_hours_7d_2 == 0, FALSE) |   # member 2
      coalesce(cooking_hours_7d_3 == 0, FALSE)     # member 3
  )

### (4) Cooking time too long (>= 35 hours/week = 5 hours/day)
lpg_pilot_hc <- lpg_pilot_hc |>
  mutate(
    hc4_longcooking =
      coalesce(cooking_hours_7d_1 >= 35, FALSE) |   # member 1
      coalesce(cooking_hours_7d_2 >= 35, FALSE) |   # member 2
      coalesce(cooking_hours_7d_3 >= 35, FALSE)     # member 3
  )

### (5) Firewood collection time too long (> 21 hours/week = 3 hours/day)
lpg_pilot_hc <- lpg_pilot_hc |>
  mutate(
    hc5_firewood =
      coalesce(firewood_hours_7d_1 > 21, FALSE) |   # member 1
      coalesce(firewood_hours_7d_2 > 21, FALSE) |   # member 2
      coalesce(firewood_hours_7d_3 > 21, FALSE) |   # member 3
      coalesce(firewood_hours_7d_4 > 21, FALSE) |   # member 4
      coalesce(firewood_hours_7d_5 > 21, FALSE)     # member 5
  )

# Quick summary of all flags so far
lpg_pilot_hc |>
  summarise(across(starts_with("hc"), \(x) sum(x, na.rm = TRUE)))
  
#-------------Soft checks --------------------

## Cooking member 
### If at least one cooking member is male, flag it as soft checks 
lpg_pilot_sc = lpg_pilot_hc |>
mutate(
  sc1_mencook = 
    coalesce(cooking_member_gender_1 == 1, FALSE) | 
    coalesce(cooking_member_gender_2 == 1, FALSE) | 
    coalesce(cooking_member_gender_3 == 1, FALSE)
  ) 

### if listed cooking member has age under 10 
lpg_pilot_sc = lpg_pilot_sc |>
  mutate(
    sc2_youngcook = 
      coalesce(cooking_member_age_1 < 10, FALSE) | 
      coalesce(cooking_member_age_2 < 10, FALSE) | 
      coalesce(cooking_member_age_3 < 10, FALSE)
  ) 

### (3) Stove used in past 7 days but reported not working
lpg_pilot_sc <- lpg_pilot_sc |>
  mutate(
    sc3_stovenotworking =
      (coalesce(days_used_7d_1 > 0, FALSE) & stove_working_1 %in% 0) |   # stove 1
      (coalesce(days_used_7d_2 > 0, FALSE) & stove_working_2 %in% 0) |   # stove 2
      (coalesce(days_used_7d_3 > 0, FALSE) & stove_working_3 %in% 0)     # stove 3
  )

### (4) Survey time too long (> 60 min, consented interviews only)
lpg_pilot_sc <- lpg_pilot_sc |>
  mutate(
    sc4_surveytime = consent %in% 1 & coalesce(survey_duration > 3600, FALSE)
  )

# Quick summary of all soft flags so far
lpg_pilot_sc |>
  summarise(across(starts_with("sc"), \(x) sum(x, na.rm = TRUE)))

# ---- 3. Handles Duplicates ------------------------------------------

# 1. See the duplicates
lpg_pilot_dupes = lpg_pilot_sc %>%
  group_by(hh_id) %>%
  filter(n() > 1) %>%
  arrange(hh_id, SubmissionDate) 

# per district 
lpg_pilot_sc |> group_by(district) |> summarise(n = n())
