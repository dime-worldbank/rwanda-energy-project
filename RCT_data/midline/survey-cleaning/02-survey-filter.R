
# -------- Set up ----------------------------------------------
rm(list = ls())
options(scipen = 9999)

list_packages <- c("readxl", "dplyr", "tidyr", "fixest")

if(!require("pacman")) install.packages("pacman")

pacman::p_load(list_packages, character.only = TRUE, install = TRUE)

# ---------- Paths ----------------------------------------------
# Yeji work
if (Sys.getenv("USERNAME") == "wb636130"){
    DROPBOX <- file.path("C:/Users/wb636130/Dropbox/Rwanda Energy")
    GITHUB <- file.path("C:/Users/wb636130/OneDrive - WBG/Documents/Github/rwanda-energy-project")
    ONEDRIVE <- file.path("C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project")
    SHARED_EAQIP <- file.path("C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/EAQIP_HFC_shared")
    SHARED_ASCENT_CC <- file.path("C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/ASCENT_clean_cooking") 
  } 

# ------------ Bring in Data -------------------------------------
# Contact info
contact_info <- read.csv(file.path(ONEDRIVE, "EAQIP_HFC_shared/questionnaires/02-midline/02-CTO-preload/contact_info.csv"))
rb_tidy <- read_xlsx(file.path(ONEDRIVE, "EAQIP_HFC_shared/datawork/data-cleaning/intermediate/readyboard-survey-tidy-261125.xlsx"))

hh_treatment <- contact_info |> 
  select(householdid_key, treat, treat_label)|>
  mutate(hh_id = as.character(householdid_key))


# merge treatment assignment -- our independent variable 
rb_tidy  = rb_tidy |>
  left_join(hh_treatment, by = "hh_id")

# -------------- Filter for valid observations ---------------------------
treatment = table(rb_tidy$treat, useNA = "always")
round(prop.table(treatment)*100, 1)

n_distinct(rb_tidy$hh_id) # 1936 unique hhid 
table(locate = rb_tidy$locate, useNA = "always") # 1835 located, 101 not located
table(consent = rb_tidy$consent, useNA = "always") # among 1835 located, 1816 consented, 19 non-consented

# Step 1: remove not located one 
rb_tidy_located = rb_tidy |>
  filter(locate == 1 ) #1835
# Step 2: remove not consented 
rb_tidy_consent = rb_tidy_located |>
  filter(consent == 1) # 1816
# Step 3: remove not finished 
rb_tidy_finish = rb_tidy_consent |>
  filter(finish == 1) #1808
# Step 3: remove hard check 
rb_tidy_hardcheck = rb_tidy_finish |>
  filter(hardcheck == 0) #1788

# Let's observe what are the 'hard checks' removed 
# Step 3: remove hard check 
rb_tidy_hardcheck_removed = rb_tidy_finish |>
  filter(hardcheck == 1)

# ------------- Check key variables ------------------------
## Village treatment 
n_distinct(rb_tidy_hardcheck$village) #180
rb_tidy_hardcheck |> group_by(treat)|> summarise(village = n_distinct(village)) |>
mutate(pct = round(village / sum(village)*100, 1)) # 25.6% C village, 25% T1, T2 and T3 24.4%  

tv = table(rb_tidy_hardcheck$village, rb_tidy_hardcheck$treat, useNA = "always")
tv
t = table(rb_tidy_hardcheck$treat, useNA = "always")
round(prop.table(t)*100, 1) # 27% (hh = 483) for C and T1, 24.4% (hh=436) for T2 and 21.6% (hh=386) for T3 

## Meter related variables
table(rb_tidy_hardcheck$meter_confirm, useNA = "always") #1091 meter confirmed, 691 meter not confirmed (noNA)
m1 = table(meter = rb_tidy_hardcheck$meter_confirm, treat = rb_tidy_hardcheck$treat, useNA = "always") 
#1091 meter confirmed, 691 meter not confirmed (noNA)
m1
round(prop.table(m1)*100, 1)
round(prop.table(m1, margin  = 2)*100, 1) # per column percentage

#        C   T1   T2   T3    <NA>
#  0    47.2 38.5 32.3 35.2     
#  1    52.8 61.5 67.7 64.8     
# <NA>  0.0  0.0  0.0  0.0     

# Among those who confirmed meter, what % has working meter?
# 38.6% of households does not have meter, 61.4% has meter (9.8% said not working, 51.5% said working)
m = table(meter = rb_tidy_hardcheck$meter_confirm, working = rb_tidy_hardcheck$meter_confirm_working, useNA = "always")
round(prop.table(m)*100, 1) 

## Meter and readyboard 
mrb = table(meter = rb_tidy_hardcheck$meter_confirm, readyboard = rb_tidy_hardcheck$readyboard_confirm, useNA = "always") 
mrb
round(prop.table(mrb, margin = 1) * 100, 1) # of households WITH meter, 29.4(322)% have readyboard

## Meter and electricity 
me = table(meter = rb_tidy_hardcheck$meter_confirm, electricity = rb_tidy_hardcheck$electricity_usage_confirm, useNA = "always")
me
round(prop.table(me, margin = 1) * 100, 1) # of households WITH meter, 80.4(882)% have electricity 

## Meter and internal wiring 
miw = table(meter = rb_tidy_hardcheck$meter_confirm, wiring = rb_tidy_hardcheck$additional_wire_confirm, useNA = "always") 
miw
round(prop.table(miw, margin=1)*100, 1) # among metered, 69.3% have internal wiring 

table(meter = rb_tidy_hardcheck$meter_confirm, shs = rb_tidy_hardcheck$shs_confirm, useNA = "always") #54 shs households

# ---------------- Recoding --------------------------------
rb_clean <- rb_tidy_hardcheck |>
  mutate(
    across(
      c(readyboard_confirm, readyboard_confirm_working, 
        additional_wire_confirm, additional_wire_confirm_working,
        electricity_usage_confirm, electricity_usage_payment),
      ~ if_else(meter_confirm %in% 0, 0, .x)
    )
  )

# -----------------Output -------------------------------------

writexl::write_xlsx(rb_clean, file.path(ONEDRIVE, "EAQIP_HFC_shared/datawork/data-cleaning/intermediate/readyboard_clean.xlsx"))
