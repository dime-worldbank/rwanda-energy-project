# preloads for redeployment 

library(readxl)
library(dplyr)
rm(list = ls())

#Path
out_dir <- "C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/EAQIP_HFC_shared/questionnaires/02-midline/02-CTO-preload/mop-up"

redeployment_list_final <- read_excel("C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/EAQIP_HFC_shared/datawork/HFC_midline/output/checks/redeployment_list_final.xlsx")
shs_eligible <- read.csv("C:/Users/wb636130/OneDrive - WBG/Rwanda Energy Project/EAQIP_HFC_shared/questionnaires/02-midline/02-CTO-preload/shs_eligible.csv")

# Scope villages 
scope_villages <- redeployment_list_final |>
  select(-c(treat, enumerator, enumerator_key, householdid_key, household_head_name, primary_phone, secondary_phone)) |>
  distinct() |>
  rename(district_key = district,
         sector_key = sector,
         cell_key = cell,
         village_key = village) |>
  arrange(districtid_key,
       sectorid_key,
       cellid_key,
       villageid_key)

# save Scope villages output
readr::write_csv(scope_villages, file.path(out_dir, "mop-up-scope-villages.csv"), na = "")

# contact information 
contact_information <- redeployment_list_final |>
  select(village, villageid_key, householdid_key, treat, household_head_name, primary_phone, secondary_phone)
readr::write_csv(contact_information, file.path(out_dir, "mop-up-contact-information.csv"), na = "")

#SHS eligible 
mop_up_shs_eligible <- redeployment_list_final |>
  filter(treat == "T3" | treat == "T2") |>
  mutate(eligible = 1)

sanity_eligible_list <- redeployment_list_final |>
  inner_join(
    shs_eligible |> mutate(householdid_key = format(householdid_key, scientific = FALSE, trim = TRUE)),
    by = "householdid_key"
  ) # should be 80

nrow(inner_join(mop_up_shs_eligible, sanity_eligible_list, by = "householdid_key")) #should be 80 
readr::write_csv(mop_up_shs_eligible, file.path(out_dir, "mop-up-shs-eligible.csv"), na = "")

