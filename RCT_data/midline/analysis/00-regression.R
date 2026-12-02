

# --------------- main Regression --------------------------------------------

#rb_clean <- read.csv(file.path(ONEDRIVE, "EAQIP_HFC_shared/datawork/data-cleaning/intermediate/readyboard_clean.xlsx"))

# Create equal weight for each villages (weights across each households should sum up to 1 for every villages)
w_village = rb_clean |> 
  group_by(village) |>
  summarise(n_hh = n()) |>
  mutate(w_village = 1/n_hh)

rb_clean = rb_clean |> 
  left_join(w_village, by = "village")

# Still T2 is significant, perhaps we can control to the LV distance? 
scope_villages <- read_excel(file.path(DROPBOX, "EAQIP/datawork/RCT_data/baseline/data/Updated scope villages& households/scope_193_0807.xlsx"))

strata = scope_villages |>
  select(village_id, lot, strata)

lv_village = scope_villages |>
  select(village_id, length_mv, length_lv, length_buffer_LV, length_buffer_MV, total_length, total_buffered_length)

rb_clean = rb_clean |>
  mutate(village_id = as.character(village)) |>
  left_join(lv_village, by = "village_id") |>
  left_join(strata, by = "village_id")


# --------------- (1) Household level, strata FE --------------------------
m_unw    <- feols(meter_confirm ~ treat | strata, data = rb_clean, cluster = ~village)
m_w      <- feols(meter_confirm ~ treat | strata, data = rb_clean,
                  weights = ~w_village, cluster = ~village)

# --------------- (2) Household level, lot (5) FE --------------------------
m_unw2    <- feols(meter_confirm ~ treat | lot, data = rb_clean, cluster = ~village)
m_w2      <- feols(meter_confirm ~ treat | lot, data = rb_clean,
                   weights = ~w_village, cluster = ~village)

# --------------- (3) Village level, strata FE ----------------------------
village_df <- rb_clean |>
  group_by(village, treat, strata, lot) |>
  summarise(meter_confirm = mean(meter_confirm, na.rm = TRUE), .groups = "drop")

nrow(village_df)                                      # should be 180

m_vil <- feols(meter_confirm ~ treat | strata, data = village_df, vcov = "hetero")
m_vil2 <- feols(meter_confirm ~ treat | lot, data = village_df, vcov = "hetero")

etable(list("Strata" = m_w, "Lot" = m_w2, "village" = m_vil, "village" = m_vil2),
       se.below = TRUE,
       dict = c(treatT1 = "RDB",
                treatT2 = "SHS",
                treatT3 = "RDB+SHS"))

table(rb_clean$treat, useNA = "always")
treatvill = rb_clean |> group_by(treat, village) |> summarise(n = n())
treatvill_a = rb_clean |> group_by(treat)

# --------------- (1) Household level, strata FE --------------------------
m_unw    <- feols(meter_confirm ~ treat | strata, data = rb_clean, cluster = ~village)
m_w      <- feols(meter_confirm ~ treat | strata, data = rb_clean,
                  weights = ~w_village, cluster = ~village)

# --------------- (2) Household level, lot (5) FE --------------------------
m_unw2    <- feols(meter_confirm ~ treat | lot, data = rb_clean, cluster = ~village)
m_w2      <- feols(meter_confirm ~ treat | lot, data = rb_clean,
                  weights = ~w_village, cluster = ~village)

# --------------- (3) Village level, strata FE ----------------------------
village_df <- rb_clean |>
  group_by(village, treat, strata, lot) |>
  summarise(meter_confirm = mean(meter_confirm, na.rm = TRUE), .groups = "drop")

nrow(village_df)                                      # should be 180

m_vil <- feols(meter_confirm ~ treat | strata, data = village_df, vcov = "hetero")
m_vil2 <- feols(meter_confirm ~ treat | lot, data = village_df, vcov = "hetero")

etable(list("Strata" = m_w, "Lot" = m_w2, "village" = m_vil, "village" = m_vil2),
       se.below = TRUE,
       dict = c(treatT1 = "RDB",
                treatT2 = "SHS",
                treatT3 = "RDB+SHS"))

etable(list("Strata" = m_unw, "Lot" = m_unw2, "village" = m_vil, "village" = m_vil2),
       se.below = TRUE,
       dict = c(treatT1 = "RDB",
                treatT2 = "SHS",
                treatT3 = "RDB+SHS"))

table(rb_clean$strata, useNA = "always")
table(rb_clean$strata, rb_clean$treat_label)


# Sanity check: collapse to village means, one obs per village
village_df <- rb_clean |>
  group_by(village, treat) |>
  summarise(meter_confirm = mean(meter_confirm, na.rm = TRUE), .groups = "drop")

feols(shs_confirm ~ treat, data = rb_clean, cluster = ~village)
feols(additional_wire_confirm ~ treat, data = rb_clean, cluster = ~village)
feols(electricity_usage_confirm ~ treat, data = rb_clean, cluster = ~village)
feols(readyboard_confirm ~ treat, data = rb_clean, cluster = ~village)

