# ==============================================================================
# 2.hfc_construct.R
# Clean cooking HFC: load the export, parse dates, classify and filter pilot/main
# phases (or the synthetic test window), special codes -> NA (continuous only),
# join enumerator / admin names and preload stove type (stratum), derive
# household-level variables from repeat groups, and find duplicates.
#
# All survey columns are read as text; continuous fields are converted to
# numbers. Choice codes stay text ("1", "0", "-77"), so checks compare to strings.
#
# Repeat groups in the WIDE export: <field>_i (stove_loop, hh_roster,
# cooking_time_loop, firewood_time_loop) and <field>_i_j for the nested
# stove_fuel_loop (i = stove instance, j = fuel instance). rep_long() reads a
# field at its exact depth into a long table (KEY, i1[, i2], value).
#
# Derived variables (one row per submission):
#   complete          located, consented and observe_stoves answered (last required question)
#   prog_*            answers for the program stove, taken from the stove loop
#                     instance whose stove_type = program_stove_type
#   prog_top_share    program stove used and its cooking share is the highest
#                     among the stoves used in the last 7 days (ties count)
#   op_days_year      program stove days used in the last 7 days x 365/7
#   n_stoves_used_7d  stoves with days_used_7d > 0
#   share_sum         sum of cooking_share midpoints (SHARE_MID) over those stoves
#   trad_used_7d      traditional stoves (TRADITIONAL_STOVES) used in the last 7 days
#   n_events_below_days, n_used_not_working, n_stove_fuel_mismatch   (stove loop)
#   kwh_nonelec, cyl_nongas, firewood_no_source                      (fuel loop)
#   n_roster, n_heads, name_not_found                                (hh_roster)
#   any_cook, max_cook_hours, n_child_cook, only_male_cook           (time use)
#
# Sourced by 1.hfc_main.R. Outputs: hfc_constr, stoves_long, duration_data, duplicates
#
# Author: Tanay (using Claude) · Last modified: 2026-11-05 (Yeji: new form structure)
# ==============================================================================


# ---- 1. Helper functions -----------------------------------------------------

read_preload <- function(file) {
  if (HFC_MODE %in% c("pilot", "live")) {
    df <- switch(file,
      household_frame.csv = {
        stoves <- read_csv(file.path(preload_dir, "stove_type.csv"),
                           col_types = cols(.default = col_character()), show_col_types = FALSE)
        households <- read_csv(file.path(preload_dir, "household_head.csv"),
                               col_types = cols(.default = col_character()), show_col_types = FALSE)
        stoves |> select(householdid_key, stove_type = stove_type_code) |>
          left_join(households |> select(householdid_key, villageid_key), by = "householdid_key")
      },
      enumerators.csv = read_csv(file.path(preload_dir, ENUM_FILE),
                                 col_types = cols(.default = col_character()), show_col_types = FALSE),
      scope_villages.csv = read_csv(file.path(preload_dir, "scope_villages.csv"),
                                    col_types = cols(.default = col_character()), show_col_types = FALSE),
      stop("Unknown pilot preload: ", file)
    )
  } else {
    df <- read_csv(file.path(preload_dir, file), col_types = cols(.default = col_character()),
                   show_col_types = FALSE, name_repair = "unique_quiet")
  }
  assert_no_identifying_cols(names(df), file)
  df
}

# Export columns of a form field: the field itself, or its repeat instances at its exact depth
rep_cols <- function(cols, field) {
  d <- field_depth[field]
  d <- if (is.na(d)) 0L else d
  str_subset(cols, paste0("^", field, strrep("_\\d+", d), "$"))
}

# Long table of a repeat field: KEY, i1 (, i2), <field>; answered instances only
rep_long <- function(df, field) {
  d <- field_depth[[field]]
  idx <- paste0("i", seq_len(d))
  cols <- rep_cols(names(df), field)
  if (length(cols) == 0) {
    return(tibble(KEY = character(), !!!set_names(rep(list(integer()), d), idx), !!field := character()))
  }
  long <- df |>
    select(KEY, all_of(cols)) |>
    pivot_longer(all_of(cols), names_to = "column", values_to = field) |>
    filter(!is.na(.data[[field]]), as.character(.data[[field]]) != "")
  sfx <- str_split_fixed(str_sub(long$column, nchar(field) + 2), "_", d)
  for (k in seq_len(d)) long[[idx[k]]] <- as.integer(sfx[, k])
  long |> select(KEY, all_of(idx), all_of(field))
}

# Several fields of the same repeat group side by side
rep_wide <- function(df, fields) {
  idx <- paste0("i", seq_len(field_depth[[fields[1]]]))
  map(fields, \(f) rep_long(df, f)) |> reduce(full_join, by = c("KEY", idx))
}

has_code <- function(multi, code) map_lgl(str_split(coalesce(multi, ""), " "), \(x) code %in% x)
n_inst   <- function(long, i = "i1") if (nrow(long) == 0) 0L else max(long[[i]])


# ---- 2. Data loading ---------------------------------------------------------

form_survey <- read_excel(form_path, "survey", col_types = "text", .name_repair = "unique_quiet") |>
  filter(!is.na(type)) |>
  mutate(type = str_squish(type), name = str_squish(name),
         depth = cumsum(type == "begin repeat") - cumsum(type == "end repeat"))

form_fields_only  <- form_survey |> filter(!type %in% c("begin repeat", "end repeat", "begin group", "end group", "note"))
field_depth       <- set_names(as.integer(form_fields_only$depth), form_fields_only$name)
continuous_fields <- form_survey$name[word(form_survey$type, 1) %in% c("integer", "decimal")]
repeat_fields     <- names(field_depth)[field_depth > 0]

export_path <- if (HFC_MODE %in% c("pilot", "live")) {
  find_raw_export()
} else {
  file.path(data_dir, paste0(FORM_ID, "_WIDE.csv"))
}
raw <- read_csv(export_path, col_types = cols(.default = col_character()), show_col_types = FALSE)
if (HFC_MODE == "test") assert_no_identifying_cols(names(raw), "Survey export")

if (any(str_detect(raw$hh_id, "[Ee]\\+"), na.rm = TRUE)) {
  stop("hh_id in the export is in scientific notation (the CSV was saved from Excel), so no household matches the preload.\n",
       "Download a fresh WIDE export from SurveyCTO and do not open and save it in Excel.", call. = FALSE)
}

enumerators     <- read_preload("enumerators.csv") |> select(enumeratorid_key, enumerator_key)
villages        <- read_preload("scope_villages.csv") |>
  select(villageid_key, district_key, sector_key, cell_key, village_key)
household_frame <- read_preload("household_frame.csv") |> select(householdid_key, stove_type)

message(sprintf("      export: %d submissions x %d columns", nrow(raw), ncol(raw)))


# ---- 3. Construct ------------------------------------------------------------

parse_export_datetime <- function(x) {
  x <- stringr::str_squish(as.character(x))
  x <- stringr::str_replace_all(x, c("오전" = "AM", "오후" = "PM"))
  parsed <- lubridate::parse_date_time(
    x,
    orders = c("ymd p IMS", "mdy IMS p", "ymd HMS"),
    locale = "C", tz = EXPORT_TZ, quiet = TRUE
  )
  lubridate::with_tz(parsed, TZ)
}

hfc_constr <- raw |>
  mutate(across(c(SubmissionDate, starttime, endtime), parse_export_datetime),
         submissiondate = lubridate::as_date(SubmissionDate, tz = TZ),
         startdate = lubridate::as_date(starttime, tz = TZ),
         enddate = lubridate::as_date(endtime, tz = TZ),
         phase = classify_hfc_phase(submissiondate))

if (HFC_MODE == "test") {
  hfc_constr <- hfc_constr |> filter(submissiondate >= FIELDWORK_START)
} else {
  expected_phase <- if (HFC_MODE == "pilot") "pilot" else "main"
  hfc_constr <- hfc_constr |> filter(phase == expected_phase)
}

if (!"program_stove_type" %in% names(hfc_constr)) {
  if (!"pull_stovetype" %in% names(hfc_constr)) {
    stop("Survey export is missing program_stove_type and pull_stovetype.")
  }
  pull_stovetype_en <- if ("pull_stovetype_en" %in% names(hfc_constr)) {
    hfc_constr$pull_stovetype_en
  } else {
    rep(NA_character_, nrow(hfc_constr))
  }
  hfc_constr$program_stove_type <- program_stove_code(pull_stovetype_en, hfc_constr$pull_stovetype)
  n_unmapped <- sum(!is.na(pull_stovetype_en) & is.na(hfc_constr$program_stove_type))
  if (n_unmapped > 0) warning(n_unmapped, " submission(s) have an unrecognized pull_stovetype_en value.")
}

# Continuous fields (and their repeat instances) -> numbers; special codes -> NA
cont_cols <- unlist(map(continuous_fields, \(f) rep_cols(names(hfc_constr), f)))
hfc_constr <- hfc_constr |>
  mutate(across(all_of(cont_cols), \(x) { v <- suppressWarnings(as.numeric(x)); if_else(v %in% SPECIAL_CODES, NA_real_, v) }),
         survey_duration = suppressWarnings(as.numeric(survey_duration)),
         formdef_version = suppressWarnings(as.numeric(formdef_version)))

hfc_constr <- hfc_constr |>
  left_join(enumerators, by = c("enumerator" = "enumeratorid_key")) |>
  left_join(villages, by = c("village" = "villageid_key")) |>
  left_join(household_frame, by = c("hh_id" = "householdid_key")) |>
  mutate(stove_group = unname(STOVE_TYPES[stove_type]),
         located = locate %in% "1",
         consented = consent %in% "1",
         complete = located & consented & finish %in% "1",
         survey_min = survey_duration / 60)

n_no_stratum <- sum(is.na(hfc_constr$stove_group))
if (n_no_stratum > 0) warning(n_no_stratum, " submission(s) have an hh_id not in household_frame.csv (no stove type).")


# ---- 4. Derived variables from the repeat groups ------------------------------

## 4.1 Stove loop (one row per submission x stove)
stoves_long <- rep_wide(hfc_constr, c("stove_type", "stove_working", "days_used_7d", "cooking_events_7d",
                                      "cooking_share", "stove_fuels")) |>
  filter(!is.na(stove_type)) |>
  left_join(hfc_constr |> select(KEY, program_stove_type), by = "KEY") |>
  mutate(days = as.numeric(days_used_7d), events = as.numeric(cooking_events_7d),
         used = coalesce(days, 0) > 0,
         share_mid = unname(SHARE_MID[cooking_share]),
         is_prog = stove_type == coalesce(program_stove_type, ""),
         fuel_mismatch = used & !is.na(stove_fuels) &
           ((stove_type %in% c("1", "2") & !has_code(stove_fuels, "3")) |
              (stove_type == "3" & !has_code(stove_fuels, "6"))))

stove_hh <- stoves_long |>
  summarise(n_stoves_used_7d      = sum(used),
            share_sum             = if (any(used)) sum(share_mid[used], na.rm = TRUE) else NA_real_,
            max_share_used        = if (any(used)) max(share_mid[used], na.rm = TRUE) else NA_real_,
            trad_used_7d          = any(stove_type %in% TRADITIONAL_STOVES & used),
            n_used_not_working    = sum(used & stove_working %in% "0"),
            n_stove_fuel_mismatch = sum(fuel_mismatch),
            .by = KEY)

prog_hh <- stoves_long |>
  filter(is_prog) |>
  arrange(KEY, i1) |>
  distinct(KEY, .keep_all = TRUE) |>
  transmute(KEY, prog_in_loop = TRUE, prog_working = stove_working, prog_days_7d = days,
            prog_events_7d = events, prog_share = share_mid)

## 4.2 Fuel loop, nested in the stove loop (one row per submission x stove x fuel)
fuels_long <- rep_wide(hfc_constr, c("fuel_type", "fuel_unit", "fuel_qty_7d", "fuel_spend_7d", "fuel_own_7d")) |>
  mutate(qty = as.numeric(fuel_qty_7d), own = as.numeric(fuel_own_7d),
         spend = as.numeric(fuel_spend_7d))
fuel_hh <- fuels_long |>
  summarise(kwh_nonelec         = sum(fuel_unit %in% "6" & !fuel_type %in% "6"),
            cyl_nongas          = sum(fuel_unit %in% "5" & !fuel_type %in% "3"),
            firewood_no_source  = any(fuel_type %in% "1" & own %in% 0 & spend %in% 0),
            .by = KEY)

## 4.3 Household roster and time use
roster_long <- rep_wide(hfc_constr, c("rel_to_hhh", "member_gender", "member_age"))
roster_hh <- roster_long |>
  summarise(n_roster = n(), n_heads = sum(rel_to_hhh %in% "1"), .by = KEY)

cook_long <- rep_wide(hfc_constr, c("cooking_member_index", "cooking_member_gender",
                                    "cooking_member_age", "cooking_hours_7d"))
cook_hh <- cook_long |>
  summarise(max_cook_hours = suppressWarnings(max(as.numeric(cooking_hours_7d), na.rm = TRUE)),
            n_zero_cook_hours = sum(as.numeric(cooking_hours_7d) == 0, na.rm = TRUE),
            n_long_cook_hours = sum(as.numeric(cooking_hours_7d) >= COOK_HOURS_HARD_LIMIT, na.rm = TRUE),
            only_male_cook = {
              g <- cooking_member_gender[!is.na(cooking_member_gender)]
              length(g) > 0 && all(g == "1")
            },
            n_child_cook = sum(as.numeric(cooking_member_age) < CHILD_COOK_AGE, na.rm = TRUE),
            .by = KEY) |>
  mutate(max_cook_hours = if_else(is.finite(max_cook_hours), max_cook_hours, NA_real_))

firewood_long <- rep_long(hfc_constr, "firewood_hours_7d") |>
  mutate(firewood_hours = suppressWarnings(as.numeric(firewood_hours_7d)))
firewood_hh <- firewood_long |>
  summarise(n_long_firewood_hours = sum(firewood_hours > FIREWOOD_HOURS_HARD_LIMIT, na.rm = TRUE),
            .by = KEY)

if (!"number_stoves_received" %in% names(hfc_constr)) {
  hfc_constr$number_stoves_received <- NA_character_
}

## 4.4 Household head name against roster names (names stay out of hfc_constr)
clean_name <- function(x) {
  x <- x |>
    stringi::stri_trans_general("Latin-ASCII") |>
    str_to_lower() |>
    str_replace_all("[^a-z ]", " ") |>
    str_squish()
  x[which(str_detect(x, "^x+$"))] <- NA       # placeholder names like "xxx"
  na_if(x, "")
}

sort_tokens <- function(x) {
  ifelse(is.na(x), NA_character_,
         map_chr(str_split(x, " "), \(t) paste(sort(t), collapse = " ")))
}

# Similarity of two cleaned names (0-1): best of word-order-free JW and word-level match
name_score <- function(a, b) {
  full <- 1 - stringdist::stringdist(sort_tokens(a), sort_tokens(b), method = "jw", p = 0.1)
  token <- map2_dbl(a, b, \(x, y) {
    if (is.na(x) || is.na(y)) return(NA_real_)
    ty <- str_split_1(y, " ")
    mean(map_dbl(str_split_1(x, " "), \(t) max(1 - stringdist::stringdist(t, ty, method = "jw", p = 0.1))))
  })
  pmax(full, token, na.rm = TRUE)
}

roster_name_cols <- str_subset(names(hfc_constr), "^roster_name_[0-9]+$")
if (HFC_MODE != "test" && length(roster_name_cols) > 0) {
  heads <- read_csv(file.path(preload_dir, "household_head.csv"),
                    col_select = c(householdid_key, hh_head_name),
                    col_types = cols(.default = col_character()), show_col_types = FALSE) |>
    distinct(householdid_key, .keep_all = TRUE)
  name_hh <- hfc_constr |>
    select(KEY, hh_id, all_of(roster_name_cols)) |>
    left_join(heads, by = c("hh_id" = "householdid_key")) |>
    mutate(
      head_clean = clean_name(hh_head_name),
      head_best_score = pick(all_of(roster_name_cols)) |>
        map(\(r) name_score(head_clean, clean_name(r))) |>
        c(na.rm = TRUE) |>
        do.call(what = pmax),
      name_not_found = case_when(
        is.na(head_clean)      ~ NA,    # no head name or placeholder
        is.na(head_best_score) ~ TRUE,  # no roster names recorded
        head_best_score < 0.85 ~ TRUE,
        TRUE                   ~ FALSE
      )
    ) |>
    select(KEY, name_not_found)
} else {
  name_hh <- tibble(KEY = character(), name_not_found = logical())
}

## 4.5 Back to one row per submission
hfc_constr <- hfc_constr |>
  left_join(stove_hh, by = "KEY") |>
  left_join(prog_hh, by = "KEY") |>
  left_join(fuel_hh, by = "KEY") |>
  left_join(roster_hh, by = "KEY") |>
  left_join(cook_hh, by = "KEY") |>
  left_join(firewood_hh, by = "KEY") |>
  left_join(name_hh, by = "KEY") |>
  mutate(across(c(n_stoves_used_7d, n_used_not_working, n_stove_fuel_mismatch,
                  kwh_nonelec, cyl_nongas, n_roster, n_heads, n_zero_cook_hours,
                  n_long_cook_hours, n_child_cook, n_long_firewood_hours), \(x) coalesce(x, 0L)),
         across(c(firewood_no_source, only_male_cook, trad_used_7d, prog_in_loop), \(x) coalesce(x, FALSE)),
         received_multiple_stoves = coalesce(as.numeric(number_stoves_received) > 1, FALSE),
         prog_top_share = coalesce(prog_days_7d > 0 & prog_share >= max_share_used, FALSE),
         any_cook       = coalesce(members_cooking, "") != "",
         # Operational days per year, annualised from the last 7 days (no seasonality in the form)
         op_days_year   = coalesce(prog_days_7d, 0) * 365 / 7)


# ---- 5. Durations and duplicates ---------------------------------------------

duration_data <- hfc_constr |>
  select(KEY, hh_id, submissiondate, district_key, sector_key, cell_key, village_key,
         enumerator, enumerator_key, stove_group, consent, survey_min) |>
  arrange(submissiondate)

duplicates <- hfc_constr |>
  filter(!is.na(hh_id), str_squish(as.character(hh_id)) != "") |>
  mutate(hh_id = as.character(hh_id), n = n(), .by = hh_id) |>
  filter(n > 1) |>
  transmute(submission_date = lubridate::as_date(submissiondate),
            KEY, hh_id,
            village_key, cell_key, sector_key, district_key,
            enumerator_code = enumerator,
            enumerator_name = enumerator_key,
            n_duplicates = n) |>
  arrange(submission_date, hh_id, KEY)

add_flags(duplicates, "2.hfc_construct: duplicate", detail = "multiple submissions for hh_id")

hfc_outputs$duration_data <- duration_data
hfc_outputs$duplicates    <- duplicates

message(sprintf("      %d submissions after %s; %d duplicate submissions (%d households); repeats: %d stoves, %d fuels per stove, %d members",
                nrow(hfc_constr), FIELDWORK_START, nrow(duplicates), n_distinct(duplicates$hh_id),
                n_inst(stoves_long), n_inst(fuels_long, "i2"), n_inst(roster_long)))
