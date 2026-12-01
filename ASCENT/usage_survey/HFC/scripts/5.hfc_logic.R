# ==============================================================================
# 5.hfc_logic.R
# Clean cooking HFC: logic checks, one row per submission x check. Two kinds:
#   inconsistent  answers that contradict each other: count toward LOGIC_TARGET
#   verify        plausible answers worth a back-check call (soft flags, e.g. a
#                 program stove not used in the last 30 days); reported, not targeted
# All checks are soft: nothing here is a form constraint.
#
# Sourced by 1.hfc_main.R after 2.hfc_construct.R (uses hfc_constr and the
# derived prog_* / stove / fuel / roster / time-use variables).
# Outputs: logic_data, logic_summary (check x date)
#
# Author: Tanay (using Claude) · Last modified: 2026-11-05 (Yeji: new form structure)
# ==============================================================================


# ---- 1. Helper functions -----------------------------------------------------

flag_rows <- function(check, kind, issue, cond) {
  hfc_constr |>
    filter({{ cond }}) |>
    transmute(KEY, hh_id, enumerator, enumerator_key, district_key, village_key, submissiondate,
              stove_group, check = paste0("5.hfc_logic: ", check), kind, issue)
}


# ---- 2. Checks: logic ----------------------------------------------------------

logic_data <- bind_rows(
  # Retained long-survey check is soft; only requested checks are included below.
  flag_rows("duration_long", "verify", sprintf("Consented survey longer than %g min", DURATION_MAX),
            consented & survey_min > DURATION_MAX),

  # Hard checks
  flag_rows("received_multiple_stoves", "inconsistent", "Household received more than one ASCENT stove",
            received_multiple_stoves),
  flag_rows("zero_cooking_hours", "inconsistent", "A cooking member reports zero cooking hours in the last 7 days",
            n_zero_cook_hours > 0),
  flag_rows("long_cooking_hours", "inconsistent", sprintf("A cooking member reports at least %g hours in the last 7 days", COOK_HOURS_HARD_LIMIT),
            n_long_cook_hours > 0),
  flag_rows("long_firewood_collection", "inconsistent", sprintf("A member reports more than %g firewood-collection hours in the last 7 days", FIREWOOD_HOURS_HARD_LIMIT),
            n_long_firewood_hours > 0),
  flag_rows("firewood_ownership_mismatch", "inconsistent",
            "Firewood was collected but no firewood use was reported as own-collected",
            firewood_consistency_issue),

  # Soft checks
  flag_rows("used_but_not_working", "verify", "A stove used in the last 7 days is reported as not working",
            n_used_not_working > 0),
  flag_rows("male_cooking_member", "verify", "At least one male member is reported as cooking",
            n_male_cooks > 0),
  flag_rows("child_cook", "verify", sprintf("A member younger than %g cooked in the last 7 days", CHILD_COOK_AGE),
            n_child_cook > 0)

) |>
  arrange(kind, check, submissiondate)

add_flags(logic_data, detail = logic_data$issue)


# ---- 3. Summaries ------------------------------------------------------------

n_inconsistent_sub <- n_distinct(logic_data$KEY[logic_data$kind == "inconsistent"])
n_verify_sub       <- n_distinct(logic_data$KEY[logic_data$kind == "verify"])

logic_summary <- logic_data |>
  count(kind, check, issue, submissiondate) |>
  arrange(submissiondate) |>
  mutate(submissiondate = format(submissiondate)) |>
  pivot_wider(names_from = submissiondate, values_from = n, values_fill = 0) |>
  mutate(total = rowSums(across(-c(kind, check, issue))),
         pct_of_submissions = round(100 * total / nrow(hfc_constr), 1), .after = issue) |>
  add_row(kind = "inconsistent", check = "5.hfc_logic: any_inconsistent",
          issue = sprintf("Submissions with at least one inconsistency (target <%.0f%%)", 100 * LOGIC_TARGET),
          total = n_inconsistent_sub, pct_of_submissions = round(100 * n_inconsistent_sub / nrow(hfc_constr), 1)) |>
  add_row(kind = "verify", check = "5.hfc_logic: any_verify",
          issue = "Submissions with at least one answer to verify (no target; back-check list)",
          total = n_verify_sub, pct_of_submissions = round(100 * n_verify_sub / nrow(hfc_constr), 1))


# ---- 4. Export ---------------------------------------------------------------

inconsistency_data <- logic_data |> filter(kind == "inconsistent")
verify_data <- logic_data |> filter(kind == "verify")

checks_summary <- logic_summary |>
  filter(!str_detect(check, "any_(inconsistent|verify)$")) |>
  mutate(section = if_else(kind == "verify", "Soft check", "Hard check")) |>
  arrange(match(section, c("Hard check", "Soft check")), desc(total))

hfc_outputs$logic_data         <- logic_data
hfc_outputs$logic_summary      <- logic_summary
hfc_outputs$checks_summary     <- checks_summary
hfc_outputs$inconsistency_data <- inconsistency_data
hfc_outputs$verify_data        <- verify_data

message(sprintf("      %d logic flags; %d submissions inconsistent (%.1f%%), %d to verify (%.1f%%)",
                nrow(logic_data), n_inconsistent_sub, 100 * n_inconsistent_sub / nrow(hfc_constr),
                n_verify_sub, 100 * n_verify_sub / nrow(hfc_constr)))
