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

# Hard = "inconsistent", soft = "verify"; row order is the dashboard numbering
CHECK_DEFS <- tribble(
  ~check,                      ~kind,          ~issue,
  "firewood_no_source",        "inconsistent", "Use firewood but do not report buying & collecting firewoods",
  "received_multiple_stoves",  "inconsistent", "Household received more than one ASCENT stove",
  "zero_cooking_hours",        "inconsistent", "A member reports cooking for 0 hours in the last 7 days",
  "long_cooking_hours",        "inconsistent", sprintf("A member reports cooking for %g hours or more in the last 7 days", COOK_HOURS_HARD_LIMIT),
  "long_firewood_collection",  "inconsistent", sprintf("A member reports collecting firewood for %g hours or more in the last 7 days", FIREWOOD_HOURS_HARD_LIMIT),
  "used_but_not_working",      "inconsistent", "stove reported as not working is being used",
  "only_male_cook",            "verify",       "Only member reported cooking is male",
  "child_cook",                "verify",       sprintf("If listed cooking member is under %g", CHILD_COOK_AGE),
  "duration_long",             "verify",       sprintf("Survey duration is %g minutes or longer", DURATION_MAX),
  "name_not_found",            "verify",       "Customer name not found survey roaster"
)

flag_rows <- function(check, cond) {
  def <- CHECK_DEFS[CHECK_DEFS$check == check, ]
  hfc_constr |>
    filter({{ cond }}) |>
    transmute(KEY, hh_id, enumerator, enumerator_key, district_key, village_key, submissiondate,
              stove_group, check = paste0("5.hfc_logic: ", def$check), kind = def$kind, issue = def$issue)
}


# ---- 2. Checks: logic ----------------------------------------------------------

logic_data <- bind_rows(
  # Hard checks
  flag_rows("firewood_no_source", firewood_no_source),
  flag_rows("received_multiple_stoves", received_multiple_stoves),
  flag_rows("zero_cooking_hours", n_zero_cook_hours > 0),
  flag_rows("long_cooking_hours", n_long_cook_hours > 0),
  flag_rows("long_firewood_collection", n_long_firewood_hours > 0),
  flag_rows("used_but_not_working", n_used_not_working > 0),

  # Soft checks
  flag_rows("only_male_cook", only_male_cook),
  flag_rows("child_cook", n_child_cook > 0),
  flag_rows("duration_long", consented & survey_min > DURATION_MAX),
  flag_rows("name_not_found", name_not_found %in% TRUE)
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
