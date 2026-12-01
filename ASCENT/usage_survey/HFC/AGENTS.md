# Clean cooking usage survey HFC: agent instructions

High-frequency checks for the **ASCENT clean cooking usage survey** (Ci-Dev): about 1,000
beneficiary households with LPG, PAYG smart LPG or electric pressure cooker (EPC) stoves. Same
structure and conventions as the EAQIP midline HFC (`RCT_data/midline/HFC/AGENTS.md`): read that
file for the shared rules on privacy, paths, coding style and testing.

Author: Tanay (using Claude) ?? Last modified: 2026-11-05 (Yeji: updated to the 2026-11-04 form revision)

## Rules (in addition to the root CLAUDE.md)

- Code only in this repo. Data, outputs, figures and tables live in the shared OneDrive folder
  `ASCENT_clean_cooking` (`SHARED_ASCENT_CC` in `PATHS.R`). Never write data into the repo.
- All paths and the run mode come from `scripts/hfc_config.R`. No script builds its own paths.
- Logic flags are soft. "inconsistent" flags count toward the <5% target; "verify" flags are
  plausible answers (e.g. program stove never used) that feed the back-check list. Do not turn
  them into form constraints or tighten them without asking.
- Do not change a parameter definition in `9.hfc_usage.R` without asking: the report uses the
  same definitions.

## Run

From the repo root (Tanay: `C:\Program Files\R\R-4.4.1\bin\x64\Rscript.exe`; Yeji: see root CLAUDE.md):

```
Rscript ASCENT/usage_survey/HFC/scripts/0.hfc_deidentify.R   # test mode only: synthetic export + preload -> deidentified
Rscript ASCENT/usage_survey/HFC/scripts/1.hfc_main.R         # checks, dashboard, usage preview
Rscript ASCENT/usage_survey/HFC/scripts/11.hfc_backcheck.R   # call list (identified; core team only)
Rscript ASCENT/usage_survey/HFC/test/run_test.R              # end-to-end test on synthetic data
```

Mode: `HFC_MODE_DEFAULT` in `hfc_config.R` (`test`, `pilot`, `live`). Before going live, set
`fieldwork_start` for the mode and confirm the TBDs below.

## Folders (OneDrive `ASCENT_clean_cooking/`)

| Path | Contents | Shared with |
|---|---|---|
| `questionnaires/clean_cooking_questionnaire_YYMMDD.xlsx` | The one active form (older ones in `archive/`) | core team |
| `datawork/HFC/data/` | Raw SurveyCTO export `LPG_usage_survey_WIDE_YYMMDD.csv` (one active) | core team |
| `questionnaires/preload/pilot/` | Current pilot `household_head.csv`, `scope_villages.csv`, `stove_type.csv`; pilot enumerator list is in a dated snapshot | core team |
| `questionnaires/preload/main/261130-preloads/` | Live `enumerator_list.csv`, `household_head.csv`, `scope_villages.csv`, `stove_type.csv` | core team |
| `datawork/HFC/test/synthetic_data/preload/` | Synthetic test preload files | core team |
| `datawork/HFC/test/deidentified/` | Output of script 0; test-mode input to scripts 2-10 | core team |
| `datawork/HFC/output/` | `hfc_constr.xlsx`, dashboard, `usage_params.csv`, `checks/` (flags, back-check lists) | core team |
| `share/main/` | Current dashboard (deidentified) | survey firm |
| `datawork/HFC/test/`, `pilot/`, `share/test/` | Same layout for test and pilot | core team |
| `report/` | Overleaf report skeleton; exhibits written by the analysis scripts | core team |

## Strata and key definitions

- Stratum = preload stove type (`stove_type.csv`, `stove_type_code`): 1 LPG, 2 LPG PAYG, 3 EPC.
  The sample is also stratified by `stove_year` (2025, 2026); see
  `ASCENT/usage_survey/preload/3.preload.R`.
- Submissions = each SurveyCTO wide row whose `SubmissionDate` falls within the mode's survey window.
- Complete = located = 1, consented = 1, and `finish = 1`. A duplicate or not-observed answer does not remove completion.
- Duplicate = more than one submission for the same nonmissing `hh_id`, regardless of locate, consent,
  finish, observation, or stove answer.
- Operational days per year = program stove `days_used_7d` x 365/7 (0 if not used; no seasonality in the form).
- Primary stove = the program stove has the highest `cooking_share` among stoves used in the last 7 days (ties count).
- Decisions behind these definitions, and the check list: `README.md`, "Decision log".

## Form structure (2026-11-04 revision)

- Roster: `A1_1` members, repeat `hh_roster` (`rel_to_hhh`, `member_gender`, `member_dob`, `member_age`; names and
  DOB are dropped by `0.hfc_deidentify.R`).
- Stoves: repeat `stove_loop` (one instance per `stoves_used`), with the **nested** repeat `stove_fuel_loop`
  (one instance per `stove_fuels`). WIDE columns: `<field>_<stove>` and `<field>_<stove>_<fuel>`.
- Time use: `members_cooking` -> repeat `cooking_time_loop` (`cooking_hours_7d`); `members_firewood` -> repeat
  `firewood_time_loop` (`firewood_hours_7d`).
- Repeat columns are read at their exact depth (`rep_cols()` / `rep_long()` in `2.hfc_construct.R`), so
  SurveyCTO's 0/1 columns per `select_multiple` choice are ignored. Confirm the naming on the first pilot export.

## TBD before live

- `fieldwork_start` for pilot and live (`hfc_config.R`); `DURATION_MIN` / `DURATION_MAX` / `CHILD_COOK_AGE` from the pilot (`1.hfc_main.R`).
- Form `settings` version must be numeric (currently `261104_activity_first_timeuse`; the HFC warns).
- Production enumerator list name (the form searches `test_enumerators`).
- Contact column names in `household_head.csv` (`CONTACT_COLS` in `11.hfc_backcheck.R`).
- Form `pull_stovetype` (survey sheet, row 36, column K) must read `stove_type` instead of
  `beneficiary-list-intermediate`, and `stove_type.csv` must be attached to the form in SurveyCTO.
- Where the shared folder appears on Yeji's machine (`SHARED_ASCENT_CC` in `PATHS.R`).

## Known pilot and remaining live items
- Pilot fieldwork starts 2026-11-21; live/main starts 2026-11-30. Submissions before Nov 21 are excluded; Nov 21-29 are pilot, and Nov 30 onward are main.
- Pilot and live read raw SurveyCTO exports and source preloads directly; de-identification is only used for synthetic test mode.
- Pilot DURATION_MIN, DURATION_MAX, and CHILD_COOK_AGE are provisional (`10`, `60`, `10`); confirm from pilot before live.
- Pilot runs use the current 261129 questionnaire (`2611290923`); the pilot export may contain submissions from earlier form versions.
- Pilot enumerator preload: `11-24-preloads/enumerator_list.csv`; live enumerator preload: `261130-preloads/enumerator_list.csv`.
- Raw household contact columns: `hh_head_name`, `phone_clean`, `phone2_clean`; these names must be confirmed for live refreshes.
- Program stove type comes from the preload pulls: prefer `pull_stovetype_en`, falling back to `pull_stovetype`; normalize either to stove codes 1/2/3. Both fields should read `stove_type.csv`, attached to the form.
- `SHARED_ASCENT_CC` is set in `PATHS.R` for the current machine.

## Rules
- Submissions: each row of the SurveyCTO WIDE export in the mode's survey window. Count daily submissions by `SubmissionDate`, not `starttime` or `endtime`.
- Duplicates: convert `hh_id` to character and exclude missing/blank IDs; within the mode's survey window, an `hh_id` with more than one submission is duplicate, regardless of locate, consent, finish, observation, or stove answers.
- Completed: `locate = 1` and `consent = 1` and `finish = 1`. Neither not-observed stove status nor duplicate status removes a household from completion.

## HFC sheets 
S1 Dashboard:
S2 Enumerator check: Enumerator code, name, total days worked,
total number of submissions,
total completion, average complete per day,  
not-located, not consented, n-duplicates, not finished, hard checks, soft checks (columns for each of the check criteria), daily breakdown of completed surveys

SX: Treatment data (in this case stove_type): Treatment 
Target per treatment,
Total submissions,
Total completed
Completed / target * 100 (not including data quality related attrition) 
Treatment specific key variables (in this clean cooking, include how many confirmed 'ascent_confirm' the stove received among completed surveys) 

SX District_data: District ID, name
Target sample size,
Total submissions , Total completion, Total completed / total target * 100, 
Daily completion breakdown, 
Total summation row 

SX Village_data: District, sector, cell, village names
Village_key
Treatment assignment
Target per village
Total submissions, total completion, 
Completion / target rate 
Daily breakdown of completion 

SX duplicates: (sort it by submission date and hhid) Submission date (calender date and don't include the time of submission),
SurveyKEY (IMP), since this is hhid duplicate, hh_id alone cannot identify the specific entry, 
hh_id, village, cell, sector, district, (good to have it in small to bigger scale), Enumerator code & name, 
Number of duplicates 

SX not_reached: (remove not_located and replace with this instead) (sort it by submission date and hhid) Submission date (calender date and don't include the time of submission),
SurveyKEY (IMP), since this is hhid duplicate, hh_id alone cannot identify the specific entry, 
hh_id, village, cell, sector, district, (good to have it in small to bigger scale), Enumerator code & name, not_reached and comment

SX not_consented :(sort it by submission date and hhid) Submission date (calender date and don't include the time of submission),
SurveyKEY (IMP), since this is hhid duplicate, hh_id alone cannot identify the specific entry, 
hh_id, village, cell, sector, district, (good to have it in small to bigger scale), Enumerator code & name,  not_consented (no_consent_reason)

SX hard checks: (for the first draft, soft check = inconsistent and hard check = verify is in same sheet called logic_data and logic_summary. Make this into three. checks_summary (with verify on top and inconsistent in bottom, and inconsistency_data and verify_data))
Program stove not among the stoves used in the last 30 days
A member collected firewood but no stove uses firewood
A stove used in the last 7 days is reported as not working
A member younger than 10 cooked in the last 7 days
Submissions with at least one answer to verify (no target; back-check list)

SX: usage_param: preliminary, unweighted means for consented households. One household is used once by selecting the first consented submission. The sheet shows stove confirmation, 7-day stove use, 7-day days and events, cooking-share midpoint, primary-stove status, annualized operational days, traditional-stove stacking, and observed usability. It is monitoring only, not the report estimate.

SX: duration_date: submission, survey duration, module stamp duration, and negative-duration checks. Module duration is the difference between module start/end stamps in minutes.

SX: outlier_data: pooled repeat-field values are tested with log(1+x) plus/minus 3 SD limits. Fuel quantity and spending are grouped by fuel and, for quantity, fuel unit so unlike units are not mixed. This supports review, not automatic cleaning.

SX: desc_stat: key variables among consented submissions. Yes/no choices show percentage yes; numeric variables show mean/SD/min/median/max and stove-stratum breakdown. Relevance text shows who the form asks.

SX: desc_cat_data: frequencies of every static choice field across submissions, including -77/-88. Select-multiple fields are split into selected codes. Counts and percentages show distribution overall and by preload stove stratum.

SX: stove_use: first consented submission per household; counts stove types used in the last 30 and 7 days. Used in 30 days means any reported stove instance; used in 7 days requires days_used_7d > 0.











