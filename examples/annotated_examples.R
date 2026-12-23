##############################################################################
# Supplementary Code: annotated BEFORE and AFTER excerpts for Examples 1-6
# "Silent Failures in EHR Research Pipelines: Six Examples from a
#  Restricted-Access Cloud Workbench"
#
# IMPORTANT: this file documents the failure-producing (BEFORE) and corrected
# (AFTER) code. It is not a runnable pipeline: the excerpts depend on upstream
# objects (a connected data warehouse, a constructed cohort, earlier stages)
# that exist only inside the two source analyses. The assertion functions that
# the AFTER excerpts call are in R/verification_gates.R and ARE runnable;
# their synthetic-data tests are in tests/run_tests.R.
# Example numbers follow the revised manuscript.
##############################################################################
source("R/verification_gates.R")


##############################################################################
# EXAMPLE 1: Ephemeral session state (State and provenance; platform-specific)
##############################################################################
# BEFORE: stages referenced earlier objects with no check that they were
# current after a reconnect. The first revision only printed existence:
#
#   for (obj in required) message(obj, " exists: ", exists(obj))
#
# That does not stop execution, and it passes for a stale object. In a later
# incident, older versions of three analysis objects (529 to 540 rows) were
# still present and passed, while the correct versions held 2,623 to 2,660 rows.
#
# AFTER: the producing stage records a manifest; the consuming stage asserts
# identity (row count and content hash) and the expected population.

# --- end of the stage that builds the cohort ---
write_stage_manifest("build_cohort",
                     c("cohort_with_history", "ids_excl_cvd", "ids_excl_hf",
                       "ids_excl_esrd", "ids_excl_pregnancy"))

# --- start of the stage that uses them (stops if anything is missing or stale) ---
assert_stage_inputs("build_cohort",
                    c("cohort_with_history", "ids_excl_cvd", "ids_excl_hf",
                      "ids_excl_esrd", "ids_excl_pregnancy"))
final_cohort <- cohort_with_history %>%
  filter(!person_id %in% c(ids_excl_cvd, ids_excl_hf, ids_excl_esrd, ids_excl_pregnancy))


##############################################################################
# EXAMPLE 2: Stale distributed artifact (State and provenance; platform-specific)
##############################################################################
# BEFORE: a later stage re-derived the scratch-table reference without
# re-running the upload, so the join used an earlier, smaller cohort.
#
#   cohort_ref <- glue("{billing_project}.{scratch_dataset_id}.tmp_ckm_cohort_stage1")
#
# AFTER: compare the remote table with the local cohort immediately before use.

remote_n   <- dbGetQuery(bq_con, glue("SELECT COUNT(*) AS n FROM `{cohort_ref}`"))$n
remote_ids <- dbGetQuery(bq_con, glue("SELECT COUNT(DISTINCT person_id) AS n FROM `{cohort_ref}`"))$n
assert_remote_fresh(cohort, remote_n, remote_ids, label = "cohort_ref scratch table")


##############################################################################
# EXAMPLE 3: Field representation and schema assumptions (Inputs and external code)
##############################################################################
# BEFORE 3a: free-text patterns applied to vocabulary-coded values; every
# branch failed to match and income_group was missing for all respondents.
#
#   income_group = case_when(
#     grepl("75,000 to 99,999|100,000 to 149,999", income_answer) ~ "High (>$75k)", ...)
#   # income_answer actually held values such as "AnnualIncome_75k100k".
#
# BEFORE 3b: a field name that does not exist in the data release. The query
# was valid and returned zero rows.
#
#   filter(observation_source_value == "Education_EducationLevel")
#
# AFTER: inspect raw values and field names, then assert.

income_vocab <- c("AnnualIncome_less10k", "AnnualIncome_10k25k", "AnnualIncome_25k35k",
                  "AnnualIncome_35k50k", "AnnualIncome_50k75k", "AnnualIncome_75k100k",
                  "AnnualIncome_100k150k", "AnnualIncome_150k200k", "AnnualIncome_more200k",
                  "PMI_Skip", "PMI_PreferNotToAnswer", "PMI_DontKnow")
assert_known_vocabulary(income_raw$income_answer, income_vocab, "income_answer")

income_raw <- income_raw %>%
  mutate(income_group = case_when(
    income_answer %in% c("AnnualIncome_less10k", "AnnualIncome_10k25k", "AnnualIncome_25k35k") ~ "Low (<$35k)",
    income_answer %in% c("AnnualIncome_35k50k", "AnnualIncome_50k75k") ~ "Middle ($35k-$75k)",
    income_answer %in% c("AnnualIncome_75k100k", "AnnualIncome_100k150k",
                         "AnnualIncome_150k200k", "AnnualIncome_more200k") ~ "High (>$75k)",
    TRUE ~ NA_character_))
assert_nonmissing_share(income_raw$income_group, min_share = 0.5, label = "income_group")
# (min_share is set from the raw tabulation of the actual data, not guessed.)

assert_fields_present(unique(ses_raw$observation_source_value),
                      c("EducationLevel_HighestGrade"), "education query")
education_raw <- ses_raw %>%
  filter(observation_source_value == "EducationLevel_HighestGrade") %>%
  select(person_id, education_answer = value_source_value) %>%
  distinct(person_id, .keep_all = TRUE)
assert_nrow_at_least(education_raw, 1, "education_raw")


##############################################################################
# EXAMPLE 4: Invocation-dependent third-party output (Inputs and external code)
##############################################################################
# BEFORE: extraction validated under one calling pattern, reused under another.
# With time = "10yr" the returned object has no $risk_est_10yr element, so
# every extracted field was NULL and tibble() silently dropped the columns.
#
#   prevent_total_cvd = res$risk_est_10yr$total_cvd
#
# AFTER: extract from the structure actually returned, then assert the result
# and run a known-answer test for every call signature used in production.

scores <- tibble(
  person_id             = person_id,
  prevent_total_cvd     = res$total_cvd,
  prevent_ascvd         = res$ascvd,
  prevent_heart_failure = res$heart_failure,
  prevent_chd           = res$chd,
  prevent_stroke        = res$stroke)
assert_columns_valid(scores, c("prevent_total_cvd", "prevent_ascvd", "prevent_heart_failure",
                               "prevent_chd", "prevent_stroke"), label = "PREVENT output")

# Known-answer test (once per call signature; `reference_input` is a fixed,
# synthetic reference person and `expected_total_cvd` was recorded from the
# validated call):
#   assert_known_answer(function(x) as.list(estimate_risk(x, time = "10yr")),
#                       reference_input, c(total_cvd = expected_total_cvd),
#                       label = "PREVENT time = '10yr'")


##############################################################################
# EXAMPLE 5: Figure values disconnected from verified results (Results to report)
##############################################################################
# BEFORE: plotted values were typed into the figure code.
#
#   forest_data <- tibble(group = c(...), hr = c(2.86, 2.25, 2.77, 2.09), ...)
#
# AFTER: build plot data from the result object, then reconcile before saving.

forest_data <- fg_hr_table_final %>%
  filter(term %in% c("income_groupLow (<$35k)", "income_groupMiddle ($35k-$75k)")) %>%
  mutate(income_label = if_else(grepl("Low", term), "Low income", "Middle income"),
         group = paste0(income_label, " (", tolower(model), ")")) %>%
  select(term, group, hr, ci_low, ci_high, model)
assert_plot_matches(forest_data, fg_hr_table_final, by = "term",
                    cols = c("hr", "ci_low", "ci_high"), label = "forest plot")


##############################################################################
# EXAMPLE 6: Correct number, wrong outcome (Results to report)
##############################################################################
# BEFORE: the manuscript attributed the broadened-outcome count (44) to the
# narrower ASCVD-only sensitivity outcome (24). Both numbers were real.
#
# AFTER: counts come from named objects and the expected set relationship is
# asserted. Observed in the source analysis: 24 ASCVD-only events, all within
# the 44 broadened events, 20 heart-failure-only additions.

broadened_event_ids  <- eval_cohort_prevent_valid %>% filter(outcome_status == 1) %>% pull(person_id)
ascvd_only_event_ids <- eval_cohort_ascvd_valid %>% filter(ascvd_outcome_status == 1) %>% pull(person_id)
assert_subset(ascvd_only_event_ids, broadened_event_ids, "ASCVD-only outcome")
n_broadened  <- report_count(broadened_event_ids)    # use these in the text, never typed numbers
n_ascvd_only <- report_count(ascvd_only_event_ids)
