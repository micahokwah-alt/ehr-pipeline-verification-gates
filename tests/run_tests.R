# Synthetic-data tests for verification_gates.R. No participant-level data.
# Run from the repository root:  Rscript tests/run_tests.R
source("R/verification_gates.R")
passed <- 0L; failed <- 0L
expect_stop <- function(expr, label) {
  r <- tryCatch({ force(expr); "no error" }, error = function(e) "stopped")
  if (r == "stopped") passed <<- passed + 1L else { failed <<- failed + 1L; cat("FAIL (should stop):", label, "\n") }
}
expect_ok <- function(expr, label) {
  r <- tryCatch({ force(expr); "ok" }, error = function(e) conditionMessage(e))
  if (identical(r, "ok")) passed <<- passed + 1L else { failed <<- failed + 1L; cat("FAIL (should pass):", label, "-", r, "\n") }
}
mf <- tempfile(fileext = ".rds")

# Example 1: missing object, same-name stale object, differently named stale object
cohort <- data.frame(person_id = 1:2660, x = rnorm(2660))
write_stage_manifest("build_cohort", "cohort", path = mf)
expect_ok(assert_stage_inputs("build_cohort", "cohort", path = mf, expected_n = c(cohort = 2660)), "current object passes")
cohort_stale <- cohort[1:540, ]
cohort_backup <- cohort; rm(cohort)
expect_stop(assert_stage_inputs("build_cohort", "cohort", path = mf), "missing object stops")
cohort <- cohort_stale                       # same name, stale content
expect_stop(assert_stage_inputs("build_cohort", "cohort", path = mf), "same-name stale object stops")
cohort <- cohort_backup; cohort$x[1] <- cohort$x[1] + 1   # same size, changed content
expect_stop(assert_stage_inputs("build_cohort", "cohort", path = mf), "changed content stops")
cohort <- cohort_backup
expect_stop(assert_stage_inputs("build_cohort", "cohort", path = mf, expected_n = c(cohort = 2623)), "wrong expected population stops")
# exists() alone would have passed the stale object:
cohort <- cohort_stale
stopifnot(exists("cohort"))

# Example 2: stale remote table
local <- data.frame(person_id = 1:3000)
expect_stop(assert_remote_fresh(local, remote_n = 1000, remote_distinct_ids = 1000), "stale remote count stops")
expect_stop(assert_remote_fresh(local, remote_n = 3000, remote_distinct_ids = 2999), "distinct id mismatch stops")
expect_ok(assert_remote_fresh(local, remote_n = 3000, remote_distinct_ids = 3000), "fresh remote passes")

# Example 3: coded values read as free text; zero-row query
raw_income <- c("AnnualIncome_75k100k", "AnnualIncome_less10k", "PMI_Skip", NA)
vocab <- c("AnnualIncome_less10k", "AnnualIncome_75k100k", "PMI_Skip")
expect_ok(assert_known_vocabulary(raw_income, vocab, "income"), "known vocabulary passes")
expect_stop(assert_known_vocabulary(c(raw_income, "75,000 to 99,999"), vocab, "income"), "unknown value stops")
free_text_map <- ifelse(grepl("75,000 to 99,999", raw_income), "High", NA)   # the failed mapping
expect_stop(assert_nonmissing_share(free_text_map, 0.5, "income_group"), "100% missing after mapping stops")
expect_stop(assert_nrow_at_least(data.frame(), 1, "education query"), "zero rows stops")
expect_stop(assert_fields_present(c("a", "b"), c("a", "Education_EducationLevel"), "education query"), "absent field stops")

# Example 4: dropped columns and out-of-range values
only_id <- data.frame(person_id = 1:5)
expect_stop(assert_columns_valid(only_id, c("prevent_total_cvd")), "dropped column stops")
bad <- data.frame(prevent_total_cvd = c(0.1, 1.4))
expect_stop(assert_columns_valid(bad, "prevent_total_cvd"), "out-of-range value stops")
ok  <- data.frame(prevent_total_cvd = c(0.1, 0.2))
expect_ok(assert_columns_valid(ok, "prevent_total_cvd"), "valid column passes")
good_fn <- function(x) c(total_cvd = 0.0421)
null_fn <- function(x) list(risk_est_10yr = NULL)
expect_ok(assert_known_answer(good_fn, NULL, c(total_cvd = 0.0421)), "known answer passes")
expect_stop(assert_known_answer(function(x) c(total_cvd = 0.05), NULL, c(total_cvd = 0.0421)), "wrong value stops")
expect_stop(assert_known_answer(function(x) c(other = 1), NULL, c(total_cvd = 0.0421)), "absent element stops")

# Example 5: figure values drifted from the result object
res  <- data.frame(group = c("Low", "Middle"), hr = c(2.09, 2.77))
typed <- data.frame(group = c("Low", "Middle"), hr = c(2.25, 2.86))
expect_stop(assert_plot_matches(typed, res, by = "group", cols = "hr"), "typed drifted values stop")
expect_ok(assert_plot_matches(res, res, by = "group", cols = "hr"), "values from result object pass")

# Example 6: subset relationship and counts
broad  <- 1:44
narrow <- 1:24
expect_ok(assert_subset(narrow, broad), "true subset passes")
expect_stop(assert_subset(c(narrow, 99), broad), "non-subset stops")
stopifnot(report_count(broad) == "44", report_count(narrow) == "24")

cat(sprintf("%d passed, %d failed\n", passed, failed))
if (failed > 0) quit(status = 1)
