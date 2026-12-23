##############################################################################
# verification_gates.R
# Assertion functions that STOP execution when a pipeline check fails.
# Supports the manuscript "Silent Failures in EHR Research Pipelines: Six
# Examples from a Restricted-Access Cloud Workbench" (Examples 1 to 6).
#
# Design rules
#   1. Fail loudly: every failed check calls stop(); nothing here only prints.
#   2. Test identity and content, not existence.
#   3. Contain no participant-level data. Error messages report counts and
#      category labels only, never participant-level values.
#
# Dependency: digest (for content hashes). Everything else is base R.
##############################################################################

.fail <- function(fmt, ...) stop(sprintf(fmt, ...), call. = FALSE)

##### Example 1: session state ###############################################

# Fingerprint of an object: class, size and content hash.
object_fingerprint <- function(x) {
  list(
    class = class(x)[1],
    nrow  = if (is.data.frame(x)) nrow(x) else length(x),
    hash  = digest::digest(x, algo = "xxhash64")
  )
}

# Call at the END of a stage to record what the stage produced.
write_stage_manifest <- function(stage, objs, path = "stage_manifest.rds",
                                 env = parent.frame()) {
  manifest <- if (file.exists(path)) readRDS(path) else list()
  manifest[[stage]] <- lapply(stats::setNames(objs, objs), function(nm) {
    if (!exists(nm, envir = env, inherits = FALSE))
      .fail("write_stage_manifest: object '%s' not found at the end of stage '%s'.", nm, stage)
    object_fingerprint(get(nm, envir = env, inherits = FALSE))
  })
  saveRDS(manifest, path)
  invisible(manifest)
}

# Call at the START of the next stage. Stops if an object is missing, or if a
# same-named or differently named stale object differs from what the producing
# stage recorded. `expected_n` optionally pins row counts to the expected
# population, e.g. c(final_cohort = 2660).
assert_stage_inputs <- function(stage, objs, path = "stage_manifest.rds",
                                expected_n = NULL, env = parent.frame()) {
  if (!file.exists(path))
    .fail("assert_stage_inputs: no manifest at '%s'. Re-run stage '%s'.", path, stage)
  m <- readRDS(path)[[stage]]
  if (is.null(m)) .fail("assert_stage_inputs: no manifest entry for stage '%s'.", stage)
  for (nm in objs) {
    if (!exists(nm, envir = env, inherits = FALSE))
      .fail("Required object '%s' is missing from this session. Re-run stage '%s'.", nm, stage)
    if (is.null(m[[nm]]))
      .fail("Object '%s' has no manifest entry for stage '%s'.", nm, stage)
    fp <- object_fingerprint(get(nm, envir = env, inherits = FALSE))
    if (fp$nrow != m[[nm]]$nrow)
      .fail("Object '%s' has %d rows but stage '%s' produced %d. It is stale or wrong.",
            nm, fp$nrow, stage, m[[nm]]$nrow)
    if (!identical(fp$hash, m[[nm]]$hash))
      .fail("Object '%s' has the expected size but its content differs from what stage '%s' produced.",
            nm, stage)
  }
  if (!is.null(expected_n)) {
    for (nm in names(expected_n)) {
      if (!exists(nm, envir = env, inherits = FALSE))
        .fail("Required object '%s' is missing from this session.", nm)
      n <- NROW(get(nm, envir = env, inherits = FALSE))
      if (n != expected_n[[nm]])
        .fail("Object '%s' has %d rows; the expected population has %d.", nm, n, expected_n[[nm]])
    }
  }
  invisible(TRUE)
}

##### Example 2: stale remote table ##########################################

# `remote_n` and `remote_distinct_ids` come from the caller's own queries, e.g.
#   n   <- DBI::dbGetQuery(con, glue("SELECT COUNT(*) AS n FROM `{ref}`"))$n
#   ids <- DBI::dbGetQuery(con, glue("SELECT COUNT(DISTINCT person_id) AS n FROM `{ref}`"))$n
assert_remote_fresh <- function(local, remote_n, remote_distinct_ids = NULL,
                                id_col = "person_id", label = "remote table") {
  if (!is.data.frame(local) || !id_col %in% names(local))
    .fail("assert_remote_fresh: local cohort must be a data frame with column '%s'.", id_col)
  if (remote_n != nrow(local))
    .fail("%s has %d rows but the current local cohort has %d. Refresh the remote table before any join.",
          label, remote_n, nrow(local))
  if (!is.null(remote_distinct_ids) && remote_distinct_ids != length(unique(local[[id_col]])))
    .fail("%s has %d distinct '%s' values but the local cohort has %d.",
          label, remote_distinct_ids, id_col, length(unique(local[[id_col]])))
  invisible(TRUE)
}

##### Example 3: raw input representation ####################################

assert_fields_present <- function(available, required, label = "query") {
  missing_fields <- setdiff(required, available)
  if (length(missing_fields))
    .fail("%s: field(s) not present in the data: %s", label, paste(missing_fields, collapse = ", "))
  invisible(TRUE)
}

assert_nrow_at_least <- function(df, n = 1, label = "extraction") {
  if (NROW(df) < n) .fail("%s returned %d rows; at least %d expected.", label, NROW(df), n)
  invisible(TRUE)
}

# Every non-missing raw value must belong to a declared vocabulary
# (mapped categories plus explicit skip codes).
assert_known_vocabulary <- function(x, allowed, label = "variable") {
  vals <- unique(as.character(x[!is.na(x)]))
  unknown <- setdiff(vals, allowed)
  if (length(unknown)) {
    shown <- paste(utils::head(unknown, 5), collapse = ", ")
    .fail("%s: %d raw value(s) are outside the declared vocabulary (first: %s).",
          label, length(unknown), shown)
  }
  invisible(TRUE)
}

# After mapping, the share of non-missing values must reach a stated minimum.
assert_nonmissing_share <- function(x, min_share, label = "variable") {
  share <- mean(!is.na(x))
  if (is.nan(share) || share < min_share)
    .fail("%s: only %.1f%% non-missing after mapping; at least %.1f%% expected.",
          label, 100 * ifelse(is.nan(share), 0, share), 100 * min_share)
  invisible(TRUE)
}

##### Example 4: external function output ####################################

# Required columns must exist, be numeric, not be entirely missing, and lie in range.
assert_columns_valid <- function(df, cols, lower = 0, upper = 1, label = "external output") {
  absent <- setdiff(cols, names(df))
  if (length(absent))
    .fail("%s: required column(s) absent: %s", label, paste(absent, collapse = ", "))
  for (cl in cols) {
    v <- df[[cl]]
    if (!is.numeric(v))       .fail("%s: column '%s' is not numeric.", label, cl)
    if (all(is.na(v)))        .fail("%s: column '%s' is entirely missing.", label, cl)
    if (any(v < lower | v > upper, na.rm = TRUE))
      .fail("%s: column '%s' has values outside [%g, %g].", label, cl, lower, upper)
  }
  invisible(TRUE)
}

# Known-answer test for one call signature. `fn` takes `input` and returns a
# named numeric vector or one-row data frame; `expected` is a named numeric
# vector recorded from the validated call. Run once per distinct call
# signature used in production.
assert_known_answer <- function(fn, input, expected, tol = 1e-6, label = "external function") {
  out <- fn(input)
  out <- if (is.data.frame(out)) unlist(out[1, , drop = TRUE]) else out
  for (nm in names(expected)) {
    if (is.null(out) || !nm %in% names(out) || is.null(out[[nm]]))
      .fail("%s: expected output element '%s' is absent.", label, nm)
    if (!is.finite(out[[nm]]) || abs(out[[nm]] - expected[[nm]]) > tol)
      .fail("%s: '%s' = %s, expected %s (tolerance %g).", label, nm,
            format(out[[nm]]), format(expected[[nm]]), tol)
  }
  invisible(TRUE)
}

##### Example 5: figures ######################################################

# Plot data must equal the verified result object. Build plot data FROM the
# result object, then call this immediately before saving the figure.
assert_plot_matches <- function(plot_df, result_df, by, cols, tol = 1e-8, label = "figure") {
  if (nrow(plot_df) == 0) .fail("%s: plot data are empty.", label)
  merged <- merge(plot_df, result_df, by = by, suffixes = c(".plot", ".result"))
  if (nrow(merged) != nrow(plot_df))
    .fail("%s: %d plotted row(s) not found in the result object.", label, nrow(plot_df) - nrow(merged))
  for (cl in cols) {
    d <- abs(merged[[paste0(cl, ".plot")]] - merged[[paste0(cl, ".result")]])
    if (any(is.na(d) | d > tol))
      .fail("%s: plotted '%s' differs from the result object.", label, cl)
  }
  invisible(TRUE)
}

##### Example 6: counts and set relationships ################################

assert_subset <- function(narrow_ids, broad_ids, label = "narrow outcome") {
  stray <- setdiff(unique(narrow_ids), unique(broad_ids))
  if (length(stray))
    .fail("%s: %d id(s) are not in the broader outcome set.", label, length(stray))
  invisible(TRUE)
}

# Reported counts come from named objects, never typed. In an R Markdown or
# Quarto manuscript, cite them inline, e.g. `r report_count(ascvd_only_event_ids)`.
report_count <- function(ids) {
  format(length(unique(ids)), big.mark = ",")
}
