# Verification gates for EHR research pipelines

Supplementary code for "Silent Failures in EHR Research Pipelines: Six Examples from a Restricted-Access Cloud Workbench" (Applied Clinical Informatics).

- `R/verification_gates.R`: assertion functions that stop execution when a check fails (identity of session objects, freshness of remote tables, raw-value vocabularies, external-function output, figure-to-result reconciliation, set relationships between outcomes).
- `tests/run_tests.R`: tests on synthetic data. Run `Rscript tests/run_tests.R` from the repository root. Requires R and the `digest` package.
- `examples/annotated_examples.R`: BEFORE and AFTER excerpts for Examples 1 to 6. Documentary, not runnable, because it depends on the source analyses' own objects.

No participant-level data are included, and none should be added. Error messages report counts and category labels only.
