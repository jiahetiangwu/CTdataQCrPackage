# CTdataQCrPackage — Testing and Evaluation

Reproducible quality-control testing for three SDTM domains: **Demographics (DM)**, **Adverse Events (AE)**, and **Laboratory Test Results (LB)**.

This repository brings together public example data, documented error injections, detailed QC reports, performance evaluation, and automated tests. The workflows compare package findings with independently defined expected rule violations. QC leaves the input data unchanged and reports findings for review.

The original CTdataQCrPackage is an **external dependency**, supplied separately. This delivery contains our testing workflows, data, reports, and verification records.

## Start here

You can review the saved results without installing R.

| What would you like to see? | Open |
| --- | --- |
| Overall results | [Performance comparison](00_summary/Comparison_Summary.csv) |
| Detailed QC reports | [5% report](02_experiments/5pct/QC_Report.xlsx) · [10% report](02_experiments/10pct/QC_Report.xlsx) |
| Exactly what was changed | [5% injection audit](02_experiments/5pct/Injection_Audit.xlsx) · [10% injection audit](02_experiments/10pct/Injection_Audit.xlsx) |
| Rule coverage | [Coverage comparison](00_summary/Rule_Coverage_Comparison.csv) · [27-rule injection coverage](03_supplementary/Rule_Injection_Coverage_27.csv) |
| Automated test results | [137 interface tests](04_tests/Extended_Unit_Test_Results.csv) · [Function coverage](04_tests/Function_By_Category_Coverage.csv) |
| Standards verification | [Audit summary](05_standards/Metadata_Audit_Summary.json) · [Official sources](05_standards/Official_Source_Provenance.csv) |

Each injection audit records the original subject, domain, row, variable, original value, replacement value, and reason for the change. The corresponding `changes_and_detection.csv` files provide these details in a machine-readable format, together with their links to QC findings.

## Evaluation results

| Scenario | True positives | False positives | False negatives | Precision / Recall / F1 |
| --- | ---: | ---: | ---: | --- |
| 5% main experiment | 3,170 | 0 | 0 | 100% / 100% / 100% |
| 10% main experiment | 6,538 | 0 | 0 | 100% / 100% / 100% |

Injection rates describe the proportion of deliberately edited original rows **within each domain**, rounded to whole rows. Multiple changes to one row count once. Expected rule violations are counted separately because one change can trigger several rules.

### Supplementary checks

Three additional checks were run separately from the main experiments:

- **GEN01 — Missing required column: PASS.** We removed the `SUBJID` column from a copy of the DM data. We expected one GEN01 finding. The package reported exactly that finding, with no other new findings. This is a column-level check, so it is outside the row-based injection rate.
- **LB02 — Result present for a test marked NOT DONE: PASS.** The source LB data do not contain `LBSTAT`. We first prepared a passing control by adding that column, marking one test as `NOT DONE`, and clearing its result fields. We then set `LBORRES` to `85`. We expected one LB02 finding; the package reported exactly that finding, with no other new findings. The [control preparation log](03_supplementary/LB02_NOT_DONE_WITH_RESULT/Control_Preparation_Log.csv) records the setup separately from the injection.
- **Valid age change — Negative control: PASS.** We changed age from 63 to 64, which remains valid under the selected rules. **Expected new findings: 0. Observed new findings: 0.** No rule violations were expected or reported, so precision, recall, and F1 are undefined for this check.

The 5% main experiment covers **21 of 27 rule templates**. The 10% main experiment covers **25 of 27**. The separate GEN01 and LB02 checks cover the two remaining templates, giving **27/27 coverage across the combined 10% test suite**. These supplementary checks and their control preparation are excluded from the main 10% injection rate.

The original reference data produce **20,660 findings** under the selected rule profile. Detailed QC reports include these findings; performance metrics exclude the unchanged baseline findings. Injected targets were checked for zero overlap with baseline finding keys.

**These results describe the specified controlled experiments.** They do not establish accuracy across all clinical datasets or all possible data errors. The two main experiments use different seeds and error mixtures, so they are not a paired comparison of injection rate alone.

## Reproduce the results

### 1. Install the R dependencies

The workflows were validated with **R 4.2.1**. Install the following packages in your R environment:

```r
install.packages(c("readr", "jsonlite", "writexl", "readxl"))
```

The frozen example data are included. You do not need to install or download `pharmaversesdtm` to reproduce the experiments.

Provide a separate copy of the **original CTdataQCrPackage source** at commit `17b6d6f38327d5b3659a509f6ed2f02fdd696f12` (version 0.0.0.9000). The original package is an external dependency: its implementation, metadata, help files, and existing tests are excluded from this testing delivery. The runner checks the supplied source against the recorded checksums before use.

### 2. Check the downloaded files

Open a terminal in the folder containing this README and `RUN_ALL.R`, then run:

```sh
Rscript --vanilla RUN_ALL.R --check-only
```

This checks file integrity against the manifest and parses the R workflow scripts.

### 3. Run the experiments and tests

Choose a **new or empty output directory outside this repository**:

```sh
Rscript --vanilla RUN_ALL.R ../ctqc-results --package-source /path/to/CTdataQCrPackage
```

Replace `/path/to/CTdataQCrPackage` with your original package source directory. A complete source checkout is needed to rerun its existing test groups and inspect the metadata for the standards audit.

The runner verifies this external dependency, installs it into a private library inside the output directory, then:

1. Recreates the 5% and 10% injections using fixed seeds.
2. Runs QC, exports reports, and evaluates findings against the expected violations.
3. Executes the rule and integration tests for both experiments.
4. Repeats QC to check reproducibility.
5. Runs the supplementary scenarios and 137 interface tests.
6. Compares the regenerated evidence with the saved results.

Generated data, intermediate R objects, reports, and logs stay in your chosen output directory. The bundled reference data and saved results remain unchanged.

### Optional: repeat the standards audit

This step also requires **Python 3**, **Beautiful Soup** (`beautifulsoup4`), **curl**, and internet access to retrieve the pinned official sources.

```sh
python3 -m pip install beautifulsoup4
Rscript --vanilla RUN_ALL.R ../ctqc-results-with-standards --package-source /path/to/CTdataQCrPackage --standards
```

Use a different empty output directory if you have already completed the previous run. With the standards audit enabled, the verified workflow reproduces **98 retained evidence tables**, excluding declared runtime-dependent columns.

## Check your run

Look in your output directory for:

| File or folder | Purpose |
| --- | --- |
| `REPRODUCTION_STATUS.txt` | Final completion status |
| `Evidence_Comparison_Results.csv` | Comparisons with the saved evidence |
| `Stage_Results.csv` | Status and elapsed time for each stage |
| `validation_5pct/` and `validation_10pct/` | Regenerated QC reports, scores, and rule tests |
| `extended_tests/` | Interface test results and coverage |
| `logs/` | Logs for individual stages |

An unexpected error or failed assertion stops the workflow. If that happens, read `ERROR.txt` and the relevant stage logs in the output directory. Elapsed times and report timestamps can vary between runs; findings and evaluation results should agree.

## Repository layout

```text
00_summary/       Overall results, project status, and reproduction evidence
01_data/          Shared frozen reference data and baseline findings
02_experiments/   5% and 10% data, injection audits, QC reports, and scores
03_supplementary/ GEN01, LB02, and valid-value negative-control evidence
04_tests/         Saved rule, integration, and interface test results
05_standards/     Standards verification and reference-data compatibility
workflows/        Injection, QC, evaluation, and testing scripts
RUN_ALL.R         Reproduction entry point
```

[FILE_LIST.txt](FILE_LIST.txt) lists the current files. [FILE_MAP.csv](FILE_MAP.csv) records how files from the full archive were retained, consolidated, or left for regeneration. [MANIFEST.csv](MANIFEST.csv) contains file checksums. Some detailed project notes are retained in Chinese; the main result tables and this guide are in English.

## Data, standards, and scope

- **Data:** public CDISCPILOT01 example datasets from `pharmaversesdtm` 1.6.0, preserved as frozen snapshots.
- **Standards:** SDTMIG 3.3, SDTM 1.7, CDISC Controlled Terminology release 2019-12-20, and project rule specification 1.0.
- **External package dependency:** CTdataQCrPackage version 0.0.0.9000, commit `17b6d6f38327d5b3659a509f6ed2f02fdd696f12`. See the [dependency record](00_summary/package_dependency.json).
- **Tests:** each main experiment passed the same 133 rule/integration test cases or script groups. A separate 137-case interface suite covers 14 core interfaces and two supplementary helpers across seven categories, producing 112 covered function/category combinations.

The package is an educational proof of concept for selected domains and rules. Baseline compatibility findings remain available for independent review. The evaluator's known limitation for changed findings sharing a baseline key remains in the frozen package; these experiments avoid that overlap by design. This evaluation covers command-line workflows; dashboard acceptance testing and full package release documentation are separate project tasks.

## Detailed file reference

This reference explains **every file in this testing delivery**. The original package implementation, help files, metadata tables, and existing test sources are supplied separately and are excluded from this inventory. Paths below are relative to the repository root. Expand a directory to see its contents; filenames link to the actual files.

The main distinction is between **reference data**, **injected data**, **QC findings**, **expected violations**, and **evaluation results**. QC reports include the unchanged baseline findings. Evaluation files score the newly injected violations after baseline exclusion. A header-only result can be intentional: it records zero findings or zero expected violations for an executed check.

### Root files

| File | Purpose and contents |
| --- | --- |
| [FILE_LIST.txt](FILE_LIST.txt) | Flat inventory of every packaged file, using paths relative to the bundle root. Use it to check what the delivery contains. |
| [FILE_MAP.csv](FILE_MAP.csv) | Disposition of all 389 files from the full archive: retained location, consolidation, regeneration, or archive-only status. Helps trace older evidence names used in project notes. |
| [MANIFEST.csv](MANIFEST.csv) | Relative path, byte size, MD5, and SHA256 for every packaged file except this manifest itself. RUN_ALL.R verifies sizes and MD5 before running and checks that inputs remain unchanged. |
| [README.md](README.md) | English entry point for the bundle: results, reading order, setup, reproduction commands, limitations, and this complete file reference. |
| [README_zh.txt](README_zh.txt) | Chinese reading and reproduction guide. Explains the compact layout, shared inputs, external runtime directory, and scope of the delivery. |
| [RUN_ALL.R](RUN_ALL.R) | Main reproduction entry point. Checks the delivery and external original-package dependency, installs that dependency into a private runtime library, rebuilds both experiments, runs tests, and compares saved evidence. Use --package-source to supply the original source. |

<details>
<summary><strong>00_summary — Results, scope, and provenance</strong></summary>

Read this directory first for the experiment comparison, rule coverage, project status, and the verified extracted-bundle rerun.

| File | Purpose and contents |
| --- | --- |
| [Comparison_Summary.csv](00_summary/Comparison_Summary.csv) | Five-scenario result table: the main 5% and 10% experiments, GEN01, LB02, and the valid-age negative control. Includes counts, metrics, seeds, injection scale, and coverage; empty metric cells mean undefined values. |
| [Outline_Compliance_zh.txt](00_summary/Outline_Compliance_zh.txt) | Chinese assessment of 65 requirements or requirement groups in the project outline. Records completed work, remaining work, evidence names, and ownership. Older evidence paths can be resolved using FILE_MAP.csv. |
| [Reproduction_Table_Checks.csv](00_summary/Reproduction_Table_Checks.csv) | The 98 successful comparisons between packaged evidence and regenerated runtime tables. Each row gives the packaged path, runtime path, and result; runtime-dependent columns are excluded where declared by the comparison plan. |
| [Reproduction_Verification.txt](00_summary/Reproduction_Verification.txt) | Completion record for the actual extracted-bundle rerun. Summarizes both experiments, supplementary checks, automated tests, unchanged inputs, and the 98 evidence-table comparisons; contains Chinese notes and an English status summary. |
| [Rule_Coverage_Comparison.csv](00_summary/Rule_Coverage_Comparison.csv) | One row per rule template, showing expected findings in each main experiment and the supplementary checks, corresponding detection counts, and combined 10% suite coverage. Distinguishes the main 25-rule coverage from the combined 27-rule coverage. |
| [Scope_and_Limitations_zh.txt](00_summary/Scope_and_Limitations_zh.txt) | Chinese explanation of the experiment boundaries: row-based rates, baseline handling, conditional metrics, distinct seeds, the evaluator overlap limitation, and remaining project tasks. |
| [Slimming_Summary_zh.txt](00_summary/Slimming_Summary_zh.txt) | Chinese explanation of the compact delivery: what was consolidated or omitted, which core evidence remains, and how removed intermediate objects can be recreated. |
| [outline_source_snapshot.txt](00_summary/outline_source_snapshot.txt) | Unedited project-outline snapshot retained as the specification reference. Used by the standards audit and by the outline-compliance assessment. |
| [package_dependency.json](00_summary/package_dependency.json) | External CTdataQCrPackage dependency record: required version and commit, plus expected source-file hashes. Used to verify the separately supplied original package; no original implementation or help files are shipped. |

</details>

<details>
<summary><strong>01_data — Shared original reference and baseline</strong></summary>

One original snapshot and one baseline serve all experiments. These files contain no deliberate injected changes. The RDS retains native R types; the CSVs are convenient for inspection.

| File | Purpose and contents |
| --- | --- |
| [baseline_findings.csv](01_data/baseline_findings.csv) | All 20,660 findings reported on the original reference under the selected rule profile. Shared by the experiments and audits to identify pre-existing findings; these are not automatically treated as confirmed clinical errors. |
| [baseline_summary.csv](01_data/baseline_summary.csv) | Overall QC summary for the original reference, including record totals, errors, warnings, affected records and identifiers, and check-status counts. Provides context for interpreting the injected-data reports. |
| [reference/ae.csv](01_data/reference/ae.csv) | Original Adverse Events data: 1,191 rows. Shared unmodified reference for event-level comparisons and compatibility review. |
| [reference/dm.csv](01_data/reference/dm.csv) | Original Demographics data: 306 rows. Shared unmodified reference for comparing subject-level values with the injected data. |
| [reference/lb.csv](01_data/reference/lb.csv) | Original Laboratory Test Results data: 59,580 rows. Shared unmodified reference for laboratory comparisons and the standards audit. |
| [reference_native.rds](01_data/reference_native.rds) | Frozen original DM, AE, and LB objects from the public pharmaversesdtm 1.6.0 example data, preserving native R types. Both injection scripts read this snapshot, so reproducing the experiments requires no fresh data download. |

</details>

<details>
<summary><strong>02_experiments — Main 5% and 10% experiments</strong></summary>

The two subdirectories use the same file roles but contain different injections, seeds, and results. QC_Report.xlsx retains all 15 worksheets and all baseline/new findings. Affected-subject counts use the submitted identifiers, so deliberate identifier changes can affect those counts.

#### 5pct

| File | Purpose and contents |
| --- | --- |
| [Baseline_And_New_Findings_Summary.csv](02_experiments/5pct/Baseline_And_New_Findings_Summary.csv) | Domain-level reconciliation of reference findings, total findings after injection, new findings, and independently expected injected violations. Use it to explain why the full QC report contains more findings than the performance evaluation. |
| [Evaluation_By_Error_Type.csv](02_experiments/5pct/Evaluation_By_Error_Type.csv) | TP, FP, FN, precision, recall, and F1 grouped by issue type, such as structure, missingness, terminology, dates, consistency, and cross-domain issues. Scores newly introduced violations after baseline exclusion. |
| [Evaluation_by_domain.csv](02_experiments/5pct/Evaluation_by_domain.csv) | The same detection metrics separately for DM, AE, and LB, scoring newly introduced rule violations. |
| [Evaluation_by_rule.csv](02_experiments/5pct/Evaluation_by_rule.csv) | Detection metrics for each rule represented in this main experiment. The number of rows reflects its actual injected-rule coverage, not the full 27-rule inventory. |
| [Evaluation_false_negatives.csv](02_experiments/5pct/Evaluation_false_negatives.csv) | Expected injected violations that were not matched to a detection. It contains only its header in the verified result because FN is zero; the empty body is an evaluated result. |
| [Evaluation_false_positives.csv](02_experiments/5pct/Evaluation_false_positives.csv) | New detections unmatched to the expected violations after unchanged baseline findings are excluded. It contains only its header because FP is zero in this experiment. |
| [Evaluation_overall.csv](02_experiments/5pct/Evaluation_overall.csv) | One-row performance result for the main experiment: TP, FP, FN, precision, recall, and F1. This is the primary machine-readable detection-score table. Saved result: TP 3,170; FP 0; FN 0. |
| [Execution_Runtime.csv](02_experiments/5pct/Execution_Runtime.csv) | Original measured QC runtime and issue count for the reference and injected data. These are recorded single-run timings, not a multi-run speed benchmark. |
| [Expected_Findings_And_Detection.csv](02_experiments/5pct/Expected_Findings_And_Detection.csv) | Row-by-row match between independently expected violations and actual findings. Includes stable location, rule, variable, expected severity/type, detection flag, and matched issue ID and severity/type. |
| [Injection_Audit.xlsx](02_experiments/5pct/Injection_Audit.xlsx) | Human-readable modification workbook with Overview, Patient scenario, and All changes worksheets. Shows original subject and row, variable, before/after values, exact change descriptions, and reasons. |
| [Manual_Edit_Detection_Coverage.csv](02_experiments/5pct/Manual_Edit_Detection_Coverage.csv) | Per-domain counts and rates linking edited cells and rows to findings. Separates cell-level linkage from rule-level recall and records that restoring original values is not implemented. |
| [Nonoverlap_Validation.csv](02_experiments/5pct/Nonoverlap_Validation.csv) | Seven checks covering initially unflagged targets, zero overlap of expected and baseline finding keys, passing original prerequisites, retained baseline findings, unchanged baseline content, and zero injected targets excluded as baseline. |
| [QC_Check_Status.csv](02_experiments/5pct/QC_Check_Status.csv) | Every recorded check instance, with rule, domain, variable, PASS/FAIL/SKIPPED/NOT_APPLICABLE status, evaluated count, issue count, and reason. Check instances can exceed the number of rule templates. |
| [QC_Detailed_Issues.csv](02_experiments/5pct/QC_Detailed_Issues.csv) | Full 13-column QC issue table, including both unchanged baseline and new findings. Identifies rule, domain, subject, original row position, variable, observed/expected values, severity, and message. Contains 23,830 findings. |
| [QC_Report.xlsx](02_experiments/5pct/QC_Report.xlsx) | Complete 15-sheet QC workbook for DM/AE/LB: overview, domain summary, all and filtered findings, type/rule/severity summaries, check statuses, dataset information, run metadata, and the rule dictionary. |
| [QC_Reproducibility_Runs.csv](02_experiments/5pct/QC_Reproducibility_Runs.csv) | First and repeat QC runtimes and finding counts. The generating workflow additionally asserts equality of detailed findings, checks, summaries, and dataset information; timestamps and runtime are allowed to differ. |
| [QC_Summary_domain.csv](02_experiments/5pct/QC_Summary_domain.csv) | QC counts separately for DM, AE, and LB: records, findings, errors, warnings, affected records/identifiers, and affected-record rate. Includes baseline findings. |
| [QC_Summary_overall.csv](02_experiments/5pct/QC_Summary_overall.csv) | Overall QC counts across submitted domains, including findings, affected records/identifiers, and check statuses. This describes the submitted data and is separate from injection-detection performance. |
| [Reference_Prerequisite_Audit.csv](02_experiments/5pct/Reference_Prerequisite_Audit.csv) | One row for every expected violation, checking that its original location met the rule prerequisites, was initially unflagged, and had no matching baseline finding. Supports the nonoverlapping design. |
| [changes_and_detection.csv](02_experiments/5pct/changes_and_detection.csv) | Complete cell-change log plus detection linkage: case/scenario, original subject, stable row, variable, original/new values, missing-value flags, exact description, reason, linked-finding count, and linked rules. Contains 3,628 cell modifications. |
| [data/ae.csv](02_experiments/5pct/data/ae.csv) | AE data after this experiment’s planned modifications, retaining original row positions and columns. Used for QC and comparison with the shared original AE data. |
| [data/dm.csv](02_experiments/5pct/data/dm.csv) | DM data after this experiment’s planned modifications, retaining original row positions and columns. Used for QC and comparison with the shared original DM data. |
| [data/lb.csv](02_experiments/5pct/data/lb.csv) | LB data after this experiment’s planned modifications, retaining original row positions and columns. Used for QC and comparison with the shared original LB data. |
| [ground_truth.csv](02_experiments/5pct/ground_truth.csv) | Independently specified expected rule violations, including indirect violations from combined changes. Contains rule, domain, variable, severity/type, stable record ID, original subject, and the basis for each expectation. Contains 3,170 expected violations. |
| [injection_plan.csv](02_experiments/5pct/injection_plan.csv) | Explicit operations to apply to original rows, with target domain, row, variable, replacement value, case ID, and scenario ID. This is the planned change recipe; ground_truth.csv records the resulting expected violations. |
| [injection_summary.csv](02_experiments/5pct/injection_summary.csv) | Per-domain original row count, target rate, edited-row count, actual rounded rate, edited-cell count, and original patients affected. Defines the denominator used for the injection rate. |
| [row_mapping.csv](02_experiments/5pct/row_mapping.csv) | Mapping of all input records between stable IDs, original reference row positions, and corrupted-data row positions. Supplies consistent locations for matching and provenance. |
| [scenario_summary.csv](02_experiments/5pct/scenario_summary.csv) | Modification scale by scenario: domains, edited rows, distinct original patients, and cell edits. Includes scenarios with multiple errors in one patient and the same error across multiple patients. |

#### 10pct

| File | Purpose and contents |
| --- | --- |
| [Baseline_And_New_Findings_Summary.csv](02_experiments/10pct/Baseline_And_New_Findings_Summary.csv) | Domain-level reconciliation of reference findings, total findings after injection, new findings, and independently expected injected violations. Use it to explain why the full QC report contains more findings than the performance evaluation. |
| [Evaluation_By_Error_Type.csv](02_experiments/10pct/Evaluation_By_Error_Type.csv) | TP, FP, FN, precision, recall, and F1 grouped by issue type, such as structure, missingness, terminology, dates, consistency, and cross-domain issues. Scores newly introduced violations after baseline exclusion. |
| [Evaluation_by_domain.csv](02_experiments/10pct/Evaluation_by_domain.csv) | The same detection metrics separately for DM, AE, and LB, scoring newly introduced rule violations. |
| [Evaluation_by_rule.csv](02_experiments/10pct/Evaluation_by_rule.csv) | Detection metrics for each rule represented in this main experiment. The number of rows reflects its actual injected-rule coverage, not the full 27-rule inventory. |
| [Evaluation_false_negatives.csv](02_experiments/10pct/Evaluation_false_negatives.csv) | Expected injected violations that were not matched to a detection. It contains only its header in the verified result because FN is zero; the empty body is an evaluated result. |
| [Evaluation_false_positives.csv](02_experiments/10pct/Evaluation_false_positives.csv) | New detections unmatched to the expected violations after unchanged baseline findings are excluded. It contains only its header because FP is zero in this experiment. |
| [Evaluation_overall.csv](02_experiments/10pct/Evaluation_overall.csv) | One-row performance result for the main experiment: TP, FP, FN, precision, recall, and F1. This is the primary machine-readable detection-score table. Saved result: TP 6,538; FP 0; FN 0. |
| [Execution_Runtime.csv](02_experiments/10pct/Execution_Runtime.csv) | Original measured QC runtime and issue count for the reference and injected data. These are recorded single-run timings, not a multi-run speed benchmark. |
| [Expected_Findings_And_Detection.csv](02_experiments/10pct/Expected_Findings_And_Detection.csv) | Row-by-row match between independently expected violations and actual findings. Includes stable location, rule, variable, expected severity/type, detection flag, and matched issue ID and severity/type. |
| [Injection_Audit.xlsx](02_experiments/10pct/Injection_Audit.xlsx) | Human-readable modification workbook with Overview, Patient scenario, and All changes worksheets. Shows original subject and row, variable, before/after values, exact change descriptions, and reasons. |
| [Manual_Edit_Detection_Coverage.csv](02_experiments/10pct/Manual_Edit_Detection_Coverage.csv) | Per-domain counts and rates linking edited cells and rows to findings. Separates cell-level linkage from rule-level recall and records that restoring original values is not implemented. The 75 copied AE context fields without explicit variable-level links are not 75 rule-level false negatives. |
| [Nonoverlap_Validation.csv](02_experiments/10pct/Nonoverlap_Validation.csv) | Seven checks covering initially unflagged targets, zero overlap of expected and baseline finding keys, passing original prerequisites, retained baseline findings, unchanged baseline content, and zero injected targets excluded as baseline. |
| [QC_Check_Status.csv](02_experiments/10pct/QC_Check_Status.csv) | Every recorded check instance, with rule, domain, variable, PASS/FAIL/SKIPPED/NOT_APPLICABLE status, evaluated count, issue count, and reason. Check instances can exceed the number of rule templates. |
| [QC_Detailed_Issues.csv](02_experiments/10pct/QC_Detailed_Issues.csv) | Full 13-column QC issue table, including both unchanged baseline and new findings. Identifies rule, domain, subject, original row position, variable, observed/expected values, severity, and message. Contains 27,198 findings. |
| [QC_Report.xlsx](02_experiments/10pct/QC_Report.xlsx) | Complete 15-sheet QC workbook for DM/AE/LB: overview, domain summary, all and filtered findings, type/rule/severity summaries, check statuses, dataset information, run metadata, and the rule dictionary. |
| [QC_Reproducibility_Runs.csv](02_experiments/10pct/QC_Reproducibility_Runs.csv) | First and repeat QC runtimes and finding counts. The generating workflow additionally asserts equality of detailed findings, checks, summaries, and dataset information; timestamps and runtime are allowed to differ. |
| [QC_Summary_domain.csv](02_experiments/10pct/QC_Summary_domain.csv) | QC counts separately for DM, AE, and LB: records, findings, errors, warnings, affected records/identifiers, and affected-record rate. Includes baseline findings. |
| [QC_Summary_overall.csv](02_experiments/10pct/QC_Summary_overall.csv) | Overall QC counts across submitted domains, including findings, affected records/identifiers, and check statuses. This describes the submitted data and is separate from injection-detection performance. |
| [Reference_Prerequisite_Audit.csv](02_experiments/10pct/Reference_Prerequisite_Audit.csv) | One row for every expected violation, checking that its original location met the rule prerequisites, was initially unflagged, and had no matching baseline finding. Supports the nonoverlapping design. |
| [changes_and_detection.csv](02_experiments/10pct/changes_and_detection.csv) | Complete cell-change log plus detection linkage: case/scenario, original subject, stable row, variable, original/new values, missing-value flags, exact description, reason, linked-finding count, and linked rules. Contains 7,332 cell modifications. |
| [data/ae.csv](02_experiments/10pct/data/ae.csv) | AE data after this experiment’s planned modifications, retaining original row positions and columns. Used for QC and comparison with the shared original AE data. |
| [data/dm.csv](02_experiments/10pct/data/dm.csv) | DM data after this experiment’s planned modifications, retaining original row positions and columns. Used for QC and comparison with the shared original DM data. |
| [data/lb.csv](02_experiments/10pct/data/lb.csv) | LB data after this experiment’s planned modifications, retaining original row positions and columns. Used for QC and comparison with the shared original LB data. |
| [ground_truth.csv](02_experiments/10pct/ground_truth.csv) | Independently specified expected rule violations, including indirect violations from combined changes. Contains rule, domain, variable, severity/type, stable record ID, original subject, and the basis for each expectation. Contains 6,538 expected violations. |
| [injection_plan.csv](02_experiments/10pct/injection_plan.csv) | Explicit operations to apply to original rows, with target domain, row, variable, replacement value, case ID, and scenario ID. This is the planned change recipe; ground_truth.csv records the resulting expected violations. |
| [injection_summary.csv](02_experiments/10pct/injection_summary.csv) | Per-domain original row count, target rate, edited-row count, actual rounded rate, edited-cell count, and original patients affected. Defines the denominator used for the injection rate. |
| [row_mapping.csv](02_experiments/10pct/row_mapping.csv) | Mapping of all input records between stable IDs, original reference row positions, and corrupted-data row positions. Supplies consistent locations for matching and provenance. |
| [scenario_summary.csv](02_experiments/10pct/scenario_summary.csv) | Modification scale by scenario: domains, edited rows, distinct original patients, and cell edits. Includes scenarios with multiple errors in one patient and the same error across multiple patients. |

</details>

<details>
<summary><strong>03_supplementary — Additional positive checks and negative control</strong></summary>

GEN01 and LB02 supply the two rule templates absent from the main 10% injection. The valid-age check expects no new violation. Control preparation is distinct from the injected edit; none of these scenarios enters the main 10% denominator.

#### Combined supplementary results

| File | Purpose and contents |
| --- | --- |
| [Rule_Injection_Coverage_27.csv](03_supplementary/Rule_Injection_Coverage_27.csv) | One row for each of the 27 rules, with expected and detected counts from the 10% main experiment and separate positive checks. Demonstrates 25 main plus two supplementary rule templates. |
| [Supplementary_Ground_Truth.csv](03_supplementary/Supplementary_Ground_Truth.csv) | Combined positive-check expectations, labelled by scenario. GEN01 and LB02 contribute one violation each; the valid-age negative control contributes no expected violation rows. |
| [Supplementary_Scenario_Results.csv](03_supplementary/Supplementary_Scenario_Results.csv) | One result row per supplementary scenario, including expected findings, TP/FP/FN, metrics, reporting unit, and baseline counts. Undefined metrics for the zero-finding negative control are empty cells. |
| [Supplementary_Scenario_Verification.csv](03_supplementary/Supplementary_Scenario_Verification.csv) | Per-scenario verification of the passing control, zero baseline overlap, unchanged old findings, preserved input values, CSV round-trip preservation, repeated-QC equality, and final PASS status. |

#### GEN01_DROP_REQUIRED_COLUMN

| File | Purpose and contents |
| --- | --- |
| [Control_Preparation_Log.csv](03_supplementary/GEN01_DROP_REQUIRED_COLUMN/Control_Preparation_Log.csv) | Header-only preparation log: this scenario starts from the unchanged source reference and needs no additional control preparation. |
| [EXACT_CHANGES.csv](03_supplementary/GEN01_DROP_REQUIRED_COLUMN/EXACT_CHANGES.csv) | The injected edit: The required DM SUBJID column is removed; its original contents remain in the shared reference. Records the operation and exact change description. |
| [Evaluation_false_negatives.csv](03_supplementary/GEN01_DROP_REQUIRED_COLUMN/Evaluation_false_negatives.csv) | Expected violations unmatched to detections. Header-only in this verified scenario because there are no false negatives. |
| [Evaluation_false_positives.csv](03_supplementary/GEN01_DROP_REQUIRED_COLUMN/Evaluation_false_positives.csv) | New findings unmatched to the scenario expectations after baseline exclusion. Header-only because no unexpected new findings were reported. |
| [Evaluation_overall.csv](03_supplementary/GEN01_DROP_REQUIRED_COLUMN/Evaluation_overall.csv) | Positive-check result: one true positive, zero false positives, zero false negatives, and precision/recall/F1 equal to one. |
| [Ground_Truth.csv](03_supplementary/GEN01_DROP_REQUIRED_COLUMN/Ground_Truth.csv) | One independent expected violation: GEN01 on the missing DM SUBJID column, with no row ID because the finding is column-level. |
| [Injection_Plan.csv](03_supplementary/GEN01_DROP_REQUIRED_COLUMN/Injection_Plan.csv) | The single drop_column operation removing DM SUBJID. Control preparation, where needed, is recorded separately. |
| [QC_New_Findings.csv](03_supplementary/GEN01_DROP_REQUIRED_COLUMN/QC_New_Findings.csv) | The single newly reported GEN01 issue, using the standard 13 QC columns. Unchanged baseline findings are stored once in 01_data/baseline_findings.csv. |
| [README_zh.txt](03_supplementary/GEN01_DROP_REQUIRED_COLUMN/README_zh.txt) | Short Chinese explanation of the compact scenario evidence and its separation from the main 10% rate. Explains that full data copies, reports, and R objects can be rebuilt in the external runtime directory. |

#### LB02_NOT_DONE_WITH_RESULT

| File | Purpose and contents |
| --- | --- |
| [Control_Preparation_Log.csv](03_supplementary/LB02_NOT_DONE_WITH_RESULT/Control_Preparation_Log.csv) | Five setup operations for the passing LB02 control: add LBSTAT, mark the selected row NOT DONE, and clear three result fields. These setup changes are separate from the injected error and the main 10% denominator. |
| [EXACT_CHANGES.csv](03_supplementary/LB02_NOT_DONE_WITH_RESULT/EXACT_CHANGES.csv) | The injected edit: LBORRES changes from missing in the prepared control to 85. Records the operation and exact change description. |
| [Evaluation_false_negatives.csv](03_supplementary/LB02_NOT_DONE_WITH_RESULT/Evaluation_false_negatives.csv) | Expected violations unmatched to detections. Header-only in this verified scenario because there are no false negatives. |
| [Evaluation_false_positives.csv](03_supplementary/LB02_NOT_DONE_WITH_RESULT/Evaluation_false_positives.csv) | New findings unmatched to the scenario expectations after baseline exclusion. Header-only because no unexpected new findings were reported. |
| [Evaluation_overall.csv](03_supplementary/LB02_NOT_DONE_WITH_RESULT/Evaluation_overall.csv) | Positive-check result: one true positive, zero false positives, zero false negatives, and precision/recall/F1 equal to one. |
| [Ground_Truth.csv](03_supplementary/LB02_NOT_DONE_WITH_RESULT/Ground_Truth.csv) | One independent expected violation: LB02 on the prepared LB row, including its variables, stable record ID, severity, and issue type. |
| [Injection_Plan.csv](03_supplementary/LB02_NOT_DONE_WITH_RESULT/Injection_Plan.csv) | The single set_value operation that inserts LBORRES=85 into the passing NOT DONE control. Control preparation, where needed, is recorded separately. |
| [QC_New_Findings.csv](03_supplementary/LB02_NOT_DONE_WITH_RESULT/QC_New_Findings.csv) | The single newly reported LB02 issue, using the standard 13 QC columns. Unchanged baseline findings are stored once in 01_data/baseline_findings.csv. |
| [README_zh.txt](03_supplementary/LB02_NOT_DONE_WITH_RESULT/README_zh.txt) | Short Chinese explanation of the compact scenario evidence and its separation from the main 10% rate. Explains that full data copies, reports, and R objects can be rebuilt in the external runtime directory. |

#### VALID_AGE_CHANGE_NEGATIVE_CONTROL

| File | Purpose and contents |
| --- | --- |
| [Control_Preparation_Log.csv](03_supplementary/VALID_AGE_CHANGE_NEGATIVE_CONTROL/Control_Preparation_Log.csv) | Header-only preparation log: this scenario starts from the unchanged source reference and needs no additional control preparation. |
| [EXACT_CHANGES.csv](03_supplementary/VALID_AGE_CHANGE_NEGATIVE_CONTROL/EXACT_CHANGES.csv) | One deliberate valid-value edit: DM original row 1, AGE 63 to 64. Includes the operation and before/after description. |
| [Evaluation_false_negatives.csv](03_supplementary/VALID_AGE_CHANGE_NEGATIVE_CONTROL/Evaluation_false_negatives.csv) | Expected violations unmatched to detections. Header-only in this verified scenario because there are no false negatives. |
| [Evaluation_false_positives.csv](03_supplementary/VALID_AGE_CHANGE_NEGATIVE_CONTROL/Evaluation_false_positives.csv) | New findings unmatched to the scenario expectations after baseline exclusion. Header-only because no unexpected new findings were reported. |
| [Evaluation_overall.csv](03_supplementary/VALID_AGE_CHANGE_NEGATIVE_CONTROL/Evaluation_overall.csv) | Negative-control result: TP/FP/FN all zero and precision/recall/F1 undefined. Together with the empty expectation and new-finding files, confirms zero expected and observed new violations. |
| [Ground_Truth.csv](03_supplementary/VALID_AGE_CHANGE_NEGATIVE_CONTROL/Ground_Truth.csv) | Header-only expected-violations table. The age change remains valid, so no rule violation is expected; this does not mean the check was skipped. |
| [Injection_Plan.csv](03_supplementary/VALID_AGE_CHANGE_NEGATIVE_CONTROL/Injection_Plan.csv) | The single set_value operation changing DM AGE from 63 to 64. Control preparation, where needed, is recorded separately. |
| [QC_New_Findings.csv](03_supplementary/VALID_AGE_CHANGE_NEGATIVE_CONTROL/QC_New_Findings.csv) | Header-only 13-column QC table: no finding was added by the valid age change. The original 20,660 baseline findings are retained separately. |
| [README_zh.txt](03_supplementary/VALID_AGE_CHANGE_NEGATIVE_CONTROL/README_zh.txt) | Short Chinese explanation of the compact scenario evidence and its separation from the main 10% rate. Explains that full data copies, reports, and R objects can be rebuilt in the external runtime directory. |

</details>

<details>
<summary><strong>04_tests — Test plans, results, and coverage</strong></summary>

Rule-template coverage, function/category coverage, and the number of executed cases or script groups are different measures. The files below preserve those distinctions.

| File | Purpose and contents |
| --- | --- |
| [10pct_rule_and_integration_results.csv](04_tests/10pct_rule_and_integration_results.csv) | Results of the same 133-case/group test design executed for the 10% experiment. Kept separately to show both runs passed; the two files do not represent 266 distinct test designs. |
| [5pct_rule_and_integration_results.csv](04_tests/5pct_rule_and_integration_results.csv) | Results of the 133 rule/integration test cases or script groups executed for the 5% experiment. Records the test ID, case type, PASS status, and notes. |
| [Extended_Unit_Test_Plan.csv](04_tests/Extended_Unit_Test_Plan.csv) | The 137 additional interface test definitions: test ID, target function, covered categories, and expected behavior. Records expectations separately from execution results. |
| [Extended_Unit_Test_Results.csv](04_tests/Extended_Unit_Test_Results.csv) | All 137 interface test results, with function, category, status, runtime, and expected behavior. Covers input validation, empty input, known/multiple issues, edges, and output contracts. |
| [Function_By_Category_Coverage.csv](04_tests/Function_By_Category_Coverage.csv) | 112 function/category combinations: 14 core non-dashboard interfaces plus two supplementary helpers, each across seven categories. Lists the passed test IDs supporting each coverage cell. |
| [Rule_Test_Coverage.csv](04_tests/Rule_Test_Coverage.csv) | Basic coverage for all 27 rule templates: valid, invalid, prerequisite/empty cases, additional special-case counts, and the corresponding outline section. |
| [original_sessionInfo.txt](04_tests/original_sessionInfo.txt) | R session information captured for the extended test run, including R/platform and package versions. A fresh reproduction saves its own session information in the chosen output directory. |

</details>

<details>
<summary><strong>05_standards — Pinned standards and compatibility audit</strong></summary>

The audit verifies the current selected metadata and terminology against fixed official versions. Compatibility tables explain findings under that profile and retain the need for independent review.

| File | Purpose and contents |
| --- | --- |
| [8_15_Standards_And_Compatibility_zh.txt](05_standards/8_15_Standards_And_Compatibility_zh.txt) | Detailed Chinese report of the pinned-standard audit and the interpretation of all baseline finding categories. Explains reference compatibility, rounding proximity, review limits, and rule-change control. |
| [Baseline_LB06_Numeric_Review.csv](05_standards/Baseline_LB06_Numeric_Review.csv) | Independent review of all 162 baseline LB06 findings: numeric result and limits, submitted versus exact indicator, boundary distance, and descriptive rounding proximity. Does not authorize a new tolerance policy. |
| [Baseline_Representative_Records.csv](05_standards/Baseline_Representative_Records.csv) | Selected baseline examples with rule, original row/subject, observed and expected values, severity, and original-field context. Provides concrete records for reviewing each finding category. |
| [Baseline_Terminology_Compatibility.csv](05_standards/Baseline_Terminology_Compatibility.csv) | Counts and checks for the six observed terminology tokens behind baseline GEN07 warnings: BUN and five unit tokens. Records fixed-release membership, codelist extensibility, and review interpretation. |
| [Codelist_Completeness.csv](05_standards/Codelist_Completeness.csv) | Comparison of the package’s term sets with each of the 11 used official codelists, including missing/extra term counts and extensibility. Verifies completeness for those selected codelists. |
| [Controlled_Term_Traceability.csv](05_standards/Controlled_Term_Traceability.csv) | Term-level traceability for 4,862 extracted entries, using codelist code, NCI code, submission value, extension flag, comparison status, and differing-field indicators. Detailed source-text checks are performed by verify_metadata.py. |
| [Laboratory_Code_Name_Mappings.csv](05_standards/Laboratory_Code_Name_Mappings.csv) | 2,046 laboratory-code mappings independently joined to permitted test names through shared NCI codes in the pinned release. Shows package versus official names and comparison status. |
| [Metadata_Audit_Summary.json](05_standards/Metadata_Audit_Summary.json) | Compact machine-readable audit totals and lists of discrepancies, plus the selected unit-requirement scope and LB06 review counts. Empty discrepancy lists indicate matching comparisons. |
| [Official_Source_Provenance.csv](05_standards/Official_Source_Provenance.csv) | Official source URL, pinned version, local source filename, downloaded byte size, SHA256, and retrieval time for SDTMIG 3.3 and the 2019-12-20 terminology archive. |
| [Outline_Selected_Scope_Verification.csv](05_standards/Outline_Selected_Scope_Verification.csv) | Checks 50 variables listed in the outline against expected types, selected-versus-supporting use, effective core designation, and required-value switches. Distinguishes the 46 selected variables from four supporting fields. |
| [Reference_Data_Compatibility_Assessment.csv](05_standards/Reference_Data_Compatibility_Assessment.csv) | Six-category assessment accounting for all 20,660 baseline findings, with counts, severity, evidence, and disposition. Separates exact profile mismatches from extension, rounding, seriousness, and duplicate candidates requiring review. |
| [Rule_Stability_And_Change_Control.csv](05_standards/Rule_Stability_And_Change_Control.csv) | All 27 rule IDs and their names, sources, reporting units, and severity policies, with a record of unchanged semantics and the requirement to communicate future rule-definition changes before implementation. |
| [SDTMIG_Metadata_Verification.csv](05_standards/SDTMIG_Metadata_Verification.csv) | Variable-level comparison of 133 metadata rows with the official DM/AE/LB specifications. Shows published/effective core, type, terminology binding, status, and any differing fields; the audit also checks labels and roles. |
| [Source_And_Reference_Fingerprints.csv](05_standards/Source_And_Reference_Fingerprints.csv) | Per-file SHA256 values identifying the external original-package version used for this audit and the shared reference CSVs. These are verification records, not copies of the original package files. |
| [Unit_Requirement_Scope.csv](05_standards/Unit_Requirement_Scope.csv) | Documents the project-specific LB07 unit-completeness scope: GLUC is the seeded unit-requiring test. Confirms the code exists while avoiding a claim that all laboratory tests or unit conversions are covered. |
| [Variable_CT_Bindings.csv](05_standards/Variable_CT_Bindings.csv) | Verification of 17 variable-to-codelist bindings and variable-specific subsets, including Y/N restrictions and LBDRVFL=Y. Shows the SDTMIG binding, package/expected configuration, extensibility, and status. |

</details>

<details>
<summary><strong>workflows — Reproduction scripts</strong></summary>

Use RUN_ALL.R for the full sequence. The stage scripts use runtime inputs and output directories; generated R objects, full supplementary data copies, and test export examples are reconstructed there rather than shipped repeatedly.

| File | Purpose and contents |
| --- | --- |
| [01_run_qc.R](workflows/01_run_qc.R) | Checks generated injection-file hashes, imports reference and modified CSVs, runs QC on both, verifies input preservation, and saves complete reports, summaries, check status, and runtime R objects. |
| [02_evaluate.R](workflows/02_evaluate.R) | Rechecks independent expected violations and original prerequisites, enforces zero baseline overlap and unchanged baseline content, validates scoring with hand-worked examples, and exports metrics plus per-edit and per-violation matches. |
| [03_rule_tests.R](workflows/03_rule_tests.R) | Runs four existing test groups from the separately supplied original package, followed by our focused rule, boundary, integration, and report-content checks. Produces133 recorded cases/groups per main run; the original package test files are not included in this delivery. |
| [04_reproducibility.R](workflows/04_reproducibility.R) | Repeats QC on the same injected data and asserts identical issues, checks, six summaries, and dataset information. Saves repeat-run counts/timings and adds outline-section references to rule coverage. |
| [05_supplementary_scenarios.R](workflows/05_supplementary_scenarios.R) | Builds and checks the separate GEN01, LB02, and valid-age scenarios from the full reference. Records control preparation, injection, expected/new findings, scores, unchanged baseline, CSV round trips, repeated-QC equality, and 27-rule coverage. |
| [expected_outputs.csv](workflows/expected_outputs.csv) | The 98 packaged-to-runtime evidence comparisons used by RUN_ALL.R. Declares exact CSV comparison, selected-column comparison for runtime-varying test results, or baseline-filtered new-findings comparison. Includes the optional standards-audit checks. |
| [extended_unit_tests.R](workflows/extended_unit_tests.R) | Defines and executes the 137 interface cases and 112 coverage cells. Each case runs in its own child environment so local variables cannot overwrite runner state; unexpected failures stop execution and create an error record. |
| [injection_10pct/ground_truth_helpers.R](workflows/injection_10pct/ground_truth_helpers.R) | Independent expectation and prerequisite logic for the expanded 10% design, including treatment-arm and AE scenarios. Finds additional interactions without using modified-data QC output to define the expected answer. |
| [injection_10pct/inject_10pct.R](workflows/injection_10pct/inject_10pct.R) | Recreates the 10% main experiment with seed 2026120510 and its 25 injected rule templates. Saves the explicit plan, independent expectations, full change audit, mappings, and input-preservation checks in the runtime directory. |
| [injection_5pct/ground_truth_helpers.R](workflows/injection_5pct/ground_truth_helpers.R) | Independent expectation and prerequisite logic retained for the 5% experiment. Completes planned expectations with missingness/duplicate interactions without deriving truth from modified-data QC findings. |
| [injection_5pct/inject_5pct.R](workflows/injection_5pct/inject_5pct.R) | Recreates the 5% experiment with seed 20261205 from the shared native reference. Builds explicit edits, independent expected violations, prerequisites, complete change logs, row mappings, and data-difference/round-trip checks in the runtime directory. |
| [verify_metadata.py](workflows/verify_metadata.py) | Reads the separately supplied original-package metadata and pinned official sources, then checks terms, bindings, mappings, outline scope, and reference compatibility. Writes this project’s audit results separately; requires an external original-source path, Python, Beautiful Soup, curl, and source access. |

</details>

### Local files outside the delivery

Opening the folder in Finder or R can create local files. They are retained on the local machine and excluded from the delivery ZIP, file inventory, and checksum manifest.

| Local file | Purpose |
| --- | --- |
| `.DS_Store` | macOS Finder folder-view settings. It is not an input, result, or reproduction dependency. |
| `01_data/.Rapp.history` | Command history created by the R graphical application. It is a local session record and is not used by the delivered workflows. |
