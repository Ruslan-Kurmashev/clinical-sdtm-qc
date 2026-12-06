
# Clinical Trial Data Quality and Validation Pipeline

An automated and reproducible R-based framework for clinical trial
data quality assessment using CDISC SDTM demonstration datasets.

**Author:** Ruslan Kurmashev

[![Clinical Data Quality CI](https://github.com/Ruslan-Kurmashev/clinical-sdtm-qc/actions/workflows/qc-tests.yml/badge.svg?branch=main)](https://github.com/Ruslan-Kurmashev/clinical-sdtm-qc/actions/workflows/qc-tests.yml)

![R](https://img.shields.io/badge/R-4.5.3-276DC3)
![SDTM](https://img.shields.io/badge/Data-CDISC%20SDTM-blue)
![QC Rules](https://img.shields.io/badge/QC%20Rules-50-blue)
![Local Coverage](https://img.shields.io/badge/Local%20QC%20Library%20Coverage-100%25-brightgreen)
![Integration Tests](https://img.shields.io/badge/Local%20Integration%20Checks-13%2F13-brightgreen)

## Overview

Clinical trial datasets require systematic quality control before
statistical analysis, clinical interpretation and regulatory reporting.

This project implements a modular clinical data quality validation
pipeline covering structural integrity, data completeness, adverse
event consistency, treatment exposure and temporal reconciliation.

The framework combines medical domain knowledge with reproducible
software engineering, automated testing and clinical data reporting.

It is an independent portfolio and research software project using
demonstration datasets distributed through the Pharmaverse ecosystem.

It is not an official Pharmaverse or CDISC product.

## Key Features

- 50 automated clinical data quality rules.
- SDTM Demographics, Adverse Events and Exposure validation.
- Primary key and referential integrity checks.
- Variable-level missing data profiling.
- Serious adverse event consistency assessment.
- Fatal outcome consistency validation.
- Treatment dose and exposure reconciliation.
- SDTM study day recalculation.
- Calendar date sequence validation.
- Machine-readable QC rule registry.
- Deduplicated clinical error reporting.
- Reusable R validation functions.
- Synthetic unit tests and regression tests.
- End-to-end integration testing.
- Reproducible R dependency management using renv.
- Automated HTML reporting using Quarto.
- GitHub Actions continuous integration configuration.

## Demonstration Results

The following results were obtained using pharmaversesdtm version 1.6.0
and R version 4.5.3.

| Metric | Result |
|---|---:|
| Clinical records analysed | 2,088 |
| SDTM domains | 3 |
| Variables profiled | 80 |
| Automated QC rules | 50 |
| Rules with PASS status | 24 |
| Rules with INCOMPLETE status | 12 |
| Rules with INFO status | 7 |
| Rules with REVIEW status | 4 |
| Rules with ERROR status | 3 |
| Error rule-record pairs | 37 |
| Unique AE records with errors | 34 |
| Subjects affected by AE errors | 21 |
| Local QC function library coverage | 100% |
| Local integration checks passed | 13/13 |
| Identical analytical CSV outputs | 6/6 |

These results describe the internal consistency of demonstration
datasets and do not establish clinical misconduct, regulatory
violations or causal drug safety conclusions.

## Clinical Dataset Overview

| Domain | Description | Records | Variables | Participants |
|---|---|---:|---:|---:|
| DM | Demographics | 306 | 28 | 306 |
| AE | Adverse Events | 1,191 | 35 | 225 |
| EX | Exposure | 591 | 17 | 254 |

Participant counts are not additive across clinical domains.

## Validation Architecture

```mermaid
flowchart TD
    A[SDTM Demonstration Data] --> B[DM]
    A --> C[AE]
    A --> D[EX]

    B --> E[Reusable QC Functions]
    C --> E
    D --> E

    E --> F[50 QC Rules]

    F --> G[Rule Registry]
    F --> H[QC Summary]
    F --> I[Detailed Findings]

    G --> J[Output Validation]
    H --> J
    I --> J

    J --> K[Quarto HTML Report]

    L[Unit and Regression Tests] --> E
    M[Integration Tests] --> J
    N[renv Environment] --> E
    O[GitHub Actions] --> M
```

## Validation Domains

### Structural Integrity

- Missing primary keys.
- Duplicate record keys.
- Cross-domain subject reconciliation.
- Referential integrity.

### Data Completeness

- Missing values.
- Blank character values.
- Completely missing variables.
- Partially populated variables.

### Adverse Event Validation

- Seriousness flag consistency.
- Fatal outcome classification.
- Missing causality assessment.
- Outcome and end-date completeness.

### Exposure Validation

- Negative and missing doses.
- Missing dose units.
- Study-specific placebo dose conventions.
- Missing exposure dates.
- DM and EX treatment reconciliation.

### Temporal Validation

- Start and end date ordering.
- SDTM study day derivation.
- Detection of study day zero.
- First and last treatment date reconciliation.
- Incomplete date handling without imputation.

## Selected Clinical Findings

| Rule ID | Description | Findings |
|---|---|---:|
| AE-001 | Non-serious AE with a positive seriousness criterion | 33 records |
| AE-007 | Fatal outcome classified as non-serious | 3 records |
| AE-005 | Missing causality assessment | 4 records |
| EX-008 | Exposure without last treatment date in DM | 2 subjects |
| EX-010 | Exposure record without end date | 6 records |
| TMP-003-AE-START | Recorded study day inconsistency | 1 record |
| TMP-008 | DM last treatment date precedes known EX start date | 4 subjects |

Some rules identify overlapping records.

The pipeline therefore distinguishes rule-record pairs from
unique affected clinical records.

## Quality Control Statuses

| Status | Meaning |
|---|---|
| PASS | Applicable check completed without a finding |
| ERROR | Internal inconsistency under a defined QC rule |
| REVIEW | Finding requiring additional interpretation |
| INFO | Contextual observation |
| NOT_EVALUABLE | Insufficient information to perform the check |
| NOT_APPLICABLE | Rule does not apply to the observation |
| INCOMPLETE | Rule-level status indicating incomplete evaluability |

These are project-defined statuses rather than official
CDISC CORE severity classifications.

## Project Structure

```text
clinical-sdtm-qc/
│
├── 01_sdtm_data_exploration.R
├── 02_subject_integrity_check.R
├── 03_missing_data_analysis.R
├── 04_adverse_events_validation.R
├── 05_exposure_validation.R
├── 06_temporal_consistency.R
├── 07_run_qc_pipeline.R
├── 08_quality_report.qmd
├── 09_code_coverage.R
├── 10_pipeline_integration_tests.R
│
├── R/
│   └── qc_functions.R
│
├── tests/
│   └── testthat/
│       └── test-qc-functions.R
│
├── config/
│   └── rule_registry.csv
│
├── renv/
│   ├── activate.R
│   └── settings.json
│
├── .github/
│   └── workflows/
│       └── qc-tests.yml
│
├── .Rprofile
├── .gitignore
├── renv.lock
├── README.md
├── LICENSE
└── CITATION.cff
```

The output directory and generated reports are created locally
when the pipeline is executed.

## Requirements

- R 4.5.3.
- Quarto CLI (version 1.11.9 verified in cloud CI).
- Git, if cloning the repository.
- Internet access for restoring R package dependencies.

Core R dependencies include:

| Package | Tested version |
|---|---|
| dplyr | 1.2.1 |
| tibble | 3.3.1 |
| pharmaversesdtm | 1.6.0 |
| testthat | 3.3.2 |
| covr | 4.1.0 |
| rlang | 1.3.0 |
| httr2 | 1.3.0 |
| DT | 0.34.0 |
| knitr | 1.51 |
| rmarkdown | 2.32 |
| renv | 1.2.4 |

The complete dependency environment is recorded in renv.lock.

## Installation

Clone or download the repository and open its root directory
as an R project.

Restore the project environment:

```r
renv::restore()
```

Verify the environment:

```r
renv::status()
```

## Running the Validation Pipeline

From the project root:

```r
source("07_run_qc_pipeline.R")
```

The pipeline loads the reference datasets directly from
pharmaversesdtm and generates the validation outputs.

No manual dataset download is required.

## Running Automated Tests

Execute the unit and regression test suite:

```r
testthat::test_file(
  "tests/testthat/test-qc-functions.R",
  reporter = "summary",
  stop_on_failure = TRUE
)
```

Execute the complete integration test suite:

```r
source("10_pipeline_integration_tests.R")
```

## Code Coverage

Run:

```r
source("09_code_coverage.R")
```

The QC function library achieved 100% measured code coverage
in both the local Windows environment and the independent
GitHub Actions Linux environment.

This measurement applies specifically to R/qc_functions.R.

It does not represent whole-project branch coverage, exhaustive
clinical validation or qualification for regulated use.

## Automated Reporting

Generate the clinical data quality report using Quarto:

```bash
quarto render 08_quality_report.qmd --to html
```

The report includes:

- Executive summary.
- Clinical dataset overview.
- Validation methodology.
- QC status distributions.
- Missing data assessment.
- Adverse event safety findings.
- Exposure reconciliation.
- Temporal consistency assessment.
- Detailed QC findings.
- Rule registry.
- Computational environment.
- Methodological limitations.

## Generated Outputs

The validation pipeline generates the following files locally:

| File | Purpose |
|---|---|
| qc_summary.csv | Summary of all QC rules |
| qc_findings.csv | Detailed validation findings |
| missing_data_profile.csv | Variable completeness |
| dataset_summary.csv | Clinical dataset dimensions |
| exposure_reconciliation.csv | Cross-domain date reconciliation |
| session_info.txt | Computational environment |
| code_coverage_summary.csv | Code coverage results |
| integration_test_summary.csv | Integration testing results |
| reproducibility_checksums.csv | Analytical reproducibility checks |
| 08_quality_report.html | Clinical data quality report |

## Software Quality

The project implements:

- Reusable validation functions.
- Synthetic test fixtures.
- Negative testing.
- Boundary condition testing.
- Clinical logic testing.
- Regression testing.
- End-to-end integration testing.
- Deterministic output verification.
- Input data preservation checks.

Two independent local R processes generated identical MD5
checksums for all six analytical CSV outputs.

All 13 integration check groups passed in both Windows
and GitHub Actions Linux environments.

## Continuous Integration

A GitHub Actions workflow is configured to perform:

1. R environment setup.
2. Dependency restoration using renv.
3. Automated unit and regression testing.
4. Integration testing.
5. Code coverage assessment.
6. Clinical QC pipeline execution.
7. Output validation.
8. Quarto report generation.
9. Analytical reproducibility verification.

**Continuous integration status: successfully verified.**

The first GitHub Actions run completed successfully on
5 December 2026 using Ubuntu 24.04 and R 4.5.3.

All configured workflow steps passed, including dependency
restoration, automated testing, clinical output validation
and Quarto HTML report generation.

| Validation metric | Windows | GitHub Actions (Linux) |
|---|---:|---:|
| Clinical records analysed | 2,088 | 2,088 |
| QC rules | 50 | 50 |
| Variables profiled | 80 | 80 |
| Error rule-record pairs | 37 | 37 |
| Unique AE records with errors | 34 | 34 |
| Affected subjects | 21 | 21 |
| QC function library coverage | 100% | 100% |
| Integration checks | 13/13 | 13/13 |
| Deterministic CSV checks | 6/6 | 6/6 |
| HTML report generation | PASS | PASS |

Deterministic CSV reproducibility was verified independently
within each operating environment. Byte-level equivalence
between Windows and Linux was not separately assessed.

Verified cloud execution:

[GitHub Actions run #1](https://github.com/Ruslan-Kurmashev/clinical-sdtm-qc/actions/runs/47584216995)

Validated commit: `c158268`.

The configured minimum QC library coverage threshold is 90%.

## Data Sources and Attribution

The demonstration input datasets are provided by the
pharmaversesdtm R package, version 1.6.0.

Package documentation:

https://pharmaverse.github.io/pharmaversesdtm/

Package repository:

https://github.com/pharmaverse/pharmaversesdtm

Package DOI:

https://doi.org/10.32614/CRAN.package.pharmaversesdtm

The demonstration datasets originate from the CDISC SDTM/ADaM
Pilot Project and are acknowledged accordingly.

https://github.com/cdisc-org/sdtm-adam-pilot-project

The original datasets are not redistributed in this repository.

The Apache-2.0 license applies to the project's original
software code and does not supersede the terms applicable
to third-party software or CDISC demonstration datasets.

Users should consult the original CDISC Pilot Project
repository for the applicable data usage conditions
and attribution requirements.

Generated subject-level outputs and detailed HTML reports are
excluded from version control by default.

Third-party software and datasets remain subject to their
respective licenses and terms of use.

## Limitations

- This framework uses clinical demonstration datasets.
- It is not an exhaustive implementation of CDISC validation rules.
- It is not a replacement for CDISC CORE or validated commercial tools.
- It does not verify medical coding against a licensed MedDRA dictionary.
- Missing values require study-specific interpretation.
- Clinical findings do not establish drug causality.
- The framework does not modify or correct source clinical datasets.
- Calendar date checks do not constitute full ISO 8601 validation.
- Some exposure rules depend on study-specific conventions.
- Local software testing does not establish regulatory compliance.
- The software has not been qualified for regulated production use.

## Intended Use

This project is intended for educational, research software
development and professional portfolio purposes.

It demonstrates practical competencies in:

- Clinical Data Management.
- Clinical Data Quality.
- Pharmaceutical Data Science.
- Pharmacovigilance Data Analysis.
- Clinical Statistical Programming.
- Reproducible Research.
- Research Software Engineering.
- Automated Software Quality Assurance.

## References

- [Pharmaverse](https://pharmaverse.org/)
- [Pharmaverse SDTM](https://pharmaverse.github.io/pharmaversesdtm/)
- [CDISC SDTM](https://www.cdisc.org/standards/foundational/sdtm)
- [CDISC CORE](https://www.cdisc.org/core)
- [ICH Efficacy Guidelines](https://www.ich.org/page/efficacy-guidelines)
- [FDA: Serious Adverse Events](https://www.fda.gov/safety/reporting-serious-problems-fda/what-serious-adverse-event)
- [testthat](https://testthat.r-lib.org/)
- [covr](https://covr.r-lib.org/)
- [renv](https://rstudio.github.io/renv/)
- [Quarto](https://quarto.org/)

## Citation

Citation metadata is provided in CITATION.cff.

## License

See the LICENSE file for the licensing terms applicable to
the project's original source code.

Third-party components and demonstration datasets retain their
respective licensing terms.

## Author

**Ruslan Kurmashev**

Independent Clinical Data Science and Research Software Project.

Research interests include computational biology, clinical data
quality, biomedical data science, clinical research and
healthcare artificial intelligence.

---

Independent project. No affiliation, endorsement or regulatory
approval by Pharmaverse or CDISC is implied.
