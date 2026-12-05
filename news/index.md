# Changelog

## otargen 3.0.0

#### Open Targets Platform 26.12 migration

- Migrated GraphQL requests to the current Platform endpoint and
  centralized endpoint configuration with the `otargen.api_url` R
  option.
- Updated queries for the 26.12 schema: evidence pagination now uses
  `page { index, size }`, page results are read from `rows`, variant IDs
  use `variantId`, and updated clinical report, adverse event,
  pharmacogenomics, mouse phenotype, DepMap, credible set and
  colocalisation fields are used.
- Replaced cursor pagination in
  [`chemblQuery()`](https://amirfeizi.github.io/otargen/reference/chemblQuery.md),
  [`clinVarQuery()`](https://amirfeizi.github.io/otargen/reference/clinVarQuery.md)
  and
  [`europePMCQuery()`](https://amirfeizi.github.io/otargen/reference/europePMCQuery.md)
  with zero-based `index` pagination. Cursor columns are no longer
  returned.
- Migrated
  [`gwasCredibleSet()`](https://amirfeizi.github.io/otargen/reference/gwasCredibleSet.md)
  and
  [`overlapInfoForStudy()`](https://amirfeizi.github.io/otargen/reference/overlapInfoForStudy.md)
  away from the retired Open Targets Genetics endpoint. Overlap
  calculations now compare GWAS lead variants from Platform study
  credible sets.
- GraphQL errors are now surfaced as R errors instead of being mistaken
  for empty results.
- Updated examples, tests and documentation for the 26.12 schema.

#### Breaking changes

- [`chemblQuery()`](https://amirfeizi.github.io/otargen/reference/chemblQuery.md),
  [`clinVarQuery()`](https://amirfeizi.github.io/otargen/reference/clinVarQuery.md)
  and
  [`europePMCQuery()`](https://amirfeizi.github.io/otargen/reference/europePMCQuery.md)
  now accept `index` instead of the removed cursor argument; the former
  cursor result column is removed.
- [`gwasCredibleSet()`](https://amirfeizi.github.io/otargen/reference/gwasCredibleSet.md)
  output is assembled from current credible-set locus rows, and
  [`overlapInfoForStudy()`](https://amirfeizi.github.io/otargen/reference/overlapInfoForStudy.md)
  reports overlap among study lead variants.

## otargen 2.2.0

#### New Features

- Added
  [`clinicalReportsQuery()`](https://amirfeizi.github.io/otargen/reference/clinicalReportsQuery.md),
  which exposes the harmonised **clinical reports** produced by the new
  [Open Targets
  Mira](https://blog.opentargets.org/introducing-open-targets-mira/)
  pipeline — the individual trial, drug-label and regulatory records
  behind the Platform’s drug-indication (“Clinical Precedence”)
  evidence. Provide either a drug `chemblId` (returns all distinct
  reports linked to the drug’s indications) or a vector of `reportIds`
  (fetched directly via the Platform’s `clinicalReports` root query).
  Returns a tidy tibble with one row per report, including clinical
  stage, trial phase and status, primary purpose, sponsor, countries,
  and the associated diseases and drugs.

## otargen 2.1.0

#### New Features

- Added
  [`targetLiability()`](https://amirfeizi.github.io/otargen/reference/targetLiability.md),
  a convenience wrapper that combines
  [`geneticConstraintQuery()`](https://amirfeizi.github.io/otargen/reference/geneticConstraintQuery.md),
  [`safetyQuery()`](https://amirfeizi.github.io/otargen/reference/safetyQuery.md)
  and (optionally)
  [`depMapQuery()`](https://amirfeizi.github.io/otargen/reference/depMapQuery.md)
  into a single target-liability score (0-1) with a written rationale
  and recommendation, flagging genes that look risky for full inhibition
  versus those that may tolerate a partial or tissue-restricted approach
  (requested in issue
  [\#16](https://github.com/amirfeizi/otargen/issues/16)).

#### Bug Fixes

- [`gwasColocalisation()`](https://amirfeizi.github.io/otargen/reference/gwasColocalisation.md):
  fixed a “column doesn’t exist” error that occurred when a study locus
  returned a single colocalisation row. Results are now extracted via
  nested access instead of relying on flattened column names, which
  works for one or many rows.

## otargen 2.0.1

CRAN release: 2026-05-23

#### New Features

- Added five built-in plotting functions for visualizing query outputs:
  - [`plot_adverse_events()`](https://amirfeizi.github.io/otargen/reference/plot_adverse_events.md):
    Lollipop chart of adverse events ranked by log-likelihood ratio.
  - [`plot_interactions()`](https://amirfeizi.github.io/otargen/reference/plot_interactions.md):
    Circular network graph of protein interaction partners.
  - [`plot_l2g()`](https://amirfeizi.github.io/otargen/reference/plot_l2g.md):
    Horizontal bar chart of locus-to-gene prediction scores.
  - [`plot_colocalisation()`](https://amirfeizi.github.io/otargen/reference/plot_colocalisation.md):
    Scatter plot of H4 posterior vs colocalising variant count.
  - [`plot_indications()`](https://amirfeizi.github.io/otargen/reference/plot_indications.md):
    Bar chart of drug indications colored by clinical trial stage.
- Added `ggplot2` as a package dependency.

#### Bug Fixes

- Fixed HTTP 400 errors caused by Open Targets Platform API schema
  changes (renamed/removed fields):
  - [`chemblQuery()`](https://amirfeizi.github.io/otargen/reference/chemblQuery.md):
    Removed deprecated `variantEffect`, `clinicalStatus`; renamed
    `clinicalPhase` to `clinicalStage`, `studyStopReason` to
    `trialWhyStopped`, `studyStopReasonCategories` to
    `trialStopReasonCategories`.
  - [`clinVarQuery()`](https://amirfeizi.github.io/otargen/reference/clinVarQuery.md):
    Removed deprecated `variantEffect` from Evidence query.
  - [`geneBurdenQuery()`](https://amirfeizi.github.io/otargen/reference/geneBurdenQuery.md):
    Removed deprecated `variantEffect` from Evidence query.
  - [`orphanetQuery()`](https://amirfeizi.github.io/otargen/reference/orphanetQuery.md):
    Removed deprecated `variantEffect` from Evidence query.
  - [`indicationsQuery()`](https://amirfeizi.github.io/otargen/reference/indicationsQuery.md):
    Renamed `maxPhaseForIndication` to `maxClinicalStage`; replaced
    `references` with `clinicalReports`.
  - [`knownDrugsChemblQuery()`](https://amirfeizi.github.io/otargen/reference/knownDrugsChemblQuery.md):
    Replaced removed `knownDrugs` field on `Drug` type with
    `indications` + `clinicalReports`.
  - [`knownDrugsGeneQuery()`](https://amirfeizi.github.io/otargen/reference/knownDrugsGeneQuery.md):
    Replaced removed `knownDrugs` field on `Target` type with
    `drugAndClinicalCandidates`.
  - [`geneOntologyQuery()`](https://amirfeizi.github.io/otargen/reference/geneOntologyQuery.md):
    Renamed `name` to `label` on `GeneOntologyTerm` type.
  - [`interactionsQuery()`](https://amirfeizi.github.io/otargen/reference/interactionsQuery.md):
    Changed `sourceDatabase` parameter type from `String` to
    `InteractionSourceEnum`; fixed error when `sourceDatabase` is NULL
    (the default) by omitting it from the GraphQL variables.

------------------------------------------------------------------------

## otargen 2.0.0

CRAN release: 2025-07-15

#### Major Release

Following [Open Targets’
announcement](https://community.opentargets.org/t/open-targets-genetics-will-be-deprecated-on-9-july-2025/1796),
Open Targets Genetics has been officially merged into the Open Targets
Platform API. Consequently, **otargen 2.0.0 represents a complete
overhaul** of the package’s functionality to support this unified API
endpoint and schema.

##### What’s New

- 🔁 **Unified API Integration**: Full migration from the deprecated
  Open Targets Genetics GraphQL API to the new Platform GraphQL API.
- 🔍 **Expanded Query Support**: Includes all major data types now
  available in the merged schema.
- 📘 **Updated Documentation**: All help files and vignettes have been
  rewritten to reflect new function usage.
- 📄 **New Example Articles**: Practical use cases demonstrating the new
  API queries.
- **Deprecation Notice**: Many query functions from version 1.1.5 are
  now deprecated but retained for backward compatibility where possible.

We **highly recommend** upgrading to otargen 2.0.0 for the best
experience with the latest Open Targets Platform API.

------------------------------------------------------------------------

## otargen 1.1.5

CRAN release: 2024-09-21

#### Resubmission to CRAN

#### Added frequently requested query functions from Open Target to the package

- chemblQuery(): This function queries the Open Targets GraphQL API to
  retrieve ChEMBL data for a specified gene and disease, including
  evidence from the ChEMBL datasource.
- clinvarQuery(): This function queries the Open Targets GraphQL API to
  retrieve ClinVar data for a specified gene and disease, including
  evidence from the NCBI datasource.
- knownDrugsQuery(): This function queries the Open Targets GraphQL API
  to retrieve known drugs data for a specified gene.
- mousePhenotypesQuery(): This function queries the Open Targets GraphQL
  API to retrieve mouse phenotypes data for a specified gene.
- compGenomicsQuery() This function queries the Open Targets GraphQL API
  to retrieve comparative genomics data for a specified gene.

## otargen 1.1.4

#### Bug fixed for `overlapInfoForStudy()` function.

## otargen 1.1.3

## otargen 1.1.2

## otargen 1.1.1

CRAN release: 2024-02-21

#### Updated the examples article

- Fixed several inconsistencies between parameters naming in the
  functions used in the examples article and the main function in the
  package.
- Streamline the examples description to be short and organized.
- Added additional plotting case for example 7 for the additional
  parameters that has been added in the current version to the
  `plot_l2g` function.

#### Bug Fixes

- Fixed and issue with the
  [`plot_l2g()`](https://amirfeizi.github.io/otargen/reference/plot_l2g.md)
  function for the cases when the `disease` parameter were not selected.
  The previous function were plotting only top disease for one gene. The
  function now updated with two more parameters to expand the
  [`plot_l2g()`](https://amirfeizi.github.io/otargen/reference/plot_l2g.md)
  functionality for plotting disease agnostic scenario. These two
  parameters are:

- `top_n_disease` (default: `1`): Determines the number of top diseases
  to plot for each gene, ranked by L2G score. Increase this value to
  include more diseases in the analysis. Use in conjunction with being
  disease-agnostic to dynamically select the top diseases for each gene.

- `l2g_cutoff` (default: `0.5`): Sets the minimum L2G score threshold
  for diseases to be considered in the plot. Increasing this value can
  help reduce plot clutter by focusing on higher-confidence
  associations.

## otargen 1.1.0

CRAN release: 2023-12-12

#### Bug Fixes

- Fixed an issue in the `variantInfo` function where the wrong variable
  (`result`) was being referenced, leading to an ‘object not found’
  error. Modified `variantInfo()` to correctly process the API response
  data. Additionally, added checks to ensure that the results are not
  `NULL` before processing, which improves the function’s robustness and
  error handling.

#### Test Suite Enhancement

- Improved the `test plot_l2g.R` test case to provide better error
  handling and diagnostic information. The test now uses a `tryCatch`
  block to gracefully handle errors and explicitly fail with a clear
  message, enhancing the reliability and maintainability of the test
  suite.

#### Bug Fix

- Fixed the issue with `genesForVariant()` on giving an error when using
  `rsId` variants.

#### Code Improvement

- Updated all functions to include connection timeout checks. Added
  try-catch blocks to handle timeouts during API requests gracefully,
  ensuring that the functions provide informative error messages and
  fail safely in case of network or connection issues.

## otargen 1.0.0

CRAN release: 2023-06-23

#### Initial Release

- This is the first release of otargen.
