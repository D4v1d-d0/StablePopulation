# NEWS for StablePopulation

## 1.1.0 - 2026-12-26

Prepared during the UCM doctoral stage.

### Reconstruction routes and derived profiles

- Adds `reconstruct_population()` for one fixed-beta Weibull reconstruction
  under `R0 = 1`.
- Adds `scan_beta()` to generate constrained candidate profiles and, when a
  terminal-survivorship window is supplied, retain explicitly defined scenario
  profiles rather than select an arbitrary result.
- Adds `select_beta()` to select the constrained candidate with the smallest
  RMSE against observed survivorship, including an explicit warning and stored
  note when the selected beta lies on the boundary of the scanned range.
- Adds `derive_demographic_profile()` to derive the stable structure `R`, raw
  exit-by-death profile `D`, separately normalised `D_relative`, and
  conditional survival `B`.
- Adds `fit_weibull_free()` as a descriptive free two-parameter Weibull
  reference fit that complements the constrained reconstruction route.
- Adds `normalize_fertility()` for the explicit rescaling of a fertility
  schedule relative to a reference survivorship profile before an analysis that
  is deliberately expressed at `R0 = 1`.

### Excel workflows and compatibility

- Adds `run_reconstruction_excel()` as the recommended external-workbook
  interface for fixed-beta reconstruction, beta scanning, observed-
  survivorship selection, and terminal-window scenarios. When called without
  `input_file` in an interactive R session, it opens the operating-system file
  chooser.
- Redesigns `run_reconstruction_excel()` output workbooks. The default
  `output_detail = "standard"` creates `Overview` followed by one
  `Result_<sheet>` worksheet per processed input sheet. `output_detail =
  "full"` additionally writes candidate and scan-profile sheets, followed by
  `Metadata` as the final worksheet.
- Prevents a scan route from presenting an arbitrary first beta as a selected
  result. Scan output now reports stable or terminal-window-admissible
  candidates and clearly states that no unique profile has been chosen.
- Extends `run_reconstruction_excel()` to recognise descriptive legacy headings
  such as `Age (years)`, `mx (Fertility Rate)`, and `lx (Survivorship)`. In
  `mode = "auto"`, a one-value `Beta` column is used for a fixed-beta route
  when observed survivorship is absent.
- Restores the interface of `run_analysis()` from the historical
  StablePopulation 1.0.3 source-tree Excel workflow: the original interactive
  interface, fertility in column B, one fixed beta in cell C2, and one output
  workbook per worksheet/species.

### Reliability and verification

- Supports custom beta bounds in the free Weibull fit even when none of the
  usual optimization starts lies inside the supplied interval. Explicit
  starting values are checked against their bounds.
- Corrects rounding-level survivorship violations within the validation
  tolerance, maintaining non-negative mortality and conditional survival
  in [0, 1]. Larger deviations are rejected.
- Handles a single age class correctly in the historical
  `calculate_population()` helper.

- Uses a shared log-alpha root solver with an analytically derived search
  interval and verification of the conventional Weibull demographic residual.
  Both `find_alphas()` and the extended reconstruction routes use this solver.
  The historical numerical return value of `find_alphas()` is retained for
  valid reconstructions; a failed reconstruction now raises an informative
  error instead of returning a search endpoint.
- Records failed candidates as missing alpha and survivorship values, retaining
  available numerical diagnostics. Excel batch workflows report failed
  reconstructions by sheet and continue processing other sheets. Standard
  output uses the existing Overview status and notes; full output also
  includes candidate diagnostics.
- Adds self-contained numerical regression tests against saved Model-V2022
  MATLAB outputs for *Castor fiber* and *Cervus elaphus*, including the
  historical terminal-window scenario range for *C. fiber*.
- Adds test coverage for the new reconstruction, selection, free-fit,
  normalisation, derived-profile, and Excel-workflow components.

### Documentation and citation

- Standardises source comments, user-facing messages, and package
  documentation in English.
- Clarifies the documentation of the historical demographic helper functions
  `weibull_survival()`, `calculate_population()`, `alpha_objective()`, and
  `find_alphas()` using an input-output-interpretation structure.
- Clarifies the distinction between the route with observed survivorship
  (`select_beta()`) and the scenario route without it (`scan_beta()`), including
  the role of explicit fertility normalisation and the terminal window.
- Adds package-level help for choosing a route and interpreting `lx`, `R`, `D`,
  `D_relative`, and `B`.
- Updates package citation metadata for version 1.1.0, retaining the
  package-level CRAN DOI and the methodological article.
- Updates the maintainer contact to davipala@ucm.es.
- Adds an English vignette, `stablepopulation-workflow`, with a complete
  step-by-step workflow from input fertility and survivorship data to constrained
  Weibull reconstruction, derived demographic profiles, scenario scanning, and
  the Excel interface.
- Adds three additional English vignettes: `function-guide` for explaining the
  purpose and demographic meaning of the main functions, `excel-workflow` for
  preparing external workbooks, and `demographic-interpretation` for reading
  `lx`, `R`, `D`, `D_relative`, `B`, and `lxmx` biologically.
- Keeps the inverse alpha-to-beta exploration route (`solve_beta()` and
  `scan_alpha()`) in historical development material until a concrete
  analytical use case justifies exposing it here.

## 1.0.3 - 2025-07-24

- Added reference to a relevant scientific article in the Description field.
- Improved the documentation for all exported functions: included the
  structure, type, and meaning of the results in the `@return` section.
- Updated `run_analysis()` to use `message()` for console output (instead of
  `cat()`), improving R compatibility and meeting CRAN requirements.
- Replaced Unicode symbols with LaTeX math notation (`\eqn{}`) in the
  documentation for PDF manual generation.
- General cleanup of code and documentation for CRAN submission.

## 1.0.2 - 2025-07-13

- Bumped version to **1.0.2**.
- Added cross-references to imported package functions in documentation.
- Optimized internal functions for better efficiency.

## 1.0.1

- Previous version.
- Create and document all functions.
