# StepRegShiny NEWS

## Version 1.7.0 (2026-12-18)

Requires StepReg (>= 1.7.0).

### New features

- **NEW**: "Keep model hierarchy" checkbox (`hierarchy = "single"`): an interaction enters only after its lower-order terms and they cannot leave while it is in the model.
- **NEW**: "Grouped terms" box (`group`): terms separated by commas, groups by semicolons (e.g. `x1, x2, x1:x2; x3, x4`); each group enters and leaves as one candidate with a joint test.
- **NEW**: options for `best_n` (subset strategy), `seed` (data splitting and feature sampling), `weight` (a numeric column; removed from the predictors of a formula with `.`) and `tolerance`, under "Step 6: Advanced Options".
- **NEW**: metric `SBC` for multivariate linear models, which StepReg already supported.
- **NEW**: example datasets `affairs` and `tobacco`.
- Errors from `stepwise()` are shown as a notification and in the Results tab instead of a placeholder.

### Bug fixes

- **FIX**: every analysis with the default 'Test ratio' of 0 failed with "undefined columns selected": since StepReg 1.6.5 the performance table exists only with a test set, and the app called `performance()` unconditionally. The Model Performance tab and the report now ask for a test ratio above 0 instead.
- **FIX**: the significance level sliders were defined three times each with the same input ids (`sle`, `sls`); with duplicated ids only one slider is bound, so the value set for multivariate linear or glm/Cox models could be ignored. There is now one slider each.
- **FIX**: multivariate formulas (`cbind(y1, y2) ~ ...`) were detected on the right-hand side of the formula only, so the metrics chosen for multivariate models were ignored and the univariate list (usually empty) was passed to `stepwise()`.
- **FIX**: the standalone app (`inst/shiny`, deployed to shinyapps.io) located `report.Rmd` with `system.file(package = "StepRegShiny")`, which is empty when the package is not installed, so the report download failed there; it now falls back to `report.Rmd` next to `app.R`. The About page no longer names StepRegShiny literally in `packageVersion()`, so deployment does not list StepRegShiny as a dependency.
- **FIX**: the HTML report called `plot_grid()` without loading 'cowplot' and failed when rendered from the installed package.
- **FIX**: `feature_ratio` is applied by `stepwise()` to the entry steps of forward and bidirection selection; the slider is now shown for both.
- **FIX**: tooltips of the significance levels named the wrong tests (Cox entry uses a likelihood ratio test, Gamma removal a Wald t test; "poission").

### Documentation

- Formula examples describe interactions written separately and nested effects with a factor; the About page lists the current features and reads the citation (The R Journal 2026, doi:10.32614/RJ-2026-005) from the installed StepReg.
- `tools/sync_standalone.R` writes `inst/shiny/*_standalone.R` from `R/server.R`, `R/ui.R` and `R/utils.R`.

## Version 1.6.1 (2025-10-22)

### Initial Release

- **NEW PACKAGE**: StepRegShiny is a new companion package to StepReg
- **FEATURE**: Interactive Shiny web interface for stepwise regression analysis
- **FEATURE**: Support for multiple regression types (linear, logistic, Cox, Poisson, Gamma, negative binomial)
- **FEATURE**: Multiple stepwise selection strategies (forward, backward, bidirectional, subset)
- **FEATURE**: Comprehensive visualization tools and report generation
- **FEATURE**: Model voting across different strategies and metrics
- **CHANGE**: Shiny components separated from main StepReg package for better modularity
- **DEPENDENCY**: Requires StepReg package to function

### Migration from StepReg

This package contains the Shiny application components that were previously part of the main StepReg package. Users who were using the `StepRegGUI()` function from StepReg should now install and use this separate package.

**Migration steps:**
1. Install StepRegShiny: `install.packages("StepRegShiny")`
2. Use the new function: `StepRegShiny::StepRegGUI()`
3. The original StepReg package no longer includes Shiny components
