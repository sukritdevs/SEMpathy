# SEMpathy — Future Development Plan

**Run the app:**
```
"C:\Program Files\R\R-4.6.0\bin\Rscript.exe" "D:\1 Work\1 Coding Project\SEM Automation\alpha\run_SEMpathy.R"
```

---

This document catalogues potential features and improvements, roughly ordered by priority and implementation effort. Each item includes a motivation, a technical sketch, and any known dependencies or blockers.

---

## Contents

- [Tier 1 — Completed](#tier-1--completed)
- [Tier 2 — High value, higher effort](#tier-2--high-value-higher-effort)
- [Tier 3 — Nice to have](#tier-3--nice-to-have)
- [Infrastructure and code quality](#infrastructure-and-code-quality)
- [Potential open-source readiness checklist](#potential-open-source-readiness-checklist)

---

## Tier 1 — Completed

The following items have been implemented:

| # | Feature | Where |
|---|---------|-------|
| 1.1 | **CFA export** — `generate_cfa_output_dir()` writes fit indices, loadings, parameter estimates, path diagram, lavaan summary, and modification history to a ZIP | Tab 3③ "Export CFA" + Tab 6 |
| 1.2 | **Item removal from within CFA** — `selectInput` + "Remove & Refit" removes a weak-loading item and immediately refits without leaving Tab 3②; "Re-add" reverses the removal | Tab 3② sidebar |
| 1.3 | **Model-implied reliability** — `get_model_implied_reliability()` calls `semTools::reliability()` post-CFA; shows Omega_h, Omega_t, AVE | Tab 3③ below loadings |
| 1.4 | **Session save and restore** — `saveRDS` with two flavours (with/without data); restored via `fileInput` on Tab 1; lavaan objects in model registry stripped before serialization | Tab 1 sidebar + Tab 6 |
| 1.5 | **Johnson-Neyman regions of significance** — quadratic solve for Z-boundary points; t-statistic plot with significance shading and rug overlay | Tab 5 |
| 1.6 | **Mediation (indirect effects)** — labeled lavaan syntax with `:=`; simple, parallel, and serial chains; bootstrap BCA CI or delta-method SE; estimator auto-override to ML for WLS-family | Tab 4 right panel |
| 1.7 | **Measurement invariance testing** — configural → metric → scalar → strict; ΔCFI-primary decision rule; auto-generated text interpretation; failed steps highlighted in yellow; post-invariance structural path comparison (LRT) | Tab 3④ (CFA-level) + Tab 4 bottom (SEM-level) |
| 1.8 | **Model comparison registry** — named model snapshots with CFI, TLI, RMSEA, SRMR, AIC, BIC, N_params; LRT between any two saved models | Tab 4 right panel |
| 1.9 | **Multi-path moderation + per-path slopes/JN** — tests W on all paths enumerated from the mediation setup; per-path simple slopes, slope difference test, and J-N analysis in an expandable panel | Tab 5 |
| 1.10 | **Tab 2 sub-tabs: Totals and Descriptives** — compute mean/sum scores; descriptive statistics (N, Mean, SD, Skewness, Kurtosis with flags); Pearson/Spearman correlations; normality tests (SW, AD, KS) | Tab 2② and Tab 2③ |

**Additional fixes in this batch:**
- Simple slopes graph recoloured (blue/purple/green; all solid; no red/dotted)
- "Show mean level (0 SD)" and "Show 95% CI ribbons" checkboxes on slope plot
- Slope difference test added before the slopes table
- CFA model syntax is now editable in Tab 3③ with auto-sync from scales
- Full SEM export expanded to 18 numbered files (invariance tables, structural comparison, mediation syntax, multi-path results)

---

## Tier 1 (former) — reference entries kept for context

### 1.1 Export CFA results separately

**Current gap**: The Tab 6 download button requires a fitted SEM. CFA-only sessions produce no exportable output.

**Plan**: Add a second download button in Tab 3 Phase ③ that exports:
- `cfa_fit_indices.csv`
- `cfa_parameter_estimates.csv`
- `cfa_loadings.csv` (formatted version of the loadings table)
- `cfa_path_diagram.png`
- `cfa_lavaan_summary.txt`
- `modification_history.txt`

A separate `generate_cfa_output_dir()` helper in `helpers.R` handles this cleanly without modifying `generate_output_dir()`.

---

### 1.2 Item removal from within CFA (without returning to Tab 2)

**Current gap**: If a loading comes back < .40 in the per-factor CFA phase, the user must navigate back to Tab 2, uncheck the item, and re-confirm scales — resetting all CFA work done so far.

**Plan**: Add a "Remove item" action in the per-factor loadings table (a small ✕ button per row). Clicking it removes the item from `rv$latent_vars[[fac]]` and immediately re-runs `fit_per_factor_btn`'s logic. This requires no navigation and preserves other factors' fits.

**Technical note**: DT's `actionButton` in a row requires Shiny's `DT` extension with `escape = FALSE` and an `observeEvent` on a dynamically generated button ID. A simpler implementation: add a separate `selectInput` below the table labelled "Remove item from this factor" and a "Remove & Refit" button.

---

### 1.3 Reliability after CFA (model-implied omega via semTools)

**Current gap**: Reliability is computed on raw item data before CFA using `psych::omega()`, which does its own internal factor extraction. This is a reasonable pre-CFA diagnostic, but once the measurement model is established, model-implied omega from `semTools::reliability()` is more defensible for reporting.

**Plan**: After the joint CFA is fitted (Tab 3③), add a "Model-implied reliability" section that calls:

```r
semTools::reliability(rv$cfa_fit)
```

This returns omega_h (hierarchical), omega_t (total), and alpha for each factor in the fitted CFA. Display alongside the pre-CFA estimates as a comparison table.

**Dependency**: `semTools` package.

---

### 1.4 Save and restore session state

**Current gap**: Closing the browser or reloading the app loses all work. Sessions cannot be shared or reproduced.

**Plan**: Add an "Export session" button (Tab 6) that serialises `rv` to an `.rds` file via `saveRDS()`. Add a "Restore session" file input on Tab 1 that reads the `.rds` and restores all `rv` fields. The restore process should skip `rv$df` (re-upload data separately for privacy) or optionally include it.

**Considerations**: Session files will be large if `rv$df` is included. Offer two flavours: with data (for local use) and without data (for sharing model specifications only).

---

### 1.5 Johnson-Neyman regions of significance

**Current gap**: The current simple slopes analysis tests significance at exactly ±1 SD of the moderator. The Johnson-Neyman technique identifies the *range* of moderator values at which the slope of X on Y is significant — more informative than the two-point spotlight analysis.

**Plan**: In `helpers.R`, add `run_johnson_neyman(fit_obj, x_var, z_var, y_var, alpha = 0.05)`:

```r
# Given the quadratic formula from:
# t(z) = (b_x + b_xz*z) / sqrt(var_x + z^2 * var_xz + 2*z * cov)
# set t = t_critical and solve for z
# Region of significance is outside the two roots
```

The result renders as a number line plot with the significant region shaded, overlaid on a histogram of observed Z values.

---

### 1.6 Mediation analysis (indirect effects)

**Current gap**: The SEM tab specifies paths and reports direct effects. Many social science models involve mediation (X → M → Y). Indirect effects require bootstrapped CIs and currently require manual lavaan syntax.

**Plan**: Add a "Define indirect effects" panel in Tab 4. The user selects X, M (mediator), Y from dropdowns and clicks "Add Mediation Path". The app auto-generates:
```
M ~ a * X
Y ~ b * M + c * X
ab := a * b
```
After fitting, `parameterEstimates(boot.ci.type = "bca.simple", level = 0.95)` reports the indirect effect with bootstrapped CI. Display in a dedicated "Indirect effects" table below the structural paths table.

**Technical note**: Bootstrapped mediation is slow (typically 1000–5000 resamples). Consider a progress bar (`withProgress`) and a lower default (e.g., 200 resamples) with a user-configurable slider.

---

## Tier 2 — High value, higher effort

### 2.1 Multiple imputation support

**Current gap**: Only pairwise and listwise deletion are fully supported (FIML works only with ML/MLR). The user originally noted interest in working with multiply imputed datasets.

**Plan**: Accept a list of imputed datasets (e.g., output from `mice::complete(mids, action = "all")`) or a `.rds` file containing a `mids` object. For each imputed dataset, fit the specified CFA/SEM, then pool results using Rubin's rules. Display pooled estimates with between- and within-imputation variance breakdown.

**Key packages**: `mice`, `semTools::runMI()` (which handles pooling for lavaan models natively).

**Complexity**: The Shiny app would need a separate "imputed data" mode toggle on Tab 1. All downstream steps would need to handle list-of-results rather than single-result objects. `rv$cfa_fit` would become a list; pooled fit indices would be averages. This is a significant structural change.

---

### 2.2 Bifactor model support

**Current gap**: The "higher-order factor" option adds a second-order latent variable. True bifactor models (general factor + orthogonal specific factors) require a different lavaan specification and are a common alternative for scales with subfactors.

**Plan**: Add "Bifactor" as a fourth option in the Tab 3① factor structure panel. When selected:
- User chooses the general factor name
- User assigns items to specific factors (reusing the sub-factor UI from Tab 2)
- The model is specified as:
  ```
  G =~ item1 + item2 + ... + itemN
  S1 =~ item1 + item2 + item3
  S2 =~ item4 + item5 + item6
  ```
  with `orthogonal = TRUE` for the S factors
- Bifactor reliability indices (omega_h, omega_s per specific factor) are computed via `psych::omega()` or `semTools::reliability()`

**Research context**: Bifactor models are particularly relevant for constructs like depression (general distress + specific cognitive/somatic components) that the user explicitly mentioned.

---

### ~~2.3 Measurement invariance testing~~ — **IMPLEMENTED** (see Tier 1, item 1.7)

Configural → metric → scalar → strict testing is live at both the CFA level (Tab 3④) and the full SEM level (Tab 4 bottom). Includes ΔCFI-primary decision rule, auto-generated interpretation text, failed-step highlighting, and a post-invariance structural comparison LRT panel.

---

### 2.4 Drag-and-drop path diagram builder

**Current gap**: The Tab 4 path builder uses dropdowns and buttons. While functional, it is not as intuitive as visually drawing arrows between construct boxes.

**Plan**: Replace the wellPanel builder with an interactive canvas using one of:
- **`DiagrammeR`** with custom Shiny click handlers
- **`visNetwork`** with nodes (latent variables) and editable edges (paths)
- A custom JavaScript widget that renders an SVG canvas, allowing click-to-connect interactions

The canvas would show latent variable nodes. Clicking a node selects it as the source; clicking another node creates an edge (structural path). Edge type (regression `~` vs. covariance `~~`) toggled via a button. The lavaan syntax textArea stays live-updated from the diagram state.

**Complexity**: High. Requires either a mature R package that already handles this (none do perfectly) or a custom HTMLwidget, which is a significant JavaScript project.

---

### 2.5 APA-style output table generator

**Current gap**: Results are shown in interactive DT tables but cannot be directly pasted into a manuscript.

**Plan**: Add a "Generate report" button in Tab 6 that renders an R Markdown document via `rmarkdown::render()`. The output (Word or HTML) would include:
- Participant descriptive statistics table
- Reliability table (formatted per APA 7)
- CFA fit indices table
- Factor loadings table
- SEM path coefficients table
- Moderation results table (with interaction coefficient)
- Simple slopes table
- Path diagram figure
- Inline text snippets ready to paste ("The measurement model demonstrated acceptable fit: CFI = .94, RMSEA = .06 [.04–.08], SRMR = .07.")

**Key packages**: `rmarkdown`, `officer` (for Word), `flextable` (for APA tables in Word), `papaja` (APA-compliant R Markdown templates).

---

### ~~2.6 Model comparison~~ — **IMPLEMENTED** (see Tier 1, item 1.8)

The Model Registry in Tab 4 saves named snapshots with CFI, TLI, RMSEA, SRMR, AIC, BIC, N_params, and status. Any two saved models can be compared via `lavTestLRT()`. Non-nested comparison uses AIC/BIC from the registry table. Note: nested detection is manual — the user is responsible for selecting genuinely nested models for LRT.

---

### 2.7 Cross-lagged panel model (CLPM) support

**Current gap**: The app assumes a cross-sectional measurement design. Many datasets are longitudinal and require cross-lagged specifications.

**Plan**: Add a "Longitudinal / CLPM" mode toggle on Tab 1 that activates a time-wave selection UI. Users assign columns to waves and construct names. The app auto-generates the CLPM or random-intercept CLPM (RI-CLPM) lavaan syntax:

```
# RI-CLPM for two constructs, two waves
# Random intercepts
RI_A =~ 1*A1 + 1*A2
RI_B =~ 1*B1 + 1*B2
# Occasion-specific components
wA1 =~ 1*A1; wA2 =~ 1*A2
wB1 =~ 1*B1; wB2 =~ 1*B2
# Cross-lagged paths
wA2 ~ wA1 + wB1
wB2 ~ wB1 + wA1
```

**Reference**: Hamaker, Kuiper & Grasman (2015) for RI-CLPM rationale. This model type is increasingly expected in longitudinal mediation work.

---

## Tier 3 — Nice to have

### 3.1 Per-item descriptive statistics panel

Tab 2③ already provides descriptive statistics (N, Mean, SD, Median, Min, Max, Skewness, Kurtosis with flags) for computed totals and raw items selected by the user. What is not yet covered: an automatic per-item breakdown scoped to each scale's raw items, visible directly within Tab 2①'s scale panels before CFA. This would surface item-level problems (extreme skewness, high % missing) at the point where items are being assigned, rather than requiring the user to navigate to Tab 2③.

**Key function**: `psych::describe()`.

---

### 3.2 Parallel analysis for factor number determination

When a scale is marked as multi-factor but the user is unsure how many sub-factors to extract, run a parallel analysis via `psych::fa.parallel()` and show the scree plot. The suggested number of factors pre-populates the sub-factor textArea with the appropriate number of blank sub-factor lines.

---

### 3.3 Exploratory factor analysis (EFA) pre-screening

Before committing to a CFA specification for a scale, optionally run an EFA on the items (`psych::fa()`) to inspect the empirical factor structure. The EFA loadings table and scree plot appear in a collapsible panel in Tab 2, informing how many sub-factors to define and which items to assign.

**Caveat**: EFA and CFA should ideally use different datasets (split-half or separate samples). Flag this caveat prominently in the UI.

---

### 3.4 Profile plots for latent variable scores

After a SEM is fitted, extract factor scores (`lavPredict()`) and plot distributions and profile comparisons (e.g., high vs. low anxiety profiles on depression). Useful for cluster-based follow-ups.

---

### 3.5 Sensitivity analysis for MI threshold

The current MI threshold (10) is fixed in `config.R`. Add a slider in Tab 3 that adjusts the threshold live, updating the MI suggestion tables without re-fitting. This helps users understand how many modifications would be needed under stricter or more liberal thresholds.

---

### 3.6 Heterotrait-monotrait ratio (HTMT) for discriminant validity

After fitting the joint CFA, compute HTMT ratios for all factor pairs:
```
HTMT = (mean inter-factor correlations) / sqrt(mean intra-factor correlations × mean intra-factor correlations)
```
Display a matrix and flag pairs where HTMT > .85 (strict) or > .90 (lenient), which would suggest discriminant validity problems.

**Package**: `semTools::htmt()`.

---

### 3.7 Local fit evaluation (SEPC, correlation residuals)

Beyond global fit indices, show a heatmap of standardized expected parameter changes (SEPC) and residual correlations between observed items. Items with large residuals that are not already freed (by MI) stand out visually. This is a more diagnostic view than a single RMSEA.

---

### 3.8 Dark mode / theming

Use `bslib` instead of plain Bootstrap to enable a user-selectable theme (light/dark, accessible colour palettes). Also enables a consistent and more modern visual appearance.

```r
ui <- navbarPage(..., theme = bslib::bs_theme(bootswatch = "flatly"))
```

---

### 3.9 Configurable fit threshold UI

Currently thresholds are only changeable by editing `config.R`. Add a "Settings" modal (gear icon in the navbar) where the user can adjust CFI_good, RMSEA_acceptable, MI_threshold, ORDINAL_MAX_UNIQUE, etc., and have them persist for the session.

---

## Infrastructure and Code Quality

### Modular observers

As the app has grown, `server` is a single function containing all observers. Consider splitting into `R/server_tab1.R`, `R/server_tab2.R`, etc., each containing a `tab_X_server(input, output, session, rv)` function, sourced from `server`. This improves navigability without changing behaviour.

### Unit tests for helpers.R

`helpers.R` contains all pure functions and is fully testable without Shiny. A `tests/` directory with `testthat` tests for:
- `extract_prefix()` edge cases
- `check_reverse_coding()` with synthetic data
- `get_fit_indices()` output structure
- `run_simple_slopes()` with known parameter values

would catch regressions when adding new features.

### Async fitting with `future` and `promises`

CFA and SEM fitting can take 5–30 seconds for large models or many observations. During this time the UI freezes. Using `future::future()` and `promises::then()` moves fitting to a background process:

```r
future::plan(future::multisession)
observeEvent(input$fit_cfa_btn, {
  promise <- future({
    fit_cfa(model, df, ...)
  }) %...>% (function(result) {
    if (is_lav(result)) rv$cfa_fit <- result
  })
})
```

This requires care around reactive dependencies but significantly improves perceived responsiveness.

### Configuration file UI / `.env` style

Replace `config.R` with a YAML config file (`config.yml`) parsed by `config::get()`. This makes configuration environment-specific (development vs. deployed) and separable from R code. Useful if the app is eventually deployed on a server.

### Logging

Add structured logging via `logger::log_info()` or `futile.logger::flog.info()` so that model fitting events, modification history, and errors are written to a log file alongside the session. This is particularly useful for debugging modsem integration issues where error messages from DA methods can be cryptic.

---

## Tier 4 — Scale Validation & Full SEM Paper Pipeline

The long-term vision for SEMpathy is to cover the full workflow for two major paper types: **scale validation papers** and **full structural equation modelling papers**. Below are the missing features for each.

---

### Scale Validation Paper Pipeline

A complete scale validation paper typically reports: item analysis → EFA → CFA → reliability → validity evidence → invariance testing. SEMpathy currently covers CFA onward; the following would complete the pipeline.

#### 4.1 Item analysis panel (pre-CFA)
- Item-total correlations, corrected item-total correlations, inter-item correlations
- Flag items with corrected r < .30 as weak (Nunnally & Bernstein, 1994)
- Item deletion impact: show α-if-item-deleted for each item
- Response distribution (bar chart per item) to detect ceiling/floor effects

#### 4.2 Exploratory Factor Analysis (EFA) with rotation
- `psych::fa()` with promax (oblique) and varimax (orthogonal) rotation options
- Parallel analysis (`psych::fa.parallel()`) to determine number of factors
- Scree plot and factor loading matrix with suppressed small loadings (< .30)
- Cross-loading detection and recommendations
- EFA → CFA hand-off: pre-populate CFA syntax from EFA structure

#### 4.3 Convergent and discriminant validity
- Average Variance Extracted (AVE) per factor (should be > .50; Fornell & Larcker, 1981)
- Composite Reliability (CR, should be > .70) — distinct from Cronbach's α
- HTMT ratios (Henseler et al., 2015): flag HTMT > .85
- Fornell-Larcker criterion matrix: compare AVE to squared inter-factor correlations
- Multi-trait Multi-method (MTMM) matrix if convergent measures are provided

#### 4.4 Normative data and percentile scoring
- After confirming scales, compute percentile ranks from sample distribution
- Option to export a norm table (raw score → percentile) for clinical/applied use

#### 4.5 Known-groups validity
- Test mean differences across groups on latent means (requires scalar invariance)
- Cohen's d effect sizes between groups
- One-way ANOVA on scale totals as a quick check before latent-variable group comparison

#### 4.6 Test-retest reliability (longitudinal upload)
- Accept a second-wave data file matched by participant ID
- Compute intraclass correlation coefficient (ICC) using `psych::ICC()`
- Minimal Detectable Change (MDC) and Standard Error of Measurement (SEM_measurement)

---

### Full SEM Paper Pipeline

A complete SEM paper requires: measurement model → fit assessment → modification → cross-validation → mediation/moderation → invariance.

#### 4.7 Cross-validation / model replication
- Split-sample or k-fold cross-validation of CFA/SEM
- Calibration sample: develop model; Validation sample: test replication
- Report ΔCFI between calibration and validation samples

#### 4.8 Power analysis for SEM
- A priori power using `semPower` package: determine minimum N for given df, effect size, α
- Post-hoc power report: given fitted model and N, estimate achieved power
- Sensitivity analysis: what minimum effect size is detectable at current N?

#### 4.9 Equivalent models check
- List statistically equivalent models (same df, same fit) using Lee-Hershberger replacement rules
- Warn user that model fit alone cannot distinguish between equivalent specifications

#### 4.10 Indirect effects with covariates (PROCESS-style)
- Conditional process analysis: mediation + moderation in one model (Hayes, 2022 PROCESS)
- Index of moderated mediation (Hayes, 2015)
- Bootstrapped conditional indirect effects at values of W

#### 4.11 Latent growth curve models (LGC)
- For longitudinal data: specify intercept and slope factors across ≥ 3 time points
- Free vs. constrained slope factor loadings
- Add time-varying and time-invariant covariates
- Plot estimated growth trajectories with individual variation

#### 4.12 Sensitivity analysis and robustness checks
- Refit with alternative estimators (WLSMV vs MLR vs ML) and compare key parameters
- Refit excluding outliers (Mahalanobis distance-based)
- Report standardised vs unstandardised solutions side-by-side

#### 4.13 APA-ready manuscript tables (Word/PDF export)
- `flextable` or `officer`-based Word export for all key tables
- Inline text snippets: "The model demonstrated acceptable fit, χ²(df) = X.XX, CFI = .XX, RMSEA = .XX [90% CI: .XX–.XX], SRMR = .XX."
- Auto-formatted references section for all methods used

#### 4.14 Preregistration checklist
- Interactive checklist aligned with OSF SEM preregistration template
- Flags if the user is making undisclosed model modifications (MI-based changes that were not pre-specified)
- Generates a preregistration stub document

---

## Potential Open-Source Readiness Checklist

If the tool is eventually open-sourced, the following would be needed:

- [ ] Replace all hard-coded personal assumptions (e.g., ordinal threshold of 7) with documented, user-configurable defaults
- [ ] Add a `CONTRIBUTING.md` explaining the code structure and how to add a new tab
- [ ] Write a proper `README.md` with screenshots, installation instructions, and a quick-start example dataset
- [ ] Create a synthetic example dataset (no real participant data) included in the repo for testing and demonstration
- [ ] Add a license file (MIT recommended for open academic tooling)
- [ ] Set up a `renv.lock` file via `renv::snapshot()` for reproducible package versions
- [ ] Create a GitHub Actions workflow that runs `R CMD check` and the testthat suite on push
- [ ] Add a Dockerfile for deployment on Shiny Server or shinyapps.io
- [ ] Replace `psych::omega()` with a more formally published implementation if reproducibility for published research is a concern (note `psych` is maintained by Revelle and is widely cited)
- [ ] Write a short methods paper or pre-print describing the tool's pipeline, citing the underlying packages (lavaan: Rosseel 2012; modsem: Hertel & Uanhoro; psych: Revelle)
