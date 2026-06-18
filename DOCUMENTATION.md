# SEMpathy — Documentation

**Run the app:**
```
"C:\Program Files\R\R-4.6.0\bin\Rscript.exe" "D:\1 Work\1 Coding Project\SEM Automation\alpha\run_SEMpathy.R"
```

---

**SEM + Empathy. You've got this (^o^)/**

A personal R/Shiny application for guided, interactive Structural Equation Modelling. The application is named SEMpathy — SEM meets empathy, for people who find stats intimidating — and covers the full pipeline from raw data file to latent moderation with post-hoc simple slopes and Johnson-Neyman regions of significance, driven by a point-and-click interface that always exposes the underlying lavaan syntax for inspection and editing.

---

## Changelog

### v3.0 — Invariance testing, model registry, multi-path moderation

#### Measurement invariance testing
Configural → Metric → Scalar → Strict invariance tests are fully implemented at two levels:
- **CFA level** (Tab 3 **④ Invariance**): test the measurement model alone, for all factors jointly or one factor at a time.
- **SEM level** (Tab 4, bottom): test the full SEM (measurement + structural) across groups.

Both levels run `run_invariance_tests()` → `summarise_invariance()` → `interpret_invariance()` and display fit-index tables, difference-test tables (Δχ², ΔCFI, ΔRMSEA, Sig), and an auto-generated text interpretation. Failed steps are highlighted in yellow. A post-invariance **structural path comparison** panel (LRT of metric model vs. structurally-constrained model) is available from both tabs. Key helpers added: `run_invariance_tests()`, `summarise_invariance()`, `interpret_invariance()`, `run_structural_comparison()`.

#### Model Registry & LRT
Tab 4 now has a **Model Registry & Comparison** card below the structural paths table. After fitting a SEM, the user names and saves the model; it is stored with CFI, TLI, RMSEA, SRMR, AIC, BIC, N_params, and fit status. Any two saved models can be compared via `lavaan::lavTestLRT()`.

#### Multi-path moderation — per-path simple slopes & J-N
The Multi-path Moderation test panel (Tab 5) now also offers per-path simple slopes, slope difference test, and Johnson-Neyman analysis. After running the multi-path test, a path selector appears; clicking "Generate" runs `run_simple_slopes()` and `run_johnson_neyman()` for the chosen path and renders the tables and plots inline.

---

### v2.0 — Branding, descriptives, parallel/serial mediation

#### SEMpathy branding
The app is named SEMpathy (SEM + empathy — for people who find stats intimidating). The navbar displays the subtitle "you've got this (^o^)/" and uses a dark blue (#1a237e) colour scheme applied via inline CSS, with a consistent h4/h5/h6 typographic hierarchy throughout.

#### Tab 2 sub-tabs: Totals and Descriptives
Tab 2 (Scales) is a tabsetPanel with three pill sub-tabs:
- **"① Scales & Reliability"** — scale definition, reverse-coding, and reliability analysis.
- **"② Compute Totals"** — computes mean and/or sum scores for each latent variable's items, adds them as new columns (`FactorName_mean`, `FactorName_sum`), and provides a dataset download.
- **"③ Descriptives"** — descriptive statistics table (N, Mean, SD, Median, Min, Max, Skewness, Kurtosis with normality flags), Pearson and Spearman correlation matrices with significance stars, and a normality tests table (Shapiro-Wilk, Anderson-Darling, Kolmogorov-Smirnov).

#### Multiple mediator support (parallel and serial)
The mediation panel in Tab 4 supports three chain types via a radio button:
- **Simple** (1 mediator): X → M → Y.
- **Parallel** (2+ mediators): X → {M1, M2, ...} → Y with per-path and total indirect effects.
- **Serial** (2-step): X → M1 → M2 → Y with the serial indirect effect (a × d × b).

A live syntax preview textarea shows the lavaan syntax before the path is added. `run_mediation_sem()` handles all three types and labels effects consistently.

#### Bootstrap estimator fix
`run_mediation_sem()` detects WLS-family estimators (WLSMV, ULSMV, WLS, DWLS) and automatically overrides to ML for bootstrapping, returning an `estimator_note` shown as an info alert.

#### Multi-path moderation test
A "Multi-path Moderation Test" section in Tab 5 tests a moderator W on every path enumerated from the mediation setup (a-paths, b-paths, direct paths). Each path is fitted as a separate modsem model; results appear in a single table with interaction beta, SE, t, p, and significance stars.

---

## Table of Contents

1. [Overview](#1-overview)
2. [Project Structure](#2-project-structure)
3. [Dependencies](#3-dependencies)
4. [Configuration — config.R](#4-configuration--configr)
5. [Helper Functions — R/helpers.R](#5-helper-functions--rhelpersR)
6. [The Shiny App — app.R](#6-the-shiny-app--appr)
7. [Reactive State — rv](#7-reactive-state--rv)
8. [Key Design Decisions](#8-key-design-decisions)
9. [Fit Index Thresholds Reference](#9-fit-index-thresholds-reference)
10. [Workflow Walkthrough](#10-workflow-walkthrough)
11. [Known Limitations](#11-known-limitations)

---

## 1. Overview

The application walks the user through a fixed six-step pipeline:

```
Data upload → Scale selection & reliability → CFA → SEM → Moderation → Export
```

Each step builds on the previous one. Decisions made earlier (which columns are ordinal, which items belong to which scale, which estimator to use, which residual covariances to free) propagate automatically to later steps. The user never has to write lavaan syntax from scratch — but the syntax is always visible and editable in both the CFA and SEM tabs.

The core analysis engine is **lavaan**. Latent variable moderation uses the **modsem** package. Scale prefix detection, reliability analysis, simple slopes, and Johnson-Neyman analysis are handled in pure R helper functions that have no Shiny dependencies.

---

## 2. Project Structure

```
SEM Automation/
├── app.R              # Shiny UI + Server
├── config.R           # Global constants and thresholds
├── R/
│   └── helpers.R      # All pure R helper functions
├── DOCUMENTATION.md   # This file
└── FUTURE_PLAN.md     # Planned features
```

---

## 3. Dependencies

### Required (must be installed)

| Package   | Role |
|-----------|------|
| `shiny`   | Web application framework |
| `DT`      | Interactive DataTables in the browser |
| `lavaan`  | CFA and SEM estimation |
| `semPlot` | Path diagram rendering |
| `modsem`  | Latent variable moderation (LMS, QML, PI methods) |
| `readr`   | CSV import (`read_csv`) |
| `readxl`  | Excel import (`read_excel`) |
| `dplyr`   | `n_distinct()` used in ordinal detection |

### Optional (feature degrades gracefully if absent)

| Package    | Role | Fallback |
|------------|------|----------|
| `psych`    | Cronbach's alpha and McDonald's omega | Reliability table shows error; CFA/SEM unaffected |
| `semTools` | Model-implied omega after CFA | Section shows "semTools not installed" |
| `ggplot2`  | Simple slopes and J-N interaction plots | Falls back to base R plots |

Install everything at once:

```r
install.packages(c("shiny", "DT", "lavaan", "semPlot", "modsem",
                   "readr", "readxl", "dplyr", "psych", "semTools", "ggplot2"))
```

### Launching the app

```r
shiny::runApp("path/to/SEM Automation")
```

---

## 4. Configuration — `config.R`

All tunable constants live here.

```r
FIT_THRESHOLDS <- list(
  cfi_good          = 0.95,   # CFI/TLI "good" threshold
  cfi_acceptable    = 0.90,   # CFI/TLI "acceptable" threshold
  rmsea_good        = 0.06,   # RMSEA "good" threshold
  rmsea_acceptable  = 0.08,   # RMSEA "acceptable" threshold
  srmr_good         = 0.08,   # SRMR/WRMR "good" threshold
  srmr_acceptable   = 0.10    # SRMR/WRMR "acceptable" threshold
)

MI_THRESHOLD          <- 10    # Minimum MI value to surface as a suggestion
MAX_MI_ITER           <- 10    # (Reserved) Max auto-MI iterations
MISSING               <- "pairwise"   # Default missing data method
DEFAULT_MODSEM_METHOD <- "qml"        # Default modsem estimator
ORDINAL_MAX_UNIQUE    <- 7     # Columns with ≤ this many unique values are flagged as ordinal
```

---

## 5. Helper Functions — `R/helpers.R`

All functions here are pure R — no Shiny reactivity, no side effects. They can be unit-tested independently.

### 5.1 Data loading

#### `read_data_file(path)`
Reads CSV or Excel files. Returns a plain `data.frame`. Throws an informative error for unsupported extensions.

#### `detect_ordinal_candidates(df)`
Returns column names that are numeric AND have between 2 and `ORDINAL_MAX_UNIQUE` unique non-NA values.

---

### 5.2 Significance display

#### `sig_stars(p)`
Maps a p-value to a significance indicator for display in DT tables and plots:

| p-value | Returns |
|---------|---------|
| < .001  | `***` (dark green `#1b5e20`) |
| < .01   | `**` (dark green) |
| < .05   | `*` (dark green) |
| ≥ .05   | `✗` (red `#c62828`) |
| `NA`    | `—` (grey) |

The `style_sig()` helper in `app.R` applies these colours to any DT column named `Sig` via `formatStyle`.

---

### 5.3 Prefix detection

#### `extract_prefix(x)`
Strips trailing item numbers and optional `r`/`R` suffix using `[_\-\.\s]?\d+[rR]?$`.
Examples: `PHQ_1` → `PHQ`, `PSS3R` → `PSS`, `DEPRESS-12r` → `DEPRESS`

#### `get_prefix_groups(df)`
Returns `scale_groups` (prefix → items, for prefixes with ≥ 2 columns) and `singletons`.

---

### 5.4 Reverse coding

#### `check_reverse_coding(df, scale_groups)`
Flags items by: (1) `r`/`R` suffix in column name; (2) negative mean pairwise correlation with scale-mates. Returns a data.frame with `Scale`, `Item`, `Reason`, or `NULL`.

#### `reverse_item(vals)`
Reverses using `min + max − vals`. Works for any Likert range without knowing the theoretical bounds.

---

### 5.5 Reliability

#### `run_reliability(df, latent_vars, method = "both")`
Computes Cronbach's alpha (`psych::alpha`) and/or McDonald's omega (`psych::omega`). Returns a data.frame with `Factor`, `N_Items`, `Alpha`, `Alpha_95_CI`, `Omega`.

#### `interpret_reliability(v)`
Maps a numeric reliability value to a label (Excellent/Good/Acceptable/Questionable/Poor).

#### `get_model_implied_reliability(cfa_fit)`
Calls `semTools::reliability(cfa_fit)` to compute model-implied omega values from the fitted measurement model — more defensible for publication than the pre-CFA `psych::omega()`. Returns a data.frame with columns for Factor, Alpha (model), Omega_h (hierarchical), Omega_t (total), and AVE (average variance extracted). Returns `list(error = ...)` if semTools is not installed.

---

### 5.6 Model building

#### `build_model_string(latent_vars, extra_params = character(0))`
Generates lavaan CFA syntax from a named list of `factor → items` plus optional extra lines (residual covariances, higher-order paths).

---

### 5.7 Fit evaluation

#### `get_fit_indices(fit_obj)`
Extracts fit measures; prefers scaled versions (WLSMV): `cfi.scaled`, `rmsea.scaled`, etc. Uses `wrmr` in place of `srmr` when the latter is absent.

Returns: `cfi`, `tli`, `rmsea`, `rmsea_lower`, `rmsea_upper`, `srmr`, `srmr_label`, `chisq`, `df`, `pvalue`.

#### `evaluate_fit(fi)` → `"GOOD"` / `"ACCEPTABLE"` / `"POOR"`

#### `interpret_fit(fi)` → one-sentence summary string

---

### 5.8 Factor loadings

#### `get_factor_loadings(fit_obj)`
Returns a data.frame:

| Column | Content |
|--------|---------|
| `Factor` | Latent variable name |
| `Item` | Observed variable name |
| `B` | Unstandardized loading |
| `SE` | Standard error |
| `p` | Formatted p-value |
| `Sig` | `***` / `**` / `*` / `✗` (from `sig_stars()`) |
| `Beta` | Standardized loading (`std.all`) |
| `Strength` | Strong (≥.70) / Moderate (.40–.69) / Weak (<.40) |

---

### 5.9 CFA and SEM fitting

Both wrap lavaan calls in `tryCatch` and return the lavaan S4 object on success or `list(error = "message")` on failure. The app checks success with `inherits(result, "lavaan")` — never with `result$error` (which crashes on S4 objects).

#### `fit_cfa(model_string, df, ordinal_cols, estimator, missing_method, orthogonal)`
#### `fit_sem_model(model_string, df, ordinal_cols, estimator, missing_method)`

---

### 5.10 SEM path extraction

#### `get_sem_paths(fit_obj, latent_names)`
Filters `parameterEstimates(standardized = TRUE)` to `op == "~"` rows for latent outcomes. Returns `Path`, `B`, `SE`, `p`, `Sig`, `Beta`.

---

### 5.11 Modification indices

#### `get_within_factor_mi(fit_obj, latent_vars, already_added)`
Residual covariance MIs (`~~`) where both variables share the same factor, MI > threshold, not already added.

#### `get_structural_mi(fit_obj, latent_names, already_added)`
MIs for paths or covariances between latent variables.

---

### 5.12 modsem integration

#### `inject_interaction(model_string, outcome, x_var, z_var)`
Appends `+ x_var:z_var` (and main effects if absent) to the outcome's regression line in an existing lavaan model string.

#### `run_modsem(model_string, df, method, nodes, robust_se, adaptive_quad)`
Dispatches to `modsem::modsem()` with `verbose = FALSE`. All output is captured and suppressed via `capture.output()` + `suppressMessages()`. Returns either the modsem object or `list(error = "message")`.

**S4-safe check**: `is.list(result) && !is.null(result[["error"]])` — `is.list()` returns `FALSE` for S4 modsem objects, so success and failure are unambiguous.

#### `summarise_modsem(fit_obj, method)`
Calls `summary()` with method-appropriate arguments, then filters out EM iteration lines (`Eval=`, `ΔLL=`, `LogLik=`, etc.) via grep. Returns a cleaned character string. The app uses `cat(summarise_modsem(...))` inside `renderPrint` to display the result.

---

### 5.13 Simple slopes

#### `extract_modsem_params(fit_obj)`
Five-strategy fallback to extract a parameter data.frame from any modsem object:
1. `lavaan::parameterEstimates(fit_obj)` — works for PI methods
2. `lavaan::parameterEstimates(fit_obj@lavaan)` — DA method slot
3. `modsem:::parameter_estimates(fit_obj)` — modsem internal function
4. Build from `coef()` names containing `~`
5. Return `NULL`

#### `run_simple_slopes(fit_obj, x_var, z_var, y_var)`
Computes slopes at three levels of the moderator Z:

| Level | Z value | Slope formula |
|-------|---------|---------------|
| Low   | −1 SD   | β_X + β_XZ × (−1) |
| Mean  |  0 SD   | β_X |
| High  | +1 SD   | β_X + β_XZ × (+1) |

**Delta-method SEs** (when `vcov()` is accessible):
```
SE(slope at z) = sqrt( Var(β_X) + z² × Var(β_XZ) + 2z × Cov(β_X, β_XZ) )
```

Returns a named list with `slope_low/mean/high`, `se_low/mean/high`, `t_low/mean/high`, `p_low/mean/high`, plus `b_x`, `b_xz`, `x_var`, `z_var`, `y_var`.

SEs are `NA` when the VCV matrix is inaccessible (common for DA methods). Slope estimates remain valid in that case.

#### `run_difference_test(slopes)`
Tests whether the simple slopes differ significantly between the high and low moderator conditions. The difference equals `2 × β_XZ`:

```
delta  = slope_high − slope_low = 2 × β_XZ
SE(δ)  = 2 × sqrt(Var(β_XZ))

# Var(β_XZ) recovered from the three SEs:
Var(β_X)  = se_mean²
Var(β_XZ) = (se_high² + se_low²)/2 − Var(β_X)
```

Returns `b_xz`, `delta`, `se_delta`, `t_delta`, `p_delta`. SE is `NA` when vcov is unavailable.

#### `run_johnson_neyman(slopes, alpha = 0.05)`
Identifies the Z values at which the X→Y slope crosses the significance threshold (J-N technique). Solves the quadratic:

```
A·z² + B·z + C = 0
where:
  A = β_XZ² − z_crit² × Var(β_XZ)
  B = 2 × (β_X × β_XZ − z_crit² × Cov(β_X, β_XZ))
  C = β_X² − z_crit² × Var(β_X)
```

Returns `jn_points` (the roots, sorted), `alpha`, `z_crit`, and the quadratic coefficients. Returns `list(error = ...)` when SEs are unavailable (DA methods without vcov access).

#### `plot_johnson_neyman(jn_result, z_var, x_var, y_var, z_obs = NULL)`
Plots the t-statistic of the X→Y slope as a function of Z. Features:
- Blue line: t-statistic curve
- Red dashed lines: ±z_crit significance boundaries
- Green shading: region where the slope is significant
- Orange vertical lines: J-N boundary points with value labels
- Optional rug plot of observed Z values

#### `plot_simple_slopes(slopes, x_var, z_var, y_var, show_mean = FALSE, show_ci = FALSE)`
Interaction plot with fixed colour scheme:

| Line | Colour | Hex |
|------|--------|-----|
| Low Z (−1 SD) | Steel blue | `#2171B5` |
| Mean Z (0 SD) | Purple | `#6A51A3` |
| High Z (+1 SD) | Forest green | `#238B45` |

All lines are solid. The horizontal zero-reference is a dashed grey line. When `show_ci = TRUE` and SEs are available, 95% confidence ribbons are shown as semi-transparent fills (α = 0.12). When `show_mean = TRUE`, the mean-level line is included between low and high.

---

### 5.14 Mediation analysis

#### `run_mediation_sem(cfa_model, df, ordinal_cols, estimator, missing_method, med_paths, n_bootstrap, use_bootstrap)`

Builds lavaan mediation syntax from a list of path definitions and fits the full model. `med_paths` is a list of lists; each element has a `type` field and type-specific fields:

| type | fields | generated effects |
|------|--------|-------------------|
| `"simple"` | `x`, `m`, `y` | `ind#` (a×b), `tot#` (a×b + c′) |
| `"parallel"` | `x`, `ms` (character vector), `y` | `ind#_j` per mediator, `total_ind#`, `tot#` |
| `"serial"` | `x`, `m1`, `m2`, `y` | `ind_serial#` (a×d×b), `tot#` |

Paths for all elements are combined into a single lavaan structural block appended to the CFA measurement model, then fitted in one call.

**Estimator handling**: when `use_bootstrap = TRUE`, WLS-family estimators (WLSMV/ULSMV/WLS/DWLS) are automatically overridden to plain ML (bootstrap requires ML). An `estimator_note` string is returned and shown as an info alert in the UI.

When `use_bootstrap = FALSE`, the user's chosen estimator is kept and delta-method SEs are used.

Returns `list(fit, table, model_string, estimator_note, use_bootstrap)` or `list(error = ...)`.

The indirect effects table reports BCA bootstrapped 95% CIs when bootstrapping, or standard delta-method 95% CIs otherwise.

**Performance note**: 200 bootstrap samples takes 30 s – 3 min depending on model size and sample N. A `withProgress()` spinner is shown in the UI during fitting.

#### `enumerate_moderation_paths(med_paths)`
Converts a `med_paths` list into a flat list of unique X→Y pairs (with labels like "a-path", "b-path", "direct") that the multi-path moderation panel uses to enumerate which paths to test.

---

### 5.15 CFA export

#### `generate_cfa_output_dir(cfa_fit, latent_vars, cfa_extra, estimator, missing_method)`
Creates a timestamped temp directory and writes:

| File | Contents |
|------|----------|
| `cfa_fit_indices.csv` | CFI, TLI, RMSEA, SRMR, χ², estimator, status |
| `cfa_parameter_estimates.csv` | Full `parameterEstimates()` table |
| `cfa_loadings.csv` | Formatted loadings table (Factor, Item, B, SE, p, Sig, Beta, Strength) |
| `cfa_lavaan_summary.txt` | Full `summary(fit, fit.measures=TRUE, standardized=TRUE)` |
| `modification_history.txt` | All residual covariances added during CFA phase |
| `cfa_path_diagram.png` | 1600×1100px standardized path diagram |

#### `generate_output_dir(sem_result, cfa_extra, modsem_result, med_result, multipath_result, slopes_result, jn_result, invariance_result)`
Full SEM export. Creates a timestamped temp directory and writes up to 18 numbered files:

| File | Contents |
|------|----------|
| `01_sem_fit_indices.csv` | Global fit (CFI, TLI, RMSEA, SRMR, χ²) |
| `02_sem_parameter_estimates.csv` | All paths (APA-formatted p-values) |
| `03_lavaan_syntax.txt` | Full lavaan model string |
| `04_lavaan_summary.txt` | `lavaan::summary()` output |
| `05_modification_history.txt` | Freed residual covariances |
| `06_path_diagram.png` | 1600×1100 px standardised path diagram |
| `07_moderation_results.txt` | Single-path modsem summary |
| `08_modsem_syntax.txt` | modsem model string |
| `09_multipath_moderation.csv` | Multi-path moderation test table |
| `10_simple_slopes.csv` | Slopes at low/mean/high moderator |
| `11_johnson_neyman.txt` | J-N transition points |
| `12_mediation_indirect_effects.csv` | Indirect and total effects |
| `13_mediation_syntax.txt` | Mediation model string |
| `14_invariance_fit_table.csv` | Fit indices per invariance model |
| `15_invariance_difference_tests.csv` | Δχ², ΔCFI, ΔRMSEA |
| `16_invariance_interpretation.txt` | Auto-generated invariance level text |
| `17_structural_group_comparison_lrt.csv` | LRT for structural path differences by group |
| `18_structural_group_params.csv` | Group-specific structural path coefficients |

Files are only written when the corresponding analysis was run in the session. All optional arguments default to `NULL` and are skipped if absent. A `README.txt` describing all files is always written.

---

### 5.16 Measurement invariance

#### `run_invariance_tests(model, df, group_var, ordinal_cols, estimator, missing_method, type)`
Fits four models for the configural → metric → scalar → strict sequence by calling either `lavaan::cfa` or `lavaan::sem` (controlled by `type`). Each model is wrapped in `tryCatch`; failures return `list(error = ...)` rather than stopping. Returns a list with four lavaan (or error) objects named `config`, `metric`, `scalar`, `strict`.

#### `summarise_invariance(inv_fits)`
Extracts fit indices for each model step into `fit_table` and computes difference tests (Δχ², ΔCFI, ΔRMSEA) for each consecutive pair into `diff_table`. Failed steps are flagged in the table and their error messages are collected in `step_errors`. Returns `list(fit_table, diff_table, fits, step_errors)`.

#### `interpret_invariance(diff_table)`
Walks the difference tests using ΔCFI > .01 as the primary criterion (chi-square is noted but not used as the sole decision rule). Returns the highest supported invariance level as a character string with a verbose explanation, partial-invariance notes, and a warning if any step failed.

#### `run_structural_comparison(sem_model, df, group_var, ordinal_cols, estimator, missing_method)`
Post-invariance helper: fits a metric-constrained SEM (`group.equal = "loadings"`) and a structurally-constrained SEM (`group.equal = c("loadings","regressions")`) and runs `lavTestLRT()` between them. A significant result means structural paths differ across groups (the grouping variable acts as a moderator). Returns `list(fit_free, fit_constrained, lrt, params, group_var)` or `list(error = ...)`.

---

### 5.17 Session persistence

Sessions are saved as `.rds` files containing a named list equivalent to `reactiveValuesToList(rv)` (via `make_session_list(include_data)`). Two flavours: with data (includes `rv$df`; large file) and without data (excludes `rv$df`; smaller, shareable).

**Serialization note**: lavaan fit objects inside `rv$model_registry` are stripped before saving (set to `NULL`) to prevent `.rds` files from growing excessively large. The saved entry retains the fit indices and model string; refitting is required to regenerate the lavaan object after restore.

On restore, all named fields from the saved list (except `df` if the checkbox is unchecked) are written back into `rv`. The CFA syntax textarea is also updated to reflect the restored `cfa_model`.

---

## 6. The Shiny App — `app.R`

### Global helpers (top of file)

```r
is_lav     <- function(x) inherits(x, "lavaan")
`%||%`     <- function(a, b) if (!is.null(a)) a else b
style_sig  <- function(dt_obj, col_name = "Sig") { ... }   # DT colour-coding helper
MODSEM_DESC <- list(qml = "...", lms = "...", ...)          # Method descriptions
```

---

### Tab 1 · Data

**Purpose**: Upload the data file, configure ordinal columns, and optionally restore a previous session.

**Key behaviours**:
- Accepted formats: `.csv`, `.xlsx`, `.xls`
- `detect_ordinal_candidates()` pre-selects columns with ≤ 7 unique values
- **Session restore**: upload an `.rds` file saved from Tab 6. A checkbox controls whether `rv$df` is also restored (requires the session to have been saved "with data").

---

### Tab 2 · Scales

**Purpose**: Define latent variables, detect reverse-coded items, and compute pre-CFA reliability.

**Key behaviours**:
- One wellPanel per scale prefix, with master include/exclude checkbox and item-level checkboxes
- Reverse-coding UI: flagged items shown with per-item checkboxes; unchecked items are NOT reversed
- Multi-subfactor option: split one scale into named sub-factors by entering lavaan-style definitions
- Reliability analysis: Cronbach's α (with 95% CI) and/or McDonald's ω via `psych`, user-selectable
- Results shown in the sidebar of this tab; also propagate to the model-implied reliability section in Tab 3③

---

### Tab 3 · CFA

Four pill sub-tabs:

**① Configure**: estimator (WLSMV / MLR / ML / ULSMV), missing data method, factor structure (correlated / orthogonal / higher-order), optional scale merging.

**② Per-Factor CFA**:
- Fit each factor individually; view fit indices, loadings table (with `Sig` column), MI table
- **Item removal**: `selectInput` + "Remove & Refit" button removes a weak item from `rv$latent_vars[[fac]]` and immediately refits; removed items can be re-added via a second selectInput — no need to return to Tab 2
- Add within-factor residual covariances one at a time via the MI carry button
- Factor overview table tracks all per-factor fits

**③ Joint CFA**:
- **Editable model syntax**: `textAreaInput` is the source of truth; "↺ Sync from scales" regenerates from scale definitions; "Fit Joint CFA" reads from the textarea
- Fit display (CFI/TLI/RMSEA/SRMR with GOOD/ACCEPTABLE/POOR badge)
- Full loadings table with colour-coded Sig column
- **Model-implied reliability** (semTools): shows Omega_h, Omega_t, AVE per factor
- Path diagram (toggleable; 680px tall)
- **Export CFA** button: produces a ZIP of all CFA output files (available in both Tab 3③ and Tab 6)
- "Proceed to SEM →" copies `rv$cfa_model` into `rv$sem_model`

**④ Invariance**:
- Select a grouping variable (any column in the dataset)
- Scope: test the joint CFA or a single factor in isolation
- "Run Invariance Tests" fits configural → metric → scalar → strict models, shows fit-index table and difference-test table (Δχ², ΔCFI, ΔRMSEA with significance stars)
- Failed steps are highlighted in yellow with the error shown in the fit table
- Auto-generated text interpretation citing the highest supported invariance level
- **Post-invariance structural comparison**: if a SEM is fitted in Tab 4, a "Run Structural Comparison" button tests whether structural paths differ across groups (LRT of metric vs. structurally-constrained SEM)

---

### Tab 4 · SEM

**Left panel**:
- Visual path builder (dropdowns + "Path" / "Cov" buttons)
- **Editable lavaan structural syntax textarea** (source of truth for fitting — same pattern as Tab 3③)
- "Fit SEM" + "Add Top MI" buttons; structural MI table

**Right panel**:
- Fit indices with GOOD/ACCEPTABLE/POOR badge
- Structural paths table (B, SE, p, Sig, Beta)
- **Model Registry & Comparison** card:
  - Name and save the current SEM; stored with CFI, TLI, RMSEA, SRMR, AIC, BIC, N_params, Status
  - Table of all saved models
  - **Likelihood-Ratio Test**: select any two saved models and run `lavTestLRT()` (for nested models only)
- **Mediation panel**:
  - Radio button: Simple (1 mediator) / Parallel (2+ mediators) / Serial (X→M1→M2→Y)
  - Live syntax preview before adding the path
  - Add multiple chains; each is listed and combined into one lavaan model
  - Bootstrap CI checkbox (default: on, 200 samples) or delta-method SEs
  - "Run Mediation" — wrapped in `withProgress`
  - Results table: indirect/total effects with bootstrapped 95% BCA CI or delta-method CI + Sig column
  - Estimator-override info alert shown when WLS → ML switch is made
- **Measurement Invariance (SEM level)** card:
  - Select grouping variable; choose "CFA (measurement only)" or "Full SEM" scope
  - "Run Invariance" fits all four models; displays fit table, difference-test table, and interpretation
  - "Run Structural Comparison" tests whether structural regression paths differ by group (LRT)
- Path diagram (toggleable; 680px tall)
- "Proceed to Moderation →"

---

### Tab 5 · Moderation

**Sidebar**: Variable selectors (X, Z, Y); method selector (DA: QML/LMS; PI: CA/dblcent/UCA/RCA/pind) with per-method description; LMS/QML options (nodes, adaptive quadrature, robust SE); "Run Moderation" button with `withProgress`.

**Main panel**:
- **Moderation results**: cleaned `verbatimTextOutput` (EM iteration lines stripped by `summarise_modsem`)
- **Multi-path Moderation Test** card:
  - Preview of paths enumerated from the mediation setup (Tab 4)
  - Select a moderator W and a modsem method; "Test All Paths" runs one modsem fit per path
  - Results table: interaction beta, SE, t, p, Sig for each path
  - **Per-path simple slopes & J-N panel** (appears after test):
    - Path selector; "Generate" button runs `run_simple_slopes()` + `run_johnson_neyman()`
    - Simple slopes table (low/mean/high), slope difference test, slopes plot, J-N plot
- **Simple slopes** (for single-path moderation):
  - "Run Simple Slopes" button
  - Two checkboxes: "Show mean level (0 SD) line" and "Show 95% CI ribbons"
  - **Slope difference test** (`run_difference_test`): tests H₀: slope_high = slope_low; displays delta, SE, t, p, Sig in a DT table
  - Slopes table at low / (optional mean) / high Z levels: slope, SE, t, p, Sig
  - Interaction plot: fixed colour scheme (blue / purple / green), all solid lines, optional CI ribbon
- **Johnson-Neyman region of significance** (for single-path moderation):
  - Alpha input (default 0.05)
  - "Run Johnson-Neyman" button
  - Text summary of J-N boundary points
  - Plot: t-statistic curve with significance boundaries, shaded significant region, J-N point labels, optional rug of observed Z values

---

### Tab 6 · Export

| Button | Output |
|--------|--------|
| Download SEM ZIP | Full SEM results (requires fitted SEM) |
| Download CFA ZIP | CFA-only results (requires fitted joint CFA) |
| Save session (with data) | `.rds` including `rv$df` |
| Save session (no data) | `.rds` without `rv$df` |

---

## 7. Reactive State — `rv`

| Field | Type | Description |
|-------|------|-------------|
| `df` | data.frame | Uploaded dataset (may be `NULL` after no-data restore) |
| `ordinal_cols` | character | Column names declared ordinal |
| `latent_vars` | named list | `factor → character vector of items` |
| `lv_parents` | named list | Sub-factor to parent scale mapping |
| `estimator` | character | Active estimator ("WLSMV", "MLR", etc.) |
| `missing_choice` | character | Active missing method |
| `orthogonal` | logical | Whether CFA uses orthogonal factors |
| `higher_order` | logical | Whether higher-order factor is active |
| `factor_fits` | named list | Per-factor `list(fit, model)` or `list(error)` |
| `factor_extras` | named list | Per-factor residual covariance strings |
| `removed_items` | named list | Per-factor character vectors of items removed in Tab 3② (enables re-add) |
| `cfa_fit` | lavaan | Fitted joint CFA |
| `cfa_extra` | character | All residual covariances from CFA phase |
| `cfa_model` | character | Full joint CFA lavaan string |
| `sem_fit` | lavaan | Fitted full SEM |
| `sem_model` | character | Full SEM lavaan string |
| `sem_extra` | character | Structural MIs added post-SEM |
| `modsem_result` | list | `list(fit, method, model_string, x, z, y)` |
| `reliability_results` | data.frame | Pre-CFA alpha/omega table |
| `simple_slopes` | list | Output of `run_simple_slopes()` for single-path moderation |
| `jn_result` | list | Output of `run_johnson_neyman()` for single-path moderation |
| `gui_paths` | character | Visual builder paths (display only; not used for fitting) |
| `reverse_flagged` | data.frame | Items flagged for reverse coding (`Scale`, `Item`, `Reason`) |
| `med_paths` | list | List of path definition lists (`type`, `x`, `m`/`ms`/`m1`/`m2`, `y`) |
| `med_result` | list | Output of `run_mediation_sem()` |
| `totals_added` | character | Names of columns added by Compute Totals (e.g. `Factor_mean`, `Factor_sum`) |
| `desc_result` | data.frame | Output of `get_descriptive_stats()` |
| `pearson_result` | list | Output of `get_correlations(..., "pearson")` |
| `spearman_result` | list | Output of `get_correlations(..., "spearman")` |
| `normality_result` | data.frame | Output of `run_normality_tests()` |
| `model_registry` | named list | Saved SEM models keyed by user-supplied name; each entry holds name, model string, fit indices, AIC, BIC, N_params, status; **lavaan fit object is stripped on save** |
| `multipath_result` | data.frame | Summary table from multi-path moderation test |
| `multipath_fits` | named list | Per-path `list(fit, x, z, y, label)` for downstream slopes/JN |
| `mp_slopes` | list | Simple slopes for the selected multi-path entry |
| `mp_jn` | list | J-N result for the selected multi-path entry |
| `mp_diff_test` | list | Slope difference test for the selected multi-path entry |
| `mp_slope_path_obj` | list | The selected `multipath_fits` entry (x, z, y, label) |
| `invariance_result` | list | `list(fit_table, diff_table, fits, conclusion, structural_comparison, group_var, step_errors)` |

---

## 8. Key Design Decisions

### 8.1 S4-safe lavaan checks

lavaan returns an S4 object on success. Calling `result$error` on an S4 object throws `$ operator not defined for this S4 class`. The app uses:

```r
is_lav <- function(x) inherits(x, "lavaan")
# ... after fitting:
if (is_lav(result)) { use result } else { show result$error }
```

For modsem, the object is also S4 on success, so:

```r
if (is.list(result) && !is.null(result[["error"]])) { error } else { success }
```

`is.list()` returns `FALSE` for S4 objects, making this unambiguous.

### 8.2 CFA syntax as the source of truth

In Tab 3③, the `textAreaInput("cfa_syntax_edit")` is the source of truth for fitting. The app writes to it when:
- The user carries from Phase ②
- The user clicks "↺ Sync from scales"
- The user clicks "Add Top MI"

When the user edits the textarea manually and clicks "Fit Joint CFA", `rv$cfa_model` is updated from the textarea value — not the other way around. This gives the user full control without losing auto-generation.

### 8.3 Simple slopes colour scheme

The plot uses a psychologically neutral palette:
- **Low** (`#2171B5`, steel blue): universally associated with lower/cooler values
- **Mean** (`#6A51A3`, purple): neutral/intermediate
- **High** (`#238B45`, forest green): associated with growth/higher without the danger connotation of red

All lines are solid. Dotted lines are reserved for the zero-reference line only, preventing confusion with non-significance conventions.

### 8.4 Verbose output suppression (modsem LMS/QML)

Two-pronged:
1. `run_modsem()`: `verbose = FALSE` + `capture.output(..., type = "output")` + `suppressMessages()` during fitting
2. `summarise_modsem()`: `capture.output(summary(...))` + grep filter on `Eval=`, `ΔLL=`, `LogLik=`, `^\\s*EM`, etc.

The display in Tab 5 uses `cat(summarise_modsem(...))` inside `renderPrint`, so the cleaned string (not the raw output) reaches the browser.

### 8.5 Johnson-Neyman mathematics

Given slope(Z) = β_X + β_XZ × Z and SE(Z) = sqrt(Var_X + Z²·Var_XZ + 2Z·Cov), the J-N points are where t(Z) = β_X/SE(Z) = ±z_crit. Setting t² = z_crit² yields the quadratic:

```
(β_XZ² − z_crit² Var_XZ) Z² + 2(β_X β_XZ − z_crit² Cov) Z + (β_X² − z_crit² Var_X) = 0
```

The three variance components are recovered from the three simple slope SEs using:
- Var_X = se_mean²
- Var_XZ = (se_high² + se_low²)/2 − Var_X
- Cov = (se_high² − se_low²)/4

This avoids needing direct VCV matrix access beyond what `run_simple_slopes()` already computes.

---

## 9. Fit Index Thresholds Reference

| Index | Good | Acceptable | Direction |
|-------|------|------------|-----------|
| CFI / TLI | ≥ .95 | ≥ .90 | higher better |
| RMSEA | ≤ .06 | ≤ .08 | lower better |
| SRMR / WRMR | ≤ .08 | ≤ .10 | lower better |

For WLSMV models, all scaled versions (`cfi.scaled`, `rmsea.scaled`) are preferred over the non-scaled equivalents. WRMR is used instead of SRMR when the latter is not produced.

---

## 10. Workflow Walkthrough

1. **Tab 1 — Data**: Upload CSV/Excel → review ordinal pre-selection → click "Confirm & Go to Scales".
2. **Tab 2① — Scales & Reliability**: Review detected prefixes → include/exclude scales → handle reverse coding → set reliability type → "Confirm Scales". Reliability results appear in the sidebar.
3. **Tab 2② — Compute Totals** *(optional)*: Compute mean/sum scores to use as observed variables in descriptive analyses.
4. **Tab 2③ — Descriptives** *(optional)*: Select variables → "Run Descriptive Analyses" → review stats, correlations, and normality tests.
5. **Tab 3① — CFA Configure**: Choose estimator, missing-data method, and factor structure.
6. **Tab 3② — Per-Factor CFA**: For each factor: "Fit This Factor" → review loadings (remove Weak items with "Remove & Refit") → add top MI if needed → check the overview table.
7. **Tab 3③ — Joint CFA**: "Carry All Modifications" → review/edit the syntax textarea → "Fit Joint CFA" → check fit, loadings, and model-implied omega. Export CFA ZIP if needed.
8. **Tab 3④ — Invariance** *(optional)*: Select grouping variable → "Run Invariance Tests" → read interpretation → optionally run structural comparison.
9. **Tab 4 — SEM**: Use the path builder or type structural syntax → "Fit SEM" → check paths table → save to model registry if comparing alternatives → optionally add mediation chains and run bootstrap → optionally run SEM-level invariance.
10. **Tab 5 — Moderation**: Select X, Z, Y → choose method → "Run Moderation" → review summary → "Run Simple Slopes" → check difference test → optionally show mean level and CI → "Run Johnson-Neyman". For multi-path testing: set up mediation first in Tab 4, then use the Multi-path test panel.
11. **Tab 6 — Export**: Download SEM or CFA ZIP; save session (with or without data) for later restoration.

---

## 11. Known Limitations

- **Simple slopes SEs for DA methods**: LMS and QML often do not expose a usable `vcov()` matrix through the modsem API. Slopes are still reported correctly but without SEs, which means the difference test and J-N analysis are unavailable for those methods. The workaround is to use a PI method (e.g., `dblcent`) for the post-hoc analyses.

- **Mediation bootstrap time**: With ML/MLR and large N, 200 bootstrap samples can take 2–5 minutes. The app shows a progress notification. For very large datasets, consider reducing to 50–100 samples for exploration.

- **semPlot diagrams with many indicators**: The `draw_sem_diagram()` helper uses `layout = "tree2"` with `residuals = FALSE, intercepts = FALSE` to manage complexity. Very large models (> 8 factors × 8 items) may still produce cluttered diagrams; the diagram toggle checkboxes allow users to disable them.

- **FIML with WLSMV**: FIML missing data handling is only valid with ML or MLR estimators. Selecting FIML with WLSMV in the UI will cause lavaan to produce a warning; the app passes the selection through without restriction.

- **Session restore file compatibility**: Restored `rv` fields are written as-is. If the app version changed between saving and restoring (e.g., new fields were added to `rv`), new fields will be absent — they will use their initial default values.
