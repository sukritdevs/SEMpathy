# SEMpathy v4

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25495148.svg)](https://doi.org/10.5281/zenodo.25495148)

SEMpathy takes you from questionnaire answers to a structural equation model, and explains each step in plain language. It is built for students and researchers who are learning SEM: every page says what the step is for, recommends settings for your data, and reads your results back to you with what to do next.

## Start on Windows

Double-click **Setup and Run SEMpathy (Windows).bat**. The launcher finds the installed R version, installs any missing packages from CRAN, and starts SEMpathy in your browser. Keep the terminal window open while using the app; closing it stops the local server.

## Start on Mac

Double-click **Setup and Run SEMpathy (Mac).command**. If R isn't installed yet, the launcher will tell you where to get it (https://cran.r-project.org/bin/macosx/) — install it, then run the launcher again. It installs any missing packages from CRAN and opens SEMpathy in your browser. Keep the Terminal window open while using the app; closing it stops the local server.

The first time you run it, macOS Gatekeeper may block it as being from an unidentified developer. Right-click (or Control-click) the file and choose **Open**, then confirm **Open** in the dialog — this is only needed once.

You can also run these commands from the project folder:

```r
source("install_dependencies.R")
source("app.R")
```

R 4.1 or newer is required.

## Workflow

1. **Data.** Upload a CSV or Excel file, or start with one of six practice datasets. SEMpathy checks sample size, missing answers and how each column was read.
2. **Scales.** Confirm which questions belong together, reverse negatively worded items, and check reliability.
3. **Measurement (CFA).** Use the recommended estimator, fit each scale, then the joint model. Results come with a plain reading and the items to look at.
4. **Structure (SEM).** Draw your hypotheses as paths, test mediation, and compare rival models or groups.
5. **Moderation** (optional). Test whether one construct changes the effect of another.
6. **Report.** A Word draft, an R script that reproduces everything, and all results in one folder.

**Change over time** handles repeated measurements. Panel data (a few waves) is analysed with the random-intercept cross-lagged panel model, shown next to the classic model it corrects, and as temporal, contemporaneous and between-person networks. Diary and experience-sampling data is analysed with dynamic SEM, which runs in the background. Two practice datasets cover both.

Two pages sit beside the workflow. The **Method log** records every choice as you make it, asks for a reason whenever the data drove a change, and has a reporting checklist. **Glossary & reading** explains each term and links the sources.

Practise first: each practice dataset was simulated with known effects, and the Overview page shows your estimates next to the true values once you have fitted the model.

Use **Ctrl/Cmd + K** to find a step and **Ctrl/Cmd + S** to save. **Hide explanations** in the top bar is for readers who already know the method; warnings stay visible.

## Tests

Double-click **Run Tests (Windows).bat** or **Run Tests (Mac).command**, or run `Rscript tests/testthat.R` from this folder (`--fast` leaves out the browser tests). The results are also written to `tests/last_test_run.log`.

ove between pages, **Ctrl/Cmd + K** to find a workflow step, and **Ctrl/Cmd + S** to save the current project.

## Save and open projects

Use **Projects** in the left sidebar or **Open project** in the top bar to manage named projects. SEMpathy autosaves the current analysis and offers to restore it when the same browser opens the same installation again. Named projects remain in the SEMpathy data folder returned by `tools::R_user_dir("SEMpathy", "data")`.

Download a `.sempathy` project file to move a complete project between computers or hosted installations. The file includes the data and saved analysis state. Existing `.rds` SEMpathy session files can also be opened from the project manager or restored from the Data page. Hosted services may clear server-side project storage when an app instance is recycled, so keep portable project files for long-term backups.

## APA report and reproducibility

The **Reports & export** page creates an APA-style `.docx` draft from the analyses available in the current session. It can include descriptive results, reliability, CFA, SEM, mediation, moderation, invariance, formatted tables, and interpretive text. Review model assumptions, estimates, and the generated write-up before sharing or submitting it.

The same page can download SEM/CFA result bundles, a runnable R replication script, and session files. Individual analyses also retain their focused downloads.

## Application structure

- `R/app_ui.R` builds the responsive navigation shell and assembles each page's `tabPanel()`.
- `R/mod_*.R` — one real Shiny UI module (`NS(id)`) per workflow page, plus `mod_dimensionality.R`
  (rendered as a sub-tab inside the CFA page, not a page of its own).
- `R/app_server.R` creates the shared `rv` reactive-state object and calls each page's server
  module (`server_data("data", rv)`, etc.), plus the three shell-level servers
  (`app_shell_server`/`home_server`/`projects_server`, which stay on the flat/unmodularized
  pattern: they are cross-cutting and tied to the top-level ids the JavaScript bridge sets).
- `R/server_*.R` — one real `moduleServer(id, ...)` per workflow page's server logic.
- `R/helpers.R` / `R/helpers_project_store.R` contain the SEM, reporting, and project-persistence
  functions (fully covered by the test suite — see `tests/testthat/`).
- `inst/app/www/` contains the SEMpathy theme and browser interactions.
- `R/run_app.R` and `R/app_sys.R` provide the golem runtime and packaged assets.


## Deploy to shinyapps.io

Install and configure `rsconnect`, then deploy this folder with `rsconnect::deployApp()`. The package metadata lists the runtime dependencies, and the root `app.R` loads the golem-structured package before starting the app.

## Browser version (lite)

A copy of SEMpathy that runs entirely in the web browser through WebAssembly (shinylive), with nothing to install. Data never leaves the computer. It is marked LITE, and what it cannot do is crossed out with a short explanation and a link to this full version:

- **No DSEM.** The mlts/Stan sampler does not run in the browser, and the run needs a separate R process. Panel models (RI-CLPM, CLPM, panel networks) work.
- **No Word (.docx) report.** The officer package does not finish inside the browser yet; the Method and Results text, the script and the tables still download.
- **One processor core**, so bootstrapped mediation and other resampling are slower.
- **Saved projects last until the tab is closed.** Download a `.sempathy` file to keep one.
- The first visit downloads about 190 MB of R and packages; later visits load them from the browser's storage.

Build it from the repository root:

```
Rscript dev/export_lite.R ../sempathy-lite-site     # build, export and add the loading screen
python -m http.server 8000 -d ../sempathy-lite-site  # try it locally
```

`dev/build_lite.R` copies the app and patches the copy for the browser (the source in `R/` is not changed); `dev/lite/` holds the banner, the crossed-out options and the loading screen.
