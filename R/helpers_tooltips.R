#' @include helpers_ui_system.R
NULL

# Help text for controls whose label cannot say everything. Keys are "<module>-<id>".
# The browser adds an "i" button after the label (inputs) or a tooltip (buttons).
# tests/testthat/test-ui-contract.R fails when an input has neither an entry here nor a
# place in TOOLTIP_EXEMPT, so a new control cannot ship unexplained.

TOOLTIPS <- c(
  # Data
  "data-file_upload" = "One row per person, one column per question, with column names in the first row. Your file stays on this computer when SEMpathy runs locally.",
  "data-bulk_level_choice" = "Ordinal: ordered options such as 1 to 5. Binary: two options. Continuous: sliders, scores, age. Nominal: categories with no order, such as country.",
  "data-restore_include_data" = "Untick this if you were sent a session without data and have already loaded the data yourself.",
  # Scales
  "scales-reliability_type" = "Omega makes fewer assumptions than alpha. Many journals still ask for alpha, so reporting both is a safe choice.",
  "scales-totals_type" = "A mean stays on the original answer scale, which is easier to read. A sum is what some published cut-offs use.",
  "scales-cor_dir_mode" = "Only choose a direction if you predicted it before looking at the data.",
  # CFA
  "cfa-estimator_choice" = "The method that finds the model's numbers. It should match how your items were answered.",
  "cfa-missing_choice" = "What to do about skipped questions. FIML and pairwise keep people who skipped some. Listwise drops them.",
  "cfa-factor_structure" = "Correlated is right for nearly all questionnaires. Orthogonal forces factors to be unrelated, which is rarely true.",
  "cfa-hof_name_new" = "A broad construct that explains why several factors correlate, such as Wellbeing above Mood, Energy and Sleep.",
  "cfa-combined_factor_name" = "The ticked scales disappear and their items become one factor with this name.",
  "cfa-cfa_syntax_edit" = "=~ means 'is measured by'. Each line lists one factor and its items. ~~ lets two things correlate.",
  "cfa-cfa_inv_group_var" = "A column that splits people into groups, such as gender or country. Each group needs enough people to fit the model alone.",
  "cfa-cfa_inv_scope" = "Joint tests all scales together. Per-factor helps you find which scale differs between the groups.",
  "cfa-dim-dim_general_name" = "The name for the one factor that all the items share.",
  "cfa-dim-dim_higher_name" = "The name for the factor above the subscales.",
  "cfa-dim-dim_diagram_choice" = "Each of the fitted structures has its own diagram.",
  # SEM
  "sem-sem_paths" = "~ means 'is predicted by': Wellbeing ~ Support + Stress. ~~ lets two outcomes correlate. One outcome per line.",
  "sem-model_name" = "Something you will recognise in a table, such as 'Full mediation' or 'No direct path'.",
  "sem-med_type" = "Parallel: several mediators side by side. Serial: the first mediator affects the second.",
  "sem-med_use_bootstrap" = "Recommended, because indirect effects are usually skewed. Turn it off for a fast first look.",
  "sem-n_bootstrap" = "200 is enough to see that the model runs. Use 5,000 for results you will report; this can take several minutes.",
  "sem-sem_inv_group_var" = "A column that splits people into groups. Each group needs enough people to fit the model alone.",
  "sem-sem_inv_type" = "Measurement: do the items work the same way? Full SEM: do the same steps hold with the paths included?",
  # Moderation
  "moderation-modsem_method" = "QML is a good first choice. Choose Double Mean-Centering if you need standard errors for simple slopes.",
  "moderation-lms_nodes" = "More nodes are more accurate and slower. 24 suits most models.",
  "moderation-lms_adaptive" = "Puts the calculation points where they matter most. Often more accurate for the same number of nodes.",
  "moderation-lms_robust_se" = "Use this when your items are clearly not bell-shaped.",
  "moderation-qml_robust_se" = "Use this when your items are clearly not bell-shaped.",
  "moderation-slopes_show_mean" = "Adds a line for people at the average level of the moderator.",
  "moderation-slopes_show_ci" = "Shades the 95% confidence interval around each line.",
  "moderation-jn_alpha" = "The significance level that defines the region. .05 is the convention.",
  "moderation-mp_mode" = "Reuse the mediation chains from the SEM page, or pick predictors and an outcome here.",
  "moderation-multipath_method" = "The same method is used for every path.",
  # Change over time
  "longitudinal-growth_shape" = "Linear: constant change. Quadratic: change that speeds up or slows down. Free: the data decide the shape between the first and last wave.",
  "longitudinal-growth_estimator" = "MLR: robust standard errors and test statistic. ML: normal theory.",
  "longitudinal-growth_missing" = "FIML uses every available wave under MAR; listwise drops people with any missing wave.",
  "longitudinal-growth_measures" = "One measure: a single growth curve. Two or more: their growth factors are estimated together and correlate.",
  "power-rmsea_test" = "Exact fit asks whether misfit is zero; close fit whether RMSEA is at most .05; not-close fit whether it is at least .05 (rejecting it shows good fit).",
  "power-rmsea_find" = "Plan a study (sample size for a target power), or judge one you have (power at your sample size).",
  "power-pop_source" = "Write your planned model, or fill it from a model you have fitted (its estimates become the values; change the paths to the smallest effects you care about).",
  "power-power_params" = "The paths, covariances or defined effects (such as indirect effects) whose power you want.",
  "power-power_estimator" = "The estimator you will fit the real data with: ML for continuous normal data, MLR for skewed continuous data, WLSMV for ordinal items. Anything other than ML is simulated.",
  "power-power_thresholds" = "Where the answers fall: spread evenly over the options, or bunched at the low end (a floor effect), which lowers power.",
  "power-power_method" = "Analytic is quick and exact under normal data, for one parameter at a time. Monte Carlo simulates and also handles indirect effects.",
  "power-param_find" = "Sample size for a target power, or power at a sample size.",
  "power-mc_reps" = "More replications give a steadier estimate of power; 200 is enough to plan, 1,000 for a report.",
  "scales-efa_items" = "The items to explore. Leave out ids, totals and anything that is not a questionnaire item.",
  "scales-efa_nfactors" = "Parallel analysis compares each factor with factors from random data of the same size; it is the default. Choose a number to compare solutions.",
  "scales-efa_rotation" = "Oblique rotations let factors correlate, as psychological constructs usually do. Varimax forces them to be uncorrelated.",
  "scales-efa_fm" = "Minimum residual works well in most samples; maximum likelihood also gives fit statistics but assumes normal data.",
  "scales-efa_half" = "Explore on one random half, then test the structure with a CFA on the other half, so the CFA is not judged on the data that suggested it.",
  "longitudinal-lon_shape" = "Panel data has a few waves; diary data has many measurements per person. The models differ.",
  "longitudinal-panel_stationary" = "Equality constraints on the lagged effects across intervals. Untick for interval-specific effects.",
  "longitudinal-panel_estimator" = "MLR: robust (Huber-White) standard errors and scaled test. ML: normal theory.",
  "longitudinal-panel_missing" = "FIML uses all available waves under MAR; listwise drops incomplete cases.",
  "longitudinal-dsem_chains" = "At least 2, so convergence (R-hat) can be assessed.",
  "longitudinal-dsem_iter" = "Per chain, including warm-up (half).",
  "longitudinal-net_prune" = "Removes links that are not clearly different from zero, so the picture shows only what is well supported.",
  "longitudinal-dsem_preset" = "Which within-level parameters vary across persons. Shortcuts for the parameter-by-parameter choices below. More random effects need longer series and longer runs.",
  "longitudinal-dsem_random_phi" = "Ticked: the lagged effect differs between persons (estimates its mean and between-person SD). Unticked: one value for everyone.",
  "longitudinal-dsem_random_ln" = "Ticked: persons differ in the size of their unpredictable changes (volatility), modelled as a random log variance.",
  "longitudinal-diary_day" = "For experience sampling with several prompts a day. SEMpathy then adds missing rows each night, so that the last prompt of one day is not treated as the moment just before the first prompt of the next.",
  "longitudinal-diary_overnight" = "How many missing prompts stand in for a night. One is common; choose more when nights are much longer than the gap between prompts.",
  "longitudinal-dsem_covariates" = "Variables measured once per person (such as a trait questionnaire). Each predicts every random effect: people's usual levels and, if random, their lagged effects and volatility.",
  "longitudinal-dsem_outcomes" = "A variable measured once per person, regressed on all the random effects together. With some parameters fixed this is done in a second step from plausible values.",
  "longitudinal-dsem_trace_param" = "The parameter whose draws are shown, one line per chain.",
  "longitudinal-dsem_run" = "Report only results from a run that meets the convergence criteria.",
  # Buttons whose effect is not obvious from the label
  "cfa-carry_to_joint_btn" = "Builds the joint model from your factors, including anything you added or removed here.",
  "cfa-sync_cfa_syntax_btn" = "Rewrites the text from your scales. Anything you typed by hand is replaced.",
  "cfa-latent_network_btn" = "Partial correlations between the factors, with links that are not clearly supported removed.",
  "cfa-run_mi_joint_btn" = "Shows the suggestion and asks for your reason before anything changes.",
  "sem-run_sem_mi_btn" = "Shows the suggestion and asks for your reason before anything changes.",
  "sem-add_cov_btn" = "Lets two constructs correlate without saying that one causes the other.",
  "sem-save_model_btn" = "Keeps this fitted model so that you can compare it with another one.",
  "data-auto_detect_level_btn" = "Guesses again from the answers. Works on the selected rows, or on all rows if none are selected."
)

# Inputs whose own label or neighbouring text already says everything.
TOOLTIP_EXEMPT <- c(
  "data-restore_session_file", "scales-custom_lv_name", "cfa-show_cfa_diagram", "sem-show_sem_diagram"
)
TOOLTIP_EXEMPT_PATTERN <- "_diagram_"   # look-and-feel controls with an immediate visible effect

tooltip_payload <- function() {
  jsonlite::toJSON(as.list(TOOLTIPS), auto_unbox = TRUE)
}
