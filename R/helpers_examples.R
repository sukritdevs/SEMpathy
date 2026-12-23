#' @include helpers_decision_log.R
NULL

# Practice datasets. All are simulated (data-raw/generate_examples.R), so the true answer is
# known and the app can show it next to the learner's own estimate.

# The factor measured by `item` in a fitted model, whatever the learner called it.
.factor_of <- function(fit, item) {
  p <- lavaan::parTable(fit)
  unique(p$lhs[p$op == "=~" & p$rhs == item])[1]
}

# Standardised path or loading from a fit; NA when the model does not contain it.
.std_path <- function(fit, from, to) {
  if (is.null(fit)) return(NA_real_)
  p <- safe_estimates(fit)
  hit <- p$std.all[p$op == "~" & p$lhs %in% .factor_of(fit, to) & p$rhs %in% .factor_of(fit, from)]
  if (length(hit)) hit[1] else NA_real_
}
.std_loading <- function(fit, item) {
  if (is.null(fit)) return(NA_real_)
  p <- safe_estimates(fit)
  hit <- p$std.all[p$op == "=~" & p$rhs == item]
  if (length(hit)) hit[1] else NA_real_
}

# truth: what was planted, and how to find the learner's estimate of it in `rv`.
.planted <- function(what, value, where, estimate) list(what = what, value = value, where = where, estimate = estimate)

EXAMPLES <- list(
  campus = list(
    title = "Support and wellbeing at university",
    meta = "420 students, 16 items. CFA, SEM, mediation",
    description = "420 students answered 16 questions from 1 (strongly disagree) to 5 (strongly agree). Does support raise wellbeing because it builds confidence?",
    file = "campus_wellbeing.csv",
    scales = c(SUP = "Support", EFF = "Efficacy", STR = "Stress", WEL = "Wellbeing"),
    labels = c(
      SUP1 = "There is someone I can turn to", SUP2 = "My friends back me up",
      SUP3 = "I can talk to staff when I need to", SUP4 = "I feel part of a group here",
      EFF1 = "I can solve hard problems if I try", EFF2 = "I can handle unexpected events",
      EFF3 = "I stay calm because I trust my abilities", EFF4 = "I usually find a way through",
      STR1 = "I feel overwhelmed", STR2 = "Deadlines pile up", STR3 = "I find it hard to wind down", STR4 = "I feel tense",
      WEL1 = "I feel cheerful", WEL2 = "I wake up rested", WEL3 = "My days are interesting", WEL4r = "I feel life has little to offer",
      cohort = "Year of study"),
    try_this = c(
      "One wellbeing question is worded negatively. Find it on the Scales page and reverse it.",
      "Fit the joint CFA, then read what it says about each item.",
      "Predict efficacy from support, and wellbeing from support, efficacy and stress.",
      "Test the indirect effect of support on wellbeing through efficacy."),
    truth = list(
      .planted("Support \u2192 efficacy", .50, "SEM", function(rv) .std_path(rv$sem_fit, "SUP1", "EFF1")),
      .planted("Efficacy \u2192 wellbeing", .40, "SEM", function(rv) .std_path(rv$sem_fit, "EFF1", "WEL1")),
      .planted("Support \u2192 wellbeing (direct)", .20, "SEM", function(rv) .std_path(rv$sem_fit, "SUP1", "WEL1")),
      .planted("Stress \u2192 wellbeing", -.35, "SEM", function(rv) .std_path(rv$sem_fit, "STR1", "WEL1")))),
  motivation = list(
    title = "A questionnaire with something wrong",
    meta = "400 people, 12 items. Finding misfit",
    description = "400 people answered a 12-item study motivation questionnaire meant to have three subscales. Two things are wrong with it. Can you find them?",
    file = "study_motivation.csv",
    scales = c(INT = "Interest", VAL = "Value", COS = "Cost"),
    labels = c(
      INT1 = "I enjoy studying this", INT2 = "I get absorbed in the material", INT3 = "I read beyond what is set", INT4 = "The bus to campus is on time",
      VAL1 = "This will help my career", VAL2 = "This is useful outside class", VAL3 = "Employers value this", VAL4 = "Employers really value this",
      COS1 = "This takes too much time", COS2 = "I give up things I like for this", COS3 = "This exhausts me", COS4 = "This makes me anxious"),
    try_this = c(
      "Fit each factor on its own before the joint model.",
      "Look for an item that does not belong, and reread its wording.",
      "Look at the top modification index. Is there a reason in the wording?"),
    truth = list(
      .planted("INT4 loading (it measures nothing)", .10, "CFA", function(rv) .std_loading(rv$cfa_fit, "INT4")),
      .planted("VAL3 and VAL4 share wording (correlated errors)", .50, "CFA", function(rv) {
        if (is.null(rv$cfa_fit)) return(NA_real_)
        p <- safe_estimates(rv$cfa_fit)
        hit <- p$std.all[p$op == "~~" & p$lhs %in% c("VAL3", "VAL4") & p$rhs %in% c("VAL3", "VAL4") & p$lhs != p$rhs]
        if (length(hit)) hit[1] else NA_real_
      }))),
  workload = list(
    title = "When does workload wear people out?",
    meta = "500 employees, 9 slider items. Latent moderation",
    description = "500 employees rated workload, control over their work, and engagement on sliders. Does having control protect engagement when workload is high?",
    file = "workload_engagement.csv",
    scales = c(LOAD = "Workload", CTRL = "Control", ENG = "Engagement"),
    labels = c(
      LOAD1 = "I have too much to do", LOAD2 = "I work under time pressure", LOAD3 = "My work piles up",
      CTRL1 = "I decide how I do my work", CTRL2 = "I set my own pace", CTRL3 = "I have a say in what I do",
      ENG1 = "I feel energetic at work", ENG2 = "I am proud of my work", ENG3 = "Time flies at work"),
    try_this = c(
      "See which estimator is recommended now that the items are continuous.",
      "Predict engagement from workload and control.",
      "On the Moderation page, test whether control changes the effect of workload, then plot the simple slopes."),
    truth = list(
      .planted("Workload \u2192 engagement", -.40, "SEM", function(rv) .std_path(rv$sem_fit, "LOAD1", "ENG1")),
      .planted("Control \u2192 engagement", .30, "SEM", function(rv) .std_path(rv$sem_fit, "CTRL1", "ENG1"))))
)

# Lagged effect from the latest panel or DSEM result, for the answer key.
.panel_beta <- function(rv, from, to) {
  e <- panel_effects(rv$panel_result$riclpm, rv$panel_result$series)
  if (is.null(e)) return(NA_real_)
  hit <- e$Beta[e$From == from & e$To == to]
  if (length(hit)) hit[1] else NA_real_
}
.dsem_effect <- function(rv, label) {
  if (is.null(rv$dsem_result)) return(NA_real_)
  e <- dsem_effects(rv$dsem_result)
  hit <- e$Estimate[e$Effect == label]
  if (length(hit)) hit[1] else NA_real_
}

EXAMPLES <- c(EXAMPLES, list(
  panel = list(
    title = "Stress and sleep over two years",
    meta = "450 people, 4 waves. RI-CLPM, CLPM, panel networks",
    description = "450 people reported stress and sleep problems every six months, four times. Does stress lead to poor sleep, or the other way round?",
    track = "longitudinal",
    file = "stress_sleep_panel.csv",
    labels = c(stress_t1 = "Stress, wave 1", stress_t2 = "Stress, wave 2", stress_t3 = "Stress, wave 3", stress_t4 = "Stress, wave 4",
               sleep_t1 = "Sleep problems, wave 1", sleep_t2 = "Sleep problems, wave 2", sleep_t3 = "Sleep problems, wave 3", sleep_t4 = "Sleep problems, wave 4"),
    try_this = c(
      "Confirm stress and sleep as the repeated measures.",
      "Fit the panel models and compare the RI-CLPM with the classic CLPM: which effect does the CLPM invent?",
      "Look at the same data as three networks."),
    truth = list(
      .planted("Stress \u2192 sleep problems (within person)", .20, "Longitudinal models", function(rv) .panel_beta(rv, "stress", "sleep")),
      .planted("Sleep problems \u2192 stress (within person)", 0, "Longitudinal models", function(rv) .panel_beta(rv, "sleep", "stress")))),
  diary = list(
    title = "A 45-day mood diary",
    meta = "80 people, 45 days. DSEM",
    description = "80 people rated their mood and how much they ruminated every evening for 45 days, missing some days. Does rumination today make tomorrow's mood worse?",
    track = "longitudinal",
    file = "mood_diary.csv",
    labels = c(person = "Person", day = "Day", mood = "Negative mood", rumination = "Rumination"),
    try_this = c(
      "Check that person, day, mood and rumination were recognised.",
      "Run a quick DSEM with \u201cUsual levels only\u201d first; it takes about a minute.",
      "Read the carry-over and spill-over, then check the sampler converged."),
    truth = list(
      .planted("Carry-over of mood", .35, "Longitudinal models", function(rv) .dsem_effect(rv, "Autoregression mood")),
      .planted("Rumination \u2192 mood (spill-over)", .20, "Longitudinal models", function(rv) .dsem_effect(rv, "Cross-lag rumination \u2192 mood")),
      .planted("Mood \u2192 rumination (spill-over)", 0, "Longitudinal models", function(rv) .dsem_effect(rv, "Cross-lag mood \u2192 rumination")))),
  helpseeking = list(
    title = "Reaching out for support",
    meta = "100 people, 60 days. DSEM with random effects",
    description = "100 people rated their distress and how much they reached out to someone for support every evening for 60 days, and answered a neuroticism questionnaire once. People who reach out more are more distressed. Does reaching out make tomorrow worse, or better?",
    track = "longitudinal",
    file = "helpseeking_diary.csv",
    labels = c(person = "Person", day = "Day", distress = "Distress", help_seeking = "Reaching out for support",
               neuroticism = "Neuroticism (measured once)"),
    try_this = c(
      "Check that person, day, distress and reaching out were recognised. Neuroticism was measured once, so leave it out of the daily measures.",
      "Run a quick DSEM with random intercepts and read the spill-over from reaching out to the next day's distress.",
      "Compare it with the person means: people who reach out more are more distressed overall. Why do the two answers differ?",
      "Then choose Custom and let only the carry-over of distress vary across people: how much do people differ in how long distress lingers?",
      "Try making every lagged effect random too. Do the chains still converge? Most of those effects barely differ between people."),
    truth = list(
      .planted("Carry-over of distress", .40, "Longitudinal models", function(rv) .dsem_effect(rv, "Autoregression distress")),
      .planted("Reaching out \u2192 distress the next day", -.25, "Longitudinal models", function(rv) .dsem_effect(rv, "Cross-lag help_seeking \u2192 distress")),
      .planted("Distress \u2192 reaching out the next day", .20, "Longitudinal models", function(rv) .dsem_effect(rv, "Cross-lag distress \u2192 help_seeking")),
      # sqrt(.12^2 + .06^2): the spread of carry-over across people, before neuroticism explains part of it
      .planted("How much carry-over differs between people (SD)", .13, "Longitudinal models", function(rv) .dsem_effect(rv, "SD of autoregression distress")),
      .planted("Neuroticism \u2192 carry-over of distress (per SD)", .06, "Longitudinal models", function(rv) .dsem_effect(rv, "neuroticism \u2192 autoregression distress"))))
))

example_path <- function(key) {
  if (!key %in% names(EXAMPLES)) stop("Unknown example dataset: ", key)
  app_sys("extdata", EXAMPLES[[key]]$file)
}

# Read through the same functions as an upload, so practice and real use behave the same.
load_example <- function(key) {
  imported <- sanitize_sem_data_names(read_data_file(example_path(key)))
  labels <- EXAMPLES[[key]]$labels
  known <- intersect(names(imported$labels), names(labels))
  imported$labels[known] <- labels[known]
  imported
}

# One row per planted effect; Yours is NA until the learner has fitted a model with it.
example_answer_key <- function(rv) {
  example <- EXAMPLES[[rv$example_key %||% ""]]
  if (is.null(example)) return(NULL)
  data.frame(
    Effect = vapply(example$truth, `[[`, "", "what"),
    Planted = vapply(example$truth, `[[`, 0, "value"),
    Yours = vapply(example$truth, function(t) tryCatch(as.numeric(t$estimate(rv)), error = function(e) NA_real_), 0),
    Where = vapply(example$truth, `[[`, "", "where"),
    stringsAsFactors = FALSE)
}
