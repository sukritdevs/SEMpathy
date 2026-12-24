#' @include helpers_ui_system.R
NULL

# Glossary: one everyday sentence first, the formal meaning second, and where the term
# turns up in the app. Order within a group is the order a learner meets the terms.
.term <- function(plain, formal, page = NULL, refs = NULL) list(plain = plain, formal = formal, page = page, refs = refs)

GLOSSARY <- list(
  "The basic idea" = list(
    "Latent variable (factor)" = .term("Something you cannot measure directly, such as stress, that you work out from several questions.",
      "An unobserved variable assumed to cause the answers to its items. Drawn as an ellipse.", "tab_scales"),
    "Item (indicator)" = .term("One question or measurement in your dataset.",
      "An observed variable that reflects a latent variable. Drawn as a box.", "tab_scales"),
    "Measurement model" = .term("The part of the model that says which questions measure what.",
      "The pattern of loadings linking items to factors. Tested with CFA before any paths are added.", "tab_cfa"),
    "Structural model" = .term("The part that says how the constructs affect each other.",
      "The regressions among latent variables. This is where your hypotheses go.", "tab_sem"),
    "lavaan syntax" = .term("The short text that describes a model. SEMpathy writes it for you.",
      "=~ means 'is measured by', ~ means 'is predicted by', and ~~ means 'correlates with'.", "tab_sem", "rosseel")),
  "Scales and reliability" = list(
    "Reverse-coded item" = .term("A question worded the opposite way, so agreeing means less of the construct.",
      "Must be flipped (on a 1 to 5 scale, new = 6 - old) before it is combined with the others.", "tab_scales"),
    "Cronbach's alpha" = .term("How consistently a set of items measures together, from 0 to 1.",
      "Equals reliability only if every item is equally related to the construct. It is also higher for longer scales.", "tab_scales", c("cronbach", "mcneish")),
    "McDonald's omega" = .term("Like alpha, but it lets some items be better than others.",
      "Reliability computed from a factor model's loadings. Usually a better choice than alpha.", "tab_scales", c("raykov_1997", "mcneish", "hayes_coutts")),
    "AVE" = .term("How much of the items' variation the factor explains, on average.",
      "Average variance extracted: the mean squared standardised loading. .50 or more is the usual target.", "tab_cfa", "fornell"),
    "HTMT ratio" = .term("A check that two scales measure different things.",
      "Heterotrait-monotrait ratio: the mean correlation between items of different constructs relative to the mean correlation within constructs. Below .85 (strict) or .90 (lenient).", "tab_cfa", "henseler"),
    "Discriminant validity" = .term("Evidence that two scales are not just measuring the same thing.",
      "Doubtful when two factors correlate very highly: SEMpathy checks whether the correlation could plausibly reach .80, .90 or 1 (the top of its 95% interval).", "tab_cfa", c("ronkko_cho", "henseler"))),
  "Fitting a model" = list(
    "Factor loading" = .term("How strongly a question reflects its construct.",
      "The regression of an item on its factor. Standardised, .70 means the factor explains about half of the item.", "tab_cfa"),
    "Estimator" = .term("The method used to find the model's numbers.",
      "WLSMV suits ordered answer options. MLR suits continuous items and tolerates non-normal answers.", "tab_cfa", c("muthen_1984", "flora_curran", "rhemtulla", "li_2016")),
    "FIML" = .term("A way to use everybody's answers, even people who skipped some questions.",
      "Full information maximum likelihood. Assumes missingness can be explained by the observed data. Needs ML or MLR.", "tab_cfa", "enders"),
    "Degrees of freedom" = .term("How many ways the model could have been wrong.",
      "Pieces of information minus estimated parameters. With zero, the model always fits perfectly and cannot be tested.", "tab_cfa", "kenny_rmsea"),
    "Convergence" = .term("Whether the computer found a stable answer.",
      "If it did not, no number from that run means anything.", "tab_cfa")),
  "Model fit" = list(
    "CFI and TLI" = .term("How much better your model is than one where nothing is related.",
      "Comparative indices. Around .95 or more is the usual target. TLI above 1 means the model fits better than even a correct model should, a sign of overfitting.", "tab_cfa", c("hu_bentler", "marsh", "mcneish_dfi", "preacher_parsimony")),
    "RMSEA" = .term("How wrong the model is, allowing for how complex it is.",
      "Root mean square error of approximation. .06 or less is the usual target. Unreliable with few degrees of freedom.", "tab_cfa", c("hu_bentler", "kenny_rmsea")),
    "SRMR" = .term("The average gap between the correlations in your data and those the model predicts.",
      "Standardised root mean square residual. .08 or less is the usual target.", "tab_cfa", "hu_bentler"),
    "Overfitting" = .term("A model that fits this sample's quirks, not just its pattern.",
      "Every free parameter improves fit, so near-perfect fit can mean too many parameters. Signs: TLI above 1 (\u03c7\u00b2 below its df), few degrees of freedom, few people per parameter, and changes made from modification indices. Prefer the simpler model when fit is similar and confirm on new data.", "tab_cfa", c("preacher_parsimony", "maccallum", "bentler_chou")),
    "Modification index" = .term("How much better the model would fit if you added one more connection.",
      "The expected drop in chi-square if one fixed parameter were freed. Chasing these fits the model to chance, so each one needs a reason.", "tab_cfa", "maccallum"),
    "Expected parameter change (EPC, SEPC)" = .term("How large the added parameter would be.",
      "The EPC is its expected unstandardised value; the SEPC its completely standardised value. A large MI with a trivial SEPC rarely matters.", "tab_cfa", "maccallum"),
    "Scaled chi-square difference test" = .term("A test of whether a simpler model fits worse than a fuller one, with robust estimators.",
      "With scaled test statistics (MLR, WLSMV) the plain difference is not chi-square distributed; the scaled difference corrects it.", "tab_sem", "satorra_bentler")),
  "Testing hypotheses" = list(
    "Standardised path (\u03b2)" = .term("How many standard deviations the outcome moves when the predictor moves by one.",
      "Lets you compare predictors measured on different scales.", "tab_sem"),
    "R\u00b2" = .term("The share of an outcome's variation that its predictors account for.",
      "Computed for each predicted latent variable.", "tab_sem"),
    "Mediation" = .term("X affects Y by first changing M.",
      "Tested as the product of two paths (a \u00d7 b). Order in time has to come from your design, not the model.", "tab_sem", c("preacher", "shrout_bolger", "maxwell")),
    "Bootstrap interval" = .term("A range found by re-analysing many reshuffled copies of your data.",
      "Suits indirect effects because their sampling distribution is skewed. Report 5,000 samples or so.", "tab_sem", c("preacher", "shrout_bolger")),
    "Moderation" = .term("The effect of X on Y depends on the level of Z.",
      "A latent interaction. Follow it up with simple slopes.", "tab_moderation", c("klein", "bauer_curran")),
    "Johnson-Neyman region" = .term("The exact levels of the moderator at which the effect is significant.",
      "Avoids picking arbitrary 'low' and 'high' points.", "tab_moderation", c("bauer_curran", "preacher_probing"))),
  "Comparing groups and structures" = list(
    "Measurement invariance" = .term("Whether a questionnaire works the same way in different groups.",
      "Tested in steps: same structure, equal loadings (metric), equal intercepts (scalar), equal residuals (strict).", "tab_cfa", c("meredith", "cheung", "chen", "svetina", "putnick")),
    "Partial invariance" = .term("Invariance for most but not all items.",
      "When a level of invariance fails, selected loadings or intercepts are freed; comparisons remain possible with enough invariant indicators.", "tab_cfa", "byrne_partial"),
    "Second-order factor" = .term("A broad construct that shows itself through narrower ones.",
      "A factor whose indicators are other factors. It needs at least three of them to be testable.", "tab_cfa", "rodriguez"),
    "Bifactor model" = .term("Every question measures one general thing plus something specific.",
      "Used to ask whether a total score is enough, or whether subscales add anything.", "tab_cfa", "rodriguez"),
    "Nested models" = .term("Two models where one is a stricter version of the other.",
      "Only nested models fitted to the same data can be compared with a chi-square difference test.", "tab_sem", "satorra_bentler"))
)

GLOSSARY[["Change over time"]] <- list(
  "Panel data" = .term("The same people measured a few times, months or years apart.",
    "Few waves (3 to about 10) and many people. Analysed with cross-lagged panel models.", "tab_longitudinal", "hamaker_riclpm"),
  "Diary data (intensive longitudinal data)" = .term("The same people measured many times, hours or days apart.",
    "Experience sampling, ecological momentary assessment and daily diaries: 20 or more measurements per person.", "tab_longitudinal", "asparouhov_dsem"),
  "Within-person and between-person" = .term("How a person changes compared with their own usual level, versus how people differ from each other.",
    "Mixing the two is the main reason longitudinal results mislead. Both the RI-CLPM and DSEM keep them apart.", "tab_longitudinal", c("hamaker_riclpm", "wang_maxwell", "usami")),
  "Carry-over (autoregression)" = .term("How much of today's deviation from a person's usual level is still there next time.",
    "The lagged effect of a measure on itself. Higher means feelings linger.", "tab_longitudinal", c("hamaker_riclpm", "hamaker_grasman")),
  "Spill-over (cross-lagged effect)" = .term("Whether being higher than usual on one thing predicts being higher or lower on another next time.",
    "The lagged effect of one measure on another, within the same person. Not proof of cause, but stronger evidence than a correlation.", "tab_longitudinal", c("hamaker_riclpm", "schuurman")),
  "Random intercept" = .term("A person's stable, usual level of something.",
    "In the RI-CLPM it absorbs stable differences, so that the lagged paths describe within-person change.", "tab_longitudinal", c("hamaker_riclpm", "mulder_hamaker")),
  "Latent person-mean centring" = .term("Separating a person's usual level from their ups and downs without using their observed average.",
    "Subtracting the observed person mean biases autoregressive effects in short series; DSEM treats the person mean as latent.", "tab_longitudinal", c("hamaker_grasman", "ludtke_2008")),
  "Dynamic SEM (DSEM)" = .term("A model of each person's ups and downs over many measurements.",
    "A multilevel vector-autoregressive model with latent person means, estimated with Bayesian MCMC.", "tab_longitudinal", c("asparouhov_dsem", "asparouhov_ild")),
  "Credible interval, Rhat and ESS" = .term("The range of plausible values, and two checks that the sampler did its job.",
    "Rhat should be below 1.01 and the effective sample size (ESS) at least 100 per chain before results are reported.", "tab_longitudinal", c("vehtari_rhat", "gelman_rubin")),
  "Temporal and contemporaneous networks" = .term("What follows what over time, and what goes together at the same moment.",
    "From the (panel) graphical vector-autoregressive model: lagged partial effects and same-wave partial correlations.", "tab_longitudinal", "epskamp_panel"))

# The shortest correct route through the app, for someone who has never done this.
LEARN_PATH <- list(
  list("Ask whether the questions work", "Before testing a theory, check that each scale measures one thing, consistently. That is reliability and CFA."),
  list("Look at fit, then look past it", "Fit indices say whether the model resembles the data. They do not say it is true, or that the effects matter."),
  list("Turn each hypothesis into an arrow", "Draw only the paths you would defend without seeing the results."),
  list("Change the model slowly, and say so", "One change at a time, each with a reason. SEMpathy keeps the list for you."),
  list("Report what you would want to read", "Estimator, missing data, fit, all estimates, and everything you changed along the way.")
)

learnUI <- function(id) {
  ns <- NS(id)
  anchor <- function(x) paste0("term-", gsub("[^a-z0-9]+", "-", tolower(x)))
  groups <- unique(vapply(REFS, `[[`, "", "group"))
  tagList(
    step_intro("REFERENCE", "Glossary and references",
      "Definitions with their sources, and the methodological literature behind each analysis."),
    div(class = "sem-learn-grid",
      div(
        div(class = "sem-glossary-search",
          tags$label(`for` = "sem-glossary-filter", class = "control-label", "Find a term"),
          tags$input(id = "sem-glossary-filter", type = "search", class = "form-control",
                     placeholder = "Try \u201cloading\u201d or \u201cRMSEA\u201d", autocomplete = "off")),
        p(id = "sem-glossary-none", class = "hint", role = "status", hidden = NA,
          "No term matches. Try a shorter word."),
        lapply(names(GLOSSARY), function(group) tags$section(class = "sem-glossary-group",
          h2(group),
          tags$dl(lapply(names(GLOSSARY[[group]]), function(term) {
            entry <- GLOSSARY[[group]][[term]]
            div(class = "sem-term", id = anchor(term),
              tags$dt(term),
              # The technical definition first; the plain one is a switchable note.
              tags$dd(p(class = "sem-term-formal", entry$formal, if (length(entry$refs)) tagList(" ", cite(entry$refs))),
                p(class = "sem-term-plain sem-plain", entry$plain),
                if (!is.null(entry$page)) go_button(entry$page, paste("Open", NAV_PAGES[[entry$page]]$label), "btn-link btn-sm")))
          }))))
      ),
      div(class = "sem-learn-side",
        div(class = "sem-card",
          h2("How to cite SEMpathy"),
          p(apa_reference("sempathy")),
          p(class = "hint", "The Method section and the Word report on the Report page cite it for you.")),
        div(class = "sem-card sem-plain-block",
          h2("SEM in five moves"),
          tags$ol(class = "sem-learn-path", lapply(LEARN_PATH, function(x) tags$li(tags$strong(x[[1]]), p(x[[2]]))))),
        div(class = "sem-card",
          h2("Reading list"),
          lapply(groups, function(g) tagList(h3(g),
            tags$ul(class = "sem-reading", lapply(names(Filter(function(r) r$group == g, REFS)),
                                                  function(k) tags$li(apa_reference(k))))))))
    )
  )
}
