#' @include app_init.R
NULL

# Every source cited by the guidance layer, in one place: guidance text, the glossary and
# the reading list all look references up by key, so a link is corrected once.
# dev/check_references.R compares each DOI with Crossref.
# short = in-text form, full = reading-list form, group = reading-list section.
.ref <- function(short, full, doi, group) {
  list(short = short, full = full, url = paste0("https://doi.org/", doi), doi = doi, group = group)
}

REFS <- list(
  rosseel = .ref("Rosseel, 2012", "Rosseel (2012). lavaan: An R package for structural equation modeling.",
                 "10.18637/jss.v048.i02", "Start here"),
  appelbaum = .ref("Appelbaum et al., 2018", "Appelbaum et al. (2018). Journal article reporting standards for quantitative research in psychology.",
                   "10.1037/amp0000191", "Start here"),
  hu_bentler = .ref("Hu & Bentler, 1999", "Hu & Bentler (1999). Cutoff criteria for fit indexes in covariance structure analysis.",
                    "10.1080/10705519909540118", "Model fit"),
  marsh = .ref("Marsh, Hau, & Wen, 2004", "Marsh, Hau, & Wen (2004). In search of golden rules: Comment on approaches to setting cutoff values for fit indexes.",
               "10.1207/s15328007sem1103_2", "Model fit"),
  maccallum = .ref("MacCallum et al., 1992", "MacCallum, Roznowski, & Necowitz (1992). Model modifications in covariance structure analysis: The problem of capitalization on chance.",
                   "10.1037/0033-2909.111.3.490", "Model fit"),
  wolf = .ref("Wolf et al., 2013", "Wolf, Harrington, Clark, & Miller (2013). Sample size requirements for structural equation models.",
              "10.1177/0013164413495237", "Data and estimation"),
  flora_curran = .ref("Flora & Curran, 2004", "Flora & Curran (2004). An empirical evaluation of alternative methods of estimation for confirmatory factor analysis with ordinal data.",
                      "10.1037/1082-989X.9.4.466", "Data and estimation"),
  rhemtulla = .ref("Rhemtulla et al., 2012", "Rhemtulla, Brosseau-Liard, & Savalei (2012). When can categorical variables be treated as continuous?",
                   "10.1037/a0029315", "Data and estimation"),
  enders = .ref("Enders & Bandalos, 2001", "Enders & Bandalos (2001). The relative performance of full information maximum likelihood estimation for missing data in structural equation models.",
                "10.1207/S15328007SEM0803_5", "Data and estimation"),
  mcneish = .ref("McNeish, 2018", "McNeish (2018). Thanks coefficient alpha, we'll take it from here.",
                 "10.1037/met0000144", "Reliability and validity"),
  cronbach = .ref("Cronbach, 1951", "Cronbach (1951). Coefficient alpha and the internal structure of tests.",
                  "10.1007/BF02310555", "Reliability and validity"),
  fornell = .ref("Fornell & Larcker, 1981", "Fornell & Larcker (1981). Evaluating structural equation models with unobservable variables and measurement error.",
                 "10.1177/002224378101800104", "Reliability and validity"),
  henseler = .ref("Henseler et al., 2015", "Henseler, Ringle, & Sarstedt (2015). A new criterion for assessing discriminant validity in variance-based structural equation modeling.",
                  "10.1007/s11747-014-0403-8", "Reliability and validity"),
  rodriguez = .ref("Rodriguez et al., 2016", "Rodriguez, Reise, & Haviland (2016). Evaluating bifactor models: Calculating and interpreting statistical indices.",
                   "10.1037/met0000045", "Reliability and validity"),
  cheung = .ref("Cheung & Rensvold, 2002", "Cheung & Rensvold (2002). Evaluating goodness-of-fit indexes for testing measurement invariance.",
                "10.1207/S15328007SEM0902_5", "Comparing groups"),
  chen = .ref("Chen, 2007", "Chen (2007). Sensitivity of goodness of fit indexes to lack of measurement invariance.",
              "10.1080/10705510701301834", "Comparing groups"),
  svetina = .ref("Svetina et al., 2020", "Svetina, Rutkowski, & Rutkowski (2020). Multiple-group invariance with categorical outcomes using updated guidelines.",
                 "10.1080/10705511.2019.1602776", "Comparing groups"),
  preacher = .ref("Preacher & Hayes, 2008", "Preacher & Hayes (2008). Asymptotic and resampling strategies for assessing and comparing indirect effects in multiple mediator models.",
                  "10.3758/BRM.40.3.879", "Mediation and moderation"),
  maxwell = .ref("Maxwell & Cole, 2007", "Maxwell & Cole (2007). Bias in cross-sectional analyses of longitudinal mediation.",
                 "10.1037/1082-989X.12.1.23", "Mediation and moderation"),
  hamaker_riclpm = .ref("Hamaker et al., 2015", "Hamaker, Kuiper, & Grasman (2015). A critique of the cross-lagged panel model.",
                        "10.1037/a0038889", "Change over time"),
  mulder_hamaker = .ref("Mulder & Hamaker, 2021", "Mulder & Hamaker (2021). Three extensions of the random intercept cross-lagged panel model.",
                        "10.1080/10705511.2020.1784738", "Change over time"),
  asparouhov_dsem = .ref("Asparouhov et al., 2018", "Asparouhov, Hamaker, & Muth\u00e9n (2018). Dynamic structural equation models.",
                         "10.1080/10705511.2017.1406803", "Change over time"),
  epskamp_panel = .ref("Epskamp, 2020", "Epskamp (2020). Psychometric network models from time-series and panel data.",
                       "10.1007/s11336-020-09697-3", "Change over time"),
  klein = .ref("Klein & Moosbrugger, 2000", "Klein & Moosbrugger (2000). Maximum likelihood estimation of latent interaction effects with the LMS method.",
               "10.1007/BF02296338", "Mediation and moderation")
)

ref_link <- function(key, full = FALSE) {
  ref <- REFS[[key]]
  if (is.null(ref)) stop("Unknown reference key: ", key)
  tags$a(href = ref$url, target = "_blank", rel = "noopener", if (full) ref$full else ref$short)
}

# "(Hu & Bentler, 1999; Marsh, Hau, & Wen, 2004)", every entry a link. `end`: punctuation that follows directly.
cite <- function(..., end = "") {
  keys <- c(...)
  links <- vapply(keys, function(key) as.character(ref_link(key)), "")
  # One string: separate tags would be printed with spaces inside the brackets.
  HTML(paste0('<span class="sem-cite">(', paste(links, collapse = "; "), ")", end, "</span>"))
}
