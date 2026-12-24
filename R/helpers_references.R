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
  # SEMpathy itself (CITATION.cff). Its DOI is a Zenodo (DataCite) DOI, so its record in
  # references.json comes from CITATION.cff, not from Crossref.
  sempathy = .ref("Bhatnagar, 2026", "Bhatnagar (2026). SEMpathy: Structural equation modeling workspace [Computer software].",
                  "10.5281/zenodo.25495148", "Software and reporting"),
  rosseel = .ref("Rosseel, 2012", "Rosseel (2012). lavaan: An R package for structural equation modeling.",
                 "10.18637/jss.v048.i02", "Software and reporting"),
  appelbaum = .ref("Appelbaum et al., 2018", "Appelbaum et al. (2018). Journal article reporting standards for quantitative research in psychology.",
                   "10.1037/amp0000191", "Software and reporting"),
  hu_bentler = .ref("Hu & Bentler, 1999", "Hu & Bentler (1999). Cutoff criteria for fit indexes in covariance structure analysis.",
                    "10.1080/10705519909540118", "Model fit"),
  marsh = .ref("Marsh et al., 2004", "Marsh, Hau, & Wen (2004). In search of golden rules: Comment on approaches to setting cutoff values for fit indexes.",
               "10.1207/s15328007sem1103_2", "Model fit"),
  preacher_parsimony = .ref("Preacher, 2006", "Preacher (2006). Quantifying parsimony in structural equation modeling.",
                            "10.1207/s15327906mbr4103_1", "Model fit"),
  widaman_2010 = .ref("Widaman et al., 2010", "Widaman, Ferrer, & Conger (2010). Factorial invariance within longitudinal structural equation models: Measuring the same construct across time.",
                      "10.1111/j.1750-8606.2009.00110.x", "Change over time"),
  liu_2017 = .ref("Liu et al., 2017", "Liu, Millsap, West, Tein, Tanaka, & Grimm (2017). Testing measurement invariance in longitudinal data with ordered-categorical measures.",
                  "10.1037/met0000075", "Change over time"),
  bentler_chou = .ref("Bentler & Chou, 1987", "Bentler & Chou (1987). Practical issues in structural modeling.",
                      "10.1177/0049124187016001004", "Model fit"),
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
  kelley_pornprasertmanit = .ref("Kelley & Pornprasertmanit, 2016", "Kelley & Pornprasertmanit (2016). Confidence intervals for population reliability coefficients: Evaluation of methods, recommendations, and software for composite measures.",
                                 "10.1037/a0040086", "Reliability and validity"),
  green_yang = .ref("Green & Yang, 2009", "Green & Yang (2009). Reliability of summed item scores using structural equation modeling: An alternative to coefficient alpha.",
                    "10.1007/s11336-008-9099-3", "Reliability and validity"),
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
  putnick_bornstein = .ref("Putnick & Bornstein, 2016", "Putnick & Bornstein (2016). Measurement invariance conventions and reporting: The state of the art and future directions for psychological research.",
                           "10.1016/j.dr.2016.06.004", "Comparing groups"),
  rutkowski_svetina = .ref("Rutkowski & Svetina, 2014", "Rutkowski & Svetina (2014). Assessing the hypothesis of measurement invariance in the context of large-scale international surveys.",
                           "10.1177/0013164413498257", "Comparing groups"),
  chen = .ref("Chen, 2007", "Chen (2007). Sensitivity of goodness of fit indexes to lack of measurement invariance.",
              "10.1080/10705510701301834", "Comparing groups"),
  svetina = .ref("Svetina et al., 2020", "Svetina, Rutkowski, & Rutkowski (2020). Multiple-group invariance with categorical outcomes using updated guidelines.",
                 "10.1080/10705511.2019.1602776", "Comparing groups"),
  fritz_2012 = .ref("Fritz et al., 2012", "Fritz, Taylor, & MacKinnon (2012). Explanation of two anomalous results in statistical mediation analysis.",
                    "10.1080/00273171.2012.640596", "Mediation and moderation"),
  preacher = .ref("Preacher & Hayes, 2008", "Preacher & Hayes (2008). Asymptotic and resampling strategies for assessing and comparing indirect effects in multiple mediator models.",
                  "10.3758/BRM.40.3.879", "Mediation and moderation"),
  maxwell = .ref("Maxwell & Cole, 2007", "Maxwell & Cole (2007). Bias in cross-sectional analyses of longitudinal mediation.",
                 "10.1037/1082-989X.12.1.23", "Mediation and moderation"),
  sorjonen_2026 = .ref("Sorjonen et al., 2026", "Sorjonen, Nilsonne, Ghaderi, & Melin (2026). Spurious effects in random-intercept cross-lagged panel models: Results from simulations and reanalyses of data on self-esteem and problematic eating behaviors used by Beckers et al. (2023).",
                       "10.1371/journal.pone.0351302", "Change over time"),
  hamaker_riclpm = .ref("Hamaker et al., 2015", "Hamaker, Kuiper, & Grasman (2015). A critique of the cross-lagged panel model.",
                        "10.1037/a0038889", "Change over time"),
  mulder_hamaker = .ref("Mulder & Hamaker, 2021", "Mulder & Hamaker (2021). Three extensions of the random intercept cross-lagged panel model.",
                        "10.1080/10705511.2020.1784738", "Change over time"),
  asparouhov_dsem = .ref("Asparouhov et al., 2018", "Asparouhov, Hamaker, & Muth\u00e9n (2018). Dynamic structural equation models.",
                         "10.1080/10705511.2017.1406803", "Change over time"),
  epskamp_panel = .ref("Epskamp, 2020", "Epskamp (2020). Psychometric network models from time-series and panel data.",
                       "10.1007/s11336-020-09697-3", "Change over time"),
  # Added 2026-12-21 (third session); each DOI checked against Crossref.
  kenny_rmsea = .ref("Kenny et al., 2015", "Kenny, Kaniskan, & McCoach (2015). The performance of RMSEA in models with small degrees of freedom.",
                     "10.1177/0049124114543236", "Model fit"),
  mcneish_dfi = .ref("McNeish & Wolf, 2023", "McNeish & Wolf (2023). Dynamic fit index cutoffs for confirmatory factor analysis models.",
                     "10.1037/met0000425", "Model fit"),
  satorra_bentler = .ref("Satorra & Bentler, 2001", "Satorra & Bentler (2001). A scaled difference chi-square test statistic for moment structure analysis.",
                         "10.1007/BF02296192", "Model fit"),
  muthen_1984 = .ref("Muth\u00e9n, 1984", "Muth\u00e9n (1984). A general structural equation model with dichotomous, ordered categorical, and continuous latent variable indicators.",
                     "10.1007/BF02294210", "Data and estimation"),
  li_2016 = .ref("Li, 2016", "Li (2016). Confirmatory factor analysis with ordinal data: Comparing robust maximum likelihood and diagonally weighted least squares.",
                 "10.3758/s13428-015-0619-7", "Data and estimation"),
  raykov_1997 = .ref("Raykov, 1997", "Raykov (1997). Estimation of composite reliability for congeneric measures.",
                     "10.1177/01466216970212006", "Reliability and validity"),
  hayes_coutts = .ref("Hayes & Coutts, 2020", "Hayes & Coutts (2020). Use omega rather than Cronbach's alpha for estimating reliability. But\u2026",
                      "10.1080/19312458.2020.1718629", "Reliability and validity"),
  meredith = .ref("Meredith, 1993", "Meredith (1993). Measurement invariance, factor analysis and factorial invariance.",
                  "10.1007/BF02294825", "Comparing groups"),
  vandeschoot_2012 = .ref("van de Schoot et al., 2012", "van de Schoot, Lugtig, & Hox (2012). A checklist for testing measurement invariance.",
                          "10.1080/17405629.2012.686740", "Comparing groups"),
  byrne_partial = .ref("Byrne et al., 1989", "Byrne, Shavelson, & Muth\u00e9n (1989). Testing for the equivalence of factor covariance and mean structures: The issue of partial measurement invariance.",
                       "10.1037/0033-2909.105.3.456", "Comparing groups"),
  putnick = .ref("Putnick & Bornstein, 2016", "Putnick & Bornstein (2016). Measurement invariance conventions and reporting: The state of the art and future directions for psychological research.",
                 "10.1016/j.dr.2016.06.004", "Comparing groups"),
  wu_estabrook = .ref("Wu & Estabrook, 2016", "Wu & Estabrook (2016). Identification of confirmatory factor analysis models of different levels of invariance for ordered categorical outcomes.",
                      "10.1007/s11336-016-9506-0", "Comparing groups"),
  shrout_bolger = .ref("Shrout & Bolger, 2002", "Shrout & Bolger (2002). Mediation in experimental and nonexperimental studies: New procedures and recommendations.",
                       "10.1037/1082-989X.7.4.422", "Mediation and moderation"),
  hayes_modmed = .ref("Hayes, 2015", "Hayes (2015). An index and test of linear moderated mediation.",
                      "10.1080/00273171.2014.962683", "Mediation and moderation"),
  bauer_curran = .ref("Bauer & Curran, 2005", "Bauer & Curran (2005). Probing interactions in fixed and multilevel regression: Inferential and graphical techniques.",
                      "10.1207/s15327906mbr4003_5", "Mediation and moderation"),
  preacher_probing = .ref("Preacher et al., 2006", "Preacher, Curran, & Bauer (2006). Computational tools for probing interactions in multiple linear regression, multilevel modeling, and latent curve analysis.",
                          "10.3102/10769986031004437", "Mediation and moderation"),
  epskamp_lnm = .ref("Epskamp et al., 2017", "Epskamp, Rhemtulla, & Borsboom (2017). Generalized network psychometrics: Combining network and latent variable models.",
                     "10.1007/s11336-017-9557-x", "Networks"),
  usami = .ref("Usami et al., 2019", "Usami, Murayama, & Hamaker (2019). A unified framework of longitudinal models to examine reciprocal relations.",
               "10.1037/met0000210", "Change over time"),
  asparouhov_ild = .ref("Asparouhov & Muth\u00e9n, 2020", "Asparouhov & Muth\u00e9n (2020). Comparison of models for the analysis of intensive longitudinal data.",
                        "10.1080/10705511.2019.1626733", "Change over time"),
  hamaker_grasman = .ref("Hamaker & Grasman, 2015", "Hamaker & Grasman (2015). To center or not to center? Investigating inertia with a multilevel autoregressive model.",
                         "10.3389/fpsyg.2014.01492", "Change over time"),
  wang_maxwell = .ref("Wang & Maxwell, 2015", "Wang & Maxwell (2015). On disaggregating between-person and within-person effects with longitudinal data using multilevel models.",
                      "10.1037/met0000030", "Change over time"),
  schuurman = .ref("Schuurman et al., 2016", "Schuurman, Ferrer, de Boer-Sonnenschein, & Hamaker (2016). How to compare cross-lagged associations in a multilevel autoregressive model.",
                   "10.1037/met0000062", "Change over time"),
  hamaker_2018 = .ref("Hamaker et al., 2018", "Hamaker, Asparouhov, Brose, Schmiedek, & Muth\u00e9n (2018). At the frontiers of modeling intensive longitudinal data: Dynamic structural equation models for the affective measurements from the COGITO study.",
                      "10.1080/00273171.2018.1446819", "Change over time"),
  ludtke_2008 = .ref("L\u00fcdtke et al., 2008", "L\u00fcdtke, Marsh, Robitzsch, Trautwein, Asparouhov, & Muth\u00e9n (2008). The multilevel latent covariate model.",
                     "10.1037/a0012869", "Change over time"),
  gelman_rubin = .ref("Gelman & Rubin, 1992", "Gelman & Rubin (1992). Inference from iterative simulation using multiple sequences.",
                      "10.1214/ss/1177011136", "Bayesian estimation"),
  vehtari_rhat = .ref("Vehtari et al., 2021", "Vehtari, Gelman, Simpson, Carpenter, & B\u00fcrkner (2021). Rank-normalization, folding, and localization: An improved R-hat for assessing convergence of MCMC.",
                      "10.1214/20-BA1221", "Bayesian estimation"),
  fabrigar = .ref("Fabrigar et al., 1999", "Fabrigar, Wegener, MacCallum, & Strahan (1999). Evaluating the use of exploratory factor analysis in psychological research.",
                  "10.1037/1082-989X.4.3.272", "Data and estimation"),
  ghisletta_mcardle = .ref("Ghisletta & McArdle, 2012", "Ghisletta & McArdle (2012). Latent curve models and latent change score models estimated in R.",
                           "10.1080/10705511.2012.713275", "Change over time"),
  wang_rhemtulla = .ref("Wang & Rhemtulla, 2021", "Wang & Rhemtulla (2021). Power analysis for parameter estimation in structural equation modeling: A discussion and tutorial.",
                        "10.1177/2515245920918253", "Power and sample size"),
  jak_power = .ref("Jak et al., 2021", "Jak, Jorgensen, Verdam, Oort, & Elffers (2021). Analytical power calculations for structural equation modeling: A tutorial and Shiny app.",
                   "10.3758/s13428-020-01479-0", "Power and sample size"),
  savalei_2021 = .ref("Savalei, 2021", "Savalei (2021). Improving fit indices in structural equation modeling with categorical data.",
                      "10.1080/00273171.2020.1717922", "Data and estimation"),
  xia_yang = .ref("Xia & Yang, 2019", "Xia & Yang (2019). RMSEA, CFI, and TLI in structural equation modeling with ordered categorical data: The story they tell depends on the estimation methods.",
                  "10.3758/s13428-018-1055-2", "Model fit"),
  gao_robust_rmsea = .ref("Gao et al., 2020", "Gao, Shi, & Maydeu-Olivares (2020). Estimating the maximum likelihood root mean square error of approximation (RMSEA) with non-normal data: A Monte-Carlo study.",
                          "10.1080/10705511.2019.1637741", "Model fit"),
  flora_2020 = .ref("Flora, 2020", "Flora (2020). Your coefficient alpha is probably wrong, but which coefficient omega is right? A tutorial on using R to obtain better reliability estimates.",
                    "10.1177/2515245920951747", "Reliability and validity"),
  ronkko_cho = .ref("R\u00f6nkk\u00f6 & Cho, 2022", "R\u00f6nkk\u00f6 & Cho (2022). An updated guideline for assessing discriminant validity.",
                    "10.1177/1094428120968614", "Reliability and validity"),
  kaiser_1974 = .ref("Kaiser, 1974", "Kaiser (1974). An index of factorial simplicity.", "10.1007/BF02291575", "Data and estimation"),
  watkins_efa = .ref("Watkins, 2018", "Watkins (2018). Exploratory factor analysis: A guide to best practice.",
                     "10.1177/0095798418771807", "Data and estimation"),
  costello_osborne = .ref("Costello & Osborne, 2005", "Costello & Osborne (2005). Best practices in exploratory factor analysis: Four recommendations for getting the most from your analysis.",
                          "10.7275/jyj1-4868", "Data and estimation"),
  braeken_vanassen = .ref("Braeken & van Assen, 2017", "Braeken & van Assen (2017). An empirical Kaiser criterion.",
                          "10.1037/met0000074", "Data and estimation"),
  goretzko = .ref("Goretzko et al., 2021", "Goretzko, Pham, & B\u00fchner (2021). Exploratory factor analysis: Current use, methodological developments and recommendations for good practice.",
                  "10.1007/s12144-019-00300-2", "Data and estimation"),
  horn_1965 = .ref("Horn, 1965", "Horn (1965). A rationale and test for the number of factors in factor analysis.",
                   "10.1007/BF02289447", "Data and estimation"),
  velicer_1976 = .ref("Velicer, 1976", "Velicer (1976). Determining the number of components from the matrix of partial correlations.",
                      "10.1007/BF02293557", "Data and estimation"),
  maccallum_power = .ref("MacCallum et al., 1996", "MacCallum, Browne, & Sugawara (1996). Power analysis and determination of sample size for covariance structure modeling.",
                         "10.1037/1082-989X.1.2.130", "Power and sample size"),
  moshagen_sempower = .ref("Moshagen & Erdfelder, 2016", "Moshagen & Erdfelder (2016). A new strategy for testing structural equation models.",
                           "10.1080/10705511.2014.950896", "Power and sample size"),
  moshagen_bader = .ref("Moshagen & Bader, 2024", "Moshagen & Bader (2024). semPower: General power analysis for structural equation models.",
                        "10.3758/s13428-023-02254-7", "Power and sample size"),
  muthen_mc = .ref("Muth\u00e9n & Muth\u00e9n, 2002", "Muth\u00e9n & Muth\u00e9n (2002). How to use a Monte Carlo study to decide on sample size and determine power.",
                   "10.1207/S15328007SEM0904_8", "Power and sample size"),
  satorra_saris = .ref("Satorra & Saris, 1985", "Satorra & Saris (1985). Power of the likelihood ratio test in covariance structure analysis.",
                       "10.1007/BF02294150", "Power and sample size"),
  curran_growth = .ref("Curran et al., 2010", "Curran, Obeidat, & Losardo (2010). Twelve frequently asked questions about growth curve modeling.",
                       "10.1080/15248371003699969", "Change over time"),
  cham_2012 = .ref("Cham et al., 2012", "Cham, West, Ma, & Aiken (2012). Estimating latent variable interactions with non-normal observed data: A comparison of four approaches.",
                   "10.1080/00273171.2012.732901", "Moderation"),
  klein_muthen = .ref("Klein & Muth\u00e9n, 2007", "Klein & Muth\u00e9n (2007). Quasi-maximum likelihood estimation of structural equation models with multiple interaction and quadratic effects.",
                      "10.1080/00273170701710205", "Moderation"),
  slupphaug = .ref("Slupphaug et al., 2024", "Slupphaug, Mehmetoglu, & Mittner (2024). modsem: An R package for estimating latent interactions and quadratic effects.",
                   "10.1080/10705511.2024.2417409", "Software and reporting"),
  klein = .ref("Klein & Moosbrugger, 2000", "Klein & Moosbrugger (2000). Maximum likelihood estimation of latent interaction effects with the LMS method.",
               "10.1007/BF02296338", "Mediation and moderation")
)

ref_link <- function(key, full = FALSE) {
  ref <- REFS[[key]]
  if (is.null(ref)) stop("Unknown reference key: ", key)
  tags$a(href = ref$url, target = "_blank", rel = "noopener", if (full) ref$full else ref$short)
}

# Narrative citation, "Hu and Bentler (1999)", linked.
cite_narrative <- function(key) {
  ref <- REFS[[key]]
  if (is.null(ref)) stop("Unknown reference key: ", key)
  parts <- regmatches(ref$short, regexec("^(.*), ([0-9]{4})$", ref$short))[[1]]
  tags$a(href = ref$url, target = "_blank", rel = "noopener", sprintf("%s (%s)", parts[2], parts[3]))
}

# "(Hu & Bentler, 1999; Marsh, Hau, & Wen, 2004)", every entry a link. `end`: punctuation that follows directly.
cite <- function(..., end = "") {
  keys <- c(...)
  keys <- keys[order(vapply(keys, function(k) tolower(REFS[[k]]$short %||% k), ""))]
  links <- vapply(keys, function(key) as.character(ref_link(key)), "")
  # One string: separate tags would be printed with spaces inside the brackets.
  HTML(paste0('<span class="sem-cite">(', paste(links, collapse = "; "), ")", end, "</span>"))
}

# ── Verified reference records ────────────────────────────────────────────────
# inst/extdata/references.json holds each DOI's Crossref record (dev/check_references.R).

reference_records <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      path <- app_sys("extdata", "references.json")
      cache <<- if (nzchar(path) && file.exists(path)) jsonlite::fromJSON(path, simplifyVector = FALSE) else list()
    }
    cache
  }
})

# "Hu, L., & Bentler, P. M." from Crossref author records, APA style (up to 20 authors).
.apa_authors <- function(authors) apaw_author_list(authors)

# APA reference titles are in sentence case; Crossref often stores them in title case.
# Lower-cases every word except the first, the first after a colon, question mark or dash,
# acronyms and names written with inner capitals (SEM, WLSMV, McDonald), and proper nouns.
.sentence_case <- function(title) apaw_sentence_case(title)   # R/apa_engine.R, shared with Cleome

# How to cite SEMpathy, as one line of plain text (reports, scripts, the reading list).
sempathy_citation <- function() apa_reference_text(reference_records()[["sempathy"]], REFS$sempathy$doi)

# A full APA reference as plain text (for exports).
# `doi`: the DOI as registered in REFS, which keeps its capitalisation (Crossref returns lower case).
apa_reference_text <- function(r, doi = r$doi) apaw_reference_text(r, doi)

# The same as HTML, journal and volume in italics, DOI as a link.
apa_reference <- function(key) {
  r <- reference_records()[[key]]
  if (is.null(r)) return(ref_link(key, full = TRUE))
  esc <- htmltools::htmlEscape
  if (identical(r$type, "software")) {
    url <- paste0("https://doi.org/", REFS[[key]]$doi)
    return(HTML(sprintf('<span class="sem-apa-ref">%s (%s). <em>%s</em> (Version %s) [Computer software]. <a href="%s" target="_blank" rel="noopener">%s</a></span>',
                        esc(.apa_authors(r$authors)), r$year, esc(r$title), esc(r$version %||% ""), url, url)))
  }
  # One string: separate tags would be printed with spaces before the punctuation.
  vol <- if (nzchar(r$volume %||% "")) paste0(", <em>", esc(r$volume), "</em>", if (nzchar(r$issue %||% "")) paste0("(", esc(r$issue), ")") else "") else ""
  pages <- if (nzchar(r$pages %||% "")) paste0(", ", esc(gsub("-", "\u2013", r$pages))) else ""
  title <- gsub(" :", ":", gsub("\\s+", " ", gsub("<[^>]+>", "", r$title)))
  title <- .sentence_case(title)
  url <- paste0("https://doi.org/", REFS[[key]]$doi)
  HTML(sprintf('<span class="sem-apa-ref">%s (%s). %s. <em>%s</em>%s%s. <a href="%s" target="_blank" rel="noopener">%s</a></span>',
               esc(.apa_authors(r$authors)), r$year, esc(sub("\\.$", "", title)), esc(r$journal), vol, pages, url, url))
}

# NULL when the in-text label matches the Crossref record (first surname and year), else why not.
reference_label_problem <- function(key, record) {
  label <- REFS[[key]]$short
  first <- record$authors[[1]]$family %||% ""
  year <- as.integer(sub(".*([0-9]{4}).*", "\\1", label))
  plain <- function(x) iconv(tolower(x), "UTF-8", "ASCII//TRANSLIT")
  if (!startsWith(plain(label), plain(first))) return(sprintf("label \"%s\" but first author is %s", label, first))
  # Online-first and print years often differ by one.
  if (abs(year - as.integer(record$year)) > 1) return(sprintf("label year %d but Crossref says %s", year, record$year))
  NULL
}
