# Practice dataset for the Change over time page: reaching out for support and distress.
# Run from the project root:
#   Rscript data-raw/generate_helpseeking_example.R
# Planted values must match EXAMPLES$helpseeking in R/helpers_examples.R; tests/testthat/test-dsem.R
# checks that the app's own DSEM recovers them.
#
# The lesson: between people, those who reach out more are more distressed (both go with
# neuroticism, r = .60 between usual levels). Within a person, reaching out today is followed by
# less distress tomorrow (-.25), and a distressed day is followed by more reaching out (.20).
# On the same day the two rise together (innovation correlation .30). People differ in how long
# distress lingers (carry-over .40, SD .12, higher with neuroticism) and in how volatile it is.
#
# Daily sliders from 0 to 10, once each evening for 60 days, 10% of days missed:
#   distress      "How distressed did you feel today?"
#   help_seeking  "How much did you reach out to someone for support today?"
#   neuroticism   trait neuroticism, measured once at intake (z score)

out <- "inst/extdata"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

set.seed(2027)
people <- 100; days <- 60; burn <- 50; p_missing <- .10
mu_mean <- c(4.5, 3.0); mu_sd <- c(1.2, 1.0)
R_between <- matrix(c(1,  .60, .40,                  # neuroticism, usual distress, usual help-seeking
                      .60, 1,  .55,
                      .40, .55, 1), 3)
Phi <- matrix(c(.40, -.25,                           # distress_t     <- distress, help_seeking
                .20,  .25), 2, byrow = TRUE)         # help_seeking_t <- distress, help_seeking
sd_phi <- matrix(c(.12, .08,
                   .06, .08), 2, byrow = TRUE)
neuro_on_carry <- .06                                # +1 SD neuroticism -> distress carry-over +.06
inno_sd <- c(1.0, .9); sd_log_inno <- .25; inno_cor <- .30

L <- MASS::mvrnorm(people, c(0, 0, 0), R_between)
neuro <- L[, 1]
mu <- cbind(mu_mean[1] + mu_sd[1] * L[, 2], mu_mean[2] + mu_sd[2] * L[, 3])

diary <- do.call(rbind, lapply(seq_len(people), function(i) {
  repeat {                                           # every person's process stays stationary
    P <- Phi + matrix(rnorm(4), 2) * sd_phi
    P[1, 1] <- P[1, 1] + neuro_on_carry * neuro[i]
    if (max(Mod(eigen(P, only.values = TRUE)$values)) < .9) break
  }
  s <- c(inno_sd[1] * exp(rnorm(1, 0, sd_log_inno)), inno_sd[2])
  S <- diag(s) %*% matrix(c(1, inno_cor, inno_cor, 1), 2) %*% diag(s)
  w <- c(0, 0); y <- matrix(NA, days, 2)
  for (d in seq_len(burn + days)) {
    w <- as.vector(P %*% w) + MASS::mvrnorm(1, c(0, 0), S)
    if (d > burn) y[d - burn, ] <- mu[i, ] + w
  }
  y <- pmin(pmax(y, 0), 10)                          # a slider stops at 0 and 10 (about 1% of days)
  y[stats::runif(days) < p_missing, ] <- NA          # missed diary entries
  data.frame(person = sprintf("H%03d", i), day = seq_len(days), distress = round(y[, 1], 1),
             help_seeking = round(y[, 2], 1), neuroticism = round(neuro[i], 2))
}))
write.csv(diary, file.path(out, "helpseeking_diary.csv"), row.names = FALSE, na = "")
