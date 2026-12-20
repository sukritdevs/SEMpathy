# Practice datasets for the Change over time page. Run from the project root:
#   Rscript data-raw/generate_longitudinal_examples.R
# Planted values must match EXAMPLES in R/helpers_examples.R; tests/testthat/test-longitudinal.R
# checks that the app's own functions recover them.

out <- "inst/extdata"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# 1. Panel: stress and sleep problems over four waves, six months apart ------------------------
# The lesson: people who are stressed in general also sleep badly in general (stable traits
# correlate .60). The classic CLPM reads that stable link as cross-lagged effects; the RI-CLPM
# separates it and finds the small true within-person effects.
set.seed(404)
n <- 450; waves <- 4
traits <- MASS::mvrnorm(n, c(0, 0), matrix(c(1, .6, .6, 1), 2))   # stable person differences
A <- matrix(c(.30, .00,                                             # stress_t <- stress, sleep
              .20, .25), 2, byrow = TRUE)                           # sleep_t  <- stress, sleep
within <- matrix(0, n, 2); stress <- sleep <- matrix(NA, n, waves)
for (t in seq_len(waves)) {
  within <- if (t == 1) MASS::mvrnorm(n, c(0, 0), matrix(c(1, .3, .3, 1), 2))
            else within %*% t(A) + MASS::mvrnorm(n, c(0, 0), matrix(c(.8, .2, .2, .8), 2))
  stress[, t] <- 3 + .8 * traits[, 1] + .8 * within[, 1]
  sleep[, t]  <- 2.5 + .8 * traits[, 2] + .8 * within[, 2]
}
panel <- data.frame(id = sprintf("P%03d", seq_len(n)), round(stress, 2), round(sleep, 2))
names(panel) <- c("id", paste0("stress_t", 1:waves), paste0("sleep_t", 1:waves))
for (col in names(panel)[-1]) panel[[col]][sample(n, round(.04 * n))] <- NA   # some missed waves
write.csv(panel, file.path(out, "stress_sleep_panel.csv"), row.names = FALSE, na = "")

# 2. Diary: negative mood and rumination, once a day for 45 days --------------------------------
# The lesson: a bad mood lingers (carry-over .35) and rumination today predicts worse mood
# tomorrow (spill-over .20); mood does not predict rumination (0).
set.seed(808)
people <- 80; days <- 45
Phi <- matrix(c(.35, .20,     # mood_t <- mood, rumination
                .00, .30), 2, byrow = TRUE)   # rumination_t <- mood, rumination
diary <- do.call(rbind, lapply(seq_len(people), function(i) {
  level <- c(rnorm(1, 3, .7), rnorm(1, 2.8, .6))
  carry <- Phi; carry[1, 1] <- carry[1, 1] + rnorm(1, 0, .08)   # people differ a little in carry-over
  w <- c(0, 0); y <- matrix(NA, days, 2)
  for (d in seq_len(days)) { w <- as.vector(carry %*% w) + MASS::mvrnorm(1, c(0, 0), matrix(c(.6, .15, .15, .5), 2)); y[d, ] <- level + w }
  keep <- stats::runif(days) > .12                              # missed diary entries
  y[!keep, ] <- NA
  data.frame(person = sprintf("D%02d", i), day = seq_len(days), mood = round(y[, 1], 2), rumination = round(y[, 2], 2))
}))
write.csv(diary, file.path(out, "mood_diary.csv"), row.names = FALSE, na = "")
