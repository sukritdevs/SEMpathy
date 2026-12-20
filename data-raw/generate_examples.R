# Regenerates the practice datasets in inst/extdata/. Run from the project root:
#   Rscript data-raw/generate_examples.R
# The planted values must match EXAMPLES in R/helpers_examples.R;
# tests/testthat/test-examples.R checks that the app recovers them.

out <- "inst/extdata"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Items with standardised loadings `l` on factor `f`; `e` supplies the unique parts.
items <- function(f, l, prefix, e = replicate(length(l), rnorm(length(f)))) {
  x <- sapply(seq_along(l), function(i) l[i] * f + sqrt(1 - l[i]^2) * e[, i])
  colnames(x) <- paste0(prefix, seq_along(l))
  as.data.frame(x)
}
likert <- function(x, cuts = c(-1.5, -.6, .3, 1.2)) as.integer(cut(x, c(-Inf, cuts, Inf)))
z <- function(x) as.numeric(scale(x))

# 1. Campus wellbeing: mediation, one reverse-worded item, a little missing data ----------
set.seed(2026)
n <- 420
sup <- z(rnorm(n))
str <- z(-.30 * sup + rnorm(n, sd = sqrt(1 - .09)))
eff <- z(.50 * sup + rnorm(n, sd = sqrt(1 - .25)))
signal <- .20 * sup + .40 * eff - .35 * str
wel <- signal + z(rnorm(n)) * sqrt(1 - var(signal))
d <- cbind(items(sup, c(.80, .75, .65, .70), "SUP"), items(eff, c(.75, .80, .70, .75), "EFF"),
           items(str, c(.80, .65, .70, .80), "STR"), items(wel, c(.80, .65, .75, .70), "WEL"))
d[] <- lapply(d, likert)
d$WEL4 <- 6L - d$WEL4
names(d)[names(d) == "WEL4"] <- "WEL4r"
d[] <- lapply(d, function(x) { x[sample(n, round(.015 * n))] <- NA; x })
d$cohort <- sample(c("First year", "Final year"), n, replace = TRUE)
write.csv(d, file.path(out, "campus_wellbeing.csv"), row.names = FALSE, na = "")

# 2. Study motivation: an item that measures nothing and a near-duplicate pair -------------
set.seed(77)
n <- 400
f <- MASS::mvrnorm(n, rep(0, 3), matrix(c(1, .5, -.3, .5, 1, -.2, -.3, -.2, 1), 3))
shared <- rnorm(n)
e <- replicate(4, rnorm(n))
for (i in 3:4) e[, i] <- sqrt(.5) * shared + sqrt(.5) * e[, i]   # unique parts correlate .50
d <- cbind(items(f[, 1], c(.80, .75, .70, .10), "INT"), items(f[, 2], c(.75, .70, .65, .65), "VAL", e),
           items(f[, 3], c(.75, .70, .80, .65), "COS"))
d[] <- lapply(d, likert)
write.csv(d, file.path(out, "study_motivation.csv"), row.names = FALSE)

# 3. Workload and engagement: a latent interaction, continuous items -----------------------
set.seed(501)
n <- 500
load <- z(rnorm(n)); ctrl <- z(rnorm(n))
signal <- -.40 * load + .30 * ctrl + .25 * load * ctrl
eng <- signal + z(rnorm(n)) * sqrt(1 - var(signal))
d <- cbind(items(load, c(.80, .75, .80), "LOAD"), items(ctrl, c(.75, .80, .75), "CTRL"),
           items(eng, c(.80, .75, .80), "ENG"))
d[] <- lapply(d, function(x) round(50 + 15 * x, 1))
write.csv(d, file.path(out, "workload_engagement.csv"), row.names = FALSE)
