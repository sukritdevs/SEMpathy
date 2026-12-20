# Fixtures shared by the test-regressions*.R files.

# Ordinal items on one factor; `dif` shifts items 1-2 in group b, `mean_diff` shifts the factor.
sim_dif <- function(dif = 0, mean_diff = 0, n = 800, seed = 5) {
  set.seed(seed)
  g <- rep(c("a", "b"), each = n)
  f <- rnorm(2 * n) + ifelse(g == "b", mean_diff, 0)
  d <- as.data.frame(sapply(c(.8, .75, .7, .65, .7, .75), function(l) l * f + rnorm(2 * n, sd = sqrt(1 - l^2))))
  names(d) <- paste0("x", 1:6)
  d$x1 <- d$x1 + ifelse(g == "b", dif, 0)
  d$x2 <- d$x2 + ifelse(g == "b", dif, 0)
  d[] <- lapply(d, function(v) as.integer(cut(v, c(-Inf, -.8, 0, .8, 1.6, Inf))))
  d$g <- g
  d
}
run_inv <- function(d) suppressWarnings(run_invariance_tests(
  "F =~ x1+x2+x3+x4+x5+x6", d, "g", paste0("x", 1:6), "WLSMV", "listwise"))

# A moderator whose latent SD is about 4, so that "1 raw unit" and "1 SD" differ clearly.
moderation_data <- function() {
  set.seed(6); n <- 500
  fx <- rnorm(n); fz <- rnorm(n); fy <- .4 * fx + .2 * fz + .3 * fx * fz + rnorm(n, sd = .7)
  mk <- function(l, p, sc) {
    x <- as.data.frame(sapply(c(1, .9, .8), function(k) sc * (k * l + rnorm(n, sd = .5))))
    names(x) <- paste0(p, 1:3); x
  }
  cbind(mk(fx, "x", 1), mk(fz, "z", 4), mk(fy, "y", 1))
}
measurement <- "X =~ x1+x2+x3\nZ =~ z1+z2+z3\nY =~ y1+y2+y3"

scale_state <- function(...) {
  set.seed(1); f <- rnorm(100)
  d <- as.data.frame(replicate(6, as.integer(cut(f + rnorm(100), 4))))
  names(d) <- c(paste0("q", 1:3), paste0("w", 1:3))
  shiny::reactiveValues(df = d, df_original = d, latent_vars = list(), custom_lvs = list(),
                        hidden_vars = character(0), lv_expanded = character(0), ...)
}

# The HTML of the scale cards, as the browser would receive it.
cards_html <- function(out) as.character(out$lv_accordion_ui$html)
