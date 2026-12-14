# Demo on simulated data. Run from this folder:  Rscript example.R
# Writes example.html; open it in a browser.
source("group_matrix.R")
set.seed(1)

# Two groups of "respondents". Sleep and Stress are related differently in each.
simulate <- function(n, group, link) {
  stress <- rnorm(n)
  data.frame(
    Group   = group,
    Stress  = stress,
    Anxiety = 0.6 * stress + rnorm(n, sd = 0.8),
    Sleep   = link * stress + rnorm(n, sd = 0.8),
    Support = rnorm(n) - 0.2 * stress,
    Mood    = -0.5 * stress + rnorm(n, sd = 0.9)
  )
}
d <- rbind(simulate(300, "Students", -0.6), simulate(250, "Workers", 0.4))

x <- group_matrix_data(d, vars = c("Stress", "Anxiety", "Sleep", "Support", "Mood"), group = "Group")
group_matrix_html(x, "example.html", title = "Correlations by group (simulated data)")
cat("Wrote example.html\n")
