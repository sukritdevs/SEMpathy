# Coverage gap closed: generate_cfa_output_dir(), generate_output_dir(), and
# generate_dimensionality_output_dir() — the ZIP-bundle export functions,
# previously entirely untested despite being the same family of code (officer-
# adjacent file writing, gated on which optional analyses were run) that
# produced the real NAVY-color APA-report bug found earlier in this suite.
# Every file writes to tempdir() only.

make_export_cfa_fit <- function() {
  set.seed(1)
  n <- 300
  f1 <- rnorm(n)
  df <- data.frame(
    x1 = 0.8 * f1 + rnorm(n, sd = 0.6),
    x2 = 0.75 * f1 + rnorm(n, sd = 0.66),
    x3 = 0.7 * f1 + rnorm(n, sd = 0.71)
  )
  lavaan::cfa(build_model_string(list(F1 = c("x1", "x2", "x3"))), data = df)
}