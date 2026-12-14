
test_that("test_moderated_path() propagates a run_modsem() error without crashing", {
  testthat::local_mocked_bindings(run_modsem = function(...) list(error = "modsem failed to converge"))
  out <- test_moderated_path("F1 =~ x1", data.frame(x1 = 1), character(0), y_var = "y", x_var = "x", w_var = "w",
                              modsem_method = "dblcent")
  expect_equal(out$error, "modsem failed to converge")
})