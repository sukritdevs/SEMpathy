# End to end in a real browser; see helper-e2e.R.

test_that("a project can be saved under a name and opened again", {
  app <- start_app()
  if (visible(app, "#discard_autosave")) click(app, "discard_autosave")
  app$run_js("SEMpathy.loadExample('workload')"); app$wait_for_idle(timeout = 30000)
  app$run_js("SEMpathy.quickSave()"); app$wait_for_idle()
  app$set_inputs(project_name_input = "My first model")
  click(app, "save_project_confirm")
  expect_match(text_of(app, ".sem-project-chip"), "My first model")
  app$run_js("SEMpathy.openProjects()"); app$wait_for_idle()
  expect_match(text_of(app, ".modal"), "My first model")
})
