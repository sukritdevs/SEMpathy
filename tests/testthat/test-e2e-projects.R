# End to end in a real browser; see helper-e2e.R.

test_that("a project can be saved under a name and opened again", {
  app <- start_app()
  if (visible(app, "#discard_autosave")) click(app, "discard_autosave")
  app$run_js("SEMpathy.loadExample('workload')"); app$wait_for_idle(timeout = 30000)
  app$wait_for_js("document.querySelector('.sem-context-line').innerText.includes('500 people')", timeout = 30000)
  app$run_js("SEMpathy.quickSave()")
  wait_for(app, "#project_name_input")
  app$set_inputs(project_name_input = "My first model")
  click(app, "save_project_confirm")
  app$wait_for_js("document.querySelector('.sem-project-chip').innerText.includes('My first model')", timeout = 30000)
  expect_match(text_of(app, ".sem-project-chip"), "My first model")
  app$run_js("SEMpathy.openProjects()")
  wait_for(app, ".sem-project-table")
  expect_match(text_of(app, ".modal"), "My first model")
})
