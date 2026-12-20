# End to end in a real browser; see helper-e2e.R.

test_that("a student can take panel data through the RI-CLPM, then switch to diary data", {
  app <- start_app()
  if (visible(app, "#discard_autosave")) click(app, "discard_autosave")
  app$run_js("SEMpathy.loadExample('panel')"); app$wait_for_idle(timeout = 30000)
  wait_for(app, "#longitudinal-lon_shape")
  expect_match(text_of(app, "#longitudinal-shape_detected_ui"), "panel data")
  click(app, "longitudinal-confirm_lon_btn")
  click(app, "longitudinal-fit_panel_btn")
  expect_match(text_of(app, "#longitudinal-panel_findings_ui"), "reflects stable between-person differences")
  app$run_js("document.querySelector('a[data-value=\"lon_network\"]').click()"); app$wait_for_idle()
  click(app, "longitudinal-fit_network_btn")
  expect_true(visible(app, "#longitudinal-network_plot img"))
  expect_equal(errors_on_screen(app), "")

  # Switching data while a panel-only tab is open must not leave an empty page.
  app$run_js("SEMpathy.loadExample('diary')"); app$wait_for_idle()
  app$wait_for_js("document.querySelector('.sem-context-line').innerText.includes('80 people')", timeout = 30000)
  expect_true(visible(app, "#longitudinal-confirm_lon_btn"))
  expect_match(text_of(app, ".sem-context-line"), "80 people, 3,600 rows")
  click(app, "longitudinal-confirm_lon_btn")
  expect_true(visible(app, "#longitudinal-run_dsem_btn"))
})
