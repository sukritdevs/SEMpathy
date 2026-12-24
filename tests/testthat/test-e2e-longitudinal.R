# End to end in a real browser; see helper-e2e.R.

test_that("a student can take panel data through the RI-CLPM, then switch to diary data", {
  app <- start_app()
  if (visible(app, "#discard_autosave")) click(app, "discard_autosave")
  app$run_js("SEMpathy.loadExample('panel')"); app$wait_for_idle(timeout = 30000)
  wait_for(app, "#longitudinal-lon_shape")
  expect_match(text_of(app, "#longitudinal-shape_detected_ui"), "panel data")
  click(app, "longitudinal-confirm_lon_btn")
  wait_for(app, "#longitudinal-panel_paths_ui select")
  pair <- js(app, "document.querySelector('#longitudinal-panel_paths_ui select').id")   # the question for the pair of measures
  app$set_inputs(!!pair := "both", wait_ = FALSE); app$wait_for_idle()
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

  # Parameter-level choices and presets stay in step, in both directions.
  app$run_js("document.querySelector('a[data-value=\"lon_dsem\"]').click(); document.querySelector('.sem-dsem-structure').open = true")
  wait_for(app, "input[name='longitudinal-dsem_random_phi'][value='phi(1)_11']")
  checked <- function() js(app, "[...document.querySelectorAll('.sem-dsem-structure input:checked')].map(i => i.value).join(',')")
  preset <- function() js(app, "document.querySelector('input[name=\"longitudinal-dsem_preset\"]:checked').value")
  set_preset <- function(value) {
    app$run_js(sprintf("document.querySelector('input[name=\"longitudinal-dsem_preset\"][value=\"%s\"]').click()", value))
    app$wait_for_idle(); Sys.sleep(.5); app$wait_for_idle()
  }
  expect_equal(checked(), "")
  set_preset("dynamics")
  expect_equal(checked(), "phi(1)_11,phi(1)_12,phi(1)_21,phi(1)_22")
  app$run_js("document.querySelector('input[name=\"longitudinal-dsem_random_phi\"][value=\"phi(1)_21\"]').click()")
  app$wait_for_idle(); Sys.sleep(.5); app$wait_for_idle()
  expect_equal(preset(), "custom")
  set_preset("means")                                   # back to the default clears every box
  expect_equal(checked(), "")
  expect_equal(preset(), "means")
})
