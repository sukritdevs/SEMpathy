# End to end in a real browser; see helper-e2e.R.

test_that("a student can go from practice data to a fitted structural model with no errors", {
  app <- start_app()
  if (visible(app, "#discard_autosave")) click(app, "discard_autosave")

  # Locked pages explain themselves instead of showing dead controls.
  go(app, "tab_sem")
  expect_true(visible(app, "[data-unless='open_tab_sem'] .sem-empty"))
  expect_false(visible(app, "#sem-fit_sem_btn"))

  go(app, "tab_home")
  app$run_js("SEMpathy.loadExample('campus')"); app$wait_for_idle(timeout = 30000)
  expect_match(text_of(app, ".sem-context-line"), "420 people")
  expect_match(text_of(app, "#data-data_readiness_ui"), "Things to try")

  go(app, "tab_scales")
  wait_for(app, "#scales-reverse_WEL input:checked")              # the flagged item, ticked
  click(app, "scales-confirm_scales_btn")
  wait_for(app, "#scales-confirm_reverse_btn")                    # reverse coding waits for a yes
  expect_true(visible(app, "#scales-confirm_reverse_btn"))
  click(app, "scales-confirm_reverse_btn")
  click(app, "scales-calc_reliability_btn")
  expect_match(text_of(app, "#scales-reliability_results_ui"), "Wellbeing")

  go(app, "tab_cfa")
  expect_match(text_of(app, "#cfa-settings_advice_ui"), "Recommended: WLSMV")
  app$run_js("document.querySelector('a[data-value=\"cfa_joint\"]').click()")
  click(app, "cfa-fit_joint_btn")
  expect_match(text_of(app, "#cfa-joint_fit_ui"), "Good fit")
  expect_match(text_of(app, "#footer_tab_cfa"), "Next: Structure")

  go(app, "tab_sem")
  app$set_inputs(`sem-sem_paths` = "Efficacy ~ Support\nWellbeing ~ Support + Efficacy + Stress")
  click(app, "sem-fit_sem_btn")
  expect_match(text_of(app, "#sem-sem_findings_ui"), "Support \u2192 Efficacy: \u03b2")
  expect_equal(errors_on_screen(app), "")

  go(app, "tab_home")
  app$run_js("document.querySelector('.sem-answer-key').open = true")
  expect_match(text_of(app, ".sem-answer-key"), "Population")
  go(app, "tab_trail")
  expect_match(text_of(app, "#trail-decision_list_ui"), "Structural model")
  for (page in c("tab_data", "tab_moderation", "tab_export", "tab_learn")) {
    go(app, page)
    expect_equal(errors_on_screen(app), "", info = page)
  }
})
