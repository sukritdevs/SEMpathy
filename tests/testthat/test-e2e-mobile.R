# End to end in a real browser; see helper-e2e.R.

test_that("the app works on a phone-sized screen and from the keyboard", {
  app <- start_app()
  if (visible(app, "#discard_autosave")) click(app, "discard_autosave")
  app$set_window_size(390, 844)
  app$wait_for_idle()
  expect_false(visible(app, ".sem-sidebar .sem-nav-item"))            # menu is folded away
  expect_true(visible(app, ".sem-menu-toggle"))
  expect_lte(js(app, "document.documentElement.scrollWidth"), 391)    # nothing runs off the side
  app$run_js("SEMpathy.toggleSidebar()")
  Sys.sleep(.5)                                                       # the menu slides in
  expect_true(visible(app, ".sem-sidebar .sem-nav-item"))
  # Every button and link has a name a screen reader can say.
  unnamed <- js(app, "Array.from(document.querySelectorAll('button, a[href]')).filter(e => e.offsetParent && !(e.innerText.trim() || e.getAttribute('aria-label') || e.title)).length")
  expect_equal(unnamed, 0)
  # The skip link is the first thing the keyboard reaches.
  expect_match(js(app, "document.querySelector('a, button, input').className"), "sem-skip-link")
})
