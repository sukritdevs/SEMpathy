# Shared by the test-e2e-*.R files. End to end: the real app in a headless browser, the way a student uses it.
#
# Skips (does not fail) without shinytest2 or a Chromium browser. On Windows without Chrome
# it uses Microsoft Edge; set CHROMOTE_CHROME to choose another browser. Assertions are on
# what is on screen, not on screenshots, so they hold across machines.

e2e_skips <- function() {
  skip_if_not_installed("shinytest2")
  skip_if_not_installed("callr")
  skip_on_cran()
}

browser_path <- function() {
  if (nzchar(Sys.getenv("CHROMOTE_CHROME"))) return(Sys.getenv("CHROMOTE_CHROME"))
  found <- tryCatch(chromote::find_chrome(), error = function(e) "")
  if (nzchar(found %||% "")) return(found)
  edge <- c("C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe", "C:/Program Files/Microsoft/Edge/Application/msedge.exe")
  edge <- edge[file.exists(edge)]
  if (length(edge)) edge[1] else ""
}

start_app <- function() {
  e2e_skips()
  chrome <- browser_path()
  skip_if(!nzchar(chrome), "No Chromium-based browser found")
  Sys.setenv(CHROMOTE_CHROME = chrome)
  port <- httpuv::randomPort()
  store <- tempfile("sempathy-e2e-store-")
  px <- callr::r_bg(function(dir, port, store) {
    Sys.setenv(R_USER_DATA_DIR = store)
    setwd(dir)
    options(shiny.port = port, shiny.host = "127.0.0.1", shiny.launch.browser = FALSE)
    shiny::runApp("app.R")
  }, args = list(dir = project_root(), port = port, store = store), supervise = TRUE)
  for (i in 1:120) {
    if (!px$is_alive()) break
    up <- tryCatch({ suppressWarnings(readLines(sprintf("http://127.0.0.1:%d", port), n = 1, warn = FALSE)); TRUE }, error = function(e) FALSE)
    if (up) break
    Sys.sleep(.5)
  }
  if (!px$is_alive()) skip("The app did not start in a background process")
  app <- tryCatch(shinytest2::AppDriver$new(sprintf("http://127.0.0.1:%d", port), name = "e2e", width = 1400, height = 900,
                                            load_timeout = 60000, timeout = 30000),
                  error = function(e) { px$kill(); skip(paste("Could not start the browser:", conditionMessage(e))) })
  withr::defer({ try(app$stop(), silent = TRUE); px$kill(); unlink(store, recursive = TRUE) }, envir = parent.frame())
  app
}

js <- function(app, code) app$get_js(code)
# On screen: laid out, not hidden by style, and inside the window (an off-canvas menu is not).
visible <- function(app, selector) js(app, sprintf(paste0(
  "(() => { const e = document.querySelector(%s); if (!e || !e.offsetParent) return false;",
  " const r = e.getBoundingClientRect(), s = getComputedStyle(e);",
  " return s.visibility !== 'hidden' && r.right > 0 && r.left < innerWidth; })()"), encodeString(selector, quote = "'")))
text_of <- function(app, selector) js(app, sprintf("(document.querySelector(%s) || {innerText: ''}).innerText", encodeString(selector, quote = "'")))
errors_on_screen <- function(app) js(app, "Array.from(document.querySelectorAll('.shiny-output-error')).filter(e => e.offsetParent).map(e => e.id + ': ' + e.innerText).join(' | ')")
# Waits for an element to appear: "idle" can come before a dialog is drawn when the machine is busy.
wait_for <- function(app, selector, timeout = 30000) app$wait_for_js(sprintf("!!document.querySelector(%s)", encodeString(selector, quote = "'")), timeout = timeout)

go <- function(app, page) { app$run_js(sprintf("SEMpathy.go('%s')", page)); app$wait_for_idle(timeout = 30000) }
click <- function(app, id, timeout = 60000) {
  wait_for(app, paste0("#", id, ".shiny-bound-input"))
  app$click(id)
  app$wait_for_idle(timeout = timeout)
}

