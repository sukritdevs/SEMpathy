# The interface rules from R/helpers_ui_system.R, checked on the whole rendered UI rather
# than left to review: one solid button per view, every control labelled and explained,
# no dead buttons, valid references, no developer wording on screen.

skip_if_not_installed("xml2")

page_html <- function() {
  html <- paste(as.character(app_ui(NULL)), collapse = "\n")
  xml2::read_html(html)
}
ui <- page_html()
find <- function(xpath, root = ui) xml2::xml_find_all(root, xpath)
code <- paste(unlist(lapply(list.files(file.path(project_root(), "R"), full.names = TRUE), readLines, warn = FALSE)), collapse = "\n")

test_that("every id in the interface is unique", {
  ids <- xml2::xml_attr(find("//*[@id]"), "id")
  expect_equal(ids[duplicated(ids)], character(0))
})

test_that("no view has more than one solid button", {
  panes <- find("//div[contains(concat(' ', @class, ' '), ' tab-pane ')][not(.//div[contains(concat(' ', @class, ' '), ' tab-pane ')])]")
  expect_gt(length(panes), 15)
  # An empty state and the content it stands in for are never shown together, so each is a view.
  solid <- ".//*[contains(concat(' ', @class, ' '), ' btn-primary ')]"
  counts <- vapply(panes, function(p) {
    shown_with_content <- length(find(paste0(solid, "[not(ancestor::*[@data-unless])]"), p))
    empty_states <- vapply(find(".//*[@data-unless]", p), function(u) length(find(solid, u)), 0L)
    max(c(shown_with_content, empty_states))
  }, 0L)
  names(counts) <- xml2::xml_attr(panes, "data-value")
  expect_true(all(counts <= 1), info = paste(names(counts)[counts > 1], collapse = ", "))
})

test_that("buttons built by the server follow the same vocabulary", {
  servers <- paste(unlist(lapply(list.files(file.path(project_root(), "R"), "^server_.*R$", full.names = TRUE), readLines)), collapse = "\n")
  expect_false(grepl("btn-(info|warning|success|danger|default)\\b", servers), info = "use btn-outline-* instead")
})

test_that("every input has a visible label or an accessible name", {
  inputs <- find("//input[@id][not(@type='hidden')] | //select[@id] | //textarea[@id]")
  named <- vapply(inputs, function(el) {
    id <- xml2::xml_attr(el, "id")
    nzchar(xml2::xml_attr(el, "aria-label") %||% "") ||
      length(find(sprintf("//label[@for='%s'][normalize-space(.) != '']", id))) > 0 ||
      length(find(sprintf("//*[@id='%s']/ancestor::label[normalize-space(.) != '']", id))) > 0
  }, NA)
  expect_equal(xml2::xml_attr(inputs, "id")[!named], character(0))
})

test_that("help text belongs to controls that exist, and choices are explained", {
  ids <- xml2::xml_attr(find("//*[@id]"), "id")
  # Controls the server draws later (session$ns("...")) are not in the static page.
  drawn_later <- names(TOOLTIPS)[vapply(sub("^[a-z]+-", "", names(TOOLTIPS)), function(id)
    grepl(sprintf('session\\$ns\\("%s"\\)', id), code), NA)]
  expect_equal(setdiff(names(TOOLTIPS), c(ids, drawn_later)), character(0))
  # Inputs whose meaning is not obvious from the label: every select and radio group.
  needs <- c(xml2::xml_attr(find("//select[@id]"), "id"),
             xml2::xml_attr(find("//div[contains(@class, 'shiny-input-radiogroup')][@id]"), "id"))
  needs <- needs[!grepl(TOOLTIP_EXEMPT_PATTERN, needs) & !needs %in% TOOLTIP_EXEMPT]
  expect_equal(setdiff(needs, names(TOOLTIPS)), character(0))
})

test_that("every button in the interface does something", {
  buttons <- xml2::xml_attr(find("//button[contains(@class, 'action-button')][@id]"), "id")
  local <- sub("^[a-z]+-(dim-)?", "", buttons)
  handled <- vapply(local, function(id) grepl(paste0("input\\$", id, "\\b"), code), NA)
  expect_equal(buttons[!handled], character(0))
  targets <- unique(regmatches(code, gregexpr("(?<=SEMpathy\\.go\\(')tab_[a-z]+", code, perl = TRUE))[[1]])
  targets <- c(targets, unlist(lapply(PAGE_GATES, `[[`, "page")))
  expect_true(all(targets %in% names(NAV_PAGES)))
})

test_that("every cited reference exists and has a well-formed DOI", {
  keys <- unique(unlist(regmatches(code, gregexpr('(?<=cite\\(|ref_link\\(|refs = )(c\\()?"[a-z_]+"', code, perl = TRUE))))
  keys <- unique(gsub('^c\\(|"', "", keys))
  keys <- c(keys, unlist(lapply(unlist(GLOSSARY, recursive = FALSE), `[[`, "refs")))
  expect_equal(setdiff(keys, names(REFS)), character(0))
  expect_true(all(grepl("^10\\.[0-9]{4,}/\\S+$", vapply(REFS, `[[`, "", "doi"))))
})

test_that("the glossary and page gates point at real pages", {
  pages <- unlist(lapply(unlist(GLOSSARY, recursive = FALSE), `[[`, "page"))
  expect_true(all(pages %in% names(NAV_PAGES)))
  expect_true(all(names(PAGE_GATES) %in% NAV_PAGE_ORDER))
  expect_setequal(NAV_PAGE_ORDER, names(NAV_PAGES))
})

test_that("the interface does not speak in developer terms", {
  text <- xml2::xml_text(ui)
  for (term in c("Tab [0-9]", "Phase [0-9]", "\\bLV\\b", "\\bMI\\b", "TODO", "NULL", "rv\\$")) {
    expect_false(grepl(term, text), info = term)
  }
})

test_that("images have alternative text and pages have one main heading", {
  expect_true(all(!is.na(xml2::xml_attr(find("//img"), "alt"))))
  for (page in setdiff(NAV_PAGE_ORDER, "tab_home")) {   # Home is drawn by the server
    pane <- find(sprintf("//div[contains(@class, 'tab-pane')][@data-value='%s']", page))[[1]]
    # Sub-tabs share their page's heading; a locked page shows the gate's heading instead.
    expect_equal(length(find(".//h1[not(ancestor::*[@data-unless])]", pane)), 1, info = page)
  }
})

test_that("the browser script parses and its keyboard shortcuts are documented", {
  js <- readLines(file.path(project_root(), "inst/app/www/js/sempathy.js"))
  skip_if(nchar(Sys.which("node")) == 0, "node is not installed")
  expect_equal(system2("node", c("--check", shQuote(file.path(project_root(), "inst/app/www/js/sempathy.js")))), 0)
  expect_true(any(grepl("Ctrl K", xml2::xml_text(ui))))
})
