# Package-wide imports.
#
# The hand-written NAMESPACE this replaced used exportPattern("^[[:alpha:]]+")
# (exporting every top-level symbol as public API) plus a blanket import()
# for all 17 dependencies. Neither is golem-idiomatic: only run_app() should
# be exported, and imports should be narrow. But this codebase's ~25 R files
# call bslib/dplyr/DT/ggplot2/etc. functions unqualified throughout (no file
# has ever had an @import/@importFrom tag — confirmed by grep), because it
# previously relied on the blanket import() to make that work. Declaring the
# same set here via @import, in one place, preserves that behavior exactly
# without auditing hundreds of call sites — the same tradeoff made for the
# sibling Cleome package's migration. golem itself is deliberately excluded:
# every golem:: call in this codebase (with_golem_options(), add_resource_path())
# is already qualified, so golem only needs to be an Imports: dependency, not
# a namespace import.
#
#' @import bslib
#' @import dplyr
#' @import DT
#' @import flextable
#' @import ggplot2
#' @import lavaan
#' @import modsem
#' @import nortest
#' @import officer
#' @import psych
#' @import readr
#' @import readxl
#' @import semPlot
#' @import semTools
#' @import shiny
#' @import zip
#' @noRd
NULL
