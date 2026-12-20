#' @include helpers_references.R
NULL

# The interface grammar. Pages are assembled from these pieces so that the same situation
# always looks and behaves the same:
#   step_intro()    what this page is for, in the reader's words
#   when_flag()     show a block only once its inputs exist (see app_flags())
#   empty_state()   what to do instead, when they do not
#   guide()         an explanation; hidden by the "Explanations" switch in the top bar
#   finding_list()  "what we found / what to do about it" under a result
#
# Button rule: ONE solid button (btn-primary) per view, for that view's main action.
#   btn-outline-primary    another action that computes or adds something
#   btn-outline-secondary  navigation, downloads, undo
#   btn-link               small helpers
#   btn-outline-danger     removes something
# tests/testthat/test-ui-contract.R enforces it.

step_intro <- function(step, title, text) {
  div(class = "sem-step-intro",
    if (!is.null(step)) span(class = "sem-eyebrow", step),
    h1(class = "sem-page-title", title),
    p(text))
}

# Both start hidden; www/js/sempathy.js reveals them when the server reports the flags.
when_flag <- function(flag, ...) div(class = "sem-when", `data-when` = flag, hidden = NA, ...)
unless_flag <- function(flag, ...) div(class = "sem-when", `data-unless` = flag, hidden = NA, ...)

empty_state <- function(title, text, ..., motif = TRUE) {
  div(class = "sem-empty",
    if (motif) HTML(paste0(
      '<svg class="sem-empty-motif" viewBox="0 0 132 52" aria-hidden="true"><g fill="none" stroke-width="1.5">',
      '<rect x="3" y="4" width="20" height="12" rx="1.5"/><rect x="3" y="20" width="20" height="12" rx="1.5"/>',
      '<rect x="3" y="36" width="20" height="12" rx="1.5"/><path d="M52 22 25 10M50 26H25M52 30 25 42"/>',
      '<ellipse class="latent" cx="68" cy="26" rx="17" ry="13"/><path stroke-dasharray="3 3" d="M86 26h20"/>',
      '<ellipse class="latent" stroke-dasharray="3 3" cx="118" cy="26" rx="12" ry="10"/></g></svg>')),
    h2(title), p(text), div(class = "sem-empty-actions", ...))
}

go_button <- function(page, label, class = "btn-outline-secondary") {
  tags$button(type = "button", class = paste("btn", class),
              onclick = sprintf("SEMpathy.go('%s')", page), label)
}

guide <- function(title, ..., refs = NULL, open = FALSE) {
  tags$details(class = "sem-guide", open = if (open) NA,
    tags$summary(title),
    div(class = "sem-guide-body", ...,
      if (length(refs)) p(class = "sem-guide-refs", "Sources: ", lapply(seq_along(refs), function(i)
        tagList(if (i > 1) "; ", ref_link(refs[i]))))))
}

# One finding. `action` says what to do next; leave it out when there is nothing to do.
# title and detail state the result as it would be reported; `plain` restates it for
# students and is hidden by the Plain-language switch. `tag` replaces the status word
# (e.g. "Sig." for a significant path).
finding <- function(status, title, detail = NULL, action = NULL, refs = NULL, tag = NULL, plain = NULL) {
  stopifnot(status %in% names(FINDING_WORDS))
  list(status = status, title = title, detail = detail, action = action, refs = refs, tag = tag, plain = plain)
}

# Status is written out as a word, so it never depends on colour alone.
FINDING_WORDS <- c(ok = "OK", info = "Note", attention = "Check")

finding_list <- function(findings, title = NULL) {
  findings <- Filter(Negate(is.null), findings)
  if (!length(findings)) return(NULL)
  div(class = "sem-findings",
    if (!is.null(title)) h3(class = "sem-findings-title", title),
    tags$ul(lapply(unname(findings), function(f) {
      tags$li(class = paste0("sem-finding is-", f$status),
        span(class = "sem-finding-tag", f$tag %||% FINDING_WORDS[[f$status]]),
        div(tags$strong(f$title),
          if (!is.null(f$detail)) p(f$detail),
          if (!is.null(f$plain)) p(class = "sem-plain", f$plain),
          if (!is.null(f$action)) p(class = "sem-finding-action", f$action),
          if (length(f$refs)) p(class = "sem-finding-refs", cite(f$refs))))
    })))
}

stale_banner <- function(what) {
  div(class = "sem-stale", role = "status",
    tags$strong("Out of date. "),
    sprintf("The model specification, estimator, missing-data method or indicator levels changed after %s was estimated. Re-estimate before using these results.", what))
}
