#' @include helpers_guidance.R
NULL

# The method log: what was decided, in order, and why. Modules call log_decision() once
# per substantive choice. Entries are plain lists so they survive project files.

# `needs_reason`: the choice was driven by the data, so a reader will ask for its reason.
log_decision <- function(rv, step, decision, choice, reason = "", needs_reason = FALSE) {
  log <- rv$decision_log %||% list()
  same <- vapply(log, function(e) !e$superseded && identical(e$step, step) && identical(e$decision, decision), logical(1))
  # Pressing a button twice with the same settings is not a new decision.
  if (any(same) && identical(log[[max(which(same))]]$choice, choice)) return(invisible(FALSE))
  for (i in which(same)) log[[i]]$superseded <- TRUE
  id <- if (length(log)) max(vapply(log, `[[`, numeric(1), "id")) + 1 else 1
  rv$decision_log <- c(log, list(list(
    id = id, time = Sys.time(), step = step, decision = decision, choice = choice,
    reason = reason %||% "", needs_reason = needs_reason, superseded = FALSE)))
  invisible(TRUE)
}

set_decision_reason <- function(rv, id, reason) {
  log <- rv$decision_log %||% list()
  for (i in seq_along(log)) if (identical(as.numeric(log[[i]]$id), as.numeric(id))) log[[i]]$reason <- trimws(reason)
  rv$decision_log <- log
}

# A decision that was undone is no longer part of the method, but stays in the trail.
retract_decision <- function(rv, step, decision) {
  log <- rv$decision_log %||% list()
  for (i in seq_along(log))
    if (identical(log[[i]]$step, step) && identical(log[[i]]$decision, decision)) log[[i]]$superseded <- TRUE
  rv$decision_log <- log
}

active_decisions <- function(rv) Filter(function(e) !isTRUE(e$superseded), rv$decision_log %||% list())

unexplained_decisions <- function(rv) {
  Filter(function(e) isTRUE(e$needs_reason) && !nzchar(e$reason), active_decisions(rv))
}

decision_log_df <- function(rv) {
  log <- rv$decision_log %||% list()
  field <- function(name) vapply(log, function(e) as.character(e[[name]]), character(1))
  data.frame(
    Time = vapply(log, function(e) format(e$time, "%Y-%m-%d %H:%M"), character(1)),
    Step = field("step"), Decision = field("decision"), Choice = field("choice"), Reason = field("reason"),
    Status = vapply(log, function(e) if (isTRUE(e$superseded)) "Replaced" else "Current", character(1)),
    stringsAsFactors = FALSE)
}

# ── What a reader will expect to be reported ──────────────────────────────────

# state: "done", "todo" (you can act on it here) or "you" (only the author can supply it).
reporting_checklist <- function(rv) {
  item <- function(title, state, detail, page = NULL) list(title = title, state = state, detail = detail, page = page)
  flags <- app_flags(rv)
  open_reasons <- length(unexplained_decisions(rv))
  stale <- stale_analyses(rv)
  alternatives <- length(rv$model_registry) >= 2 || flags$has_dimensionality
  out <- list(
    item("Sample size and missing answers", if (flags$has_data) "done" else "todo",
         if (flags$has_data) sprintf("%s people, %.1f%% of answers missing.", format(nrow(rv$df), big.mark = ","), 100 * mean(is.na(rv$df)))
         else "Load your data.", "tab_data"),
    item("Where the sample came from", "you", "Who took part, how they were recruited, and who was excluded."),
    item("Estimator and missing-data method", if (flags$has_cfa) "done" else "todo",
         if (flags$has_cfa) sprintf("%s with %s.", rv$estimator, switch(rv$missing_choice, fiml = "FIML", paste(rv$missing_choice, "deletion")))
         else "Chosen when you fit the CFA.", "tab_cfa"),
    item("Reliability of each scale", if (flags$has_reliability) "done" else "todo",
         if (flags$has_reliability) "Calculated." else "Calculate alpha and omega.", "tab_scales"),
    item("Descriptives and correlations", if (flags$has_descriptives) "done" else "todo",
         if (flags$has_descriptives) "Calculated." else "Readers need these to check or reuse your results.", "tab_scales"),
    item("Measurement model before the structural model", if (flags$has_cfa && !stale[["cfa"]]) "done" else "todo",
         if (stale[["cfa"]]) "Out of date: refit it." else if (flags$has_cfa) "Joint CFA fitted." else "Fit the joint CFA.", "tab_cfa"),
    item("Other plausible models", if (alternatives) "done" else "todo",
         if (alternatives) "At least one alternative was compared." else "Good fit is more convincing when a sensible rival fits worse. Compare one.", "tab_sem"),
    item("Changes made after seeing the data", if (open_reasons) "todo" else "done",
         if (open_reasons) sprintf("%d change%s no reason yet. Add it below.", open_reasons, if (open_reasons == 1) " has" else "s have")
         else if (length(Filter(function(e) isTRUE(e$needs_reason), active_decisions(rv)))) "Each change has a reason recorded."
         else "None made.", "tab_trail")
  )
  if (flags$has_sem || flags$has_cfa) out <- c(out, list(
    item("Hypotheses, and whether they were preregistered", "you", "Say which paths were planned and which were explored.")))
  out
}
