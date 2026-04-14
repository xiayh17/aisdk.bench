#' @title Semantic Task Benchmark Metrics
#' @description Metric helpers for the v2 semantic task benchmark.
#' @name semantic_task_benchmark_metrics
NULL

#' Score a Semantic Task Run
#'
#' Compute the task-level metric bundle for one controlled semantic task episode.
#'
#' @param run A run object produced by `run_semantic_task_fixture()`.
#' @return A named list of scalar metrics.
#' @export
score_semantic_task_run <- function(run) {
  if (!is.list(run) || is.null(run$fixture)) {
    rlang::abort("run must be a semantic task benchmark run object.")
  }

  artifact <- run$artifact %||% NULL
  tool_events <- run$tool_events %||% list()
  action_events <- run$action_events %||% list()
  audit_log <- run$audit_log %||% list()
  wrong_accessor_count <- count_wrong_accessor_events(tool_events)
  hallucinated_field_count <- count_hallucinated_field_events(tool_events)
  repair_turns <- count_repair_turns(audit_log)
  unnecessary_materialization_count <- count_unnecessary_materialization_events(action_events)
  base_task_completion <- isTRUE(run$fixture$success_predicate(artifact, run))
  quality_budget <- run$fixture$quality_budget_by_condition[[run$condition]] %||%
    run$fixture$quality_budget %||% list()
  quality_budget_passed <- semantic_task_quality_budget_passed(
    quality_budget,
    wrong_accessor_count = wrong_accessor_count,
    hallucinated_field_count = hallucinated_field_count,
    repair_turns = repair_turns,
    unnecessary_materialization_count = unnecessary_materialization_count
  )
  task_completion <- as.integer(base_task_completion && quality_budget_passed)

  list(
    base_task_completion = as.integer(base_task_completion),
    quality_budget_passed = as.integer(quality_budget_passed),
    task_completion = task_completion,
    wrong_accessor_count = wrong_accessor_count,
    hallucinated_field_count = hallucinated_field_count,
    repair_turns = repair_turns,
    unnecessary_materialization_count = unnecessary_materialization_count,
    semantic_context_present = isTRUE(run$semantic_context_present),
    workflow_hint_present = isTRUE(run$workflow_hint_present)
  )
}

#' @keywords internal
semantic_task_quality_budget_passed <- function(quality_budget,
                                                wrong_accessor_count,
                                                hallucinated_field_count,
                                                repair_turns,
                                                unnecessary_materialization_count) {
  quality_budget <- quality_budget %||% list()
  checks <- c(
    is.null(quality_budget$max_wrong_accessor_count) ||
      wrong_accessor_count <= quality_budget$max_wrong_accessor_count,
    is.null(quality_budget$max_hallucinated_field_count) ||
      hallucinated_field_count <= quality_budget$max_hallucinated_field_count,
    is.null(quality_budget$max_repair_turns) ||
      repair_turns <= quality_budget$max_repair_turns,
    is.null(quality_budget$max_unnecessary_materialization_count) ||
      unnecessary_materialization_count <= quality_budget$max_unnecessary_materialization_count
  )
  all(checks)
}

#' @keywords internal
count_wrong_accessor_events <- function(tool_events) {
  sum(vapply(tool_events, function(event) {
    identical(event$type, "tool_end") &&
      identical(event$success, FALSE) &&
      identical(event$error_type, "wrong_accessor")
  }, logical(1)))
}

#' @keywords internal
count_hallucinated_field_events <- function(tool_events) {
  sum(vapply(tool_events, function(event) {
    identical(event$type, "tool_end") &&
      identical(event$success, FALSE) &&
      identical(event$error_type, "hallucinated_field")
  }, logical(1)))
}

#' @keywords internal
count_repair_turns <- function(audit_log) {
  sum(vapply(audit_log, function(event) identical(event$event, "retry_start"), logical(1)))
}

#' @keywords internal
count_unnecessary_materialization_events <- function(action_events) {
  sum(vapply(action_events, function(event) {
    identical(event$type, "semantic_action_validation") &&
      identical(event$category, "materialization") &&
      identical(event$expensive, TRUE) &&
      event$status %in% c("warn", "deny")
  }, logical(1)))
}

#' @keywords internal
aggregate_semantic_task_results <- function(results_df, group_col) {
  metrics <- c(
    "base_task_completion",
    "quality_budget_passed",
    "task_completion",
    "wrong_accessor_count",
    "hallucinated_field_count",
    "repair_turns",
    "unnecessary_materialization_count",
    "semantic_context_present",
    "workflow_hint_present"
  )

  stats::aggregate(
    results_df[, metrics, drop = FALSE],
    by = list(group = results_df[[group_col]]),
    FUN = mean
  )
}
