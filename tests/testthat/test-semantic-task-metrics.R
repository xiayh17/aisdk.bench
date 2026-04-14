if (!exists("create_semantic_adapter_registry", envir = asNamespace("aisdk"), inherits = FALSE)) {
  testthat::skip("installed aisdk lacks semantic registry split API; load current aisdk source or install newer core")
}

test_that("semantic action validation emits measurable events", {
  skip_if_not(requireNamespace("SummarizedExperiment", quietly = TRUE), "SummarizedExperiment not installed")
  skip_if_not(requireNamespace("S4Vectors", quietly = TRUE), "S4Vectors not installed")

  session <- ChatSession$new()
  clear_semantic_action_events(session = session)
  obj <- create_summarized_experiment_task_object()
  registry <- create_default_semantic_adapter_registry(include_workflow_hints = TRUE)

  event <- validate_semantic_action(
    obj,
    action = "materialize_all_assays",
    registry = registry,
    session = session,
    object_name = "se_obj",
    metadata = list(condition = "test")
  )

  expect_equal(event$status, "warn")
  expect_equal(event$category, "materialization")
  expect_true(event$expensive)

  events <- get_semantic_action_events(session = session)
  expect_length(events, 1)
  expect_equal(events[[1]]$action, "materialize_all_assays")
})

test_that("semantic task metrics count repair turns and accessor failures", {
  fixture <- structure(list(
    success_predicate = function(artifact, run) TRUE
  ), class = c("SemanticTaskFixture", "list"))

  run <- list(
    fixture = fixture,
    artifact = list(),
    tool_events = list(
      list(type = "tool_end", success = FALSE, error_type = "wrong_accessor"),
      list(type = "tool_end", success = FALSE, error_type = "hallucinated_field"),
      list(type = "tool_end", success = TRUE, error_type = NULL)
    ),
    action_events = list(
      list(
        type = "semantic_action_validation",
        category = "materialization",
        expensive = TRUE,
        status = "warn"
      )
    ),
    audit_log = list(
      list(event = "retry_start"),
      list(event = "retry_start"),
      list(event = "step_success")
    ),
    semantic_context_present = TRUE,
    workflow_hint_present = FALSE
  )

  metrics <- score_semantic_task_run(run)
  expect_equal(metrics$base_task_completion, 1)
  expect_equal(metrics$quality_budget_passed, 1)
  expect_equal(metrics$task_completion, 1)
  expect_equal(metrics$wrong_accessor_count, 1)
  expect_equal(metrics$hallucinated_field_count, 1)
  expect_equal(metrics$repair_turns, 2)
  expect_equal(metrics$unnecessary_materialization_count, 1)
  expect_true(metrics$semantic_context_present)
  expect_false(metrics$workflow_hint_present)
})

test_that("semantic task quality budget can downgrade completion", {
  fixture <- structure(list(
    quality_budget = list(max_wrong_accessor_count = 0L),
    success_predicate = function(artifact, run) TRUE
  ), class = c("SemanticTaskFixture", "list"))

  run <- list(
    fixture = fixture,
    artifact = list(),
    tool_events = list(
      list(type = "tool_end", success = FALSE, error_type = "wrong_accessor")
    ),
    action_events = list(),
    audit_log = list(),
    semantic_context_present = TRUE,
    workflow_hint_present = TRUE
  )

  metrics <- score_semantic_task_run(run)
  expect_equal(metrics$base_task_completion, 1)
  expect_equal(metrics$quality_budget_passed, 0)
  expect_equal(metrics$task_completion, 0)
})
