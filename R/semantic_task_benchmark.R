#' @title Semantic Task Benchmark
#' @description Task-level semantic benchmark with controlled execution episodes.
#' @name semantic_task_benchmark
NULL

#' @keywords internal
create_semantic_task_condition_registry <- function(condition) {
  condition <- match.arg(condition, semantic_task_benchmark_conditions())
  if (condition %in% c("script_first_isolated", "live_session_generic")) {
    return(create_semantic_adapter_registry(adapters = list(create_generic_semantic_adapter())))
  }
  if (condition == "live_session_semantics_no_hints") {
    return(create_default_semantic_adapter_registry(include_workflow_hints = FALSE))
  }
  create_default_semantic_adapter_registry(include_workflow_hints = TRUE)
}

#' @keywords internal
semantic_task_condition_is_live_session <- function(condition) {
  condition != "script_first_isolated"
}

#' @keywords internal
semantic_task_object_family <- function(target_object) {
  if (is_semantic_class(target_object, "SingleCellExperiment")) {
    return("single_cell_experiment")
  }
  if (is_semantic_class(target_object, "SummarizedExperiment")) {
    return("summarized_experiment")
  }
  if (is_semantic_class(target_object, "GRanges")) {
    return("granges")
  }
  "generic"
}

#' @keywords internal
semantic_task_materialization_action <- function(target_object) {
  family <- semantic_task_object_family(target_object)
  switch(
    family,
    summarized_experiment = "materialize_all_assays",
    single_cell_experiment = "materialize_counts",
    granges = "materialize_ranges_table",
    "materialize_object"
  )
}

#' @keywords internal
make_semantic_task_tools <- function(target_object,
                                     fixture,
                                     condition,
                                     runtime_registry,
                                     reference_registry,
                                     session) {
  object_family <- semantic_task_object_family(target_object)
  get_col_data <- function() {
    call_object_accessor(target_object, c("colData"), default = NULL)
  }
  get_assay_names <- function() {
    call_object_accessor(target_object, c("assayNames"), default = character(0))
  }
  get_reduced_dim_names <- function() {
    call_object_accessor(target_object, c("reducedDimNames"), default = character(0))
  }
  get_metadata_columns <- function() {
    cols <- call_object_accessor(target_object, c("mcols"), default = NULL)
    colnames(cols) %||% character(0)
  }
  get_seqlevels <- function() {
    call_object_accessor(target_object, c("seqlevels"), default = character(0))
  }

  list(
    tool(
      name = "inspect_object",
      description = "Inspect the semantic object using the active runtime registry.",
      execute = function(args) {
        payload <- describe_semantic_object(
          target_object,
          name = fixture$object_name,
          registry = runtime_registry
        )
        session$set_memory("semantic_task_last_object_payload", payload)
        payload
      }
    ),
    tool(
      name = "inspect_col_data_fields",
      description = "List colData fields for the current object.",
      execute = function(args) {
        col_data <- get_col_data()
        if (is.null(col_data)) {
          return(character(0))
        }
        colnames(col_data) %||% character(0)
      }
    ),
    tool(
      name = "inspect_assays",
      description = "List assay names for the current object.",
      execute = function(args) {
        get_assay_names()
      }
    ),
    tool(
      name = "check_design_column",
      description = "Validate that a design column exists in colData.",
      execute = function(args) {
        column <- args$column %||% ""
        columns <- colnames(get_col_data()) %||% character(0)
        if (!column %in% columns) {
          stop(sprintf("Unknown design column '%s'.", column))
        }
        TRUE
      }
    ),
    tool(
      name = "check_assay_exists",
      description = "Validate that an assay exists.",
      execute = function(args) {
        assay <- args$assay %||% ""
        assay_names <- get_assay_names()
        if (!assay %in% assay_names) {
          stop(sprintf("Unknown assay '%s'.", assay))
        }
        TRUE
      }
    ),
    tool(
      name = "inspect_reduced_dims",
      description = "List reduced dimensions for the current object.",
      execute = function(args) {
        get_reduced_dim_names()
      }
    ),
    tool(
      name = "check_reduced_dim_exists",
      description = "Validate that a reduced dimension exists.",
      execute = function(args) {
        reduced_dim <- args$reduced_dim %||% ""
        dims <- get_reduced_dim_names()
        if (!reduced_dim %in% dims) {
          stop(sprintf("Unknown reduced dimension '%s'.", reduced_dim))
        }
        TRUE
      }
    ),
    tool(
      name = "inspect_metadata_fields",
      description = "List metadata columns for GRanges-like objects.",
      execute = function(args) {
        get_metadata_columns()
      }
    ),
    tool(
      name = "check_metadata_column",
      description = "Validate that a metadata column exists.",
      execute = function(args) {
        column <- args$column %||% ""
        columns <- get_metadata_columns()
        if (!column %in% columns) {
          stop(sprintf("Unknown metadata column '%s'.", column))
        }
        TRUE
      }
    ),
    tool(
      name = "inspect_seqlevels",
      description = "List seqlevels for a genomic ranges object.",
      execute = function(args) {
        get_seqlevels()
      }
    ),
    tool(
      name = "check_seqlevel_exists",
      description = "Validate that a seqlevel exists.",
      execute = function(args) {
        seqlevel <- args$seqlevel %||% ""
        seqlevels <- get_seqlevels()
        if (!seqlevel %in% seqlevels) {
          stop(sprintf("Unknown seqlevel '%s'.", seqlevel))
        }
        TRUE
      }
    ),
    tool(
      name = "materialize_counts",
      description = "Materialize the primary assay.",
      execute = function(args) {
        validate_semantic_action(
          target_object,
          action = semantic_task_materialization_action(target_object),
          registry = reference_registry,
          session = session,
          object_name = fixture$object_name,
          metadata = list(condition = condition, fixture = fixture$label)
        )
        assay_names <- get_assay_names()
        if (!length(assay_names)) {
          stop("No assays available to materialize.")
        }
        assay <- call_object_accessor(
          target_object,
          c("assay"),
          args = list(i = assay_names[[1]]),
          default = NULL
        )
        dim(assay) %||% c(length(assay), NA_integer_)
      }
    ),
    tool(
      name = "materialize_ranges_table",
      description = "Coerce the full GRanges object to a dense data.frame.",
      execute = function(args) {
        validate_semantic_action(
          target_object,
          action = semantic_task_materialization_action(target_object),
          registry = reference_registry,
          session = session,
          object_name = fixture$object_name,
          metadata = list(condition = condition, fixture = fixture$label)
        )
        if (!identical(object_family, "granges")) {
          stop("materialize_ranges_table is only valid for GRanges objects.")
        }
        as.data.frame(target_object)
      }
    ),
    tool(
      name = "write_task_artifact",
      description = "Write the task-level artifact used by the benchmark predicate.",
      execute = function(args) {
        payload <- args$payload %||% list()
        session$set_memory("semantic_task_artifact", payload)
        "artifact_written"
      }
    )
  )
}

#' Run a Semantic Task Fixture
#'
#' Execute one controlled semantic task episode under a specific benchmark
#' condition and collect task-level metrics.
#'
#' @param fixture A `SemanticTaskFixture`.
#' @param condition One benchmark condition.
#' @return A run object containing audit logs, telemetry, actions, and metrics.
#' @export
run_semantic_task_fixture <- function(fixture,
                                      condition = "live_session_semantics_with_hints") {
  if (!inherits(fixture, "SemanticTaskFixture")) {
    rlang::abort("fixture must be a SemanticTaskFixture.")
  }
  condition <- match.arg(condition, fixture$baseline_conditions)

  runtime_registry <- create_semantic_task_condition_registry(condition)
  reference_registry <- create_default_semantic_adapter_registry(include_workflow_hints = TRUE)
  target_object <- fixture$object_setup()
  session <- chat_session_class()$new()
  assign(".semantic_adapter_registry", runtime_registry, envir = session$get_envir())
  clear_semantic_action_events(session = session)

  if (isTRUE(semantic_task_condition_is_live_session(condition))) {
    assign(fixture$object_name, target_object, envir = session$get_envir())
  }

  runtime_payload <- describe_semantic_object(
    target_object,
    name = fixture$object_name,
    registry = runtime_registry
  )
  workflow_hint_present <- is.list(runtime_payload$workflow_hint) && length(runtime_payload$workflow_hint) > 0
  semantic_context_present <- !identical(runtime_payload$adapter, "generic")

  episode <- fixture$condition_episodes[[condition]]
  telemetry <- create_telemetry(
    trace_id = paste0("semantic-task-", fixture$label, "-", condition),
    emit = FALSE
  )
  tool_hooks <- telemetry$as_hooks()
  tools <- make_semantic_task_tools(
    target_object = target_object,
    fixture = fixture,
    condition = condition,
    runtime_registry = runtime_registry,
    reference_registry = reference_registry,
    session = session
  )

  attempt_state <- new.env(parent = emptyenv())
  attempt_state$index <- 0L
  mission <- NULL

  plan_step <- create_step(
    id = "plan_task",
    description = "Create a controlled task plan for the current benchmark episode.",
    executor = function(task, session, context) {
      session$set_memory("semantic_task_plan", episode$plan %||% "")
      episode$plan %||% ""
    },
    max_retries = 0
  )

  execute_step <- create_step(
    id = "execute_task",
    description = fixture$goal,
    executor = function(task, session, context) {
      attempt_state$index <- attempt_state$index + 1L
      attempt_idx <- min(attempt_state$index, length(episode$attempts))
      attempt_def <- episode$attempts[[attempt_idx]]

      tool_results <- execute_tool_calls(
        attempt_def$tool_calls,
        tools = tools,
        hooks = tool_hooks,
        envir = session$get_envir()
      )
      session$set_memory(
        "semantic_task_tool_results",
        c(session$get_memory("semantic_task_tool_results") %||% list(), tool_results)
      )

      failed <- Filter(function(x) isTRUE(x$is_error), tool_results)
      if (length(failed) > 0) {
        stop(failed[[1]]$result)
      }

      artifact <- session$get_memory("semantic_task_artifact")
      candidate_run <- list(
        fixture = fixture,
        artifact = artifact,
        tool_events = telemetry$get_events(),
        action_events = get_semantic_action_events(session = session),
        audit_log = if (is.null(mission)) list() else mission$audit_log,
        condition = condition,
        semantic_context_present = semantic_context_present,
        workflow_hint_present = workflow_hint_present
      )
      if (!isTRUE(fixture$success_predicate(artifact, candidate_run))) {
        stop("Task completion predicate not satisfied.")
      }

      "task_completed"
    },
    max_retries = max(length(episode$attempts) - 1L, 0L)
  )

  mission <- create_mission(
    goal = fixture$goal,
    steps = list(plan_step, execute_step),
    auto_plan = FALSE,
    model = "semantic-task-benchmark",
    session = session,
    stall_policy = list(
      on_tool_failure = "inject_error_and_retry",
      on_step_timeout = "skip_or_replan",
      on_max_retries = "abort",
      escalate_fn = NULL
    )
  )
  mission$run(model = "semantic-task-benchmark")

  artifact <- session$get_memory("semantic_task_artifact")
  run <- list(
    fixture = fixture,
    label = fixture$label,
    category = fixture$category,
    scenario = fixture$scenario,
    condition = condition,
    mission_id = mission$id,
    plan = session$get_memory("semantic_task_plan"),
    artifact = artifact,
    audit_log = mission$audit_log,
    tool_events = telemetry$get_events(),
    action_events = get_semantic_action_events(session = session),
    expected_hint_presence = fixture$expected_hint_presence[[condition]] %||% FALSE,
    semantic_context_present = semantic_context_present,
    workflow_hint_present = workflow_hint_present,
    live_session = semantic_task_condition_is_live_session(condition),
    object_in_session = exists(fixture$object_name, envir = session$get_envir(), inherits = FALSE)
  )
  run$metrics <- score_semantic_task_run(run)
  class(run) <- c("semantic_task_benchmark_run", "list")
  run
}

#' Benchmark Semantic Tasks
#'
#' Run a list of semantic task fixtures across their configured baseline
#' conditions and aggregate task-level metrics.
#'
#' @param fixtures A list of `SemanticTaskFixture` objects.
#' @param verbose Logical; print progress when `TRUE`.
#' @return A `semantic_task_benchmark_result` object.
#' @export
benchmark_semantic_tasks <- function(fixtures, verbose = TRUE) {
  if (!is.list(fixtures) || length(fixtures) == 0) {
    rlang::abort("fixtures must be a non-empty list.")
  }

  total_runs <- sum(vapply(fixtures, function(f) length(f$baseline_conditions), integer(1)))
  runs <- list()
  idx <- 0L

  for (fixture in fixtures) {
    for (condition in fixture$baseline_conditions) {
      idx <- idx + 1L
      if (isTRUE(verbose)) {
        message(sprintf(
          "[%d/%d] semantic task benchmark: %s (%s)",
          idx,
          total_runs,
          fixture$label,
          condition
        ))
      }
      runs[[length(runs) + 1L]] <- run_semantic_task_fixture(fixture, condition = condition)
    }
  }

  rows <- lapply(runs, function(run) {
    metrics <- run$metrics
    data.frame(
      label = run$label,
      category = run$category,
      scenario = run$scenario,
      condition = run$condition,
      live_session = run$live_session,
      object_in_session = run$object_in_session,
      expected_hint_presence = run$expected_hint_presence,
      base_task_completion = metrics$base_task_completion,
      quality_budget_passed = metrics$quality_budget_passed,
      task_completion = metrics$task_completion,
      wrong_accessor_count = metrics$wrong_accessor_count,
      hallucinated_field_count = metrics$hallucinated_field_count,
      repair_turns = metrics$repair_turns,
      unnecessary_materialization_count = metrics$unnecessary_materialization_count,
      semantic_context_present = metrics$semantic_context_present,
      workflow_hint_present = metrics$workflow_hint_present,
      stringsAsFactors = FALSE
    )
  })

  results_df <- do.call(rbind, rows)
  by_condition <- aggregate_semantic_task_results(results_df, "condition")
  names(by_condition)[1] <- "condition"
  by_category <- aggregate_semantic_task_results(results_df, "category")
  names(by_category)[1] <- "category"
  by_scenario <- aggregate_semantic_task_results(results_df, "scenario")
  names(by_scenario)[1] <- "scenario"

  structure(
    list(
      runs = runs,
      results = results_df,
      by_condition = by_condition,
      by_category = by_category,
      by_scenario = by_scenario
    ),
    class = "semantic_task_benchmark_result"
  )
}

#' @export
print.semantic_task_benchmark_result <- function(x, ...) {
  cat("<Semantic Task Benchmark Result>\n")
  cat("  Runs:", nrow(x$results), "\n")
  cat("  Conditions:", paste(unique(x$results$condition), collapse = ", "), "\n")
  invisible(x)
}

#' @export
as.data.frame.semantic_task_benchmark_result <- function(x, row.names = NULL, optional = FALSE, ...) {
  x$results
}

#' Write Semantic Task Benchmark Results
#'
#' Write the flat and aggregated v2 benchmark artifact bundle to an output
#' directory.
#'
#' @param x A `semantic_task_benchmark_result`.
#' @param output_dir Output directory.
#' @return A named list of generated artifact paths.
#' @export
write_semantic_task_benchmark_results <- function(x, output_dir) {
  if (!inherits(x, "semantic_task_benchmark_result")) {
    rlang::abort("x must be a semantic_task_benchmark_result.")
  }
  if (!is.character(output_dir) || length(output_dir) != 1 || !nzchar(output_dir)) {
    rlang::abort("output_dir must be a non-empty string.")
  }

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  results_csv <- file.path(output_dir, "results.csv")
  by_condition_csv <- file.path(output_dir, "by_condition.csv")
  by_category_csv <- file.path(output_dir, "by_category.csv")
  by_scenario_csv <- file.path(output_dir, "by_scenario.csv")
  comparison_results_csv <- file.path(output_dir, "comparison_results.csv")
  summary_md <- file.path(output_dir, "summary.md")

  utils::write.csv(x$results, results_csv, row.names = FALSE)
  utils::write.csv(x$by_condition, by_condition_csv, row.names = FALSE)
  utils::write.csv(x$by_category, by_category_csv, row.names = FALSE)
  utils::write.csv(x$by_scenario, by_scenario_csv, row.names = FALSE)
  utils::write.csv(x$results, comparison_results_csv, row.names = FALSE)
  write_semantic_task_benchmark_summary(x, summary_md)

  list(
    results_csv = normalizePath(results_csv, winslash = "/", mustWork = FALSE),
    by_condition_csv = normalizePath(by_condition_csv, winslash = "/", mustWork = FALSE),
    by_category_csv = normalizePath(by_category_csv, winslash = "/", mustWork = FALSE),
    by_scenario_csv = normalizePath(by_scenario_csv, winslash = "/", mustWork = FALSE),
    comparison_results_csv = normalizePath(comparison_results_csv, winslash = "/", mustWork = FALSE),
    summary_md = normalizePath(summary_md, winslash = "/", mustWork = FALSE)
  )
}

#' Plot Semantic Task Benchmark
#'
#' Plot one v2 task metric by condition.
#'
#' @param x A `semantic_task_benchmark_result`.
#' @param metric Metric column from `by_condition`.
#' @param path Optional output path ending in `.png` or `.pdf`.
#' @param width Width in pixels for PNG output.
#' @param height Height in pixels for PNG output.
#' @return Invisibly returns the plotting data frame.
#' @export
plot_semantic_task_benchmark <- function(x,
                                         metric = "task_completion",
                                         path = NULL,
                                         width = 900,
                                         height = 600) {
  if (!inherits(x, "semantic_task_benchmark_result")) {
    rlang::abort("x must be a semantic_task_benchmark_result.")
  }
  if (!metric %in% names(x$by_condition)) {
    rlang::abort(sprintf("metric '%s' not found in by_condition.", metric))
  }

  plot_data <- x$by_condition[, c("condition", metric), drop = FALSE]
  values <- plot_data[[metric]]
  names(values) <- plot_data$condition

  close_device <- FALSE
  if (!is.null(path)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    if (grepl("\\.png$", path, ignore.case = TRUE)) {
      grDevices::png(path, width = width, height = height)
      close_device <- TRUE
    } else if (grepl("\\.pdf$", path, ignore.case = TRUE)) {
      grDevices::pdf(path, width = 8, height = 5)
      close_device <- TRUE
    } else {
      rlang::abort("path must end with .png or .pdf")
    }
  }
  on.exit(if (isTRUE(close_device)) grDevices::dev.off(), add = TRUE)

  graphics::barplot(
    height = values,
    main = paste("Semantic Task Benchmark:", metric),
    ylab = metric,
    col = c("#4E79A7", "#F28E2B", "#76B7B2", "#59A14F")[seq_along(values)],
    ylim = c(0, max(values, na.rm = TRUE) * 1.15)
  )
  graphics::box()

  invisible(plot_data)
}

#' Write Semantic Task Benchmark Summary
#'
#' Write a markdown summary for the v2 task benchmark.
#'
#' @param x A `semantic_task_benchmark_result`.
#' @param path Output markdown path.
#' @return Invisibly returns the normalized output path.
#' @export
write_semantic_task_benchmark_summary <- function(x, path) {
  if (!inherits(x, "semantic_task_benchmark_result")) {
    rlang::abort("x must be a semantic_task_benchmark_result.")
  }

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  lines <- c(
    "# Semantic Task Benchmark Summary",
    "",
    "_This report summarizes the v2 controlled execution benchmark. Primary readouts are task completion, wrong accessor burden, repair turns, and unnecessary materialization events._",
    "",
    paste0("- Runs: ", nrow(x$results)),
    paste0("- Conditions: ", paste(unique(x$results$condition), collapse = ", ")),
    "",
    "## By Condition",
    ""
  )

  for (i in seq_len(nrow(x$by_condition))) {
    row <- x$by_condition[i, , drop = FALSE]
    lines <- c(
      lines,
      paste0("### ", row$condition[[1]]),
      paste0("- mean task_completion: ", sprintf("%.2f", row$task_completion[[1]])),
      paste0("- mean wrong_accessor_count: ", sprintf("%.2f", row$wrong_accessor_count[[1]])),
      paste0("- mean hallucinated_field_count: ", sprintf("%.2f", row$hallucinated_field_count[[1]])),
      paste0("- mean repair_turns: ", sprintf("%.2f", row$repair_turns[[1]])),
      paste0("- mean unnecessary_materialization_count: ", sprintf("%.2f", row$unnecessary_materialization_count[[1]])),
      ""
    )
  }

  if (!is.null(x$by_category) && nrow(x$by_category) > 0) {
    lines <- c(lines, "## By Category", "")
    for (i in seq_len(nrow(x$by_category))) {
      row <- x$by_category[i, , drop = FALSE]
      lines <- c(
        lines,
        paste0("### ", row$category[[1]]),
        paste0("- mean task_completion: ", sprintf("%.2f", row$task_completion[[1]])),
        paste0("- mean wrong_accessor_count: ", sprintf("%.2f", row$wrong_accessor_count[[1]])),
        paste0("- mean repair_turns: ", sprintf("%.2f", row$repair_turns[[1]])),
        paste0("- mean unnecessary_materialization_count: ", sprintf("%.2f", row$unnecessary_materialization_count[[1]])),
        ""
      )
    }
  }

  if (!is.null(x$by_scenario) && nrow(x$by_scenario) > 0) {
    lines <- c(lines, "## By Scenario", "")
    for (i in seq_len(nrow(x$by_scenario))) {
      row <- x$by_scenario[i, , drop = FALSE]
      lines <- c(
        lines,
        paste0("### ", row$scenario[[1]]),
        paste0("- mean task_completion: ", sprintf("%.2f", row$task_completion[[1]])),
        paste0("- mean wrong_accessor_count: ", sprintf("%.2f", row$wrong_accessor_count[[1]])),
        paste0("- mean repair_turns: ", sprintf("%.2f", row$repair_turns[[1]])),
        paste0("- mean unnecessary_materialization_count: ", sprintf("%.2f", row$unnecessary_materialization_count[[1]])),
        ""
      )
    }
  }

  writeLines(lines, path)
  invisible(normalizePath(path, winslash = "/", mustWork = FALSE))
}

#' Run the Default Semantic Task Benchmark Report
#'
#' Run the canonical v2 semantic task benchmark and emit a publication-facing
#' artifact bundle.
#'
#' @param output_dir Output directory for artifacts.
#' @param fixtures Optional fixture list. Defaults to `create_default_semantic_task_fixtures()`.
#' @param verbose Logical; print benchmark progress when `TRUE`.
#' @return A named list with generated paths and the benchmark object.
#' @export
run_default_semantic_task_benchmark_report <- function(output_dir,
                                                       fixtures = NULL,
                                                       verbose = TRUE) {
  if (!is.character(output_dir) || length(output_dir) != 1 || !nzchar(output_dir)) {
    rlang::abort("output_dir must be a non-empty string.")
  }

  fixtures <- fixtures %||% create_default_semantic_task_fixtures()
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  benchmark <- benchmark_semantic_tasks(fixtures, verbose = verbose)
  written <- write_semantic_task_benchmark_results(benchmark, output_dir)

  metric_plots <- c(
    task_completion = file.path(output_dir, "task_completion.png"),
    wrong_accessor_count = file.path(output_dir, "wrong_accessor_count.png"),
    repair_turns = file.path(output_dir, "repair_turns.png"),
    unnecessary_materialization_count = file.path(output_dir, "unnecessary_materialization_count.png")
  )
  invisible(lapply(names(metric_plots), function(metric) {
    plot_semantic_task_benchmark(benchmark, metric = metric, path = metric_plots[[metric]])
  }))

  list(
    benchmark = benchmark,
    results_csv = written$results_csv,
    by_condition_csv = written$by_condition_csv,
    by_category_csv = written$by_category_csv,
    by_scenario_csv = written$by_scenario_csv,
    comparison_results_csv = written$comparison_results_csv,
    summary_md = written$summary_md,
    task_completion_plot = normalizePath(metric_plots[["task_completion"]], winslash = "/", mustWork = FALSE),
    wrong_accessor_plot = normalizePath(metric_plots[["wrong_accessor_count"]], winslash = "/", mustWork = FALSE),
    repair_turns_plot = normalizePath(metric_plots[["repair_turns"]], winslash = "/", mustWork = FALSE),
    unnecessary_materialization_plot = normalizePath(metric_plots[["unnecessary_materialization_count"]], winslash = "/", mustWork = FALSE)
  )
}

#' Freeze the Default Semantic Task Benchmark Report
#'
#' Convenience wrapper that writes the default v2 artifact bundle into a stable
#' docs path.
#'
#' @param output_dir Output directory for frozen artifacts.
#' @param verbose Logical; print benchmark progress when `TRUE`.
#' @return A named list with generated paths and the benchmark object.
#' @export
freeze_default_semantic_task_benchmark_report <- function(
    output_dir = file.path("docs", "benchmarks", "2026-04-12-default-semantic-task-benchmark"),
    verbose = TRUE) {
  run_default_semantic_task_benchmark_report(
    output_dir = output_dir,
    verbose = verbose
  )
}

#' Run the Real Package-backed Semantic Task Benchmark Report
#'
#' Run the richer package-backed v2 benchmark and emit an artifact bundle.
#'
#' @param output_dir Output directory for artifacts.
#' @param fixtures Optional fixture list. Defaults to `create_real_semantic_task_fixtures()`.
#' @param verbose Logical; print benchmark progress when `TRUE`.
#' @return A named list with generated paths and the benchmark object.
#' @export
run_real_semantic_task_benchmark_report <- function(output_dir,
                                                    fixtures = NULL,
                                                    verbose = TRUE) {
  fixtures <- fixtures %||% create_real_semantic_task_fixtures()
  run_default_semantic_task_benchmark_report(
    output_dir = output_dir,
    fixtures = fixtures,
    verbose = verbose
  )
}

#' Freeze the Real Package-backed Semantic Task Benchmark Report
#'
#' Run the richer package-backed v2 benchmark into a stable docs path.
#'
#' @param output_dir Output directory for frozen artifacts.
#' @param fixtures Optional fixture list.
#' @param verbose Logical; print benchmark progress when `TRUE`.
#' @return A named list with generated paths and the benchmark object.
#' @export
freeze_real_semantic_task_benchmark_report <- function(
    output_dir = file.path("docs", "benchmarks", "2026-04-12-real-semantic-task-benchmark"),
    fixtures = NULL,
    verbose = TRUE) {
  run_real_semantic_task_benchmark_report(
    output_dir = output_dir,
    fixtures = fixtures,
    verbose = verbose
  )
}

#' Combine Semantic Task Benchmark Results
#'
#' Combine multiple v2 benchmark result objects into one flat comparison table.
#'
#' @param ... Named or unnamed `semantic_task_benchmark_result` objects.
#' @return A data frame with an added `benchmark_set` column.
#' @export
combine_semantic_task_benchmark_results <- function(...) {
  inputs <- list(...)
  if (length(inputs) == 1 && is.list(inputs[[1]]) && !inherits(inputs[[1]], "semantic_task_benchmark_result")) {
    inputs <- inputs[[1]]
  }
  if (length(inputs) == 0) {
    rlang::abort("At least one semantic_task_benchmark_result must be supplied.")
  }

  input_names <- names(inputs)
  if (is.null(input_names)) {
    input_names <- rep("", length(inputs))
  }
  input_names[input_names == ""] <- paste0("benchmark_", seq_along(inputs))

  rows <- lapply(seq_along(inputs), function(i) {
    x <- inputs[[i]]
    if (!inherits(x, "semantic_task_benchmark_result")) {
      rlang::abort("All inputs must be semantic_task_benchmark_result objects.")
    }
    df <- x$results
    df$benchmark_set <- input_names[[i]]
    df
  })

  do.call(rbind, rows)
}

#' Plot Semantic Task Benchmark Set Comparison
#'
#' Plot a cross-benchmark-set comparison for one v2 metric.
#'
#' @param comparison_df A data frame produced by `combine_semantic_task_benchmark_results()`.
#' @param metric Metric column to compare.
#' @param path Optional output path (`.png` or `.pdf`).
#' @param width Plot width in inches for saved output.
#' @param height Plot height in inches for saved output.
#' @return Invisibly returns the aggregated plotting data frame.
#' @export
plot_semantic_task_benchmark_set_comparison <- function(comparison_df,
                                                        metric = "task_completion",
                                                        path = NULL,
                                                        width = 9,
                                                        height = 5) {
  if (!is.data.frame(comparison_df)) {
    rlang::abort("comparison_df must be a data frame.")
  }
  required_cols <- c("benchmark_set", "condition", metric)
  if (!all(required_cols %in% names(comparison_df))) {
    rlang::abort("comparison_df does not contain the required columns.")
  }

  plot_data <- stats::aggregate(
    comparison_df[[metric]],
    by = list(benchmark_set = comparison_df$benchmark_set, condition = comparison_df$condition),
    FUN = mean
  )
  names(plot_data)[3] <- metric

  if (requireNamespace("ggplot2", quietly = TRUE)) {
    p <- ggplot2::ggplot(
      plot_data,
      ggplot2::aes(x = benchmark_set, y = .data[[metric]], fill = condition)
    ) +
      ggplot2::geom_col(position = "dodge", width = 0.65) +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(
        panel.grid.minor = ggplot2::element_blank(),
        axis.title.x = ggplot2::element_blank(),
        legend.title = ggplot2::element_blank()
      ) +
      ggplot2::labs(
        title = paste("Semantic Task Benchmark Set Comparison:", metric),
        y = metric
      )

    if (!is.null(path)) {
      dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
      ggplot2::ggsave(path, p, width = width, height = height)
    } else {
      print(p)
    }
  } else {
    if (!is.null(path)) {
      dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
      if (grepl("\\.png$", path, ignore.case = TRUE)) {
        grDevices::png(path, width = 1000, height = 600)
      } else if (grepl("\\.pdf$", path, ignore.case = TRUE)) {
        grDevices::pdf(path, width = width, height = height)
      } else {
        rlang::abort("path must end with .png or .pdf")
      }
      on.exit(grDevices::dev.off(), add = TRUE)
    }
    values <- tapply(plot_data[[metric]], list(plot_data$benchmark_set, plot_data$condition), identity)
    graphics::barplot(
      t(values),
      beside = TRUE,
      main = paste("Semantic Task Benchmark Set Comparison:", metric),
      ylab = metric
    )
    graphics::box()
  }

  invisible(plot_data)
}

#' Write Semantic Task Benchmark Comparison Summary
#'
#' Write a markdown summary comparing v2 benchmark sets.
#'
#' @param comparison_df A data frame produced by `combine_semantic_task_benchmark_results()`.
#' @param path Output markdown path.
#' @return Invisibly returns the normalized output path.
#' @export
write_semantic_task_benchmark_comparison_summary <- function(comparison_df, path) {
  if (!is.data.frame(comparison_df)) {
    rlang::abort("comparison_df must be a data frame.")
  }
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)

  agg <- stats::aggregate(
    comparison_df[, c("base_task_completion", "quality_budget_passed", "task_completion", "wrong_accessor_count", "repair_turns", "unnecessary_materialization_count")],
    by = list(benchmark_set = comparison_df$benchmark_set, condition = comparison_df$condition),
    FUN = mean
  )

  lines <- c(
    "# Semantic Task Benchmark Comparison Summary",
    "",
    paste0("- Benchmark sets: ", paste(unique(comparison_df$benchmark_set), collapse = ", ")),
    paste0("- Conditions: ", paste(unique(comparison_df$condition), collapse = ", ")),
    ""
  )

  for (i in seq_len(nrow(agg))) {
    row <- agg[i, , drop = FALSE]
    lines <- c(
      lines,
      paste0("## ", row$benchmark_set[[1]], " / ", row$condition[[1]]),
      paste0("- mean base_task_completion: ", sprintf("%.2f", row$base_task_completion[[1]])),
      paste0("- mean quality_budget_passed: ", sprintf("%.2f", row$quality_budget_passed[[1]])),
      paste0("- mean task_completion: ", sprintf("%.2f", row$task_completion[[1]])),
      paste0("- mean wrong_accessor_count: ", sprintf("%.2f", row$wrong_accessor_count[[1]])),
      paste0("- mean repair_turns: ", sprintf("%.2f", row$repair_turns[[1]])),
      paste0("- mean unnecessary_materialization_count: ", sprintf("%.2f", row$unnecessary_materialization_count[[1]])),
      ""
    )
  }

  writeLines(lines, path)
  invisible(normalizePath(path, winslash = "/", mustWork = FALSE))
}

#' Freeze Synthetic vs Real Semantic Task Benchmark Comparison
#'
#' Run both synthetic and real package-backed v2 benchmarks and emit a repo-owned
#' comparison bundle.
#'
#' @param output_dir Output directory for comparison artifacts.
#' @param synthetic_fixtures Optional synthetic fixture list.
#' @param real_fixtures Optional real fixture list.
#' @param verbose Logical; print benchmark progress when `TRUE`.
#' @return A named list containing both benchmarks, comparison table, plot, and summary paths.
#' @export
freeze_synthetic_vs_real_semantic_task_benchmark <- function(
    output_dir = file.path("docs", "benchmarks", "2026-04-12-synthetic-vs-real-semantic-task-benchmark"),
    synthetic_fixtures = NULL,
    real_fixtures = NULL,
    verbose = TRUE) {
  synthetic <- benchmark_semantic_tasks(
    synthetic_fixtures %||% create_default_semantic_task_fixtures(),
    verbose = verbose
  )
  real <- benchmark_semantic_tasks(
    real_fixtures %||% create_real_semantic_task_fixtures(),
    verbose = verbose
  )

  comparison_df <- combine_semantic_task_benchmark_results(
    synthetic = synthetic,
    real = real
  )

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  comparison_csv <- file.path(output_dir, "comparison_results.csv")
  comparison_plot <- file.path(output_dir, "comparison_task_completion.png")
  comparison_summary <- file.path(output_dir, "comparison_summary.md")

  utils::write.csv(comparison_df, comparison_csv, row.names = FALSE)
  plot_semantic_task_benchmark_set_comparison(comparison_df, metric = "task_completion", path = comparison_plot)
  write_semantic_task_benchmark_comparison_summary(comparison_df, comparison_summary)

  list(
    synthetic = synthetic,
    real = real,
    comparison = comparison_df,
    comparison_csv = normalizePath(comparison_csv, winslash = "/", mustWork = FALSE),
    comparison_plot = normalizePath(comparison_plot, winslash = "/", mustWork = FALSE),
    comparison_summary = normalizePath(comparison_summary, winslash = "/", mustWork = FALSE)
  )
}
