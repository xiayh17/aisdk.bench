#' @title Semantic Benchmark Trace Utilities
#' @description Utilities for extracting and summarizing semantic planning traces
#' from a live session. These helpers are intended for benchmark harnesses and
#' paper-facing instrumentation.
#' @name semantic_benchmark
NULL

#' Get Mission Planning Trace
#'
#' Retrieve the semantic planning snapshot and hint-bearing objects stored for a mission.
#'
#' @param session A `ChatSession` or `SharedSession`.
#' @param mission_id Mission identifier.
#' @return A named list containing `semantics` and `hint_objects`.
#' @export
get_mission_planning_trace <- function(session, mission_id) {
  if (is.null(session) || !inherits(session, "ChatSession")) {
    rlang::abort("session must be a ChatSession or SharedSession.")
  }
  if (!is.character(mission_id) || length(mission_id) != 1 || !nzchar(mission_id)) {
    rlang::abort("mission_id must be a non-empty string.")
  }

  list(
    semantics = session$get_memory(paste0("mission_", mission_id, "_planning_semantics"), default = list()),
    hint_objects = session$get_memory(paste0("mission_", mission_id, "_planning_hint_objects"), default = character(0))
  )
}

#' Summarize Mission Planning Trace
#'
#' Summarize the semantic planning snapshot used during mission planning.
#'
#' @param session A `ChatSession` or `SharedSession`.
#' @param mission_id Mission identifier.
#' @return A named list containing counts and adapter/class usage summaries.
#' @export
summarize_mission_planning_trace <- function(session, mission_id) {
  trace <- get_mission_planning_trace(session, mission_id)
  semantics <- trace$semantics %||% list()

  adapters <- vapply(semantics, function(x) x$adapter %||% NA_character_, character(1))
  classes <- vapply(semantics, function(x) {
    identity <- x$identity %||% list()
    identity$primary_class %||% paste(identity$class %||% character(0), collapse = ", ")
  }, character(1))

  list(
    n_objects = length(semantics),
    objects = names(semantics),
    adapters = unname(adapters),
    classes = unname(classes),
    n_hint_objects = length(trace$hint_objects %||% character(0)),
    hint_objects = trace$hint_objects %||% character(0)
  )
}

#' Score Mission Planning Trace
#'
#' Convert a mission planning trace into simple benchmark-oriented metrics.
#'
#' @param session A `ChatSession` or `SharedSession`.
#' @param mission_id Mission identifier.
#' @return A named list of scalar metrics.
#' @export
score_mission_planning_trace <- function(session, mission_id) {
  summary <- summarize_mission_planning_trace(session, mission_id)
  n_objects <- summary$n_objects %||% 0L
  n_hint_objects <- summary$n_hint_objects %||% 0L
  adapter_count <- length(unique(stats::na.omit(summary$adapters %||% character(0))))
  class_count <- length(unique(stats::na.omit(summary$classes %||% character(0))))

  list(
    n_objects = n_objects,
    n_hint_objects = n_hint_objects,
    hint_coverage = if (n_objects > 0) n_hint_objects / n_objects else 0,
    adapter_diversity = adapter_count,
    class_diversity = class_count,
    semantic_context_present = n_objects > 0,
    workflow_hint_present = n_hint_objects > 0
  )
}

#' @keywords internal
ensure_synthetic_semantic_generic <- function(name, def) {
  if (!exists(name, envir = globalenv(), inherits = FALSE)) {
    methods::setGeneric(name, def = def, where = globalenv())
  }
}

#' @keywords internal
ensure_synthetic_summarized_experiment_class <- function() {
  if (requireNamespace("SummarizedExperiment", quietly = TRUE) &&
      requireNamespace("S4Vectors", quietly = TRUE)) {
    return(invisible(TRUE))
  }
  if (!methods::isClass("SummarizedExperiment")) {
    methods::setClass(
      "SummarizedExperiment",
      slots = c(
        assays = "list",
        rowData = "data.frame",
        colData = "data.frame",
        metadata = "list"
      ),
      where = globalenv()
    )
  }

  ensure_synthetic_semantic_generic("assayNames", function(x) standardGeneric("assayNames"))
  ensure_synthetic_semantic_generic("rowData", function(x) standardGeneric("rowData"))
  ensure_synthetic_semantic_generic("colData", function(x) standardGeneric("colData"))
  ensure_synthetic_semantic_generic("metadata", function(x) standardGeneric("metadata"))

  methods::setMethod("assayNames", "SummarizedExperiment", function(x) names(x@assays), where = globalenv())
  methods::setMethod("rowData", "SummarizedExperiment", function(x) x@rowData, where = globalenv())
  methods::setMethod("colData", "SummarizedExperiment", function(x) x@colData, where = globalenv())
  methods::setMethod("metadata", "SummarizedExperiment", function(x) x@metadata, where = globalenv())

  invisible(TRUE)
}

#' @keywords internal
ensure_synthetic_single_cell_experiment_class <- function() {
  if (requireNamespace("SingleCellExperiment", quietly = TRUE) &&
      requireNamespace("S4Vectors", quietly = TRUE)) {
    return(invisible(TRUE))
  }
  ensure_synthetic_summarized_experiment_class()

  if (!methods::isClass("SingleCellExperiment")) {
    methods::setClass(
      "SingleCellExperiment",
      contains = "SummarizedExperiment",
      slots = c(reducedDims = "list"),
      where = globalenv()
    )
  }

  ensure_synthetic_semantic_generic("reducedDimNames", function(x) standardGeneric("reducedDimNames"))
  methods::setMethod("reducedDimNames", "SingleCellExperiment", function(x) names(x@reducedDims), where = globalenv())

  invisible(TRUE)
}

#' @keywords internal
ensure_synthetic_granges_class <- function() {
  if (requireNamespace("GenomicRanges", quietly = TRUE) &&
      requireNamespace("IRanges", quietly = TRUE)) {
    return(invisible(TRUE))
  }
  if (!methods::isClass("GRanges")) {
    methods::setClass(
      "GRanges",
      slots = c(
        seqnames = "character",
        strand = "character",
        mcols = "data.frame",
        seqlevels = "character"
      ),
      where = globalenv()
    )
  }

  ensure_synthetic_semantic_generic("seqlevels", function(x) standardGeneric("seqlevels"))
  ensure_synthetic_semantic_generic("seqnames", function(x) standardGeneric("seqnames"))
  ensure_synthetic_semantic_generic("strand", function(x) standardGeneric("strand"))
  ensure_synthetic_semantic_generic("mcols", function(x) standardGeneric("mcols"))

  methods::setMethod("seqlevels", "GRanges", function(x) x@seqlevels, where = globalenv())
  methods::setMethod("seqnames", "GRanges", function(x) x@seqnames, where = globalenv())
  methods::setMethod("strand", "GRanges", function(x) x@strand, where = globalenv())
  methods::setMethod("mcols", "GRanges", function(x) x@mcols, where = globalenv())

  invisible(TRUE)
}

#' Create a Semantic Planning Fixture
#'
#' Create a lightweight synthetic fixture for semantic planning benchmarks.
#'
#' @param label Fixture label.
#' @param goal Planning goal.
#' @param setup Function of `(session, with_semantics)` used to populate the session.
#' @param category Optional category label.
#' @param scenario Optional scenario/subtask label to describe the fixture context.
#' @param expected_classes Character vector of classes the fixture should expose.
#' @param expected_hint_presence Named logical vector indicating whether hints are expected per condition.
#' @param expected_adapters Optional character vector of adapter identifiers that should handle the fixture.
#' @param plan_response JSON response returned by the mock planner.
#' @return A fixture object.
#' @export
create_semantic_planning_fixture <- function(label,
                                             goal,
                                             setup,
                                             category = "general",
                                             scenario = NULL,
                                             expected_classes = NULL,
                                             expected_hint_presence = c(with_semantics = TRUE, generic_only = FALSE),
                                             expected_adapters = NULL,
                                             plan_response = "[{\"id\":\"step_1\",\"description\":\"Inspect object\",\"can_parallel\":false}]") {
  if (!is.character(label) || length(label) != 1 || !nzchar(label)) {
    rlang::abort("label must be a non-empty string.")
  }
  if (!is.character(goal) || length(goal) != 1 || !nzchar(goal)) {
    rlang::abort("goal must be a non-empty string.")
  }
  if (!is.function(setup)) {
    rlang::abort("setup must be a function.")
  }
  structure(
  list(
      label = label,
      goal = goal,
      setup = setup,
      category = category %||% "general",
      scenario = scenario %||% category %||% "general",
      expected_classes = expected_classes %||% character(0),
      expected_hint_presence = expected_hint_presence,
      expected_adapters = expected_adapters %||% character(0),
      plan_response = plan_response
    ),
    class = c("SemanticPlanningFixture", "list")
  )
}

#' Create a SummarizedExperiment Planning Fixture
#'
#' Create a canonical synthetic planning fixture for `SummarizedExperiment`.
#'
#' @param label Fixture label.
#' @param goal Planning goal.
#' @return A `SemanticPlanningFixture`.
#' @export
create_summarized_experiment_planning_fixture <- function(label = "summarized-experiment-fixture",
                                                          goal = "Plan an analysis workflow for the summarized experiment") {
  create_semantic_planning_fixture(
    label = label,
    goal = goal,
    category = "summarized_experiment",
    scenario = "bulk_rna_seq",
    expected_classes = "SummarizedExperiment",
    expected_adapters = "summarized-experiment",
    setup = function(session, with_semantics) {
      if (requireNamespace("SummarizedExperiment", quietly = TRUE) &&
          requireNamespace("S4Vectors", quietly = TRUE)) {
        se_obj <- SummarizedExperiment::SummarizedExperiment(
          assays = list(
            counts = matrix(1:4, nrow = 2),
            logcounts = matrix(5:8, nrow = 2)
          ),
          rowData = S4Vectors::DataFrame(gene_id = c("g1", "g2")),
          colData = S4Vectors::DataFrame(sample_id = c("s1", "s2"), condition = c("A", "B"))
        )
        S4Vectors::metadata(se_obj)$source <- "synthetic"
      } else {
        ensure_synthetic_summarized_experiment_class()
        se_obj <- methods::new(
          "SummarizedExperiment",
          assays = list(counts = matrix(1:4, nrow = 2), logcounts = matrix(5:8, nrow = 2)),
          rowData = data.frame(gene_id = c("g1", "g2")),
          colData = data.frame(sample_id = c("s1", "s2"), condition = c("A", "B")),
          metadata = list(source = "synthetic")
        )
      }
      assign("se_obj", se_obj, envir = session$get_envir())
    }
  )
}

#' Create a SingleCellExperiment Planning Fixture
#'
#' Create a canonical synthetic planning fixture for `SingleCellExperiment`.
#'
#' @param label Fixture label.
#' @param goal Planning goal.
#' @return A `SemanticPlanningFixture`.
#' @export
create_single_cell_experiment_planning_fixture <- function(label = "single-cell-experiment-fixture",
                                                           goal = "Plan a single-cell analysis workflow") {
  create_semantic_planning_fixture(
    label = label,
    goal = goal,
    category = "single_cell_experiment",
    scenario = "scRNA_seq_qc",
    expected_classes = c("SingleCellExperiment", "SummarizedExperiment"),
    expected_adapters = c("single-cell-experiment", "summarized-experiment"),
    setup = function(session, with_semantics) {
      if (requireNamespace("SingleCellExperiment", quietly = TRUE) &&
          requireNamespace("S4Vectors", quietly = TRUE)) {
        sce_obj <- SingleCellExperiment::SingleCellExperiment(
          assays = list(counts = matrix(1:6, nrow = 3)),
          rowData = S4Vectors::DataFrame(feature = c("g1", "g2", "g3")),
          colData = S4Vectors::DataFrame(cell_id = c("c1", "c2"), cluster = c("T", "B"))
        )
        SingleCellExperiment::reducedDims(sce_obj) <- S4Vectors::SimpleList(
          PCA = matrix(1:4, nrow = 2),
          UMAP = matrix(5:8, nrow = 2)
        )
        S4Vectors::metadata(sce_obj)$source <- "synthetic"
      } else {
        ensure_synthetic_single_cell_experiment_class()
        sce_obj <- methods::new(
          "SingleCellExperiment",
          assays = list(counts = matrix(1:6, nrow = 3)),
          rowData = data.frame(feature = c("g1", "g2", "g3")),
          colData = data.frame(cell_id = c("c1", "c2"), cluster = c("T", "B")),
          metadata = list(source = "synthetic"),
          reducedDims = list(PCA = matrix(1:4, nrow = 2), UMAP = matrix(5:8, nrow = 2))
        )
      }
      assign("sce_obj", sce_obj, envir = session$get_envir())
    }
  )
}

#' Create a GRanges Planning Fixture
#'
#' Create a canonical synthetic planning fixture for `GRanges`.
#'
#' @param label Fixture label.
#' @param goal Planning goal.
#' @return A `SemanticPlanningFixture`.
#' @export
create_granges_planning_fixture <- function(label = "granges-fixture",
                                            goal = "Plan a genomic interval annotation workflow") {
  create_semantic_planning_fixture(
    label = label,
    goal = goal,
    category = "granges",
    scenario = "peak_annotation",
    expected_classes = "GRanges",
    expected_adapters = "granges",
    setup = function(session, with_semantics) {
      if (requireNamespace("GenomicRanges", quietly = TRUE) &&
          requireNamespace("IRanges", quietly = TRUE)) {
        gr_obj <- GenomicRanges::GRanges(
          seqnames = c("chr1", "chr2"),
          ranges = IRanges::IRanges(start = c(1, 100), width = c(50, 25)),
          strand = c("+", "-"),
          score = c(10, 20),
          gene = c("A", "B")
        )
      } else {
        ensure_synthetic_granges_class()
        gr_obj <- methods::new(
          "GRanges",
          seqnames = c("chr1", "chr2"),
          strand = c("+", "-"),
          mcols = data.frame(score = c(10, 20), gene = c("A", "B")),
          seqlevels = c("chr1", "chr2")
        )
      }
      assign("gr_obj", gr_obj, envir = session$get_envir())
    }
  )
}

#' Create Default Semantic Planning Fixtures
#'
#' Return a small canonical fixture set for semantic planning benchmarks.
#'
#' @return A list of `SemanticPlanningFixture` objects.
#' @export
create_default_semantic_planning_fixtures <- function() {
  list(
    create_summarized_experiment_planning_fixture(),
    create_single_cell_experiment_planning_fixture(),
    create_granges_planning_fixture()
  )
}

#' Create a Package-backed SummarizedExperiment Fixture
#'
#' Create a planning fixture using the real `SummarizedExperiment` package when available.
#'
#' @param label Fixture label.
#' @param goal Planning goal.
#' @return A `SemanticPlanningFixture`.
#' @export
create_real_summarized_experiment_planning_fixture <- function(label = "real-summarized-experiment-fixture",
                                                               goal = "Plan an analysis workflow for a real summarized experiment") {
  create_semantic_planning_fixture(
    label = label,
    goal = goal,
    category = "summarized_experiment_real",
    scenario = "bulk_rna_seq_real_pkg",
    expected_classes = "SummarizedExperiment",
    expected_adapters = "summarized-experiment",
    setup = function(session, with_semantics) {
      if (!requireNamespace("SummarizedExperiment", quietly = TRUE)) {
        testthat::skip("SummarizedExperiment not available")
      }
      se_obj <- SummarizedExperiment::SummarizedExperiment(
        assays = list(counts = matrix(1:4, nrow = 2)),
        rowData = S4Vectors::DataFrame(gene_id = c("g1", "g2")),
        colData = S4Vectors::DataFrame(sample_id = c("s1", "s2"), condition = c("A", "B"))
      )
      assign("se_real_obj", se_obj, envir = session$get_envir())
    }
  )
}

#' Create a Package-backed SingleCellExperiment Fixture
#'
#' Create a planning fixture using the real `SingleCellExperiment` package when available.
#'
#' @param label Fixture label.
#' @param goal Planning goal.
#' @return A `SemanticPlanningFixture`.
#' @export
create_real_single_cell_experiment_planning_fixture <- function(label = "real-single-cell-experiment-fixture",
                                                                goal = "Plan a real single-cell analysis workflow") {
  create_semantic_planning_fixture(
    label = label,
    goal = goal,
    category = "single_cell_experiment_real",
    scenario = "scRNA_seq_real_pkg",
    expected_classes = c("SingleCellExperiment", "SummarizedExperiment"),
    expected_adapters = c("single-cell-experiment", "summarized-experiment"),
    setup = function(session, with_semantics) {
      if (!requireNamespace("SingleCellExperiment", quietly = TRUE)) {
        testthat::skip("SingleCellExperiment not available")
      }
      sce_obj <- SingleCellExperiment::SingleCellExperiment(
        assays = list(counts = matrix(1:6, nrow = 3)),
        colData = S4Vectors::DataFrame(cell_id = c("c1", "c2"), cluster = c("T", "B"))
      )
      SingleCellExperiment::reducedDims(sce_obj) <- S4Vectors::SimpleList(
        PCA = matrix(1:4, nrow = 2),
        UMAP = matrix(5:8, nrow = 2)
      )
      assign("sce_real_obj", sce_obj, envir = session$get_envir())
    }
  )
}

#' Create a Package-backed GRanges Fixture
#'
#' Create a planning fixture using the real `GenomicRanges` package when available.
#'
#' @param label Fixture label.
#' @param goal Planning goal.
#' @return A `SemanticPlanningFixture`.
#' @export
create_real_granges_planning_fixture <- function(label = "real-granges-fixture",
                                                 goal = "Plan a real genomic interval annotation workflow") {
  create_semantic_planning_fixture(
    label = label,
    goal = goal,
    category = "granges_real",
    scenario = "peak_annotation_real_pkg",
    expected_classes = "GRanges",
    expected_adapters = "granges",
    setup = function(session, with_semantics) {
      if (!requireNamespace("GenomicRanges", quietly = TRUE)) {
        testthat::skip("GenomicRanges not available")
      }
      gr_obj <- GenomicRanges::GRanges(
        seqnames = c("chr1", "chr2"),
        ranges = IRanges::IRanges(start = c(1, 100), width = c(50, 25)),
        strand = c("+", "-"),
        score = c(10, 20),
        gene = c("A", "B")
      )
      assign("gr_real_obj", gr_obj, envir = session$get_envir())
    }
  )
}

#' Create Package-backed Semantic Planning Fixtures
#'
#' Return the real-package fixture set for machines with Bioconductor packages installed.
#'
#' @return A list of `SemanticPlanningFixture` objects.
#' @export
create_real_semantic_planning_fixtures <- function() {
  list(
    create_real_summarized_experiment_planning_fixture(),
    create_real_single_cell_experiment_planning_fixture(),
    create_real_granges_planning_fixture()
  )
}

#' Run a Semantic Planning Fixture
#'
#' Execute one synthetic planning fixture and collect semantic planning trace metrics.
#'
#' @param fixture A `SemanticPlanningFixture`.
#' @param with_semantics Logical. If `FALSE`, run with a generic-only registry.
#' @return A named list with the fixture result and trace summary.
#' @export
run_semantic_planning_fixture <- function(fixture, with_semantics = TRUE) {
  if (!inherits(fixture, "SemanticPlanningFixture")) {
    rlang::abort("fixture must be a SemanticPlanningFixture.")
  }

  PlanningBenchmarkModel <- R6::R6Class(
    "PlanningBenchmarkModel",
    inherit = language_model_v1_class(),
    public = list(
      last_params = NULL,
      response_text = NULL,
      initialize = function(response_text) {
        self$response_text <- response_text
        super$initialize(provider = "mock", model_id = "semantic-benchmark")
      },
      do_generate = function(params) {
        self$last_params <- params
        list(
          text = self$response_text,
          tool_calls = NULL,
          finish_reason = "stop",
          usage = list(total_tokens = 10)
        )
      }
    )
  )

  model <- PlanningBenchmarkModel$new(fixture$plan_response)
  session <- chat_session_class()$new(model = model)

  if (!isTRUE(with_semantics)) {
    assign(
      ".semantic_adapter_registry",
      create_semantic_adapter_registry(adapters = list(create_generic_semantic_adapter())),
      envir = session$get_envir()
    )
  }

  fixture$setup(session, isTRUE(with_semantics))

  mission <- create_mission(
    goal = fixture$goal,
    executor = function(task, session, context) "ok",
    session = session,
    auto_plan = TRUE
  )
  mission$run(model = model)

  trace <- get_mission_planning_trace(session, mission$id)
  summary <- summarize_mission_planning_trace(session, mission$id)
  score <- score_mission_planning_trace(session, mission$id)

  list(
    label = fixture$label,
    category = fixture$category,
    scenario = fixture$scenario,
    condition = if (isTRUE(with_semantics)) "with_semantics" else "generic_only",
    mission_id = mission$id,
    prompt = model$last_params$messages[[2]]$content,
    expected_classes = fixture$expected_classes,
    expected_hint_presence = fixture$expected_hint_presence,
    expected_adapters = fixture$expected_adapters,
    trace = trace,
    summary = summary,
    score = score
  )
}

#' Benchmark Semantic Planning
#'
#' Run a set of semantic planning fixtures under both semantic and generic-only conditions.
#'
#' @param fixtures A list of `SemanticPlanningFixture` objects.
#' @param verbose Logical; print progress when `TRUE`.
#' @return A benchmark result object.
#' @export
benchmark_semantic_planning <- function(fixtures, verbose = TRUE) {
  if (!is.list(fixtures) || length(fixtures) == 0) {
    rlang::abort("fixtures must be a non-empty list.")
  }
  collapse_vector <- function(x) {
    if (length(x) == 0) {
      return(NA_character_)
    }
    paste(x, collapse = ", ")
  }

  runs <- list()
  idx <- 0L
  for (fixture in fixtures) {
    for (condition in c(TRUE, FALSE)) {
      idx <- idx + 1L
      if (isTRUE(verbose)) {
        message(sprintf(
          "[%d/%d] semantic planning benchmark: %s (%s)",
          idx,
          length(fixtures) * 2L,
          fixture$label,
          if (condition) "with_semantics" else "generic_only"
        ))
      }
      runs[[length(runs) + 1L]] <- run_semantic_planning_fixture(
        fixture,
        with_semantics = condition
      )
    }
  }

  rows <- lapply(runs, function(run) {
    data.frame(
      label = run$label,
      category = run$category,
      scenario = run$scenario,
      condition = run$condition,
      expected_hint_presence = run$expected_hint_presence[[run$condition]] %||% NA,
      expected_classes = collapse_vector(run$expected_classes),
      expected_adapters = collapse_vector(run$expected_adapters),
      n_objects = run$score$n_objects,
      n_hint_objects = run$score$n_hint_objects,
      hint_coverage = run$score$hint_coverage,
      adapter_diversity = run$score$adapter_diversity,
      class_diversity = run$score$class_diversity,
      semantic_context_present = run$score$semantic_context_present,
      workflow_hint_present = run$score$workflow_hint_present,
      stringsAsFactors = FALSE
    )
  })

  results_df <- do.call(rbind, rows)
  aggregate_by_condition <- stats::aggregate(
    results_df[, c("n_objects", "n_hint_objects", "hint_coverage", "adapter_diversity", "class_diversity")],
    by = list(condition = results_df$condition),
    FUN = mean
  )
  aggregate_by_category <- stats::aggregate(
    results_df[, c("n_objects", "n_hint_objects", "hint_coverage", "adapter_diversity", "class_diversity")],
    by = list(category = results_df$category),
    FUN = mean
  )

  structure(
    list(
      runs = runs,
      results = results_df,
      by_condition = aggregate_by_condition,
      category_summary = aggregate_by_category
    ),
    class = "semantic_benchmark_result"
  )
}

#' @export
print.semantic_benchmark_result <- function(x, ...) {
  cat("<Semantic Benchmark Result>\n")
  cat("  Runs:", nrow(x$results), "\n")
  if (!is.null(x$by_condition) && nrow(x$by_condition) > 0) {
    cat("\nBy Condition:\n")
    print(x$by_condition, row.names = FALSE)
  }
  if (!is.null(x$category_summary) && nrow(x$category_summary) > 0) {
    cat("\nBy Category:\n")
    print(x$category_summary, row.names = FALSE)
  }
  invisible(x)
}

#' Coerce a Semantic Benchmark Result to a Data Frame
#'
#' Return the flat per-run benchmark results table.
#'
#' @param x A `semantic_benchmark_result`.
#' @param row.names Ignored.
#' @param optional Ignored.
#' @param ... Ignored.
#' @return A data frame.
#' @export
as.data.frame.semantic_benchmark_result <- function(x, row.names = NULL, optional = FALSE, ...) {
  x$results
}

#' Write Semantic Benchmark Results
#'
#' Write the flat benchmark results table to a CSV file.
#'
#' @param x A `semantic_benchmark_result`.
#' @param path Output CSV path.
#' @return Invisibly returns the normalized output path.
#' @export
write_semantic_benchmark_results <- function(x, path) {
  if (!inherits(x, "semantic_benchmark_result")) {
    rlang::abort("x must be a semantic_benchmark_result.")
  }
  if (!is.character(path) || length(path) != 1 || !nzchar(path)) {
    rlang::abort("path must be a non-empty string.")
  }

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(x$results, path, row.names = FALSE)
  invisible(normalizePath(path, winslash = "/", mustWork = FALSE))
}

#' Plot Semantic Benchmark
#'
#' Create a simple by-condition bar plot for one benchmark metric using base graphics.
#'
#' @param x A `semantic_benchmark_result`.
#' @param metric Metric column from `by_condition` to plot.
#' @param path Optional output file path (`.png` or `.pdf`). If `NULL`, plot to the current device.
#' @param width Plot width in pixels for PNG output. Ignored for PDF.
#' @param height Plot height in pixels for PNG output. Ignored for PDF.
#' @return Invisibly returns the aggregated plotting data frame.
#' @export
plot_semantic_benchmark <- function(x,
                                    metric = "hint_coverage",
                                    path = NULL,
                                    width = 900,
                                    height = 600) {
  if (!inherits(x, "semantic_benchmark_result")) {
    rlang::abort("x must be a semantic_benchmark_result.")
  }
  if (is.null(x$by_condition) || !nrow(x$by_condition)) {
    rlang::abort("benchmark result has no by-condition summary to plot.")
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

  on.exit(
    if (isTRUE(close_device)) grDevices::dev.off(),
    add = TRUE
  )

  graphics::barplot(
    height = values,
    main = paste("Semantic Benchmark:", metric),
    ylab = metric,
    col = c("#4E79A7", "#E15759")[seq_along(values)],
    ylim = c(0, max(values, na.rm = TRUE) * 1.15)
  )
  graphics::box()

  invisible(plot_data)
}

#' Plot Semantic Benchmark Comparison
#'
#' Create a cleaner comparison plot using `ggplot2` when available, with a base fallback otherwise.
#'
#' @param x A `semantic_benchmark_result`.
#' @param metric Metric column from `results` to compare.
#' @param path Optional output file path (`.png` or `.pdf`).
#' @param width Plot width in inches for saved output.
#' @param height Plot height in inches for saved output.
#' @return Invisibly returns the plotting data frame.
#' @export
plot_semantic_benchmark_comparison <- function(x,
                                               metric = "hint_coverage",
                                               path = NULL,
                                               width = 8,
                                               height = 5) {
  if (!inherits(x, "semantic_benchmark_result")) {
    rlang::abort("x must be a semantic_benchmark_result.")
  }
  if (!metric %in% names(x$results)) {
    rlang::abort(sprintf("metric '%s' not found in results.", metric))
  }

  plot_data <- x$results[, c("label", "condition", metric), drop = FALSE]

  if (requireNamespace("ggplot2", quietly = TRUE)) {
    p <- ggplot2::ggplot(
      plot_data,
      ggplot2::aes(x = label, y = .data[[metric]], fill = condition)
    ) +
      ggplot2::geom_col(position = "dodge", width = 0.65) +
      ggplot2::scale_fill_manual(values = c(with_semantics = "#4E79A7", generic_only = "#E15759")) +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(
        panel.grid.minor = ggplot2::element_blank(),
        axis.title.x = ggplot2::element_blank(),
        legend.title = ggplot2::element_blank()
      ) +
      ggplot2::labs(
        title = paste("Semantic Benchmark Comparison:", metric),
        y = metric
      )

    if (!is.null(path)) {
      dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
      ggplot2::ggsave(path, p, width = width, height = height)
    } else {
      print(p)
    }
  } else {
    plot_semantic_benchmark(x, metric = metric, path = path)
  }

  invisible(plot_data)
}

#' Write Semantic Benchmark Summary
#'
#' Write a short markdown summary for a semantic benchmark result.
#'
#' @param x A `semantic_benchmark_result`.
#' @param path Output markdown path.
#' @return Invisibly returns the normalized output path.
#' @export
write_semantic_benchmark_summary <- function(x, path) {
  if (!inherits(x, "semantic_benchmark_result")) {
    rlang::abort("x must be a semantic_benchmark_result.")
  }
  if (!is.character(path) || length(path) != 1 || !nzchar(path)) {
    rlang::abort("path must be a non-empty string.")
  }

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)

  lines <- c(
    "# Semantic Benchmark Summary",
    "",
    "_This report summarizes the v1 planning-trace benchmark. It measures semantic context exposure and workflow-hint visibility, not task-level completion reliability._",
    "",
    paste0("- Runs: ", nrow(x$results)),
    paste0("- Conditions: ", paste(unique(x$results$condition), collapse = ", ")),
    ""
  )

  if (!is.null(x$by_condition) && nrow(x$by_condition) > 0) {
    lines <- c(lines, "## By Condition", "")
    for (i in seq_len(nrow(x$by_condition))) {
      row <- x$by_condition[i, , drop = FALSE]
      lines <- c(
        lines,
        paste0("### ", row$condition[[1]]),
        paste0("- mean n_objects: ", sprintf("%.2f", row$n_objects[[1]])),
        paste0("- mean n_hint_objects: ", sprintf("%.2f", row$n_hint_objects[[1]])),
        paste0("- mean hint_coverage: ", sprintf("%.2f", row$hint_coverage[[1]])),
        paste0("- mean adapter_diversity: ", sprintf("%.2f", row$adapter_diversity[[1]])),
        paste0("- mean class_diversity: ", sprintf("%.2f", row$class_diversity[[1]])),
        ""
      )
    }
    lines <- c(lines, "## By Category", "")
    if (!is.null(x$category_summary) && nrow(x$category_summary) > 0) {
      for (i in seq_len(nrow(x$category_summary))) {
        row <- x$category_summary[i, , drop = FALSE]
        lines <- c(
          lines,
          paste0("### ", row$category[[1]]),
          paste0("- mean n_objects: ", sprintf("%.2f", row$n_objects[[1]])),
          paste0("- mean n_hint_objects: ", sprintf("%.2f", row$n_hint_objects[[1]])),
          paste0("- mean hint_coverage: ", sprintf("%.2f", row$hint_coverage[[1]])),
          paste0("- mean adapter_diversity: ", sprintf("%.2f", row$adapter_diversity[[1]])),
          paste0("- mean class_diversity: ", sprintf("%.2f", row$class_diversity[[1]])),
          ""
        )
      }
    }
  }

  writeLines(lines, path)
  invisible(normalizePath(path, winslash = "/", mustWork = FALSE))
}

#' Run the Default Semantic Benchmark Report
#'
#' Run the canonical synthetic semantic planning benchmark and emit a small
#' artifact bundle for internal comparison and paper drafting.
#'
#' @param output_dir Output directory for artifacts.
#' @param fixtures Optional fixture list. Defaults to `create_default_semantic_planning_fixtures()`.
#' @param verbose Logical; print benchmark progress when `TRUE`.
#' @return A named list with paths to generated artifacts and the benchmark object.
#' @export
run_default_semantic_benchmark_report <- function(output_dir,
                                                  fixtures = NULL,
                                                  verbose = TRUE) {
  if (!is.character(output_dir) || length(output_dir) != 1 || !nzchar(output_dir)) {
    rlang::abort("output_dir must be a non-empty string.")
  }

  fixtures <- fixtures %||% create_default_semantic_planning_fixtures()
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  benchmark <- benchmark_semantic_planning(fixtures, verbose = verbose)

  results_path <- file.path(output_dir, "results.csv")
  by_condition_path <- file.path(output_dir, "by_condition.csv")
  plot_path <- file.path(output_dir, "hint_coverage.png")
  summary_path <- file.path(output_dir, "summary.md")
  comparison_plot_path <- file.path(output_dir, "comparison_hint_coverage.png")

  write_semantic_benchmark_results(benchmark, results_path)
  utils::write.csv(benchmark$by_condition, by_condition_path, row.names = FALSE)
  plot_semantic_benchmark(benchmark, metric = "hint_coverage", path = plot_path)
  plot_semantic_benchmark_comparison(benchmark, metric = "hint_coverage", path = comparison_plot_path)
  write_semantic_benchmark_summary(benchmark, summary_path)

  list(
    benchmark = benchmark,
    results_csv = normalizePath(results_path, winslash = "/", mustWork = FALSE),
    by_condition_csv = normalizePath(by_condition_path, winslash = "/", mustWork = FALSE),
    plot = normalizePath(plot_path, winslash = "/", mustWork = FALSE),
    comparison_plot = normalizePath(comparison_plot_path, winslash = "/", mustWork = FALSE),
    summary_md = normalizePath(summary_path, winslash = "/", mustWork = FALSE)
  )
}

#' Freeze the Default Semantic Benchmark Report
#'
#' Run the default semantic benchmark into a repository-owned output directory.
#'
#' @param output_dir Output directory. Defaults to `docs/benchmarks/2026-04-11-default-semantic-benchmark`.
#' @param fixtures Optional fixture list.
#' @param verbose Logical; print progress when `TRUE`.
#' @return A named list with artifact paths and benchmark object.
#' @export
freeze_default_semantic_benchmark_report <- function(output_dir = file.path("docs", "benchmarks", "2026-04-11-default-semantic-benchmark"),
                                                     fixtures = NULL,
                                                     verbose = TRUE) {
  run_default_semantic_benchmark_report(
    output_dir = output_dir,
    fixtures = fixtures,
    verbose = verbose
  )
}

#' Run the Real-package Semantic Benchmark Report
#'
#' Run the package-backed semantic planning benchmark and emit a small artifact bundle.
#'
#' @param output_dir Output directory for artifacts.
#' @param fixtures Optional fixture list. Defaults to `create_real_semantic_planning_fixtures()`.
#' @param verbose Logical; print benchmark progress when `TRUE`.
#' @return A named list with artifact paths and the benchmark object.
#' @export
run_real_semantic_benchmark_report <- function(output_dir,
                                               fixtures = NULL,
                                               verbose = TRUE) {
  fixtures <- fixtures %||% create_real_semantic_planning_fixtures()
  run_default_semantic_benchmark_report(
    output_dir = output_dir,
    fixtures = fixtures,
    verbose = verbose
  )
}

#' Freeze the Real-package Semantic Benchmark Report
#'
#' Run the package-backed semantic benchmark into a repository-owned output directory.
#'
#' @param output_dir Output directory. Defaults to `docs/benchmarks/2026-04-12-real-semantic-benchmark`.
#' @param fixtures Optional fixture list.
#' @param verbose Logical; print benchmark progress when `TRUE`.
#' @return A named list with artifact paths and benchmark object.
#' @export
freeze_real_semantic_benchmark_report <- function(output_dir = file.path("docs", "benchmarks", "2026-04-12-real-semantic-benchmark"),
                                                  fixtures = NULL,
                                                  verbose = TRUE) {
  run_real_semantic_benchmark_report(
    output_dir = output_dir,
    fixtures = fixtures,
    verbose = verbose
  )
}

#' Combine Semantic Benchmark Results
#'
#' Combine multiple semantic benchmark results into one flat comparison table.
#'
#' @param ... Named or unnamed `semantic_benchmark_result` objects.
#' @return A data frame with an added `benchmark_set` column.
#' @export
combine_semantic_benchmark_results <- function(...) {
  inputs <- list(...)
  if (length(inputs) == 1 && is.list(inputs[[1]]) && !inherits(inputs[[1]], "semantic_benchmark_result")) {
    inputs <- inputs[[1]]
  }
  if (length(inputs) == 0) {
    rlang::abort("At least one semantic_benchmark_result must be supplied.")
  }

  input_names <- names(inputs)
  if (is.null(input_names)) {
    input_names <- rep("", length(inputs))
  }
  input_names[input_names == ""] <- paste0("benchmark_", seq_along(inputs))

  rows <- lapply(seq_along(inputs), function(i) {
    x <- inputs[[i]]
    if (!inherits(x, "semantic_benchmark_result")) {
      rlang::abort("All inputs must be semantic_benchmark_result objects.")
    }
    df <- x$results
    df$benchmark_set <- input_names[[i]]
    df
  })

  do.call(rbind, rows)
}

#' Plot Synthetic vs Real Semantic Benchmark Comparison
#'
#' Plot a cross-benchmark comparison using the combined semantic benchmark results.
#'
#' @param comparison_df A data frame produced by `combine_semantic_benchmark_results()`.
#' @param metric Metric column to compare.
#' @param path Optional output path (`.png` or `.pdf`).
#' @param width Plot width in inches for saved output.
#' @param height Plot height in inches for saved output.
#' @return Invisibly returns the aggregated plotting data frame.
#' @export
plot_benchmark_set_comparison <- function(comparison_df,
                                          metric = "hint_coverage",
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
      ggplot2::scale_fill_manual(values = c(with_semantics = "#4E79A7", generic_only = "#E15759")) +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(
        panel.grid.minor = ggplot2::element_blank(),
        axis.title.x = ggplot2::element_blank(),
        legend.title = ggplot2::element_blank()
      ) +
      ggplot2::labs(
        title = paste("Benchmark Set Comparison:", metric),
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
      main = paste("Benchmark Set Comparison:", metric),
      ylab = metric,
      col = c("#4E79A7", "#E15759")
    )
    graphics::box()
  }

  invisible(plot_data)
}

#' Write Semantic Benchmark Comparison Summary
#'
#' Write a markdown summary describing the comparison between benchmark sets.
#'
#' @param comparison_df A data frame produced by `combine_semantic_benchmark_results()`.
#' @param path Output markdown path.
#' @return Invisibly returns the normalized output path.
#' @export
write_semantic_benchmark_comparison_summary <- function(comparison_df, path) {
  if (!is.data.frame(comparison_df)) {
    rlang::abort("comparison_df must be a data frame.")
  }
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)

  agg <- stats::aggregate(
    comparison_df[, c("n_objects", "n_hint_objects", "hint_coverage", "adapter_diversity", "class_diversity")],
    by = list(benchmark_set = comparison_df$benchmark_set, condition = comparison_df$condition),
    FUN = mean
  )

  lines <- c(
    "# Semantic Benchmark Comparison Summary",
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
      paste0("- mean n_objects: ", sprintf("%.2f", row$n_objects[[1]])),
      paste0("- mean n_hint_objects: ", sprintf("%.2f", row$n_hint_objects[[1]])),
      paste0("- mean hint_coverage: ", sprintf("%.2f", row$hint_coverage[[1]])),
      paste0("- mean adapter_diversity: ", sprintf("%.2f", row$adapter_diversity[[1]])),
      paste0("- mean class_diversity: ", sprintf("%.2f", row$class_diversity[[1]])),
      ""
    )
  }

  writeLines(lines, path)
  invisible(normalizePath(path, winslash = "/", mustWork = FALSE))
}

#' Freeze Synthetic vs Real Semantic Benchmark Comparison
#'
#' Run both default synthetic and real-package semantic benchmarks and emit a repo-owned comparison bundle.
#'
#' @param output_dir Output directory. Defaults to `docs/benchmarks/2026-04-12-synthetic-vs-real-semantic-benchmark`.
#' @param synthetic_fixtures Optional synthetic fixture list.
#' @param real_fixtures Optional real-package fixture list.
#' @param verbose Logical; print progress when `TRUE`.
#' @return A named list containing both benchmarks, comparison table path, plot path, and summary path.
#' @export
freeze_synthetic_vs_real_semantic_benchmark <- function(output_dir = file.path("docs", "benchmarks", "2026-04-12-synthetic-vs-real-semantic-benchmark"),
                                                        synthetic_fixtures = NULL,
                                                        real_fixtures = NULL,
                                                        verbose = TRUE) {
  synthetic <- benchmark_semantic_planning(
    synthetic_fixtures %||% create_default_semantic_planning_fixtures(),
    verbose = verbose
  )
  real <- benchmark_semantic_planning(
    real_fixtures %||% create_real_semantic_planning_fixtures(),
    verbose = verbose
  )

  comparison_df <- combine_semantic_benchmark_results(
    synthetic = synthetic,
    real = real
  )

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  comparison_csv <- file.path(output_dir, "comparison_results.csv")
  comparison_plot <- file.path(output_dir, "comparison_hint_coverage.png")
  comparison_summary <- file.path(output_dir, "comparison_summary.md")

  utils::write.csv(comparison_df, comparison_csv, row.names = FALSE)
  plot_benchmark_set_comparison(comparison_df, metric = "hint_coverage", path = comparison_plot)
  write_semantic_benchmark_comparison_summary(comparison_df, comparison_summary)

  list(
    synthetic = synthetic,
    real = real,
    comparison = comparison_df,
    comparison_csv = normalizePath(comparison_csv, winslash = "/", mustWork = FALSE),
    comparison_plot = normalizePath(comparison_plot, winslash = "/", mustWork = FALSE),
    comparison_summary = normalizePath(comparison_summary, winslash = "/", mustWork = FALSE)
  )
}
