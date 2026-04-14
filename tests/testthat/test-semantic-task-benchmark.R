if (!exists("create_semantic_adapter_registry", envir = asNamespace("aisdk"), inherits = FALSE)) {
  testthat::skip("installed aisdk lacks semantic registry split API; load current aisdk source or install newer core")
}

test_that("default semantic task fixtures are created", {
  fixtures <- create_default_semantic_task_fixtures()

  expect_length(fixtures, 9)
  expect_true(all(vapply(fixtures, function(x) inherits(x, "SemanticTaskFixture"), logical(1))))
  expect_equal(
    semantic_task_benchmark_conditions(),
    c(
      "script_first_isolated",
      "live_session_generic",
      "live_session_semantics_no_hints",
      "live_session_semantics_with_hints"
    )
  )
})

test_that("semantic task fixture conditions represent real setup differences", {
  skip_if_not(requireNamespace("SummarizedExperiment", quietly = TRUE), "SummarizedExperiment not installed")
  skip_if_not(requireNamespace("S4Vectors", quietly = TRUE), "S4Vectors not installed")

  fixture <- create_se_design_inspection_task_fixture()

  script_run <- run_semantic_task_fixture(fixture, condition = "script_first_isolated")
  generic_run <- run_semantic_task_fixture(fixture, condition = "live_session_generic")
  semantic_run <- run_semantic_task_fixture(fixture, condition = "live_session_semantics_no_hints")
  hinted_run <- run_semantic_task_fixture(fixture, condition = "live_session_semantics_with_hints")

  expect_false(script_run$live_session)
  expect_false(script_run$object_in_session)
  expect_true(generic_run$live_session)
  expect_true(generic_run$object_in_session)
  expect_false(generic_run$semantic_context_present)
  expect_true(semantic_run$semantic_context_present)
  expect_false(semantic_run$workflow_hint_present)
  expect_true(hinted_run$workflow_hint_present)
})

test_that("semantic task benchmark runs on SummarizedExperiment fixtures", {
  skip_if_not(requireNamespace("SummarizedExperiment", quietly = TRUE), "SummarizedExperiment not installed")
  skip_if_not(requireNamespace("S4Vectors", quietly = TRUE), "S4Vectors not installed")
  skip_if_not(requireNamespace("SingleCellExperiment", quietly = TRUE), "SingleCellExperiment not installed")
  skip_if_not(requireNamespace("GenomicRanges", quietly = TRUE), "GenomicRanges not installed")
  skip_if_not(requireNamespace("IRanges", quietly = TRUE), "IRanges not installed")

  fixtures <- create_default_semantic_task_fixtures()
  benchmark <- benchmark_semantic_tasks(fixtures, verbose = FALSE)

  expect_s3_class(benchmark, "semantic_task_benchmark_result")
  expect_equal(nrow(benchmark$results), 36)
  expect_equal(sort(unique(benchmark$results$condition)), sort(semantic_task_benchmark_conditions()))
  expect_equal(
    sort(unique(benchmark$results$category)),
    sort(c("summarized_experiment", "single_cell_experiment", "granges"))
  )
  expect_true(all(c(
    "base_task_completion",
    "quality_budget_passed",
    "task_completion",
    "wrong_accessor_count",
    "hallucinated_field_count",
    "repair_turns",
    "unnecessary_materialization_count"
  ) %in% names(benchmark$results)))

  with_hints <- benchmark$results[benchmark$results$condition == "live_session_semantics_with_hints", , drop = FALSE]
  no_hints <- benchmark$results[benchmark$results$condition == "live_session_semantics_no_hints", , drop = FALSE]
  generic <- benchmark$results[benchmark$results$condition == "live_session_generic", , drop = FALSE]
  script_first <- benchmark$results[benchmark$results$condition == "script_first_isolated", , drop = FALSE]

  expect_true(all(with_hints$workflow_hint_present))
  expect_true(all(with_hints$semantic_context_present))
  expect_true(any(benchmark$results$base_task_completion == 1 & benchmark$results$task_completion == 0))
  expect_gt(mean(with_hints$task_completion), mean(no_hints$task_completion))
  expect_gt(mean(no_hints$task_completion), mean(generic$task_completion))
  expect_gt(mean(generic$task_completion), mean(script_first$task_completion))
})

test_that("semantic task benchmark writers and plotters produce artifact bundle", {
  skip_if_not(requireNamespace("SummarizedExperiment", quietly = TRUE), "SummarizedExperiment not installed")
  skip_if_not(requireNamespace("S4Vectors", quietly = TRUE), "S4Vectors not installed")
  skip_if_not(requireNamespace("SingleCellExperiment", quietly = TRUE), "SingleCellExperiment not installed")
  skip_if_not(requireNamespace("GenomicRanges", quietly = TRUE), "GenomicRanges not installed")
  skip_if_not(requireNamespace("IRanges", quietly = TRUE), "IRanges not installed")

  benchmark <- benchmark_semantic_tasks(create_default_semantic_task_fixtures(), verbose = FALSE)
  out_dir <- tempfile(pattern = "semantic-task-benchmark-")
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  written <- write_semantic_task_benchmark_results(benchmark, out_dir)
  expect_true(file.exists(written$results_csv))
  expect_true(file.exists(written$by_condition_csv))
  expect_true(file.exists(written$by_category_csv))
  expect_true(file.exists(written$by_scenario_csv))
  expect_true(file.exists(written$comparison_results_csv))
  expect_true(file.exists(written$summary_md))

  plot_path <- file.path(out_dir, "task_completion.png")
  plot_data <- plot_semantic_task_benchmark(benchmark, metric = "task_completion", path = plot_path)
  expect_true(file.exists(plot_path))
  expect_s3_class(plot_data, "data.frame")
  expect_true(all(c("condition", "task_completion") %in% names(plot_data)))
})

test_that("default semantic task benchmark report writes primary metric bundle", {
  skip_if_not(requireNamespace("SummarizedExperiment", quietly = TRUE), "SummarizedExperiment not installed")
  skip_if_not(requireNamespace("S4Vectors", quietly = TRUE), "S4Vectors not installed")
  skip_if_not(requireNamespace("SingleCellExperiment", quietly = TRUE), "SingleCellExperiment not installed")
  skip_if_not(requireNamespace("GenomicRanges", quietly = TRUE), "GenomicRanges not installed")
  skip_if_not(requireNamespace("IRanges", quietly = TRUE), "IRanges not installed")

  out_dir <- tempfile(pattern = "semantic-task-report-")
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  report <- run_default_semantic_task_benchmark_report(out_dir, verbose = FALSE)

  expect_s3_class(report$benchmark, "semantic_task_benchmark_result")
  expect_true(file.exists(report$results_csv))
  expect_true(file.exists(report$by_condition_csv))
  expect_true(file.exists(report$by_category_csv))
  expect_true(file.exists(report$by_scenario_csv))
  expect_true(file.exists(report$comparison_results_csv))
  expect_true(file.exists(report$summary_md))
  expect_true(file.exists(report$task_completion_plot))
  expect_true(file.exists(report$wrong_accessor_plot))
  expect_true(file.exists(report$repair_turns_plot))
  expect_true(file.exists(report$unnecessary_materialization_plot))

  summary_lines <- readLines(report$summary_md, warn = FALSE)
  expect_true(any(grepl("^# Semantic Task Benchmark Summary$", summary_lines)))
  expect_true(any(grepl("^## By Category$", summary_lines)))
  expect_true(any(grepl("^## By Scenario$", summary_lines)))
})

test_that("real semantic task fixtures can be created when packages are installed", {
  skip_if_not(requireNamespace("SummarizedExperiment", quietly = TRUE), "SummarizedExperiment not installed")
  skip_if_not(requireNamespace("S4Vectors", quietly = TRUE), "S4Vectors not installed")
  skip_if_not(requireNamespace("SingleCellExperiment", quietly = TRUE), "SingleCellExperiment not installed")
  skip_if_not(requireNamespace("GenomicRanges", quietly = TRUE), "GenomicRanges not installed")
  skip_if_not(requireNamespace("IRanges", quietly = TRUE), "IRanges not installed")

  fixtures <- create_real_semantic_task_fixtures()
  expect_length(fixtures, 9)
  expect_true(all(vapply(fixtures, function(x) inherits(x, "SemanticTaskFixture"), logical(1))))
})

test_that("real semantic task benchmark report writes artifact bundle", {
  skip_if_not(requireNamespace("SummarizedExperiment", quietly = TRUE), "SummarizedExperiment not installed")
  skip_if_not(requireNamespace("S4Vectors", quietly = TRUE), "S4Vectors not installed")
  skip_if_not(requireNamespace("SingleCellExperiment", quietly = TRUE), "SingleCellExperiment not installed")
  skip_if_not(requireNamespace("GenomicRanges", quietly = TRUE), "GenomicRanges not installed")
  skip_if_not(requireNamespace("IRanges", quietly = TRUE), "IRanges not installed")

  out_dir <- tempfile(pattern = "semantic-task-real-report-")
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  report <- run_real_semantic_task_benchmark_report(out_dir, verbose = FALSE)
  expect_s3_class(report$benchmark, "semantic_task_benchmark_result")
  expect_true(file.exists(report$results_csv))
  expect_true(file.exists(report$summary_md))
  expect_true(file.exists(report$task_completion_plot))
})

test_that("synthetic vs real semantic task benchmark comparison artifacts can be produced", {
  skip_if_not(requireNamespace("SummarizedExperiment", quietly = TRUE), "SummarizedExperiment not installed")
  skip_if_not(requireNamespace("S4Vectors", quietly = TRUE), "S4Vectors not installed")
  skip_if_not(requireNamespace("SingleCellExperiment", quietly = TRUE), "SingleCellExperiment not installed")
  skip_if_not(requireNamespace("GenomicRanges", quietly = TRUE), "GenomicRanges not installed")
  skip_if_not(requireNamespace("IRanges", quietly = TRUE), "IRanges not installed")

  out_dir <- tempfile(pattern = "semantic-task-compare-")
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  report <- freeze_synthetic_vs_real_semantic_task_benchmark(out_dir, verbose = FALSE)
  expect_s3_class(report$comparison, "data.frame")
  expect_true(file.exists(report$comparison_csv))
  expect_true(file.exists(report$comparison_plot))
  expect_true(file.exists(report$comparison_summary))
  expect_true(all(c("synthetic", "real") %in% unique(report$comparison$benchmark_set)))
})
