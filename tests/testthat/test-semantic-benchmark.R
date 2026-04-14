if (!exists("create_semantic_adapter_registry", envir = asNamespace("aisdk"), inherits = FALSE)) {
  testthat::skip("installed aisdk lacks semantic registry split API; load current aisdk source or install newer core")
}

test_that("default semantic planning fixtures are created", {
  fixtures <- create_default_semantic_planning_fixtures()

  expect_length(fixtures, 3)
  expect_true(all(vapply(fixtures, function(x) inherits(x, "SemanticPlanningFixture"), logical(1))))

  labels <- vapply(fixtures, function(x) x$label, character(1))
  expect_true("summarized-experiment-fixture" %in% labels)
  expect_true("single-cell-experiment-fixture" %in% labels)
  expect_true("granges-fixture" %in% labels)
})

test_that("semantic planning benchmark runs on default fixtures", {
  fixtures <- create_default_semantic_planning_fixtures()
  benchmark <- benchmark_semantic_planning(fixtures, verbose = FALSE)

  expect_s3_class(benchmark, "semantic_benchmark_result")
  expect_equal(nrow(benchmark$results), 6)
  expect_true(all(c("with_semantics", "generic_only") %in% benchmark$results$condition))
  expect_true(all(c("n_objects", "n_hint_objects", "hint_coverage") %in% names(benchmark$results)))
  expect_true(all(c("scenario", "expected_classes", "expected_adapters", "expected_hint_presence") %in% names(benchmark$results)))
  expect_true(all(benchmark$results$expected_hint_presence[benchmark$results$condition == "with_semantics"]))
  expect_true(all(!benchmark$results$expected_hint_presence[benchmark$results$condition == "generic_only"]))
  expect_equal(sort(unique(benchmark$results$category)), sort(c("summarized_experiment", "single_cell_experiment", "granges")))
  expect_equal(sort(unique(benchmark$results$scenario)), sort(c("bulk_rna_seq", "scRNA_seq_qc", "peak_annotation")))

  with_semantics <- benchmark$results[benchmark$results$condition == "with_semantics", , drop = FALSE]
  generic_only <- benchmark$results[benchmark$results$condition == "generic_only", , drop = FALSE]

  expect_true(all(with_semantics$n_objects == 1))
  expect_true(all(with_semantics$n_hint_objects == 1))
  expect_true(all(with_semantics$workflow_hint_present))

  expect_true(all(generic_only$n_objects == 1))
  expect_true(all(generic_only$n_hint_objects == 0))
  expect_true(all(!generic_only$workflow_hint_present))
})

test_that("benchmark summary aggregates by category", {
  fixtures <- create_default_semantic_planning_fixtures()
  benchmark <- benchmark_semantic_planning(fixtures, verbose = FALSE)

  expect_s3_class(benchmark$category_summary, "data.frame")
  expect_true(all(c("category", "n_objects", "n_hint_objects", "hint_coverage") %in% names(benchmark$category_summary)))
  expect_equal(sort(benchmark$category_summary$category), sort(c("granges", "single_cell_experiment", "summarized_experiment")))
})

test_that("semantic benchmark helpers export flat results and plotting data", {
  fixtures <- create_default_semantic_planning_fixtures()
  benchmark <- benchmark_semantic_planning(fixtures, verbose = FALSE)

  flat <- as.data.frame.semantic_benchmark_result(benchmark)
  expect_s3_class(flat, "data.frame")
  expect_equal(nrow(flat), 6)
  expect_true(all(c("label", "condition", "hint_coverage") %in% names(flat)))

  out_csv <- tempfile(fileext = ".csv")
  on.exit(unlink(out_csv), add = TRUE)
  written <- write_semantic_benchmark_results(benchmark, out_csv)
  expect_true(file.exists(out_csv))
  expect_equal(normalizePath(out_csv, winslash = "/", mustWork = FALSE), written)

  plot_data <- plot_semantic_benchmark(benchmark, metric = "hint_coverage")
  expect_s3_class(plot_data, "data.frame")
  expect_true(all(c("condition", "hint_coverage") %in% names(plot_data)))
})

test_that("default semantic benchmark report writes artifact bundle", {
  out_dir <- tempfile(pattern = "semantic-benchmark-")
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  report <- run_default_semantic_benchmark_report(out_dir, verbose = FALSE)

  expect_s3_class(report$benchmark, "semantic_benchmark_result")
  expect_true(file.exists(report$results_csv))
  expect_true(file.exists(report$by_condition_csv))
  expect_true(file.exists(report$plot))
  expect_true(file.exists(report$comparison_plot))
  expect_true(file.exists(report$summary_md))

  summary_lines <- readLines(report$summary_md, warn = FALSE)
  expect_true(any(grepl("^# Semantic Benchmark Summary$", summary_lines)))
  expect_true(any(grepl("v1 planning-trace benchmark", summary_lines, fixed = TRUE)))
  expect_true(any(grepl("^## By Category", summary_lines)))
})

test_that("real-package semantic fixtures can be created when packages are installed", {
  skip_if_not(requireNamespace("SummarizedExperiment", quietly = TRUE), "SummarizedExperiment not installed")
  skip_if_not(requireNamespace("SingleCellExperiment", quietly = TRUE), "SingleCellExperiment not installed")
  skip_if_not(requireNamespace("GenomicRanges", quietly = TRUE), "GenomicRanges not installed")
  skip_if_not(requireNamespace("IRanges", quietly = TRUE), "IRanges not installed")

  fixtures <- create_real_semantic_planning_fixtures()
  expect_length(fixtures, 3)
  expect_true(all(vapply(fixtures, function(x) inherits(x, "SemanticPlanningFixture"), logical(1))))
})

test_that("comparison plotting helper returns plotting data", {
  fixtures <- create_default_semantic_planning_fixtures()
  benchmark <- benchmark_semantic_planning(fixtures, verbose = FALSE)

  plot_data <- plot_semantic_benchmark_comparison(benchmark, metric = "hint_coverage")
  expect_s3_class(plot_data, "data.frame")
  expect_true(all(c("label", "condition", "hint_coverage") %in% names(plot_data)))
})

test_that("synthetic vs real semantic benchmark comparison artifacts can be produced", {
  skip_if_not(requireNamespace("SummarizedExperiment", quietly = TRUE), "SummarizedExperiment not installed")
  skip_if_not(requireNamespace("SingleCellExperiment", quietly = TRUE), "SingleCellExperiment not installed")
  skip_if_not(requireNamespace("GenomicRanges", quietly = TRUE), "GenomicRanges not installed")
  skip_if_not(requireNamespace("IRanges", quietly = TRUE), "IRanges not installed")

  out_dir <- tempfile(pattern = "semantic-benchmark-compare-")
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  report <- freeze_synthetic_vs_real_semantic_benchmark(out_dir, verbose = FALSE)
  expect_s3_class(report$comparison, "data.frame")
  expect_true(file.exists(report$comparison_csv))
  expect_true(file.exists(report$comparison_plot))
  expect_true(file.exists(report$comparison_summary))
  expect_true(all(c("synthetic", "real") %in% unique(report$comparison$benchmark_set)))
})
