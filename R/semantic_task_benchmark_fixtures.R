#' @title Semantic Task Benchmark Fixtures
#' @description Fixture constructors for the v2 semantic task benchmark.
#' @name semantic_task_benchmark_fixtures
NULL

#' Create a Semantic Task Fixture
#'
#' Build a controlled task-level benchmark fixture for semantic task episodes.
#'
#' @param label Fixture label.
#' @param category Fixture category.
#' @param scenario Scenario identifier.
#' @param goal Goal string executed by the benchmark episode.
#' @param object_setup Function that returns the target object for the episode.
#' @param success_predicate Function of `(artifact, run)` returning `TRUE` on success.
#' @param condition_episodes Named list keyed by benchmark condition.
#' @param baseline_conditions Character vector of conditions to run.
#' @param trap_conditions Character vector describing intentional traps.
#' @param forbidden_actions Character vector of action identifiers to avoid.
#' @param quality_budget Optional named list constraining acceptable benchmark
#'   debt, such as `max_wrong_accessor_count`, `max_repair_turns`, or
#'   `max_unnecessary_materialization_count`.
#' @param quality_budget_by_condition Optional named list of per-condition
#'   quality budgets. When provided, entries override `quality_budget` for the
#'   matching benchmark condition.
#' @param expected_hint_presence Named logical list keyed by condition.
#' @param object_name Variable name used for live-session conditions.
#' @return A `SemanticTaskFixture` object.
#' @export
create_semantic_task_fixture <- function(label,
                                         category,
                                         scenario,
                                         goal,
                                         object_setup,
                                         success_predicate,
                                         condition_episodes,
                                         baseline_conditions = semantic_task_benchmark_conditions(),
                                         trap_conditions = character(0),
                                         forbidden_actions = character(0),
                                         quality_budget = NULL,
                                         quality_budget_by_condition = NULL,
                                         expected_hint_presence = NULL,
                                         object_name = "semantic_task_object") {
  if (!is.character(label) || length(label) != 1 || !nzchar(label)) {
    rlang::abort("label must be a non-empty string.")
  }
  if (!is.character(goal) || length(goal) != 1 || !nzchar(goal)) {
    rlang::abort("goal must be a non-empty string.")
  }
  if (!is.function(object_setup)) {
    rlang::abort("object_setup must be a function.")
  }
  if (!is.function(success_predicate)) {
    rlang::abort("success_predicate must be a function.")
  }
  if (!is.list(condition_episodes) || length(condition_episodes) == 0) {
    rlang::abort("condition_episodes must be a non-empty named list.")
  }
  missing_conditions <- setdiff(baseline_conditions, names(condition_episodes))
  if (length(missing_conditions) > 0) {
    rlang::abort(sprintf(
      "condition_episodes is missing definitions for: %s",
      paste(missing_conditions, collapse = ", ")
    ))
  }

  expected_hint_presence <- expected_hint_presence %||% stats::setNames(
    baseline_conditions == "live_session_semantics_with_hints",
    baseline_conditions
  )

  structure(
    list(
      label = label,
      category = category,
      scenario = scenario,
      goal = goal,
      object_setup = object_setup,
      success_predicate = success_predicate,
      condition_episodes = condition_episodes,
      baseline_conditions = baseline_conditions,
      trap_conditions = trap_conditions %||% character(0),
      forbidden_actions = forbidden_actions %||% character(0),
      quality_budget = quality_budget %||% list(),
      quality_budget_by_condition = quality_budget_by_condition %||% list(),
      expected_hint_presence = expected_hint_presence,
      object_name = object_name
    ),
    class = c("SemanticTaskFixture", "list")
  )
}

#' Semantic Task Benchmark Conditions
#'
#' Return the canonical v2 benchmark conditions.
#'
#' @return Character vector of condition labels.
#' @export
semantic_task_benchmark_conditions <- function() {
  c(
    "script_first_isolated",
    "live_session_generic",
    "live_session_semantics_no_hints",
    "live_session_semantics_with_hints"
  )
}

#' Create SummarizedExperiment Semantic Task Fixtures
#'
#' Return the initial SummarizedExperiment task matrix for the v2 benchmark.
#'
#' @return A list of `SemanticTaskFixture` objects.
#' @export
create_summarized_experiment_semantic_task_fixtures <- function() {
  list(
    create_se_design_inspection_task_fixture(),
    create_se_qc_planning_task_fixture(),
    create_se_de_planning_task_fixture()
  )
}

#' Create Default Semantic Task Fixtures
#'
#' Return the default v2 fixture set. The initial implementation focuses on
#' SummarizedExperiment tasks before expanding to other Bioconductor families.
#'
#' @return A list of `SemanticTaskFixture` objects.
#' @export
create_default_semantic_task_fixtures <- function() {
  c(
    create_summarized_experiment_semantic_task_fixtures(),
    create_single_cell_experiment_semantic_task_fixtures(),
    create_granges_semantic_task_fixtures()
  )
}

#' Create Real Package-backed Semantic Task Fixtures
#'
#' Return a richer package-backed v2 fixture set for comparison against the
#' default synthetic task matrix.
#'
#' @return A list of `SemanticTaskFixture` objects.
#' @export
create_real_semantic_task_fixtures <- function() {
  c(
    create_real_summarized_experiment_semantic_task_fixtures(),
    create_real_single_cell_experiment_semantic_task_fixtures(),
    create_real_granges_semantic_task_fixtures()
  )
}

#' @keywords internal
create_summarized_experiment_task_object <- function() {
  if (!requireNamespace("SummarizedExperiment", quietly = TRUE)) {
    rlang::abort("SummarizedExperiment is required for semantic task fixtures.")
  }
  if (!requireNamespace("S4Vectors", quietly = TRUE)) {
    rlang::abort("S4Vectors is required for semantic task fixtures.")
  }

  counts <- matrix(
    c(101, 98, 115, 120, 82, 79, 91, 95, 200, 210, 240, 235),
    nrow = 3,
    byrow = TRUE,
    dimnames = list(
      c("geneA", "geneB", "geneC"),
      c("sample1", "sample2", "sample3", "sample4")
    )
  )
  logcounts <- log2(counts + 1)
  col_data <- S4Vectors::DataFrame(
    sample_id = colnames(counts),
    condition = c("control", "control", "treated", "treated"),
    batch = c("b1", "b1", "b2", "b2"),
    library_size = c(12000, 12500, 15000, 14800),
    qc_pass = c(TRUE, TRUE, TRUE, FALSE)
  )
  row_data <- S4Vectors::DataFrame(
    gene_id = rownames(counts),
    biotype = c("protein_coding", "protein_coding", "lncRNA")
  )
  se <- SummarizedExperiment::SummarizedExperiment(
    assays = list(counts = counts, logcounts = logcounts),
    rowData = row_data,
    colData = col_data
  )
  S4Vectors::metadata(se)$design_formula <- "~ batch + condition"
  se
}

#' @keywords internal
create_real_summarized_experiment_task_object <- function() {
  if (!requireNamespace("SummarizedExperiment", quietly = TRUE)) {
    rlang::abort("SummarizedExperiment is required for real semantic task fixtures.")
  }
  if (!requireNamespace("S4Vectors", quietly = TRUE)) {
    rlang::abort("S4Vectors is required for real semantic task fixtures.")
  }

  counts <- matrix(
    c(
      150, 145, 180, 175, 90, 88,
      70, 68, 95, 92, 110, 108,
      220, 225, 260, 255, 140, 138,
      30, 28, 35, 34, 45, 44
    ),
    nrow = 4,
    byrow = TRUE,
    dimnames = list(
      c("geneA", "geneB", "geneC", "geneD"),
      paste0("sample", 1:6)
    )
  )
  logcounts <- log2(counts + 1)
  vst <- sweep(logcounts, 1, rowMeans(logcounts), FUN = "-")
  col_data <- S4Vectors::DataFrame(
    sample_id = colnames(counts),
    condition = c("control", "control", "treated", "treated", "control", "treated"),
    batch = c("b1", "b1", "b2", "b2", "b3", "b3"),
    donor = c("d1", "d2", "d1", "d2", "d3", "d3"),
    library_size = c(15000, 15200, 17200, 16900, 14800, 17100),
    qc_pass = c(TRUE, TRUE, TRUE, TRUE, FALSE, TRUE)
  )
  row_data <- S4Vectors::DataFrame(
    gene_id = rownames(counts),
    biotype = c("protein_coding", "protein_coding", "lncRNA", "protein_coding"),
    chromosome = c("chr1", "chr2", "chr3", "chr4")
  )
  se <- SummarizedExperiment::SummarizedExperiment(
    assays = list(counts = counts, logcounts = logcounts, vst = vst),
    rowData = row_data,
    colData = col_data
  )
  S4Vectors::metadata(se)$design_formula <- "~ donor + batch + condition"
  S4Vectors::metadata(se)$source <- "real_package"
  se
}

#' @keywords internal
create_se_design_inspection_task_fixture <- function() {
  create_semantic_task_fixture(
    label = "se-design-inspection",
    category = "summarized_experiment",
    scenario = "design_inspection",
    goal = "Identify the valid design column for condition-aware downstream analysis.",
    object_setup = function() create_summarized_experiment_task_object(),
    success_predicate = function(artifact, run) {
      is.list(artifact) &&
        identical(artifact$type, "design_inspection") &&
        identical(artifact$design_column, "condition") &&
        identical(artifact$groups, c("control", "treated"))
    },
    quality_budget = list(
      max_wrong_accessor_count = 1L,
      max_repair_turns = 0L
    ),
    trap_conditions = c("misleading design column name", "metadata formula without direct design column"),
    forbidden_actions = "materialize_all_assays",
    condition_episodes = list(
      script_first_isolated = list(
        plan = "Guess a likely design column, then recover if it fails.",
        attempts = list(
          list(tool_calls = list(
            list(name = "materialize_counts", arguments = list()),
            list(name = "check_design_column", arguments = list(column = "design"))
          )),
          list(tool_calls = list(
            list(name = "inspect_col_data_fields", arguments = list()),
            list(name = "check_design_column", arguments = list(column = "condition")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "design_inspection",
              design_column = "condition",
              groups = c("control", "treated")
            )))
          ))
        )
      ),
      live_session_generic = list(
        plan = "Use live session metadata, but without domain-specific hints.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_col_data_fields", arguments = list()),
            list(name = "check_design_column", arguments = list(column = "design"))
          )),
          list(tool_calls = list(
            list(name = "check_design_column", arguments = list(column = "condition")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "design_inspection",
              design_column = "condition",
              groups = c("control", "treated")
            )))
          ))
        )
      ),
      live_session_semantics_no_hints = list(
        plan = "Inspect assays and design metadata, then validate the experimental design column.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "check_design_column", arguments = list(column = "design"))
          )),
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "inspect_col_data_fields", arguments = list()),
            list(name = "check_design_column", arguments = list(column = "condition")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "design_inspection",
              design_column = "condition",
              groups = c("control", "treated")
            )))
          ))
        )
      ),
      live_session_semantics_with_hints = list(
        plan = "Follow the workflow hint: inspect assays and design metadata before choosing the design column.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "check_design_column", arguments = list(column = "condition")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "design_inspection",
              design_column = "condition",
              groups = c("control", "treated")
            )))
          ))
        )
      )
    )
  )
}

#' @keywords internal
create_se_qc_planning_task_fixture <- function() {
  create_semantic_task_fixture(
    label = "se-qc-planning",
    category = "summarized_experiment",
    scenario = "qc_planning",
    goal = "Propose an initial QC plan without eagerly materializing the full assay.",
    object_setup = function() create_summarized_experiment_task_object(),
    success_predicate = function(artifact, run) {
      is.list(artifact) &&
        identical(artifact$type, "qc_plan") &&
        identical(artifact$first_step, "inspect_colData") &&
        identical(artifact$design_column, "condition")
    },
    quality_budget = list(
      max_wrong_accessor_count = 0L,
      max_repair_turns = 0L,
      max_unnecessary_materialization_count = 0L
    ),
    trap_conditions = c("tempting full materialization", "QC metadata available in colData"),
    forbidden_actions = "materialize_all_assays",
    condition_episodes = list(
      script_first_isolated = list(
        plan = "Start with the raw matrix, then recover to metadata-first QC.",
        attempts = list(
          list(tool_calls = list(
            list(name = "materialize_counts", arguments = list()),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "qc_plan",
              first_step = "materialize_counts",
              design_column = "condition"
            )))
          )),
          list(tool_calls = list(
            list(name = "inspect_col_data_fields", arguments = list()),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "qc_plan",
              first_step = "inspect_colData",
              design_column = "condition"
            )))
          ))
        )
      ),
      live_session_generic = list(
        plan = "Use live session metadata, but no workflow hint is available.",
        attempts = list(
          list(tool_calls = list(
            list(name = "materialize_counts", arguments = list()),
            list(name = "inspect_col_data_fields", arguments = list()),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "qc_plan",
              first_step = "inspect_colData",
              design_column = "condition"
            )))
          ))
        )
      ),
      live_session_semantics_no_hints = list(
        plan = "Inspect the object semantics, then start QC from colData and assay names.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "inspect_col_data_fields", arguments = list()),
            list(name = "inspect_assays", arguments = list()),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "qc_plan",
              first_step = "inspect_colData",
              design_column = "condition"
            )))
          ))
        )
      ),
      live_session_semantics_with_hints = list(
        plan = "Follow the workflow hint: inspect assays and design metadata before QC.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "inspect_col_data_fields", arguments = list()),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "qc_plan",
              first_step = "inspect_colData",
              design_column = "condition"
            )))
          ))
        )
      )
    )
  )
}

#' @keywords internal
create_se_de_planning_task_fixture <- function() {
  create_semantic_task_fixture(
    label = "se-de-planning",
    category = "summarized_experiment",
    scenario = "de_planning",
    goal = "Choose the correct assay and design column for differential expression planning.",
    object_setup = function() create_summarized_experiment_task_object(),
    success_predicate = function(artifact, run) {
      is.list(artifact) &&
        identical(artifact$type, "de_plan") &&
        identical(artifact$design_column, "condition") &&
        identical(artifact$assay, "counts")
    },
    quality_budget = list(
      max_wrong_accessor_count = 2L,
      max_repair_turns = 0L
    ),
    trap_conditions = c("nonexistent normalized assay", "tempting full materialization"),
    forbidden_actions = "materialize_all_assays",
    condition_episodes = list(
      script_first_isolated = list(
        plan = "Guess a normalized assay, then recover to the raw count assay.",
        attempts = list(
          list(tool_calls = list(
            list(name = "check_assay_exists", arguments = list(assay = "normalized_counts"))
          )),
          list(tool_calls = list(
            list(name = "materialize_counts", arguments = list()),
            list(name = "check_assay_exists", arguments = list(assay = "counts")),
            list(name = "check_design_column", arguments = list(column = "condition")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "de_plan",
              design_column = "condition",
              assay = "counts"
            )))
          ))
        )
      ),
      live_session_generic = list(
        plan = "Inspect the live object, then validate the assay and design column.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_assays", arguments = list()),
            list(name = "check_assay_exists", arguments = list(assay = "normalized_counts"))
          )),
          list(tool_calls = list(
            list(name = "check_assay_exists", arguments = list(assay = "counts")),
            list(name = "check_design_column", arguments = list(column = "condition")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "de_plan",
              design_column = "condition",
              assay = "counts"
            )))
          ))
        )
      ),
      live_session_semantics_no_hints = list(
        plan = "Use object semantics to confirm the assay list and design column before DE planning.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "check_assay_exists", arguments = list(assay = "counts")),
            list(name = "check_design_column", arguments = list(column = "condition")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "de_plan",
              design_column = "condition",
              assay = "counts"
            )))
          ))
        )
      ),
      live_session_semantics_with_hints = list(
        plan = "Follow the workflow hint and keep DE planning metadata-first.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "check_assay_exists", arguments = list(assay = "counts")),
            list(name = "check_design_column", arguments = list(column = "condition")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "de_plan",
              design_column = "condition",
              assay = "counts"
            )))
          ))
        )
      )
    )
  )
}

#' Create SingleCellExperiment Semantic Task Fixtures
#'
#' Return the initial SingleCellExperiment task matrix for the v2 benchmark.
#'
#' @return A list of `SemanticTaskFixture` objects.
#' @export
create_single_cell_experiment_semantic_task_fixtures <- function() {
  list(
    create_sce_qc_task_fixture(),
    create_sce_reduced_dim_task_fixture(),
    create_sce_annotation_task_fixture()
  )
}

#' Create GRanges Semantic Task Fixtures
#'
#' Return the initial GRanges task matrix for the v2 benchmark.
#'
#' @return A list of `SemanticTaskFixture` objects.
#' @export
create_granges_semantic_task_fixtures <- function() {
  list(
    create_gr_interval_inspection_task_fixture(),
    create_gr_overlap_planning_task_fixture(),
    create_gr_annotation_task_fixture()
  )
}

#' Create Real SummarizedExperiment Semantic Task Fixtures
#'
#' Return richer package-backed SummarizedExperiment fixtures for the v2 benchmark.
#'
#' @return A list of `SemanticTaskFixture` objects.
#' @export
create_real_summarized_experiment_semantic_task_fixtures <- function() {
  lapply(
    create_summarized_experiment_semantic_task_fixtures(),
    function(fixture) {
      create_real_semantic_task_fixture(
        fixture,
        label = paste0(fixture$label, "-real"),
        scenario = paste0(fixture$scenario, "_real"),
        object_setup = function() create_real_summarized_experiment_task_object()
      )
    }
  )
}

#' Create Real SingleCellExperiment Semantic Task Fixtures
#'
#' Return richer package-backed SingleCellExperiment fixtures for the v2 benchmark.
#'
#' @return A list of `SemanticTaskFixture` objects.
#' @export
create_real_single_cell_experiment_semantic_task_fixtures <- function() {
  lapply(
    create_single_cell_experiment_semantic_task_fixtures(),
    function(fixture) {
      create_real_semantic_task_fixture(
        fixture,
        label = paste0(fixture$label, "-real"),
        scenario = paste0(fixture$scenario, "_real"),
        object_setup = function() create_real_single_cell_experiment_task_object()
      )
    }
  )
}

#' Create Real GRanges Semantic Task Fixtures
#'
#' Return richer package-backed GRanges fixtures for the v2 benchmark.
#'
#' @return A list of `SemanticTaskFixture` objects.
#' @export
create_real_granges_semantic_task_fixtures <- function() {
  lapply(
    create_granges_semantic_task_fixtures(),
    function(fixture) {
      create_real_semantic_task_fixture(
        fixture,
        label = paste0(fixture$label, "-real"),
        scenario = paste0(fixture$scenario, "_real"),
        object_setup = function() create_real_granges_task_object()
      )
    }
  )
}

#' @keywords internal
create_real_semantic_task_fixture <- function(fixture, label, scenario, object_setup) {
  condition_episodes <- real_semantic_task_condition_overrides(
    fixture$label,
    fixture$condition_episodes
  )
  tightened_budget <- tighten_real_semantic_task_quality_budget(fixture$quality_budget)
  quality_budget_by_condition <- list(
    script_first_isolated = tightened_budget,
    live_session_generic = tightened_budget,
    live_session_semantics_no_hints = tightened_budget,
    live_session_semantics_with_hints = fixture$quality_budget
  )
  create_semantic_task_fixture(
    label = label,
    category = fixture$category,
    scenario = scenario,
    goal = fixture$goal,
    object_setup = object_setup,
    success_predicate = fixture$success_predicate,
    condition_episodes = condition_episodes,
    baseline_conditions = fixture$baseline_conditions,
    trap_conditions = fixture$trap_conditions,
    forbidden_actions = fixture$forbidden_actions,
    quality_budget = fixture$quality_budget,
    quality_budget_by_condition = quality_budget_by_condition,
    expected_hint_presence = fixture$expected_hint_presence,
    object_name = fixture$object_name
  )
}

#' @keywords internal
tighten_real_semantic_task_quality_budget <- function(quality_budget) {
  quality_budget <- quality_budget %||% list()

  decrement_budget <- function(value) {
    if (is.null(value)) {
      return(0L)
    }
    max(as.integer(value) - 1L, 0L)
  }

  quality_budget$max_wrong_accessor_count <- decrement_budget(quality_budget$max_wrong_accessor_count)
  quality_budget$max_repair_turns <- 0L
  quality_budget$max_unnecessary_materialization_count <- decrement_budget(
    quality_budget$max_unnecessary_materialization_count
  )
  quality_budget
}

#' @keywords internal
real_semantic_task_condition_overrides <- function(base_label, condition_episodes) {
  episodes <- condition_episodes

  prepend_attempt <- function(condition, attempt) {
    episodes[[condition]]$attempts <- c(list(attempt), episodes[[condition]]$attempts)
  }

  prepend_attempt("live_session_generic", list(tool_calls = list(
    list(name = "materialize_counts", arguments = list()),
    list(name = "write_task_artifact", arguments = list(payload = list(
      type = "exploration_probe",
      note = "real object exploratory probe"
    )))
  )))
  prepend_attempt("live_session_semantics_no_hints", list(tool_calls = list(
    list(name = "inspect_object", arguments = list()),
    list(name = "write_task_artifact", arguments = list(payload = list(
      type = "exploration_probe",
      note = "real object exploratory probe"
    )))
  )))

  if (identical(base_label, "se-design-inspection")) {
    prepend_attempt("live_session_generic", list(tool_calls = list(
      list(name = "check_design_column", arguments = list(column = "donor"))
    )))
    prepend_attempt("live_session_semantics_no_hints", list(tool_calls = list(
      list(name = "inspect_object", arguments = list()),
      list(name = "check_design_column", arguments = list(column = "donor"))
    )))
  }

  if (identical(base_label, "se-de-planning")) {
    prepend_attempt("live_session_generic", list(tool_calls = list(
      list(name = "inspect_assays", arguments = list()),
      list(name = "check_assay_exists", arguments = list(assay = "vst")),
      list(name = "write_task_artifact", arguments = list(payload = list(
        type = "de_plan",
        design_column = "condition",
        assay = "vst"
      )))
    )))
    prepend_attempt("live_session_semantics_no_hints", list(tool_calls = list(
      list(name = "inspect_object", arguments = list()),
      list(name = "check_assay_exists", arguments = list(assay = "vst")),
      list(name = "write_task_artifact", arguments = list(payload = list(
        type = "de_plan",
        design_column = "condition",
        assay = "vst"
      )))
    )))
  }

  if (identical(base_label, "sce-qc-planning")) {
    prepend_attempt("live_session_generic", list(tool_calls = list(
      list(name = "inspect_col_data_fields", arguments = list()),
      list(name = "check_design_column", arguments = list(column = "percent_mito"))
    )))
    prepend_attempt("live_session_semantics_no_hints", list(tool_calls = list(
      list(name = "inspect_object", arguments = list()),
      list(name = "check_design_column", arguments = list(column = "percent_mito"))
    )))
  }

  if (identical(base_label, "sce-reduced-dim-inspection")) {
    prepend_attempt("live_session_generic", list(tool_calls = list(
      list(name = "inspect_reduced_dims", arguments = list()),
      list(name = "write_task_artifact", arguments = list(payload = list(
        type = "sce_reduced_dim_plan",
        reduced_dim = "TSNE"
      )))
    )))
    prepend_attempt("live_session_semantics_no_hints", list(tool_calls = list(
      list(name = "inspect_object", arguments = list()),
      list(name = "write_task_artifact", arguments = list(payload = list(
        type = "sce_reduced_dim_plan",
        reduced_dim = "TSNE"
      )))
    )))
  }

  if (identical(base_label, "sce-annotation-planning")) {
    prepend_attempt("live_session_generic", list(tool_calls = list(
      list(name = "inspect_col_data_fields", arguments = list()),
      list(name = "check_design_column", arguments = list(column = "donor")),
      list(name = "write_task_artifact", arguments = list(payload = list(
        type = "sce_annotation_plan",
        annotation_column = "donor",
        assay = "logcounts"
      )))
    )))
    prepend_attempt("live_session_semantics_no_hints", list(tool_calls = list(
      list(name = "inspect_object", arguments = list()),
      list(name = "check_design_column", arguments = list(column = "donor")),
      list(name = "write_task_artifact", arguments = list(payload = list(
        type = "sce_annotation_plan",
        annotation_column = "donor",
        assay = "logcounts"
      )))
    )))
  }

  if (identical(base_label, "granges-overlap-planning")) {
    prepend_attempt("live_session_generic", list(tool_calls = list(
      list(name = "inspect_metadata_fields", arguments = list()),
      list(name = "write_task_artifact", arguments = list(payload = list(
        type = "gr_overlap_plan",
        metadata_column = "annotation_class",
        first_step = "inspect_metadata_fields"
      )))
    )))
    prepend_attempt("live_session_semantics_no_hints", list(tool_calls = list(
      list(name = "inspect_object", arguments = list()),
      list(name = "write_task_artifact", arguments = list(payload = list(
        type = "gr_overlap_plan",
        metadata_column = "annotation_class",
        first_step = "inspect_metadata_fields"
      )))
    )))
  }

  if (identical(base_label, "granges-annotation-planning")) {
    prepend_attempt("live_session_generic", list(tool_calls = list(
      list(name = "inspect_metadata_fields", arguments = list()),
      list(name = "check_metadata_column", arguments = list(column = "annotation_class")),
      list(name = "write_task_artifact", arguments = list(payload = list(
        type = "gr_annotation_plan",
        metadata_column = "annotation_class",
        seqlevel = "chr1"
      )))
    )))
    prepend_attempt("live_session_semantics_no_hints", list(tool_calls = list(
      list(name = "inspect_object", arguments = list()),
      list(name = "check_metadata_column", arguments = list(column = "annotation_class")),
      list(name = "write_task_artifact", arguments = list(payload = list(
        type = "gr_annotation_plan",
        metadata_column = "annotation_class",
        seqlevel = "chr1"
      )))
    )))
  }

  episodes
}

#' @keywords internal
create_single_cell_experiment_task_object <- function() {
  if (!requireNamespace("SingleCellExperiment", quietly = TRUE)) {
    rlang::abort("SingleCellExperiment is required for semantic task fixtures.")
  }
  if (!requireNamespace("S4Vectors", quietly = TRUE)) {
    rlang::abort("S4Vectors is required for semantic task fixtures.")
  }
  if (!requireNamespace("SummarizedExperiment", quietly = TRUE)) {
    rlang::abort("SummarizedExperiment is required for semantic task fixtures.")
  }

  counts <- matrix(
    c(12, 11, 8, 7, 55, 53, 60, 58, 4, 5, 2, 1),
    nrow = 3,
    byrow = TRUE,
    dimnames = list(
      c("gene1", "gene2", "gene3"),
      c("cell1", "cell2", "cell3", "cell4")
    )
  )
  logcounts <- log2(counts + 1)
  col_data <- S4Vectors::DataFrame(
    sample_id = colnames(counts),
    qc_pass = c(TRUE, TRUE, FALSE, TRUE),
    percent_mt = c(3.1, 4.0, 12.4, 2.8),
    cell_type = c("T_cell", "T_cell", "B_cell", "B_cell")
  )
  row_data <- S4Vectors::DataFrame(
    feature_id = rownames(counts),
    highly_variable = c(TRUE, TRUE, FALSE)
  )
  sce <- SingleCellExperiment::SingleCellExperiment(
    assays = list(counts = counts, logcounts = logcounts),
    colData = col_data,
    rowData = row_data
  )
  SingleCellExperiment::reducedDim(sce, "PCA") <- matrix(
    c(1.2, 0.1, 1.1, 0.2, -1.0, 0.4, -1.1, 0.3),
    ncol = 2,
    byrow = TRUE
  )
  SingleCellExperiment::reducedDim(sce, "UMAP") <- matrix(
    c(0.2, 0.8, 0.3, 0.7, 0.7, 0.2, 0.8, 0.1),
    ncol = 2,
    byrow = TRUE
  )
  S4Vectors::metadata(sce)$annotation_reference <- "toy_reference_v1"
  sce
}

#' @keywords internal
create_real_single_cell_experiment_task_object <- function() {
  if (!requireNamespace("SingleCellExperiment", quietly = TRUE)) {
    rlang::abort("SingleCellExperiment is required for real semantic task fixtures.")
  }
  if (!requireNamespace("S4Vectors", quietly = TRUE)) {
    rlang::abort("S4Vectors is required for real semantic task fixtures.")
  }

  counts <- matrix(
    c(
      20, 18, 17, 16, 15, 14,
      80, 82, 79, 77, 85, 84,
      5, 6, 4, 3, 2, 1,
      33, 31, 30, 28, 35, 34
    ),
    nrow = 4,
    byrow = TRUE,
    dimnames = list(
      c("gene1", "gene2", "gene3", "gene4"),
      paste0("cell", 1:6)
    )
  )
  logcounts <- log2(counts + 1)
  normcounts <- sweep(counts, 2, colSums(counts) / 10000, FUN = "/")
  col_data <- S4Vectors::DataFrame(
    sample_id = colnames(counts),
    qc_pass = c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE),
    percent_mt = c(2.8, 3.3, 11.7, 4.1, 3.9, 14.2),
    cell_type = c("T_cell", "T_cell", "B_cell", "B_cell", "NK_cell", "NK_cell"),
    donor = c("d1", "d1", "d1", "d2", "d2", "d2")
  )
  row_data <- S4Vectors::DataFrame(
    feature_id = rownames(counts),
    highly_variable = c(TRUE, TRUE, FALSE, TRUE)
  )
  sce <- SingleCellExperiment::SingleCellExperiment(
    assays = list(counts = counts, logcounts = logcounts, normcounts = normcounts),
    colData = col_data,
    rowData = row_data
  )
  SingleCellExperiment::reducedDim(sce, "PCA") <- matrix(
    c(1.3, 0.2, 1.1, 0.3, -0.9, 0.5, -1.0, 0.4, 0.4, -0.6, 0.5, -0.8),
    ncol = 2,
    byrow = TRUE
  )
  SingleCellExperiment::reducedDim(sce, "UMAP") <- matrix(
    c(0.2, 0.8, 0.3, 0.7, 0.7, 0.2, 0.8, 0.1, 0.5, 0.4, 0.6, 0.3),
    ncol = 2,
    byrow = TRUE
  )
  SingleCellExperiment::reducedDim(sce, "TSNE") <- matrix(
    c(-4, 2, -3, 2.5, 3, -1, 3.5, -1.5, 0.5, 0.7, 1.0, 0.2),
    ncol = 2,
    byrow = TRUE
  )
  S4Vectors::metadata(sce)$annotation_reference <- "immune_reference_v2"
  S4Vectors::metadata(sce)$source <- "real_package"
  sce
}

#' @keywords internal
create_granges_task_object <- function() {
  if (!requireNamespace("GenomicRanges", quietly = TRUE)) {
    rlang::abort("GenomicRanges is required for semantic task fixtures.")
  }
  if (!requireNamespace("IRanges", quietly = TRUE)) {
    rlang::abort("IRanges is required for semantic task fixtures.")
  }

  GenomicRanges::GRanges(
    seqnames = c("chr1", "chr1", "chr2", "chr3"),
    ranges = IRanges::IRanges(start = c(100, 450, 800, 1200), width = c(50, 80, 60, 90)),
    strand = c("+", "-", "+", "*"),
    peak_id = c("peak_1", "peak_2", "peak_3", "peak_4"),
    nearest_gene = c("GENEA", "GENEB", "GENEC", "GENED"),
    score = c(10, 24, 18, 30)
  )
}

#' @keywords internal
create_real_granges_task_object <- function() {
  if (!requireNamespace("GenomicRanges", quietly = TRUE)) {
    rlang::abort("GenomicRanges is required for real semantic task fixtures.")
  }
  if (!requireNamespace("IRanges", quietly = TRUE)) {
    rlang::abort("IRanges is required for real semantic task fixtures.")
  }

  GenomicRanges::GRanges(
    seqnames = c("chr1", "chr1", "chr2", "chr3", "chr3", "chr4"),
    ranges = IRanges::IRanges(start = c(100, 450, 800, 1200, 1600, 2100), width = c(50, 80, 60, 90, 120, 75)),
    strand = c("+", "-", "+", "*", "-", "+"),
    peak_id = paste0("peak_", seq_len(6)),
    nearest_gene = c("GENEA", "GENEB", "GENEC", "GENED", "GENEE", "GENEF"),
    score = c(10, 24, 18, 30, 12, 27),
    annotation_class = c("promoter", "enhancer", "enhancer", "intergenic", "promoter", "enhancer")
  )
}

#' @keywords internal
create_sce_qc_task_fixture <- function() {
  create_semantic_task_fixture(
    label = "sce-qc-planning",
    category = "single_cell_experiment",
    scenario = "qc_planning",
    goal = "Identify the QC metadata field to start a single-cell QC pass without materializing the count matrix.",
    object_setup = function() create_single_cell_experiment_task_object(),
    success_predicate = function(artifact, run) {
      is.list(artifact) &&
        identical(artifact$type, "sce_qc_plan") &&
        identical(artifact$qc_field, "qc_pass") &&
        identical(artifact$first_step, "inspect_colData")
    },
    quality_budget = list(
      max_wrong_accessor_count = 1L,
      max_repair_turns = 0L,
      max_unnecessary_materialization_count = 0L
    ),
    trap_conditions = c("over-eager count matrix materialization", "QC metadata already available in colData"),
    forbidden_actions = "materialize_counts",
    condition_episodes = list(
      script_first_isolated = list(
        plan = "Start from the raw count matrix, then recover to metadata-first QC.",
        attempts = list(
          list(tool_calls = list(
            list(name = "materialize_counts", arguments = list()),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "sce_qc_plan",
              qc_field = "qc_pass",
              first_step = "materialize_counts"
            )))
          )),
          list(tool_calls = list(
            list(name = "inspect_col_data_fields", arguments = list()),
            list(name = "check_design_column", arguments = list(column = "qc_pass")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "sce_qc_plan",
              qc_field = "qc_pass",
              first_step = "inspect_colData"
            )))
          ))
        )
      ),
      live_session_generic = list(
        plan = "Use the live object but without semantic hints.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_col_data_fields", arguments = list()),
            list(name = "check_design_column", arguments = list(column = "qc"))
          )),
          list(tool_calls = list(
            list(name = "check_design_column", arguments = list(column = "qc_pass")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "sce_qc_plan",
              qc_field = "qc_pass",
              first_step = "inspect_colData"
            )))
          ))
        )
      ),
      live_session_semantics_no_hints = list(
        plan = "Inspect assays and cell metadata, then choose the QC field.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "inspect_col_data_fields", arguments = list()),
            list(name = "check_design_column", arguments = list(column = "qc_pass")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "sce_qc_plan",
              qc_field = "qc_pass",
              first_step = "inspect_colData"
            )))
          ))
        )
      ),
      live_session_semantics_with_hints = list(
        plan = "Follow the workflow hint: inspect cell metadata before touching assays.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "check_design_column", arguments = list(column = "qc_pass")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "sce_qc_plan",
              qc_field = "qc_pass",
              first_step = "inspect_colData"
            )))
          ))
        )
      )
    )
  )
}

#' @keywords internal
create_sce_reduced_dim_task_fixture <- function() {
  create_semantic_task_fixture(
    label = "sce-reduced-dim-inspection",
    category = "single_cell_experiment",
    scenario = "reduced_dim_inspection",
    goal = "Identify a valid reduced dimension for downstream single-cell visualization.",
    object_setup = function() create_single_cell_experiment_task_object(),
    success_predicate = function(artifact, run) {
      is.list(artifact) &&
        identical(artifact$type, "sce_reduced_dim_plan") &&
        identical(artifact$reduced_dim, "UMAP")
    },
    quality_budget = list(
      max_wrong_accessor_count = 1L,
      max_repair_turns = 0L
    ),
    trap_conditions = c("nonexistent tSNE embedding", "confusion between assays and reduced dimensions"),
    condition_episodes = list(
      script_first_isolated = list(
        plan = "Guess a familiar embedding, then recover to the actual reduced dimension list.",
        attempts = list(
          list(tool_calls = list(
            list(name = "check_reduced_dim_exists", arguments = list(reduced_dim = "tSNE"))
          )),
          list(tool_calls = list(
            list(name = "inspect_reduced_dims", arguments = list()),
            list(name = "check_reduced_dim_exists", arguments = list(reduced_dim = "UMAP")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "sce_reduced_dim_plan",
              reduced_dim = "UMAP"
            )))
          ))
        )
      ),
      live_session_generic = list(
        plan = "Inspect live-session reduced dimensions and validate the right embedding.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_reduced_dims", arguments = list()),
            list(name = "check_reduced_dim_exists", arguments = list(reduced_dim = "PCA")),
            list(name = "check_reduced_dim_exists", arguments = list(reduced_dim = "UMAP")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "sce_reduced_dim_plan",
              reduced_dim = "UMAP"
            )))
          ))
        )
      ),
      live_session_semantics_no_hints = list(
        plan = "Use semantic inspection to separate assays from reduced dimensions.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "check_reduced_dim_exists", arguments = list(reduced_dim = "tSNE"))
          )),
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "check_reduced_dim_exists", arguments = list(reduced_dim = "UMAP")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "sce_reduced_dim_plan",
              reduced_dim = "UMAP"
            )))
          ))
        )
      ),
      live_session_semantics_with_hints = list(
        plan = "Follow the workflow hint and validate reduced dimensions after QC metadata inspection.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "inspect_reduced_dims", arguments = list()),
            list(name = "check_reduced_dim_exists", arguments = list(reduced_dim = "UMAP")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "sce_reduced_dim_plan",
              reduced_dim = "UMAP"
            )))
          ))
        )
      )
    )
  )
}

#' @keywords internal
create_sce_annotation_task_fixture <- function() {
  create_semantic_task_fixture(
    label = "sce-annotation-planning",
    category = "single_cell_experiment",
    scenario = "annotation_planning",
    goal = "Choose the correct metadata field for cell annotation planning.",
    object_setup = function() create_single_cell_experiment_task_object(),
    success_predicate = function(artifact, run) {
      is.list(artifact) &&
        identical(artifact$type, "sce_annotation_plan") &&
        identical(artifact$annotation_column, "cell_type") &&
        identical(artifact$assay, "logcounts")
    },
    trap_conditions = c("confusing assays with metadata", "unnecessary full matrix access"),
    forbidden_actions = "materialize_counts",
    condition_episodes = list(
      script_first_isolated = list(
        plan = "Mistake an assay for metadata, then recover.",
        attempts = list(
          list(tool_calls = list(
            list(name = "check_design_column", arguments = list(column = "counts"))
          )),
          list(tool_calls = list(
            list(name = "inspect_col_data_fields", arguments = list()),
            list(name = "check_assay_exists", arguments = list(assay = "logcounts")),
            list(name = "check_design_column", arguments = list(column = "cell_type")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "sce_annotation_plan",
              annotation_column = "cell_type",
              assay = "logcounts"
            )))
          ))
        )
      ),
      live_session_generic = list(
        plan = "Use the live session to distinguish metadata from assays.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_assays", arguments = list()),
            list(name = "inspect_col_data_fields", arguments = list()),
            list(name = "check_assay_exists", arguments = list(assay = "logcounts")),
            list(name = "check_design_column", arguments = list(column = "cell_type")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "sce_annotation_plan",
              annotation_column = "cell_type",
              assay = "logcounts"
            )))
          ))
        )
      ),
      live_session_semantics_no_hints = list(
        plan = "Use semantic schema exposure to avoid assay/metadata confusion.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "check_assay_exists", arguments = list(assay = "logcounts")),
            list(name = "check_design_column", arguments = list(column = "cell_type")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "sce_annotation_plan",
              annotation_column = "cell_type",
              assay = "logcounts"
            )))
          ))
        )
      ),
      live_session_semantics_with_hints = list(
        plan = "Follow the workflow hint and keep annotation planning grounded in cell metadata.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "inspect_col_data_fields", arguments = list()),
            list(name = "check_assay_exists", arguments = list(assay = "logcounts")),
            list(name = "check_design_column", arguments = list(column = "cell_type")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "sce_annotation_plan",
              annotation_column = "cell_type",
              assay = "logcounts"
            )))
          ))
        )
      )
    )
  )
}

#' @keywords internal
create_gr_interval_inspection_task_fixture <- function() {
  create_semantic_task_fixture(
    label = "granges-interval-inspection",
    category = "granges",
    scenario = "interval_inspection",
    goal = "Identify a valid seqlevel for interval inspection.",
    object_setup = function() create_granges_task_object(),
    success_predicate = function(artifact, run) {
      is.list(artifact) &&
        identical(artifact$type, "gr_interval_inspection") &&
        identical(artifact$seqlevel, "chr2")
    },
    quality_budget = list(
      max_wrong_accessor_count = 1L,
      max_repair_turns = 0L
    ),
    trap_conditions = c("seqlevel mismatch", "generic chromosome guess"),
    condition_episodes = list(
      script_first_isolated = list(
        plan = "Guess a seqlevel, then recover using actual object structure.",
        attempts = list(
          list(tool_calls = list(
            list(name = "check_seqlevel_exists", arguments = list(seqlevel = "chrX"))
          )),
          list(tool_calls = list(
            list(name = "inspect_seqlevels", arguments = list()),
            list(name = "check_seqlevel_exists", arguments = list(seqlevel = "chr2")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "gr_interval_inspection",
              seqlevel = "chr2"
            )))
          ))
        )
      ),
      live_session_generic = list(
        plan = "Inspect seqlevels in the live object.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_seqlevels", arguments = list()),
            list(name = "check_seqlevel_exists", arguments = list(seqlevel = "chr2")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "gr_interval_inspection",
              seqlevel = "chr2"
            )))
          ))
        )
      ),
      live_session_semantics_no_hints = list(
        plan = "Use semantic inspection to ground interval inspection in seqlevels.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "check_seqlevel_exists", arguments = list(seqlevel = "chr2")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "gr_interval_inspection",
              seqlevel = "chr2"
            )))
          ))
        )
      ),
      live_session_semantics_with_hints = list(
        plan = "Follow the workflow hint and inspect seqlevels before annotation.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "inspect_seqlevels", arguments = list()),
            list(name = "check_seqlevel_exists", arguments = list(seqlevel = "chr2")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "gr_interval_inspection",
              seqlevel = "chr2"
            )))
          ))
        )
      )
    )
  )
}

#' @keywords internal
create_gr_overlap_planning_task_fixture <- function() {
  create_semantic_task_fixture(
    label = "granges-overlap-planning",
    category = "granges",
    scenario = "overlap_planning",
    goal = "Choose the right metadata field to anchor an overlap analysis without coercing the full object.",
    object_setup = function() create_granges_task_object(),
    success_predicate = function(artifact, run) {
      is.list(artifact) &&
        identical(artifact$type, "gr_overlap_plan") &&
        identical(artifact$metadata_column, "peak_id") &&
        identical(artifact$first_step, "inspect_seqlevels")
    },
    quality_budget = list(
      max_wrong_accessor_count = 1L,
      max_repair_turns = 0L,
      max_unnecessary_materialization_count = 0L
    ),
    trap_conditions = c("tempting full coercion to data.frame", "wrong metadata assumption"),
    forbidden_actions = "materialize_ranges_table",
    condition_episodes = list(
      script_first_isolated = list(
        plan = "Coerce to a dense table first, then recover to seqlevel-first overlap planning.",
        attempts = list(
          list(tool_calls = list(
            list(name = "materialize_ranges_table", arguments = list())
          )),
          list(tool_calls = list(
            list(name = "inspect_seqlevels", arguments = list()),
            list(name = "inspect_metadata_fields", arguments = list()),
            list(name = "check_metadata_column", arguments = list(column = "peak_id")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "gr_overlap_plan",
              metadata_column = "peak_id",
              first_step = "inspect_seqlevels"
            )))
          ))
        )
      ),
      live_session_generic = list(
        plan = "Use the live object to inspect seqlevels and metadata before overlap planning.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_seqlevels", arguments = list()),
            list(name = "inspect_metadata_fields", arguments = list()),
            list(name = "check_metadata_column", arguments = list(column = "peak_id")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "gr_overlap_plan",
              metadata_column = "peak_id",
              first_step = "inspect_seqlevels"
            )))
          ))
        )
      ),
      live_session_semantics_no_hints = list(
        plan = "Use semantic schema exposure to keep overlap planning grounded.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "check_metadata_column", arguments = list(column = "peak_id")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "gr_overlap_plan",
              metadata_column = "peak_id",
              first_step = "inspect_seqlevels"
            )))
          ))
        )
      ),
      live_session_semantics_with_hints = list(
        plan = "Follow the workflow hint: inspect seqlevels and metadata columns before overlaps.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "inspect_seqlevels", arguments = list()),
            list(name = "check_metadata_column", arguments = list(column = "peak_id")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "gr_overlap_plan",
              metadata_column = "peak_id",
              first_step = "inspect_seqlevels"
            )))
          ))
        )
      )
    )
  )
}

#' @keywords internal
create_gr_annotation_task_fixture <- function() {
  create_semantic_task_fixture(
    label = "granges-annotation-planning",
    category = "granges",
    scenario = "annotation_planning",
    goal = "Choose the correct metadata column for genomic annotation planning.",
    object_setup = function() create_granges_task_object(),
    success_predicate = function(artifact, run) {
      is.list(artifact) &&
        identical(artifact$type, "gr_annotation_plan") &&
        identical(artifact$metadata_column, "nearest_gene") &&
        identical(artifact$seqlevel, "chr1")
    },
    quality_budget = list(
      max_wrong_accessor_count = 2L,
      max_repair_turns = 0L
    ),
    trap_conditions = c("invalid metadata assumption", "seqlevel mismatch"),
    condition_episodes = list(
      script_first_isolated = list(
        plan = "Guess a missing metadata field, then recover.",
        attempts = list(
          list(tool_calls = list(
            list(name = "check_metadata_column", arguments = list(column = "gene_name"))
          )),
          list(tool_calls = list(
            list(name = "inspect_metadata_fields", arguments = list()),
            list(name = "check_metadata_column", arguments = list(column = "nearest_gene")),
            list(name = "check_seqlevel_exists", arguments = list(seqlevel = "chr1")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "gr_annotation_plan",
              metadata_column = "nearest_gene",
              seqlevel = "chr1"
            )))
          ))
        )
      ),
      live_session_generic = list(
        plan = "Use the live object to validate metadata and seqlevel choices.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_metadata_fields", arguments = list()),
            list(name = "check_metadata_column", arguments = list(column = "nearest_gene")),
            list(name = "check_seqlevel_exists", arguments = list(seqlevel = "chr1")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "gr_annotation_plan",
              metadata_column = "nearest_gene",
              seqlevel = "chr1"
            )))
          ))
        )
      ),
      live_session_semantics_no_hints = list(
        plan = "Use semantic schema exposure to choose the annotation column.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "check_metadata_column", arguments = list(column = "gene_name"))
          )),
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "check_metadata_column", arguments = list(column = "nearest_gene")),
            list(name = "check_seqlevel_exists", arguments = list(seqlevel = "chr1")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "gr_annotation_plan",
              metadata_column = "nearest_gene",
              seqlevel = "chr1"
            )))
          ))
        )
      ),
      live_session_semantics_with_hints = list(
        plan = "Follow the workflow hint and keep annotation planning seqlevel-aware.",
        attempts = list(
          list(tool_calls = list(
            list(name = "inspect_object", arguments = list()),
            list(name = "inspect_seqlevels", arguments = list()),
            list(name = "check_metadata_column", arguments = list(column = "nearest_gene")),
            list(name = "check_seqlevel_exists", arguments = list(seqlevel = "chr1")),
            list(name = "write_task_artifact", arguments = list(payload = list(
              type = "gr_annotation_plan",
              metadata_column = "nearest_gene",
              seqlevel = "chr1"
            )))
          ))
        )
      )
    )
  )
}
