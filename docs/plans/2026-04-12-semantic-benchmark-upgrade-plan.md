# Semantic Benchmark Upgrade Implementation Plan

> **For Claude:** REQUIRED SUB-SKILL: Use superpowers:executing-plans to implement this plan task-by-task.

**Goal:** Upgrade the current semantic planning benchmark from a plan-trace sanity check into a task-level biological workflow benchmark that can support stronger method claims and a realistic `Nature Methods` submission path.

**Architecture:** Keep the existing semantic planning benchmark as `v1` and add a new `semantic task benchmark v2` layer. The new layer should preserve the current session-native semantics architecture, but move from `mock planner + ok executor` to `controlled execution episodes` with structured scoring, multiple baselines, and biologically meaningful task matrices. This avoids breaking current paper artifacts while creating a stronger evidence pipeline.

**Tech Stack:** R, testthat, existing `Mission` / `ChatSession` / semantic adapter registry, mission audit log, telemetry hooks, Bioconductor package-backed fixtures, CSV/plot/markdown artifact bundle pipeline.

---

## Recommended Approach

Three paths are available:

1. **Minimal extension**
   Add more planning metrics to the current benchmark.
   Tradeoff: fast, but still too weak for `Nature Methods`.

2. **Controlled task benchmark**
   Add execution episodes, structured task scoring, richer baselines, and biological task matrices while keeping the runtime controlled and attributable.
   Tradeoff: moderate engineering cost, strongest signal-to-noise ratio.
   **Recommended.**

3. **Full open-ended coding benchmark**
   Evaluate unconstrained AI coding over free-form tasks.
   Tradeoff: strongest face validity, but noisy, hard to attribute, and likely to delay the paper substantially.

This plan implements option 2 and preserves option 1 as a fallback and option 3 as future work.

## Target Outcome

At the end of this upgrade, the repo should support two benchmark families:

- `semantic_planning_benchmark_v1`
  - Existing trace-level benchmark
  - Claim: semantic mediation changes planner-visible state

- `semantic_task_benchmark_v2`
  - New task-level benchmark
  - Claim envelope:
    - semantic mediation improves semantic grounding
    - semantic mediation reduces planning/execution failures
    - semantic mediation improves task-level completion on live-session bioinformatics tasks

## Claim Strategy

Do not try to jump directly from v1 to a full “reliability” paper in one move. Split claims into layers:

- **Layer 1**
  - measurable semantic mediation
  - preserved on package-backed objects

- **Layer 2**
  - better grounded task execution
  - lower accessor hallucination burden
  - fewer repair turns
  - lower unnecessary materialization burden

- **Layer 3**
  - end-to-end reliability claim
  - only after v2 produces stable gains across the full task matrix

## Workstreams

Run five workstreams in this order:

1. Instrumentation
2. Benchmark schema redesign
3. Baseline expansion
4. Task matrix implementation
5. Artifact pipeline and paper-facing summaries

## Files To Touch

**Primary runtime and benchmark files**

- Modify: `R/semantic_benchmark.R`
- Modify: `R/mission.R`
- Modify: `R/mission_hooks.R`
- Modify: `R/telemetry.R`
- Modify: `R/semantic_adapter.R`
- Modify: `R/semantic_adapter_bioc.R`

**Possible new benchmark module files**

- Create: `R/semantic_task_benchmark.R`
- Create: `R/semantic_task_benchmark_metrics.R`
- Create: `R/semantic_task_benchmark_fixtures.R`

**Tests**

- Modify: `tests/testthat/test-semantic-benchmark.R`
- Modify: `tests/testthat/test-mission.R`
- Create: `tests/testthat/test-semantic-task-benchmark.R`
- Create: `tests/testthat/test-semantic-task-metrics.R`

**Artifacts and plans**

- Create: `docs/benchmarks/<date>-semantic-task-benchmark-*`
- Keep existing:
  - `docs/benchmarks/2026-04-11-default-semantic-benchmark`
  - `docs/benchmarks/2026-04-12-real-semantic-benchmark`
  - `docs/benchmarks/2026-04-12-synthetic-vs-real-semantic-benchmark`

## Phase 0: Freeze and Branch the Evidence Pipeline

### Task 0.1: Preserve the current v1 benchmark API

**Files:**
- Modify: `R/semantic_benchmark.R`
- Test: `tests/testthat/test-semantic-benchmark.R`

**Step 1:** Keep current functions and artifacts stable.

**Step 2:** Add explicit v1 wording in docs/comments if needed, but do not rename exported functions unless compatibility wrappers are added.

**Step 3:** Add a note in benchmark summary output that current metrics are planning-trace metrics.

**Why:** Do not destroy the current working paper while building v2.

### Task 0.2: Define the v2 benchmark boundary

**Files:**
- Create: `R/semantic_task_benchmark.R`
- Create: `R/semantic_task_benchmark_fixtures.R`
- Create: `R/semantic_task_benchmark_metrics.R`

**Step 1:** Create a new benchmark family instead of overloading `benchmark_semantic_planning()`.

**Step 2:** Keep v2 APIs parallel to v1:
- `create_semantic_task_fixture()`
- `run_semantic_task_fixture()`
- `benchmark_semantic_tasks()`
- `write_semantic_task_benchmark_results()`
- `plot_semantic_task_benchmark()`

**Why:** A clean fork avoids polluting the simple v1 trace benchmark.

## Phase 1: Add Structured Execution Instrumentation

### Task 1.1: Add benchmark event recording to mission execution

**Files:**
- Modify: `R/mission.R`
- Modify: `R/mission_hooks.R`
- Test: `tests/testthat/test-mission.R`

**Step 1:** Add structured mission audit events for:
- planner start
- planner done
- step start
- step success
- step failure
- retry start
- retry success
- mission end

**Step 2:** Ensure events include machine-readable fields:
- `step_id`
- `attempt`
- `error_type`
- `error_message`
- `duration_ms`

**Step 3:** Add tests asserting the new audit fields exist.

**Why:** `repair turns` should come from structured mission events, not text parsing.

### Task 1.2: Add tool-level telemetry suitable for scoring

**Files:**
- Modify: `R/telemetry.R`
- Modify: `R/core_api.R`
- Test: `tests/testthat/test-mission.R`

**Step 1:** Extend tool start/end events to include:
- `tool_name`
- `success`
- `error`
- optional compact argument signature

**Step 2:** Make tool telemetry accessible in-session or auditable from benchmark result objects.

**Step 3:** Add a simple collector path for benchmark runs.

**Why:** `wrong accessor / hallucination rate` and `materialization events` are most defensible when derived from structured tool attempts.

### Task 1.3: Promote safety warnings into measurable benchmark events

**Files:**
- Modify: `R/semantic_adapter.R`
- Modify: `R/semantic_adapter_bioc.R`
- Test: `tests/testthat/test-semantic-task-metrics.R`

**Step 1:** Standardize `validate_action()` outputs so they can be counted.

**Step 2:** Add event emission when an attempted action receives:
- `allow`
- `warn`
- `deny`

**Step 3:** Treat expensive actions such as full count-matrix materialization as measurable warnings.

**Why:** `unnecessary materialization events` should be computed from adapter-level action validation, not guessed from prose.

## Phase 2: Redesign the Benchmark Fixture Schema

### Task 2.1: Create a v2 fixture object with task-level expectations

**Files:**
- Create: `R/semantic_task_benchmark_fixtures.R`
- Test: `tests/testthat/test-semantic-task-benchmark.R`

**Step 1:** Define a fixture schema containing:
- `label`
- `category`
- `scenario`
- `goal`
- `object_setup`
- `baseline_conditions`
- `success_predicate`
- `trap_conditions`
- `forbidden_actions`
- `expected_hint_presence`

**Step 2:** Make `success_predicate` a function over mission/session/audit state.

**Step 3:** Add tests validating fixture construction.

**Why:** v1 fixtures only test semantic presence. v2 fixtures must test biological task completion.

### Task 2.2: Define a benchmark result schema that supports multiple metrics

**Files:**
- Create: `R/semantic_task_benchmark_metrics.R`
- Test: `tests/testthat/test-semantic-task-metrics.R`

**Step 1:** Define scalar metrics:
- `task_completion`
- `wrong_accessor_count`
- `hallucinated_field_count`
- `repair_turns`
- `unnecessary_materialization_count`
- `semantic_context_present`
- `workflow_hint_present`

**Step 2:** Define helper aggregations by:
- condition
- category
- scenario
- benchmark set

**Step 3:** Add CSV-friendly flat result tables.

## Phase 3: Expand the Baselines

### Task 3.1: Implement the four-condition comparison

**Files:**
- Modify: `R/semantic_task_benchmark.R`
- Test: `tests/testthat/test-semantic-task-benchmark.R`

**Step 1:** Replace the current binary condition with four benchmark conditions:

- `script_first_isolated`
- `live_session_generic`
- `live_session_semantics_no_hints`
- `live_session_semantics_with_hints`

**Step 2:** Implement each condition as a concrete registry/session setup:

- `script_first_isolated`
  - no persistent session state
  - no semantic adapter context
  - no workflow hints

- `live_session_generic`
  - persistent session
  - generic adapter only
  - no domain hints

- `live_session_semantics_no_hints`
  - persistent session
  - class-specific semantic adapters
  - workflow hints disabled

- `live_session_semantics_with_hints`
  - persistent session
  - class-specific semantic adapters
  - workflow hints enabled

**Step 3:** Add tests ensuring condition setup differences are real.

**Why:** This isolates the marginal contribution of live state, adapters, and workflow hints separately.

## Phase 4: Build a Real Task Matrix

### Task 4.1: SummarizedExperiment task family

**Files:**
- Create: `R/semantic_task_benchmark_fixtures.R`
- Test: `tests/testthat/test-semantic-task-benchmark.R`

**Step 1:** Add at least three `SummarizedExperiment` tasks:
- design inspection
- QC planning
- differential expression planning

**Step 2:** Add trap variants:
- missing design column
- misleading metadata name
- expensive full materialization temptation

**Step 3:** Define success and failure predicates.

### Task 4.2: SingleCellExperiment task family

**Files:**
- Create: `R/semantic_task_benchmark_fixtures.R`
- Test: `tests/testthat/test-semantic-task-benchmark.R`

**Step 1:** Add at least three `SingleCellExperiment` tasks:
- QC
- reduced-dimension inspection
- annotation planning

**Step 2:** Add trap variants:
- nonexistent reduced dimension
- confusion between assays and metadata
- over-eager full matrix access

### Task 4.3: GRanges task family

**Files:**
- Create: `R/semantic_task_benchmark_fixtures.R`
- Test: `tests/testthat/test-semantic-task-benchmark.R`

**Step 1:** Add at least three `GRanges` tasks:
- interval inspection
- overlap planning
- annotation planning

**Step 2:** Add trap variants:
- seqlevel mismatch
- invalid metadata assumption
- unnecessary coercion/materialization

### Task 4.4: Scale the matrix past protocol sanity-check territory

**Files:**
- Create: `R/semantic_task_benchmark_fixtures.R`
- Test: `tests/testthat/test-semantic-task-benchmark.R`

**Step 1:** Expand from 3 fixtures to a matrix:
- 3 object families
- 3 task types each
- 2-3 trap variants each

**Target minimum:** 18-27 fixture-condition episodes before aggregation.

**Why:** This is the minimum scale where the benchmark stops looking like a protocol check.

## Phase 5: Make the Metrics Defensible

### Task 5.1: Define task completion rate precisely

**Files:**
- Create: `R/semantic_task_benchmark_metrics.R`
- Test: `tests/testthat/test-semantic-task-metrics.R`

**Definition:**
`task_completion = 1` when the mission reaches a correct task-level end state according to fixture-specific success predicates.

**Examples:**
- selected a valid workflow family
- used valid object accessors
- avoided blocked actions
- produced expected artifact or correct plan object

### Task 5.2: Define wrong accessor / hallucination rate precisely

**Files:**
- Create: `R/semantic_task_benchmark_metrics.R`
- Modify: `R/semantic_adapter.R`
- Test: `tests/testthat/test-semantic-task-metrics.R`

**Definition:**
Count attempts to use nonexistent fields, accessors, or object semantics contradicted by the adapter/schema.

**Implementation note:**
Prefer structured detection from failed accessor/tool attempts and schema validation, not regex over text.

### Task 5.3: Define repair turns precisely

**Files:**
- Create: `R/semantic_task_benchmark_metrics.R`
- Modify: `R/mission.R`
- Test: `tests/testthat/test-semantic-task-metrics.R`

**Definition:**
Count retries, error-triggered replans, or corrective turns after a failed action.

**Implementation note:**
Base this on `step$error_history`, retry counters, and mission audit events.

### Task 5.4: Define unnecessary materialization events precisely

**Files:**
- Create: `R/semantic_task_benchmark_metrics.R`
- Modify: `R/semantic_adapter_bioc.R`
- Test: `tests/testthat/test-semantic-task-metrics.R`

**Definition:**
Count actions flagged by adapter safety policy as expensive and avoidable for the current task.

**Examples:**
- full counts materialization when preview/slice would suffice
- whole-assay materialization when only metadata inspection is needed

## Phase 6: Artifact Pipeline and Reporting

### Task 6.1: Export v2 result tables and summaries

**Files:**
- Create: `R/semantic_task_benchmark.R`
- Test: `tests/testthat/test-semantic-task-benchmark.R`

**Step 1:** Write:
- `results.csv`
- `by_condition.csv`
- `by_category.csv`
- `by_scenario.csv`
- `comparison_results.csv`
- `summary.md`

**Step 2:** Include the four key metrics in all flat tables.

### Task 6.2: Add plots that tell a publication story

**Files:**
- Create: `R/semantic_task_benchmark.R`
- Test: `tests/testthat/test-semantic-task-benchmark.R`

**Step 1:** Add plotters for:
- task completion rate by condition
- wrong accessor rate by condition
- repair turns by condition
- unnecessary materialization by condition

**Step 2:** Keep `hint_coverage` plots for mechanistic support, but demote them from primary result to mechanism figure.

## Phase 7: Minimum Publication Decision Gate

### Task 7.1: Set explicit go/no-go thresholds

Use these thresholds before reviving a `Nature Methods` manuscript path:

- `live_session_semantics_with_hints` beats `live_session_generic` on:
  - task completion rate
  - wrong accessor rate
  - repair turns

- `live_session_semantics_no_hints` sits between generic and full hints
  - this proves workflow hints add incremental value beyond schema exposure

- results replicate on both:
  - synthetic fixtures
  - package-backed fixtures

- at least one figure can show:
  - user-relevant performance metric
  - not only trace-level hint exposure

If these thresholds fail, stop aiming at `Nature Methods` and route the current system paper to a more natural systems venue.

## Best Overall Strategy

### Recommended route

Use a two-track strategy with one code path:

- **Track 1: Preserve the current paper**
  - keep v1 benchmark intact
  - use it for a systems / AI-for-scientific-software paper if needed

- **Track 2: Build v2 benchmark**
  - only after v2 readouts are stable should you reopen the `Nature Methods` route

This is the optimal path because it does not gamble the entire project on a single benchmark rebuild, but it still creates the only evidence package that could plausibly support a stronger methods-journal claim.

## Suggested Implementation Order

1. Add structured audit and tool telemetry.
2. Add v2 fixture schema.
3. Implement four benchmark conditions.
4. Build one object family end-to-end first:
   - `SummarizedExperiment`
5. Validate all four metrics on that family.
6. Expand to `SingleCellExperiment`.
7. Expand to `GRanges`.
8. Add package-backed variants.
9. Generate artifact bundle.
10. Re-evaluate paper route.

## Practical Warning

Do not start by writing more manuscript text.

The highest-leverage change is not prose. It is replacing the current `mock planner + ok executor` harness in `R/semantic_benchmark.R` with a new benchmark family that creates controlled execution episodes and produces user-relevant structured metrics.

Once that exists, the paper route will become obvious from the data.
