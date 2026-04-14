# Semantic Task Benchmark Comparison Summary

- Benchmark sets: synthetic, real
- Conditions: script_first_isolated, live_session_generic, live_session_semantics_no_hints, live_session_semantics_with_hints

## real / live_session_generic
- mean base_task_completion: 1.00
- mean quality_budget_passed: 0.00
- mean task_completion: 0.00
- mean wrong_accessor_count: 1.67
- mean repair_turns: 0.33
- mean unnecessary_materialization_count: 0.11

## synthetic / live_session_generic
- mean base_task_completion: 1.00
- mean quality_budget_passed: 0.44
- mean task_completion: 0.44
- mean wrong_accessor_count: 1.67
- mean repair_turns: 0.33
- mean unnecessary_materialization_count: 0.11

## real / live_session_semantics_no_hints
- mean base_task_completion: 1.00
- mean quality_budget_passed: 0.11
- mean task_completion: 0.11
- mean wrong_accessor_count: 1.56
- mean repair_turns: 0.33
- mean unnecessary_materialization_count: 0.00

## synthetic / live_session_semantics_no_hints
- mean base_task_completion: 1.00
- mean quality_budget_passed: 0.67
- mean task_completion: 0.67
- mean wrong_accessor_count: 1.56
- mean repair_turns: 0.33
- mean unnecessary_materialization_count: 0.00

## real / live_session_semantics_with_hints
- mean base_task_completion: 1.00
- mean quality_budget_passed: 1.00
- mean task_completion: 1.00
- mean wrong_accessor_count: 1.22
- mean repair_turns: 0.00
- mean unnecessary_materialization_count: 0.00

## synthetic / live_session_semantics_with_hints
- mean base_task_completion: 1.00
- mean quality_budget_passed: 1.00
- mean task_completion: 1.00
- mean wrong_accessor_count: 1.22
- mean repair_turns: 0.00
- mean unnecessary_materialization_count: 0.00

## real / script_first_isolated
- mean base_task_completion: 1.00
- mean quality_budget_passed: 0.00
- mean task_completion: 0.00
- mean wrong_accessor_count: 1.89
- mean repair_turns: 1.00
- mean unnecessary_materialization_count: 0.56

## synthetic / script_first_isolated
- mean base_task_completion: 1.00
- mean quality_budget_passed: 0.11
- mean task_completion: 0.11
- mean wrong_accessor_count: 1.89
- mean repair_turns: 1.00
- mean unnecessary_materialization_count: 0.56

