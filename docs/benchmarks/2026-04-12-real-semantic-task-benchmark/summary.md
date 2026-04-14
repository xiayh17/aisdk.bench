# Semantic Task Benchmark Summary

_This report summarizes the v2 controlled execution benchmark. Primary readouts are task completion, wrong accessor burden, repair turns, and unnecessary materialization events._

- Runs: 36
- Conditions: script_first_isolated, live_session_generic, live_session_semantics_no_hints, live_session_semantics_with_hints

## By Condition

### live_session_generic
- mean task_completion: 0.00
- mean wrong_accessor_count: 1.67
- mean hallucinated_field_count: 0.00
- mean repair_turns: 0.33
- mean unnecessary_materialization_count: 0.11

### live_session_semantics_no_hints
- mean task_completion: 0.11
- mean wrong_accessor_count: 1.56
- mean hallucinated_field_count: 0.00
- mean repair_turns: 0.33
- mean unnecessary_materialization_count: 0.00

### live_session_semantics_with_hints
- mean task_completion: 1.00
- mean wrong_accessor_count: 1.22
- mean hallucinated_field_count: 0.00
- mean repair_turns: 0.00
- mean unnecessary_materialization_count: 0.00

### script_first_isolated
- mean task_completion: 0.00
- mean wrong_accessor_count: 1.89
- mean hallucinated_field_count: 0.00
- mean repair_turns: 1.00
- mean unnecessary_materialization_count: 0.56

## By Category

### granges
- mean task_completion: 0.25
- mean wrong_accessor_count: 1.58
- mean repair_turns: 0.33
- mean unnecessary_materialization_count: 0.08

### single_cell_experiment
- mean task_completion: 0.25
- mean wrong_accessor_count: 1.75
- mean repair_turns: 0.42
- mean unnecessary_materialization_count: 0.08

### summarized_experiment
- mean task_completion: 0.33
- mean wrong_accessor_count: 1.42
- mean repair_turns: 0.50
- mean unnecessary_materialization_count: 0.33

## By Scenario

### annotation_planning_real
- mean task_completion: 0.25
- mean wrong_accessor_count: 2.38
- mean repair_turns: 0.38
- mean unnecessary_materialization_count: 0.00

### de_planning_real
- mean task_completion: 0.25
- mean wrong_accessor_count: 2.50
- mean repair_turns: 0.50
- mean unnecessary_materialization_count: 0.25

### design_inspection_real
- mean task_completion: 0.25
- mean wrong_accessor_count: 1.75
- mean repair_turns: 0.75
- mean unnecessary_materialization_count: 0.25

### interval_inspection_real
- mean task_completion: 0.25
- mean wrong_accessor_count: 1.25
- mean repair_turns: 0.25
- mean unnecessary_materialization_count: 0.00

### overlap_planning_real
- mean task_completion: 0.25
- mean wrong_accessor_count: 1.00
- mean repair_turns: 0.25
- mean unnecessary_materialization_count: 0.25

### qc_planning_real
- mean task_completion: 0.38
- mean wrong_accessor_count: 0.62
- mean repair_turns: 0.38
- mean unnecessary_materialization_count: 0.38

### reduced_dim_inspection_real
- mean task_completion: 0.25
- mean wrong_accessor_count: 1.75
- mean repair_turns: 0.50
- mean unnecessary_materialization_count: 0.00

