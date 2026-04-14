# Semantic Task Benchmark Paper Memo

## Suggested Positioning

Use the v2 benchmark as the primary evidence layer for task-level claims, and keep the v1 planning-trace benchmark as mechanistic support.

Best current framing:

- The system is not only exposing richer object state to the planner.
- It is changing controlled task-level execution outcomes.
- Workflow hints are the component that closes the gap on harder package-backed objects.

## Core Results

### Synthetic task set

Task completion under the quality-budget criterion shows a clean monotonic pattern:

- `script_first_isolated`: `0.11`
- `live_session_generic`: `0.44`
- `live_session_semantics_no_hints`: `0.67`
- `live_session_semantics_with_hints`: `1.00`

Supporting readouts move in the same direction:

- wrong accessor count drops from `1.89` to `1.22`
- repair turns drop from `1.00` to `0.00`
- unnecessary materialization drops from `0.56` to `0.00`

Interpretation:

- live state helps
- semantic schema exposure helps further
- workflow hints provide the final step-change

### Real package-backed task set

The real set is intentionally harsher and creates a stronger separation:

- `script_first_isolated`: `0.00`
- `live_session_generic`: `0.00`
- `live_session_semantics_no_hints`: `0.11`
- `live_session_semantics_with_hints`: `1.00`

Interpretation:

- generic live state is not sufficient on richer package-backed objects
- schema-only semantics remain weak under the real-set quality budget
- the full semantic stack with workflow hints remains robust

### Synthetic vs real comparison

The comparison now supports a stronger statement than before:

- synthetic and real are no longer numerically identical
- the real set is materially harder for weaker conditions
- the `with_hints` condition remains stable across both sets

That is the current benchmark’s strongest paper-facing message.

## Defensible Claims

You can now make the following claims:

- Semantic mediation changes task-level controlled execution outcomes.
- Workflow hints add incremental value beyond generic live state and schema-only semantics.
- The benefit of the full semantic stack persists on richer package-backed objects.
- Improvement is visible in both completion and error-burden metrics.

## Claims To Avoid

Do not claim:

- broad end-to-end biological workflow reliability
- unconstrained autonomous bioinformatics competence
- external validity beyond the current controlled benchmark families
- that the real set is a naturalistic benchmark; it is still a controlled task suite

## Figure Plan

### Main figure

Use one two-panel figure:

- Panel A: task completion by condition on the synthetic set
- Panel B: task completion by condition on the real set

This should be the primary paper figure because it is the most interpretable user-level readout.

### Supporting figure

Use a second multi-panel figure:

- wrong accessor count by condition
- repair turns by condition
- unnecessary materialization count by condition

This figure explains why completion changes.

### Mechanistic support

Keep the v1 planning-trace benchmark in supplement or as a secondary mechanism figure:

- semantic context present
- workflow hint present

That figure should not be asked to carry the main empirical claim.

## Draft Results Paragraph

We evaluated semantic mediation using a controlled task benchmark spanning synthetic and package-backed Bioconductor object families. On the synthetic task set, task completion increased monotonically from `0.11` in the script-first isolated baseline to `0.44` with generic live-session state, `0.67` with live semantic context without workflow hints, and `1.00` with the full semantic stack including workflow hints. These gains were accompanied by reductions in wrong-accessor burden (`1.89` to `1.22`), repair turns (`1.00` to `0.00`), and unnecessary materialization (`0.56` to `0.00`). The package-backed real set was substantially harsher: generic live-session state and script-first execution both failed the quality-budget criterion (`0.00` task completion), schema-only semantics remained weak (`0.11`), whereas the full semantic stack again reached `1.00`. Together, these results suggest that workflow hints are not merely cosmetic planner aids; they are the component that stabilizes grounded execution on richer biological objects.

## Recommended Next Use

Use this memo as the seed for:

1. the benchmark subsection of the Results section
2. a short figure legend draft
3. a claims/limitations paragraph in the Discussion
