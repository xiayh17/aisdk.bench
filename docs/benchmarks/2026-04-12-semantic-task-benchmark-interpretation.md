# Semantic Task Benchmark Interpretation

## Current Read

The v2 benchmark now supports a stronger claim than the original planning-trace benchmark.

On the default synthetic task set:

- `script_first_isolated` is the weakest condition.
- `live_session_generic` improves over script-first, but still fails often under the quality-budget definition of completion.
- `live_session_semantics_no_hints` improves further.
- `live_session_semantics_with_hints` is the best condition and reaches perfect task completion under the current synthetic matrix.

Key synthetic condition means:

- `script_first_isolated`: task completion `0.11`
- `live_session_generic`: task completion `0.44`
- `live_session_semantics_no_hints`: task completion `0.67`
- `live_session_semantics_with_hints`: task completion `1.00`

This supports a layered interpretation:

1. Live session state helps.
2. Schema-level semantic mediation helps beyond generic live state.
3. Workflow hints add additional value beyond schema exposure alone.

## Real-set Read

The package-backed real set is now intentionally harsher under the quality-budget completion criterion.

Key real condition means:

- `script_first_isolated`: task completion `0.00`
- `live_session_generic`: task completion `0.00`
- `live_session_semantics_no_hints`: task completion `0.11`
- `live_session_semantics_with_hints`: task completion `1.00`

Interpretation:

- The real set is materially harder than the synthetic set.
- Generic live state is not enough on the real set.
- Schema-only semantics are still weak on the real set.
- The full semantic stack with workflow hints remains robust on the real set.

## Claims You Can Defend

- Semantic mediation changes task-level outcomes, not only planner-visible trace state.
- Full semantics plus workflow hints reduce wrong-accessor burden and repair turns.
- The hint layer contributes incremental value beyond schema exposure alone.
- The task-level advantage persists when moving from synthetic fixtures to richer package-backed objects.

## Claims You Should Not Make Yet

- Do not claim broad end-to-end biological workflow reliability.
- Do not claim general-purpose autonomous analysis competence.
- Do not claim external validity beyond the controlled benchmark families already implemented.
- Do not claim the real-set comparison is fully naturalistic; it is still a controlled execution benchmark.

## Paper Guidance

Best current framing:

- Mechanistic systems/methods paper with task-level controlled evidence.

Strongest primary figure:

- task completion by condition on synthetic and real sets.

Strongest supporting figures:

- wrong accessor count by condition
- repair turns by condition
- unnecessary materialization count by condition

Best short conclusion:

- Session-native semantic mediation is not just exposing object metadata to the planner. In this benchmark, it improves grounded execution quality, and workflow hints are the main ingredient that makes the real package-backed task set reliably pass the quality-budget completion criterion.

## Next Decision

The highest-value next step is not more wrapper code.

It is to decide whether the current real-set difficulty is calibrated correctly:

- If the current gap is viewed as plausible, these results are already strong enough for a paper-facing benchmark section.
- If the real set now looks too harsh or too hand-shaped, the next step should be calibration, not expansion.
