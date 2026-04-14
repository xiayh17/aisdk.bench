# aisdk.bench

`aisdk.bench` is the benchmark and evaluation companion package for `aisdk`.

It owns:

- semantic planning benchmarks
- semantic task benchmarks
- benchmark fixtures and metrics
- report writers, comparison summaries, and frozen benchmark artifacts

The `aisdk` core package remains responsible for runtime behavior rather than
paper-facing or benchmark-facing surfaces.

`aisdk.bench` expects the Bioconductor semantic extension package
`aisdk.bioc` to be available for the full semantics-enabled benchmark
conditions.
