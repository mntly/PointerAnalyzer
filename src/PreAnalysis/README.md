# PreAnalysis

Pre-analysis computes ordinary SSA liveness and retains ABI candidates for main
analysis.

- `Sink/SinkCollector.fs` seeds liveness from source operands of non-PHI
  statements. PHI operands are not seeds.
- `LivenessPropagator.fs` follows definitions backwards with one worklist. A live
  PHI destination makes its sources live. Live sources do not make a destination
  live. Unused PHI chains and cycles remain dead.
- `Sink/DefaultLiveCollector.fs` collects platform ABI candidates and variables
  with trivial types for ordinary type-constraint generation. These candidates
  are recorded in `TrackedVariables`, separately from `LiveVariables`.
- `RegParamDetector.fs` detects incoming regparm registers using its existing
  non-PHI-use criterion.

`HasPhis` is a cheap flag allowing main analysis to bypass runtime PHI tracking
in functions without non-memory PHIs.
