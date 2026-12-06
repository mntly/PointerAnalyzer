module PointerAnalyzer.PreAnalysis.LivenessPropagator

open B2R2.MiddleEnd.DataFlow
open PointerAnalyzer.PreAnalysis.VariableCollector

/// Follow definitions backwards from non-PHI uses. Live PHI results make
/// their sources live; independently live sources never make a result live.
let propagate (edges: SSAEdges) sinks =
  let rec loop pending live =
    match pending with
    | [] -> live
    | variable :: rest ->
      match edges.Defs.TryGetValue variable with
      | true, definition ->
        let added = Set.difference (usedVariablesInStmt definition) live
        loop (Set.toList added @ rest) (Set.union live added)
      | false, _ -> loop rest live
  loop (Set.toList sinks) sinks
