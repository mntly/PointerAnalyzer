module PointerAnalyzer.PreAnalysis.Sink.SinkCollector

open PointerAnalyzer.Frontend.ProgramDFA
open PointerAnalyzer.PreAnalysis.VariableCollector
open B2R2.BinIR.SSA

/// Only explicit non-PHI operands establish ordinary liveness.
let collect (function_: FunctionDFAResult) =
  let stmts =
    function_.CFG.Vertices
    |> Seq.collect (fun block -> block.VData.Internals.Statements)

  stmts
  |> Seq.map (fun (_, stmt) ->
    match stmt with
    | Phi _ -> Set.empty
    | ExternalCall (callee, _, _) -> variablesInExpr callee
    | _ -> usedVariablesInStmt stmt)
  |> Set.unionMany
