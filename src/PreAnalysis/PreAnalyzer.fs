module PointerAnalyzer.PreAnalysis.PreAnalyzer

open PointerAnalyzer.Frontend.ProgramDFA
open PointerAnalyzer.PreAnalysis.PreAnalysisTypes
open PointerAnalyzer.PreAnalysis.Sink

/// Extract live SSA variables of one function.
let analyzeFunction platform (function_: FunctionDFAResult) =
  let cfg = function_.CFG

  let sinks = SinkCollector.collect function_
  let liveVariables =
    LivenessPropagator.propagate function_.DFAResult.Edges sinks
  let trackedVariables =
    Set.union liveVariables (DefaultLiveCollector.collect platform cfg)
  let hasPhis =
    cfg.Vertices |> Seq.exists (fun block ->
      block.VData.Internals.Statements |> Array.exists (fun (_, stmt) ->
        match stmt with
        | B2R2.BinIR.SSA.Phi (variable, _) ->
          VariableCollector.isNonMemoryVariable variable
        | _ -> false))

  (* Extract registers used as regparm which are used but not defined *)
  let detectedRegParams = RegParamDetector.detect platform function_

  { LiveVariables = liveVariables
    TrackedVariables = trackedVariables
    HasPhis = hasPhis
    DetectedRegParams = detectedRegParams }

/// Extract live SSA variables of each function.
/// This utilzes the DFA result.
let analyze (program: ProgramDFAResult) =
  let platform = program.Binary.Platform

  let functions =
    program.Functions
    |> Map.map (fun _ function_ ->
      { FunctionDFA = function_
        PreAnalysis = analyzeFunction platform function_ })

  { Binary = program.Binary
    Functions = functions
    VisitOrder = program.VisitOrder }
