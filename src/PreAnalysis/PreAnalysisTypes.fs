module PointerAnalyzer.PreAnalysis.PreAnalysisTypes

open B2R2.BinIR.SSA
open B2R2
open PointerAnalyzer.Frontend.BinaryLoader
open PointerAnalyzer.Frontend.ProgramDFA

/// <summary>
/// Stores SSA liveness and ABI candidate information used by main analysis.
/// </summary>
/// <remarks>
/// <c>LiveVariables</c> stores SSA variables live through non-PHI uses and
/// backward propagation. A live PHI destination makes its sources live;
/// live sources alone do not make the destination live.
/// <c>TrackedVariables</c> additionally includes possible ABI argument and
/// return variables and variables with trivial types. Membership does not
/// prove that a PHI result is consumed.
/// <c>HasPhis</c> indicates whether the function contains non-memory PHIs,
/// allowing main analysis to bypass PHI tracking when none exist.
/// <c>DetectedRegParams</c> stores incoming regparm registers and their SSA
/// variables whose uses reach a non-PHI instruction.
/// </remarks>
type PreAnalysisResult =
  { LiveVariables: Set<Variable>
    TrackedVariables: Set<Variable>
    HasPhis: bool
    DetectedRegParams: (RegisterID * Variable) list }

module PreAnalysisResult =
  let empty =
    { LiveVariables = Set.empty
      TrackedVariables = Set.empty
      HasPhis = false
      DetectedRegParams = [] }

  /// Check given SSA variable is Live or Dead
  let isLive variable result =
    Set.contains variable result.LiveVariables

  let isTracked variable result =
    Set.contains variable result.TrackedVariables

/// Construct function pre-analysis result by combining function DFA result
type FunctionPreResult =
  { FunctionDFA: FunctionDFAResult
    PreAnalysis: PreAnalysisResult }

/// Construct binary pre-analysis result by combining binary DFA result
type ProgramPreResult =
  { Binary: LoadedBinary
    Functions: Map<Addr, FunctionPreResult>
    VisitOrder: Addr list }
