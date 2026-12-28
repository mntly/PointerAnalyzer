module PointerAnalyzer.Analysis.RegParamValidator

open System.Collections.Generic
open B2R2
open B2R2.BinIR
open B2R2.BinIR.SSA
open PointerAnalyzer.AbsDom.AnalysisState
open PointerAnalyzer.AbsDom.TypeIdMap
open PointerAnalyzer.Frontend.FunctionDFA
open PointerAnalyzer.Frontend.ProgramDFA
open PointerAnalyzer.Platform.PlatformTypes
open PointerAnalyzer.PreAnalysis.VariableCollector

/// <summary>
/// Observations local to one function with regparm candidates collected during
/// main-analysis.The given `returns` is the set of RET addresses of
/// corresponding function.
/// </summary>
/// <remarks>
/// <c>arguments</c> stores the type id of SSA variable used as the arguments
/// of callees.
/// <c>unresolved</c> stores the type id of SSA variable not be determined as
/// used as the arguments of callees. All of possible RegParms and StackSlots
/// are stored when the argument information of callee is unknown.
/// <c>stackStores</c> stores the version of Memory that store value into Stack.
/// <c>unknownLoad</c> indicates whether the load instruction from unknown
/// address is exist.
/// </remarks>
type RegParamUsage (returns: Set<Addr>) =
  let arguments = HashSet<TypeId> ()
  let unresolved = HashSet<TypeId> ()
  let stackStores = HashSet<int> ()
  let mutable unknownLoad = false

  /// Record the type Id of SSA variable transferred as argument of callee.
  member _.Argument id = arguments.Add id |> ignore

  /// Record given type Id of SSA variable possibly transferred as argument of
  /// callee when the concrete argument information is unknown.
  member _.UnknownArguments address ids =
    (* RET instruction maybe transformed as jmp, but is not a Call *)
    if not (returns.Contains address) then
      unresolved.UnionWith ids

  /// Record type ids of all StackVar and Reg conservatively when the callee
  /// information is not enough.
  member _.UnknownCall (state: AnalysisState) =
    (* ToDo!!! How about filtering only regparms? *)
    unresolved.UnionWith state.CurrentRegisters.Values
    unresolved.UnionWith state.CurrentStackSlots.Values

  /// Record given Memory version that the store instruction is executed on
  /// Stack address without referring the StackVar.
  member _.StackStore version = stackStores.Add version |> ignore

  /// Record the type id of SSA variable possibly used through memory.
  /// B2R2 failed to the Def-Use dependency of 2 SSA varialbe if they connected
  /// as memory store and load: mov [A], eax; mov edx, [A]. This helps to keep
  /// tracking the usage of these relationship: eax -> edx.
  member _.Load (address: Addr option) slot loaded (state: AnalysisState) =
    (* If target load address is Unknown, then mark as unknownLoad *)
    if Option.isNone address then
      unknownLoad <- true

    (*
      Store type ID of loaded value as unresolved. Due to this, the SSA
      variable containing loaded value is not eliminated from the candidates of
      parameter (regparm)
    *)
    loaded |> Option.iter (fun id -> unresolved.Add id |> ignore)

    (*
      Since the value fo Stack is processed as SSA Variable in B2R2, Load from
      Stack is interpret same as mov instruction between register.
    *)
    slot
    (* Get the valid StackSlot offset *)
    |> Option.bind (fun offset -> Map.tryFind offset state.CurrentStackSlots)
    (* Mark the SSA variable of Stack as unresolved, may be used as argument *)
    |> Option.iter (fun id -> unresolved.Add id |> ignore)

  /// Check given memory version does not exist Load instruction. If the given
  /// memory version does not exist Load instruction, then the store
  /// instruction has no significant semantics.
  member _.IsStackSpill version =
    stackStores.Contains version && not unknownLoad

  /// Check the SSA variable corresponding to the given type ID maybe used as
  /// arguments.
  member _.MayBeUsed id =
    arguments.Contains id || unresolved.Contains id

/// This function recognize a direct save (push into StackVar, `saved`) of the
/// incoming register (`incoming`) and a pop back into that register
/// immediately before RET. This function detects the Used but Undefined
/// non-argument register such as callee-saved register:
/// Push-Unused-Pop and Same StackVar (`saved`) b.w. Pushing and Popping.
///
/// In other words, this function detects below patter:
/// ```
///   push incoming:  V_-4_1 := INCOMING_0          (`saved` = V_-4_1)
///   ...             ...
///   pop incoming:   INCOMING_N := V_-4_1          (`entry`)
///                   SP_(N+1) := SP_N + WORDSIZE
///   ret         :   RET
/// ```
/// (*
///   ToDo!
///     If push A; push B; ...; pop B; pop A; ret then A and B are not recognized as the callee-saved register which is not the argument. Therefore, tracking pop instruction pattern until the last ret instruction.
/// *)
let private isRestore
  (platform: Platform)
  (func: FunctionDFAResult)
  incoming
  saved
  entry
  =
  let dfa = func.DFAResult

  (*
    Get the n-th statement of given BasicBlock (entry).
    The first(0-th) and second(1-st) stmts of given BasicBlock indicates the
    popping from Stack. (`pop incoming`)
  *)
  let next n =
    Map.tryFind (entry.BlockId, entry.Index + n) dfa.StatementIndex

  (*
    Check given register (incoming) is pushed into Stack.
    (Check `push incoming`)
  *)
  let isSave =
    match dfa.Edges.Defs.TryGetValue saved with
    | true, Def (_, Var source) -> source = incoming
    | _ -> false

  let pushIncoming = isStackVariable saved && isSave

  pushIncoming
  (* Check `pop incoming; ret` *)
  && match next 1, next 2 with
     | Some { Statement = Def (sp, BinOp (BinOpType.ADD, _, Var oldSp, Num size))
              ProgramPoint = pop },
       Some ret ->
       (* The 0-th and 1-st stmt of given basic block is `pop incoming` *)
       (* 0-th: incoming := [StackPointer] *)
       (* 1-th: StackPointer := StackPointer + WordSize *)
       pop.Address = entry.ProgramPoint.Address
       && tryRegisterId sp = Some platform.StackPointer
       && tryRegisterId oldSp = Some platform.StackPointer
       && size.ToUInt64 () = uint64 platform.WordSize
       && func.RetAddresses.Contains ret.ProgramPoint.Address
     | _ -> false

/// A partial write can read the old register just to preserve its upper
/// bits. Ignore that read only if the next mask discards every preserved
/// bit. Restrict this proof to one register and two adjacent instructions.
///
/// This function detects only below pattern of instruction:
/// ```
///   mov al, 5       : EAX_1 := (EAX_0 AND 0xFFFFFF00) OR 5
///   and eax, 0xFF   : PC := ...; EAX_2 := EAX_1 AND 0xFF
/// ```
let private discardsPreservedBits
  (dfa: FunctionDFA)
  observed
  source
  (entry: StatementEntry)
  =
  (*
    If given statement is 64 bit bitwise AND, then return target SSA variable
    and mask bit.
  *)
  let (|Masked|_|) =
    function
    | BinOp (BinOpType.AND, size, Var v, Num mask)
    | BinOp (BinOpType.AND, size, Num mask, Var v) when
      RegType.toBitWidth size <= 64
      ->
      Some (v, mask.ToUInt64 ())
    | _ -> None

  (*
    Get the n-th statement of given BasicBlock (entry).
    The first(0-th) and second(1-st) stmts of given BasicBlock indicates the
    popping from Stack. (`pop incoming`)
  *)
  let next n =
    Map.tryFind (entry.BlockId, entry.Index + n) dfa.StatementIndex

  (* Check given SSA variable `dest` is only used at given stmt `useEntry`. *)
  let isOnlyUse dest useEntry =
    match dfa.Edges.Uses.TryGetValue dest with
    | true, uses ->
      match Seq.tryExactlyOne uses with
      | Some loc ->
        statementLocationKey loc = (useEntry.BlockId, useEntry.Index)
      | None -> false
    | _ -> false

  (*
    Check the bitwise instruction overwrites the given register (`source`). For
    example, `EAX_1 := (EAX_0 AND 0xFFFFFF00) OR 5; EAX_2 := EAX_1 AND 0xFF`
    overwrites EAX as 5.
  *)
  match entry.Statement with
  | Def (dest, BinOp (BinOpType.OR, _, Masked (old, preserved), written))
  | Def (dest, BinOp (BinOpType.OR, _, written, Masked (old, preserved))) when
    (* Check operator of given bitwise instruction is given register *)
    (* ex: Compare register type of EAX_0 and EAX_1 *)
    old = source
    (* Check the register type of result register is same as given register. *)
    (* ex: EAX_1 is the result of the computation using EAX_0 *)
    && dest.Kind = source.Kind
    && Option.isSome (tryRegisterId source)
    (* Check whether lower bits are determined by given register *)
    (* ex: 5 is the lower bits of above example. Pass below test. *)
    && not (Set.contains source (variablesInExpr written))
    (* Check the temporal result register is not used as the argument *)
    && not (observed dest)
    ->
    (*
      Here, the first instruction of overwriting is detected:
        `EAX_1 := (EAX_0 AND 0xFFFFFF00) OR 5`
      Furthermore, the temoral register (`EAX_1`) is not used as others, so if
      its upper bits are discarded, then original given entire value of EAX
      register is overwritten
    *)

    (*
      Check the next assembly instruction, bitwise AND, discards previous value
      of register by overwriting pre-defined value in instruction.
    *)
    match next 1, next 2 with
    | Some { Statement = Def ({ Kind = PCVar _ }, _) },
      Some ({ Statement = Def (result, Masked (input, selected)) } as useEntry) ->
      (* Check bitwise AND is done to same one register *)
      input = dest
      && result.Kind = dest.Kind
      (* Check bitwise AND discards original value of given register *)
      && preserved &&& selected = 0UL
      (*
        Check the temporal register to store the result of changing lower bit
        is not used at other instructions then overwriting upper bits.
      *)
      && isOnlyUse dest useEntry
    | _ -> false
  | _ -> false

/// Check whether given SSA variable (`incoming`) is used except restoring
/// process of callee-saved register by tracking Def-Use chain.
let private mayBeUsed
  platform
  (func: FunctionDFAResult)
  (usage: RegParamUsage)
  (indicators: TypeIdMap)
  returnIds
  (registerId, incoming)
  =
  let dfa = func.DFAResult
  let visited = HashSet<Variable> ()
  (* The SSA variable that should be explored to check whether it used. *)
  (* DFS-based checking. *)
  let pending = Stack<Variable> ()
  pending.Push incoming
  let mutable keep = false

  (* Check given SSA variable is used as argument *)
  let observed variable =
    Map.tryFind variable indicators |> Option.exists usage.MayBeUsed

  (*
    Follow Def-Use chain of given SSA variable and check given SSA variable is
    semantically used.
  *)
  let follow variable location =
    match tryFindStatement location dfa.StatementIndex with
    | Some { Statement = Phi (dest, _) } ->
      (* PHI always exist after branch, so it should check the PHIed variable *)
      pending.Push dest
    | Some ({ Statement = Def (dest, Var source) } as entry) ->
      (* Normal Copying *)
      if
        tryRegisterId dest = Some registerId
        && isRestore platform func incoming source entry
      then
        (*
          Current stmt is popping register of the process of storing
          callee-saved register. For restored register, final check the
          restored register aditionaly used.
        *)
        if observed dest || dfa.Edges.Uses.ContainsKey dest then
          keep <- true
      else
        (* If not, check copied register *)
        pending.Push dest
    | Some { Statement = Def (mem, Store (_, _, address, Var source)) } when
      source = variable
      && usage.IsStackSpill mem.Identifier
      && not (Set.contains variable (variablesInExpr address))
      ->
      (*
        The special memory storing is not handled as using. It satisfies both:
          1. Only storing (Stack Spill).
          2. Stored varaible is not used as address.
      *)
      ()
    | Some entry when discardsPreservedBits dfa observed variable entry ->
      (* Check the case overwriting new value via bitwise operations *)
      ()
    | _ ->
      (*
        Other instructions such as computation, control, addressing, escaping
        stores are handled as using given SSA variable.
      *)
      keep <- true

  (*
    Check the use cases until the use case is found or
    the pending registers are remain
  *)
  while not keep && pending.Count > 0 do
    let variable = pending.Pop ()

    if visited.Add variable then
      // Merely appear in a possible return register: No automatic parameter confirmation.
      // Keep ambiguous return-only paths conservatively, independently of PHI demand.
      match Map.tryFind variable indicators with
      | Some id when usage.MayBeUsed id || Set.contains id returnIds ->
        (*
          Current target SSA variable is used.
          Conclude the first SSA variable is used.
        *)
        keep <- true
      | _ ->
        (* For other cases, follow Def-Use chain to figure out the use cases *)
        match dfa.Edges.Uses.TryGetValue variable with
        | true, uses ->
          for location in uses do
            if not keep then
              follow variable location
        | _ -> ()

  keep


/// Filtering real used regparms from possible regparms. The word "used" means
/// it is not used as StackSpill or Restoring callee-saved registers.
let validate (platform: Platform) func usage indicators leaves candidates =
  match usage with
  | None ->
    (*
      If the main analysis does not collect the RegParmUsage information, then
      do not filtering the candidate regparms.
    *)
    candidates
  | Some usage ->
    (* Possible return registers *)
    let returns =
      Set.ofList (
        platform.ReturnRegisters
        @ platform.ReturnSlotRegisters
        @ platform.FloatReturnSlotRegisters
      )

    (* Extract the type ID of SSA Variables used as return registers *)
    let returnIds =
      leaves
      |> Map.values
      |> Seq.collect (fun (state: AnalysisState) ->
        state.CurrentRegisters
        |> Map.toSeq
        |> Seq.choose (fun (reg, id) ->
          if returns.Contains reg then Some id else None))
      |> Set.ofSeq

    (*
      Filter only the SSA variable which is used. Assume the regparms are used
      in somewhere, if not it is not argument(regparm).
    *)
    candidates
    |> List.filter (mayBeUsed platform func usage indicators returnIds)
