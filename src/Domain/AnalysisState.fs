module PointerAnalyzer.AbsDom.AnalysisState

open B2R2
open B2R2.BinIR.SSA
open PointerAnalyzer.Platform.PlatformTypes
open PointerAnalyzer.AbsDom.AbsMem
open PointerAnalyzer.AbsDom.AbsVal
open PointerAnalyzer.AbsDom.RegMap
open PointerAnalyzer.AbsDom.TypeConstraint
open PointerAnalyzer.AbsDom.TypeIdMap
open PointerAnalyzer.AbsDom.TypeState

/// <summary>
/// Analysis state of main-analysis step.
/// </summary>
/// <remarks>
/// <c>RegMap</c> is PointerAnalyzer's
/// <see cref="PointerAnalyzer.AbsDom.RegMap" />.
/// <c>Memory</c> is PointerAnalyzer's
/// <see cref="PointerAnalyzer.AbsDom.AbsMem.AbsMem" />.
/// <c>Types</c> is PointerAnalyzer's
/// <see cref="PointerAnalyzer.AbsDom.TypeState.TypeState" />.
/// <c>PhiTracking</c> tracks the relationship of type IDs due to PHI
/// instruction or Copy instruction to prevent False Positives due to PHI
/// merging.
/// <c>CurrentRegisters</c> tracks the type Id of each register.
/// <c>CurrentRegisterValues</c> tracks the abstract value of each register.
/// <c>CurrentStackSlots</c> tracks the type Id of each stack slot.
/// <c>CurrentStackSlotValues</c> tracks the abstract value of each stack slot.
/// <c>PendingRegisterOutputs</c> tracks callee output register types after
/// applying a function summary until B2R2 defines fresh caller-side SSA
/// variables in the function abstraction.
/// <c>StackPointer</c> tracks initial and current stack pointer values.
/// </remarks>
type AnalysisState =
  { RegMap: RegMap
    Memory: AbsMem
    Types: TypeState
    PhiTracking: PhiTracking.PhiTrackingState
    CurrentRegisters: Map<RegisterID, TypeId>
    CurrentRegisterValues: Map<RegisterID, AbsVal>
    CurrentStackSlots: Map<int, TypeId>
    CurrentStackSlotValues: Map<int, AbsVal>
    PendingRegisterOutputs: Map<RegisterID, TypeId>
    StackPointer: StackPointerState }

/// <summary>
/// Updates Analysis State.
/// </summary>
type AnalysisStateModule
  (platform: Platform, startTypeId: TypeId, trackProvenance: bool) =
  let absVal = AbsValDomain.create platform
  let regMap = RegMapDomain.create platform
  let memory = AbsMemDomain.create platform
  let types = TypeStateDomain.createWithProvenance startTypeId trackProvenance

  /// Join helper for CurrentRegisters and CurrentStackSlots
  let joinCurrentTypeIds left right =
    let joinInner result key rightTypeId =
      (*
        Only track the entry that
        1. Appears only on type Map
        2. Same type Id with same key
      *)
      match Map.tryFind key result with
      | None -> Map.add key rightTypeId result
      | Some leftTypeId when leftTypeId = rightTypeId -> result
      | Some _ -> Map.remove key result

    Map.fold joinInner left right

  member _.AbsVal = absVal
  member _.RegMap = regMap
  member _.AbsMem = memory
  member _.TypeState = types

  member _.bot =
    { RegMap = regMap.bot
      Memory = memory.bot
      Types = types.bot
      PhiTracking = PhiTracking.empty
      CurrentRegisters = Map.empty
      CurrentRegisterValues = Map.empty
      CurrentStackSlots = Map.empty
      CurrentStackSlotValues = Map.empty
      PendingRegisterOutputs = Map.empty
      StackPointer = StackPointerState.empty }

  /// Consume a value without retaining dependencies through the operation.
  member _.demandPhi ids state =
    let pending, types = PhiTracking.demand ids state.PhiTracking state.Types

    { state with
        PhiTracking = pending
        Types = types }

  member _.mergePhiDemand demanded state =
    let graph =
      { state.PhiTracking with
          Demanded = Set.union state.PhiTracking.Demanded demanded }

    let graph, types = PhiTracking.reconcile graph state.Types

    { state with
        PhiTracking = graph
        Types = types }

  /// Register the relationship of directly defining such as `A := B` format.
  /// For `A := B`, type Id of A is `id`, B is `variable`,
  /// and type Id of B is `sources`.
  member _.recordPhiCopy id variable source state =
    let pending, types =
      PhiTracking.register
        id
        (Some variable)
        [ source ]
        None
        None
        state.PhiTracking
        state.Types

    { state with
        PhiTracking = pending
        Types = types }

  /// This is called only while evaluating an actual PHI statement.
  member _.recordPhi id variable sources state =
    let equality = Set.add id (Set.ofSeq sources)

    let pending, types =
      PhiTracking.register
        id
        (Some variable)
        sources
        (Some equality)
        state.Types.CurrentOrigin
        state.PhiTracking
        state.Types

    { state with
        PhiTracking = pending
        Types = types }

  /// Retain pending nodes reachable through copy/PHI dependencies from current
  /// argument/return candidates, tracked memory, and SSA variables with uses.
  /// Discard unreachable nodes without demanding values or activating
  /// constraints.
  member _.reclaimPhi hasSsaUses state =
    if Map.isEmpty state.PhiTracking.Nodes then
      state
    else
      let roots =
        seq {
          for KeyValue (regId, id) in state.CurrentRegisters do
            if
              List.contains regId platform.ArgumentRegisters
              || List.contains regId platform.RegParams
              || List.contains regId platform.ReturnRegisters
              || List.contains regId platform.ReturnSlotRegisters
              || List.contains regId platform.FloatReturnSlotRegisters
            then
              yield id

          for KeyValue (offset, id) in state.CurrentStackSlots do
            let slot =
              { Kind = StackVar (platform.WordSize * 8<rt>, offset)
                Identifier = 0 }

            if platform.MayBeCallArgument slot then
              yield id
          // Retain aliases in existing memory versions conservatively.
          for KeyValue (_, cell) in state.Memory do
            yield cell.TypeId
        }

      { state with
          PhiTracking = PhiTracking.retain roots hasSsaUses state.PhiTracking }

  /// Return new type Id
  member _.freshTypeId state =
    let typeId, typeState = types.fresh state.Types
    typeId, { state with Types = typeState }

  /// Return new type Id only if given SSA variable assigned first
  member _.getOrFreshTypeId variable state =
    match types.tryFind variable state.Types with
    | Some typeId -> typeId, state
    | None ->
      let typeId, typeState = types.fresh state.Types
      let typeState = types.set variable typeId typeState

      let newTypeState =
        if platform.IsTrivialAddress variable then
          types.addAddressWithAnnotation
            "Platform Trivial Address"
            typeId
            typeState
        // else if platform.IsTrivialValue variable then
        //   types.addValue typeId typeState
        else
          typeState

      typeId, { state with Types = newTypeState }

  member _.tryFindTypeId variable state = types.tryFind variable state.Types

  /// Return the Abstract Value of given register
  member _.findRegister variable state = regMap.find variable state.RegMap

  /// Return the Abstract Value of given register
  member _.tryFindRegister variable state = regMap.tryFind variable state.RegMap

  /// Return the latest abstract value written to a physical register.
  member _.tryFindCurrentRegisterValue registerId state =
    Map.tryFind registerId state.CurrentRegisterValues

  /// Set the abstract value of given register as given abstract value.
  /// In addition, record the lates type Id written to given register.
  member _.setRegister (variable: Variable) value typeId state =
    let currentRegisters, currentRegisterValues =
      match variable.Kind with
      | VariableKind.RegVar (_, registerId, _) ->
        Map.add registerId typeId state.CurrentRegisters,
        Map.add registerId value state.CurrentRegisterValues
      | _ -> state.CurrentRegisters, state.CurrentRegisterValues

    { state with
        RegMap = regMap.add variable value state.RegMap
        Types = types.set variable typeId state.Types
        CurrentRegisters = currentRegisters
        CurrentRegisterValues = currentRegisterValues }

  /// Record the latest type Id written to given current stack slot.
  member _.setCurrentStackSlot offset value typeId state =
    { state with
        CurrentStackSlots = Map.add offset typeId state.CurrentStackSlots
        CurrentStackSlotValues =
          Map.add offset value state.CurrentStackSlotValues }

  /// Mirror an exact active word-sized memory store into the stack frame used
  /// for call-argument discovery.
  member _.setCurrentStackMemorySlot address byteSize value typeId state =
    match absVal.tryGetUInt64 address, typeId with
    | Some address, Some typeId ->
      match
        platform.TryActiveStackSlotOffset state.StackPointer address byteSize
      with
      | Some offset ->
        { state with
            CurrentStackSlots = Map.add offset typeId state.CurrentStackSlots
            CurrentStackSlotValues =
              Map.add offset value state.CurrentStackSlotValues }
      | None -> state
    | _ -> state

  /// Add new type constraint
  member _.addConstraint constraint_ state =
    { state with
        Types = types.addConstraint constraint_ state.Types }

  /// Add new Address type constraint
  member _.addAddress typeId state =
    { state with
        Types = types.addAddress typeId state.Types }

  /// Mark given typeId as Address with given debug annotation
  member _.addAddressWithAnnotation annotation typeId state =
    { state with
        Types = types.addAddressWithAnnotation annotation typeId state.Types }

  /// Add new Value type constraint
  member _.addValue typeId state =
    { state with
        Types = types.addValue typeId state.Types }

  /// Add new Same type constraint
  member _.addSame typeIds state =
    (*
      ToDo
        Current it does not use global Type Id for Address, Value.
        If the global Type Id is removed, then change to Normal Same
    *)
    let containAddr = Seq.contains TypeIds.address typeIds
    let containVal = Seq.contains TypeIds.value typeIds

    let newTypes =
      match containAddr, containVal with
      | false, true ->
        (* All become Value *)
        Seq.fold
          (fun acc tid ->
            if tid = TypeIds.value then acc else types.addValue tid acc)
          state.Types
          typeIds
      | true, false ->
        (* All become Address *)
        Seq.fold
          (fun acc tid ->
            if tid = TypeIds.address then
              acc
            else
              types.addAddress tid acc)
          state.Types
          typeIds
      | false, false ->
        (* Normal Same *)
        types.addSame typeIds state.Types
      | true, true ->
        (* All become Conflict: This must error *)
        (* To notify error occur by including trivial types *)
        types.addSame typeIds state.Types

    { state with Types = newTypes }

  /// Mark given typeIds as Same with given debug annotation
  member _.addSameWithAnnotation annotation typeIds state =
    let containAddr = Seq.contains TypeIds.address typeIds
    let containVal = Seq.contains TypeIds.value typeIds

    let newTypes =
      match containAddr, containVal with
      | false, true ->
        (* All become Value *)
        Seq.fold
          (fun acc typeId ->
            if typeId = TypeIds.value then
              acc
            else
              types.addConstraintWithAnnotation annotation (Value typeId) acc)
          state.Types
          typeIds
      | true, false ->
        (* All become Address *)
        Seq.fold
          (fun acc typeId ->
            if typeId = TypeIds.address then
              acc
            else
              types.addAddressWithAnnotation annotation typeId acc)
          state.Types
          typeIds
      | false, false ->
        (* Normal Same *)
        types.addSameWithAnnotation annotation typeIds state.Types
      | true, true ->
        (* All become Conflict: This must error *)
        (* To notify error occur by including trivial types *)
        types.addConstraintWithAnnotation
          annotation
          (Same (Set.ofSeq typeIds))
          state.Types

    { state with Types = newTypes }

  /// Add new AddResult(result, left, right) type constraint
  member _.addAddResult result left right state =
    { state with
        Types = types.addAddResult result left right state.Types }

  /// Add new AddResult(result, left, right) type constraint with given debug
  /// annotation
  member _.addAddResultWithAnnotation annotation result left right state =
    { state with
        Types =
          types.addAddResultWithAnnotation
            annotation
            result
            left
            right
            state.Types }

  /// Add new SubResult(result, left, right) type constraint
  member _.addSubResult result left right state =
    { state with
        Types = types.addSubResult result left right state.Types }

  /// Add new SubResult(result, left, right) type constraint with given debug
  /// annotation
  member _.addSubResultWithAnnotation annotation result left right state =
    { state with
        Types =
          types.addSubResultWithAnnotation
            annotation
            result
            left
            right
            state.Types }

  /// Set the type of a callee output register as given type Id.
  member _.setPendingRegisterOutput regId calleeTypeId state =
    { state with
        PendingRegisterOutputs =
          Map.add regId calleeTypeId state.PendingRegisterOutputs }

  /// Clear outputs left by a previous or completed function abstraction.
  member _.clearPendingRegisterOutputs state =
    { state with
        PendingRegisterOutputs = Map.empty }

  /// Initialize both initial SP and current SP to given value
  member _.initializeStackPointer value (state: AnalysisState) =
    { state with
        StackPointer = StackPointerState.initialize value }

  /// Set current SP to given value
  member _.setCurrentStackPointer value (state: AnalysisState) =
    { state with
        StackPointer = state.StackPointer.SetCurrent value }

  /// Set current SP to None
  member _.forgetCurrentStackPointer (state: AnalysisState) =
    { state with
        StackPointer = state.StackPointer.ForgetCurrent }

  /// Consume the pending callee output for a freshly defined SSA register.
  member _.consumePendingRegisterOutput (variable: Variable) state =
    match variable.Kind with
    | RegVar (_, registerId, _) ->
      match Map.tryFind registerId state.PendingRegisterOutputs with
      | Some typeId ->
        Some typeId,
        { state with
            PendingRegisterOutputs =
              Map.remove registerId state.PendingRegisterOutputs }
      | None -> None, state
    | _ -> None, state

  /// Load value of given address. If the address is not in AbsMem,
  /// return AbsVal Top
  member _.load memoryVersion address state =
    match absVal.tryGetUInt64 address with
    | None ->
      (* Address is not integer -> Return AbsVal Top *)
      absVal.top, None, state
    | Some address ->
      let location = memory.location memoryVersion address

      match memory.tryFind location state.Memory with
      | Some value ->
        (* Already stored -> Normal Load *)
        value.Value, Some value.TypeId, state
      | None ->
        (* New Location -> Add new Value *)
        let typeId, typeState = types.fresh state.Types
        let newState = { state with Types = typeState }
        let value = { Value = absVal.top; TypeId = typeId }

        absVal.top,
        Some typeId,
        { newState with
            Memory = memory.add location value newState.Memory }

  /// Store value to given address. Only if given address is integer,
  /// the value is tracked
  member _.store prevVersion newVersion address value valueTypeId state =
    match absVal.tryGetUInt64 address with
    | None ->
      (* Address is not integer -> Do not store *)
      valueTypeId, state
    | Some address ->
      (* Address is integer -> Store *)
      let typeId, typeState =
        match valueTypeId with
        | None -> types.fresh state.Types
        | Some id -> id, state.Types

      let updated = memory.updateVersion prevVersion newVersion state.Memory
      let location = memory.location newVersion address

      let valueMem = { Value = value; TypeId = typeId }

      Some typeId,
      { state with
          Memory = memory.add location valueMem updated
          Types = typeState }

  /// Join analysis state
  member this.join left right =
    { RegMap = regMap.join left.RegMap right.RegMap
      Memory = memory.join left.Memory right.Memory
      Types = types.join left.Types right.Types
      PhiTracking = PhiTracking.join left.PhiTracking right.PhiTracking
      CurrentRegisters =
        joinCurrentTypeIds left.CurrentRegisters right.CurrentRegisters
      CurrentRegisterValues =
        right.CurrentRegisterValues
        |> Map.fold
          (fun result registerId rightValue ->
            match Map.tryFind registerId result with
            | Some leftValue ->
              Map.add registerId (absVal.join leftValue rightValue) result
            | None -> Map.add registerId rightValue result)
          left.CurrentRegisterValues
      CurrentStackSlots =
        joinCurrentTypeIds left.CurrentStackSlots right.CurrentStackSlots
      CurrentStackSlotValues =
        right.CurrentStackSlotValues
        |> Map.fold
          (fun result offset rightValue ->
            match Map.tryFind offset result with
            | Some leftValue ->
              Map.add offset (absVal.join leftValue rightValue) result
            | None -> Map.add offset rightValue result)
          left.CurrentStackSlotValues
      PendingRegisterOutputs =
        right.PendingRegisterOutputs
        |> Map.fold
          (fun result registerId typeId -> Map.add registerId typeId result)
          left.PendingRegisterOutputs
      StackPointer = StackPointerState.join left.StackPointer right.StackPointer }
    |> this.mergePhiDemand Set.empty

module AnalysisStateDomain =
  let createWithProvenance platform startTypeId trackProvenance =
    AnalysisStateModule (platform, startTypeId, trackProvenance)

  /// Create analysis state handler starting with given type id
  let create platform startTypeId =
    createWithProvenance platform startTypeId false

  /// Create analysis state handler starting with type Id 0
  let createDefault platform = create platform 0
