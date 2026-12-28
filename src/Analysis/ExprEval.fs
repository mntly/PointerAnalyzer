module PointerAnalyzer.Analysis.ExprEval

open B2R2
open B2R2.BinIR
open B2R2.BinIR.SSA
open PointerAnalyzer.Platform.PlatformTypes
open PointerAnalyzer.AbsDom.AbsVal
open PointerAnalyzer.AbsDom.AnalysisState
open PointerAnalyzer.AbsDom.TypeIdMap
open PointerAnalyzer.PreAnalysis.VariableCollector
open PointerAnalyzer.Analysis.RegParamValidator

/// <summary>
/// Type of constant value. This is checked by B2R2's
/// <see cref="B2R2.FrontEnd.BinFile.IContentAddressable.IsValidAddr" />.
/// </summary>
/// <remarks>
/// <c>AddressConstant</c> indicates the integer is possible address.
/// <c>ValueCount</c> indicates the integer is not address.
/// <c>UnknownConstant</c> indicates the case that it can not distinguish one
/// of above.
/// </remarks>
(*
  ToDo
    Do not use now
*)
type ConstantType =
  | AddressConstant
  | ValueConstant
  | UnknownConstant

/// <summary>
/// Classify the type of given bitvector. This is defined at PointerAnalyzer's
/// <see cref="PointerAnalyzer.Frontend.ConstantClassifier.ConstantClassifier.forBinary" />
/// </summary>
type ExprEvalConfig =
  { ClassifyConstant: BitVector -> ConstantType
    RegParamUsage: RegParamUsage option
    IsLive: Variable -> bool }

module ExprEvalConfig =
  let empty =
    { ClassifyConstant = fun _ -> ValueConstant
      RegParamUsage = None
      IsLive = fun _ -> true }

type ExprEvalModule (platform: Platform, config: ExprEvalConfig) =

  let absVal = AbsValDomain.create platform
  let stateDom = AnalysisStateDomain.createDefault platform

  new (platform: Platform) = ExprEvalModule (platform, ExprEvalConfig.empty)

  /// Add Value type constraint to given type Id
  member private _.markValue typeId state =
    match typeId with
    | Some typeId -> stateDom.addValue typeId state
    | None -> state

  /// Add Address type constraint to given type Id and set annotation for debug
  /// tracking
  member private _.markAddress annotation typeId state =
    match typeId with
    | Some typeId ->
      stateDom.demandPhi [ typeId ] state
      |> stateDom.addAddressWithAnnotation annotation typeId
    | None -> state

  member private _.allVariablesLive expr =
    variablesInExpr expr |> Seq.forall config.IsLive

  (* Evaluate Store. But, this should handled during evaluating stmt *)
  member this.EvalStore
    state
    newMemVersion
    prevMemVersion
    byteSize
    addressExpr
    valueExpr
    =
    let address, addressTypeId, state = this.Eval state addressExpr
    let state = this.markAddress "Store-memory address" addressTypeId state
    let value, valueTypeId, state = this.Eval state valueExpr

    (* Handle B2R2 fails to track SP *)
    let stackSlot =
      absVal.tryGetUInt64 address
      |> Option.bind (fun address ->
        platform.TryActiveStackSlotOffset state.StackPointer address byteSize)

    let state =
      if stackSlot.IsSome then
        match config.RegParamUsage with
        | Some usage -> usage.StackStore newMemVersion
        | None -> ()
        (*
          Storing StackSlot is same as copying value to StackVar. This case is
          handled similar with the case that PhiTracking handles.
        *)
        state
      else
        stateDom.demandPhi (Option.toList valueTypeId) state

    let storedTypeId, state =
      stateDom.store
        prevMemVersion
        newMemVersion
        address
        value
        valueTypeId
        state

    let state =
      stateDom.setCurrentStackMemorySlot
        address
        byteSize
        value
        storedTypeId
        state

    value, storedTypeId, state

  /// Evaluate expression
  member this.Eval state expr : AbsVal * TypeId option * AnalysisState =
    match expr with
    | Num bv ->
      // let typeId, state =
      //   match config.ClassifyConstant bv with
      //   | AddressConstant -> TypeIds.address, state
      //   | ValueConstant -> TypeIds.value, state
      //   | UnknownConstant -> stateDom.freshTypeId state

      (* absVal.ofBitVector bv, Some typeId, state *)
      (*
        Do not add constraint for constant integer:
        it can be used both address and Value
      *)
      absVal.ofBitVector bv, None, state

    | Var variable ->
      (* If new variable comes, assign new type Id *)
      (*
        Reading a variable does not consume a pending callee output. B2R2's
        tagged FunctionAbstraction definition performs that binding.
      *)
      (* Assign new type Id if new vaiable comes *)
      let typeId, state = stateDom.getOrFreshTypeId variable state
      (*
        An unseen read therefore remains unrelated to a callee output.
      *)
      let value = stateDom.findRegister variable state
      value, Some typeId, state

    | BinOp (op, _, leftExpr, rightExpr) ->
      let left, leftTypeId, state = this.Eval state leftExpr
      let right, rightTypeId, state = this.Eval state rightExpr

      let state =
        stateDom.demandPhi (List.choose id [ leftTypeId; rightTypeId ]) state

      let value = absVal.binOp op left right

      match op with
      | BinOpType.ADD
      | BinOpType.SUB ->
        let resultTypeId, state = stateDom.freshTypeId state

        (*
          Only add type constraint when given expression consists of only live
          SSA variables
        *)
        let state =
          match op, leftTypeId, rightTypeId, this.allVariablesLive expr with
          | BinOpType.ADD, Some left, Some right, true ->
            stateDom.addAddResult resultTypeId left right state
          | BinOpType.SUB, Some left, Some right, true ->
            stateDom.addSubResult resultTypeId left right state
          | _ -> state

        value, Some resultTypeId, state
      | _ -> value, None, state

    | Load (memoryVariable, size, addressExpr) ->
      (* Memory Load generate trivial address, do not need to check liveness *)
      let address, addressTypeId, state = this.Eval state addressExpr
      let state = this.markAddress "Load-memory address" addressTypeId state

      let value, id, state =
        stateDom.load memoryVariable.Identifier address state

      match config.RegParamUsage with
      | Some usage ->
        let address = absVal.tryGetUInt64 address

        let slot =
          address
          |> Option.bind (fun addr ->
            platform.TryActiveStackSlotOffset
              state.StackPointer
              addr
              (RegType.toByteWidth size))

        usage.Load address slot id state
      | None -> ()

      value, id, state

    | Store (sourceMemory, _, addressExpr, valueExpr) ->
      // this.EvalStore
      //   state
      //   sourceMemory.Identifier
      //   sourceMemory
      //   addressExpr
      //   valueExpr
      // printfn "This must handled by Def(Mem, Store)"
      failwith "[ExprEval.fs] Store: This must handled by Def(Mem, Store)"

    | Cast (kind, regType, innerExpr) ->
      let value, source, state = this.Eval state innerExpr
      let state = stateDom.demandPhi (Option.toList source) state
      let result = absVal.cast kind regType value
      let typeId, state = stateDom.freshTypeId state
      // result, Some typeId, stateDom.addValue typeId state
      result, Some typeId, state

    | Extract (innerExpr, regType, pos) ->
      let value, source, state = this.Eval state innerExpr
      let state = stateDom.demandPhi (Option.toList source) state
      let result = absVal.extract regType pos value
      let typeId, state = stateDom.freshTypeId state
      // result, Some typeId, stateDom.addValue typeId state
      result, Some typeId, state

    | RoundCtrl (modeExpr, _, bodyExpr) ->
      let _, mode, state = this.Eval state modeExpr
      let value, body, state = this.Eval state bodyExpr
      let state = stateDom.demandPhi (List.choose id [ mode; body ]) state
      value, body, state

    | RelOp (op, _, leftExpr, rightExpr) ->
      let left, leftTypeId, state = this.Eval state leftExpr
      let right, rightTypeId, state = this.Eval state rightExpr

      let state =
        stateDom.demandPhi (List.choose id [ leftTypeId; rightTypeId ]) state

      let result = absVal.relOp op left right
      let resultTypeId, state = stateDom.freshTypeId state

      // let state =
      //   state
      //   |> this.markValue leftTypeId
      //   |> this.markValue rightTypeId
      //   |> stateDom.addValue resultTypeId

      // result, Some resultTypeId, state
      // result, Some resultTypeId, stateDom.addValue resultTypeId state
      result, Some resultTypeId, state

    | UnOp (op, _, innerExpr) ->
      let value, innerTypeId, state = this.Eval state innerExpr
      let state = stateDom.demandPhi (Option.toList innerTypeId) state

      let result =
        match op with
        | UnOpType.NEG -> absVal.neg value
        | UnOpType.NOT -> absVal.not value
        | _ -> absVal.top

      let resultTypeId, state = stateDom.freshTypeId state

      // let state =
      //   state |> this.markValue innerTypeId |> stateDom.addValue resultTypeId

      result, Some resultTypeId, state

    | Ite (conditionExpr, _, trueExpr, falseExpr) ->
      let _, conditionTypeId, state = this.Eval state conditionExpr
      // let state = this.markValue conditionTypeId state
      let trueValue, trueTypeId, trueState = this.Eval state trueExpr
      let falseValue, falseTypeId, falseState = this.Eval state falseExpr
      let state = stateDom.join trueState falseState

      let state =
        stateDom.demandPhi
          (List.choose id [ conditionTypeId; trueTypeId; falseTypeId ])
          state

      let resultTypeId, state = stateDom.freshTypeId state

      let relatedTypeIds =
        [ Some resultTypeId; trueTypeId; falseTypeId ] |> List.choose id

      (*
        Add type constraint only when the expression is consisted of only live
        register
      *)
      let state =
        if this.allVariablesLive expr then
          stateDom.addSame relatedTypeIds state
        else
          state

      absVal.join trueValue falseValue, Some resultTypeId, state

    | ExprList exprs ->
      // let values, typeIds, state = this.evalMany state exprs
      // let value = List.fold absVal.join absVal.bot values
      // let presentTypeIds = List.choose id typeIds

      // match presentTypeIds with
      // | [] -> value, None, state
      // | _ ->
      //   let typeId, state = stateDom.freshTypeId state
      //   value, Some typeId, stateDom.addSame (typeId :: presentTypeIds) state
      (*
        ToDo
          When ExprList comes, and how to handle?
      *)
      failwith "[ExprEval.fs] ExprList: How should I handle this?"

    | FuncName _ -> absVal.bot, None, state

    | Undefined _ -> absVal.bot, None, state

module ExprEvalDomain =
  let createWithConfig platform config = ExprEvalModule (platform, config)

  let create platform = ExprEvalModule platform

  let createFromString platform =
    PointerAnalyzer.Platform.Platform.ofString platform |> create
