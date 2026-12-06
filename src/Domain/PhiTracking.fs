module PointerAnalyzer.AbsDom.PhiTracking

open B2R2.BinIR.SSA
open PointerAnalyzer.AbsDom.TypeIdMap
open PointerAnalyzer.AbsDom.TypeConstraint
open PointerAnalyzer.AbsDom.TypeState

/// Nodes exist only for value copies and PHIs encountered by main analysis.
type PendingNode =
  { Variable: Variable option
    Sources: Set<TypeId>
    Equality: Set<TypeId> option
    Origin: ConstraintOrigin option }

/// <summary>
/// Tracks deferred PHI type constraints and value-copy dependencies during
/// main analysis.
/// </summary>
/// <remarks>
/// <c>Enabled</c> indicates whether runtime PHI tracking is enabled.
/// <c>Nodes</c> maps destination type ID(result type ID) to pending copy or
/// PHI records, including source type IDs and any deferred equality and its
/// origin (PendingNode).
/// <c>Demanded</c> stores type IDs whose relationships are needed. Available
/// pending constraints are activated(inserted into main type constraint);
/// otherwise, demand is remembered for records(related type constraints)
/// encountered later.
/// <c>PhiIds</c> stores destination and source type IDs encountered during
/// PHI evaluation. Together with Demanded, it prevents type IDs allocated only
/// for unused PHIs from being counted as consumed parameters. For example,
/// argument register is used as temporal register at some branch, then PHI
/// instruction maps it with _0 identifier even the function does not get
/// arguemtn.
/// </remarks>
type PhiTrackingState =
  { Enabled: bool
    Nodes: Map<TypeId, PendingNode>
    Demanded: Set<TypeId>
    PhiIds: Set<TypeId> }

let empty =
  { Enabled = false
    Nodes = Map.empty
    Demanded = Set.empty
    PhiIds = Set.empty }

let private typeDom = TypeStateDomain.createDefault ()

/// Remember consumption even before a loop/forward PHI is encountered.
let demand ids graph types =
  let rec loop pending graph types =
    match pending with
    | [] -> graph, types
    | id :: rest when Set.contains id graph.Demanded -> loop rest graph types
    | id :: rest ->
      let graph =
        { graph with
            Demanded = Set.add id graph.Demanded }

      match Map.tryFind id graph.Nodes with
      | None -> loop rest graph types
      | Some node ->
        let types =
          match node.Equality with
          | None -> types
          | Some equality ->
            let saved = types.CurrentOrigin

            let activated =
              typeDom.addSame
                equality
                { types with
                    CurrentOrigin = node.Origin }

            { activated with CurrentOrigin = saved }

        let graph =
          { graph with
              Nodes = Map.remove id graph.Nodes }

        loop (Set.toList node.Sources @ rest) graph types

  if graph.Enabled then
    loop (Seq.toList ids) graph types
  else
    graph, types

/// Called at copies or at the PHI instruction itself.
/// For `A := B`, type Id of A is `id`, B is `variable`,
/// and type Id of B is `sources`.
let register id variable sources equality origin graph types =
  if not graph.Enabled then
    graph, types
  else
    let sources = Set.remove id (Set.ofSeq sources)

    let graph =
      match equality with
      | Some ids ->
        { graph with
            PhiIds = Set.union ids graph.PhiIds }
      | None -> graph

    if Set.contains id graph.Demanded then
      let types =
        match equality with
        | None -> types
        | Some ids ->
          let saved = types.CurrentOrigin

          let activated =
            typeDom.addSame ids { types with CurrentOrigin = origin }

          { activated with CurrentOrigin = saved }

      demand sources graph types
    else
      let node =
        match Map.tryFind id graph.Nodes with
        | Some old ->
          { old with
              Variable = Option.orElse old.Variable variable
              Sources = Set.union old.Sources sources
              Equality = Option.orElse old.Equality equality
              Origin = Option.orElse old.Origin origin }
        | None ->
          { Variable = variable
            Sources = sources
            Equality = equality
            Origin = origin }

      { graph with
          Nodes = Map.add id node graph.Nodes },
      types

/// Given `roots`, expand PHIed SSA varible used as function argument/return
/// value, and filtering the type constraint generated from PHI instruction
/// based on expanded `roots`.
/// "Mark-and-Sweep Garbage Collection"
let retain roots hasSsaUses graph =
  (*
    Based on given roots, expand PHIed SSA variable that is used using
    `hasSsaUses` function.
  *)
  let roots =
    graph.Nodes
    |> Map.fold
      (fun roots id node ->
        match node.Variable with
        | Some variable when hasSsaUses variable -> Set.add id roots
        | _ -> roots)
      (Set.ofSeq roots)

  (*
    Recursivly find out the sources of PHI instruction from the PHIed SSA
    variable used as function argument/return value.
  *)
  let rec mark pending seen =
    match pending with
    | [] -> seen
    | id :: rest when Set.contains id seen -> mark rest seen
    | id :: rest ->
      let sources =
        Map.tryFind id graph.Nodes
        |> Option.map (fun node -> Set.toList node.Sources)
        |> Option.defaultValue []

      mark (sources @ rest) (Set.add id seen)

  (* All type Ids used as the operand of the live PHI instruction *)
  let reachable = mark (Set.toList roots) Set.empty

  (* Extract only used PHIed SSA variable *)
  { graph with
      Nodes = Map.filter (fun id _ -> Set.contains id reachable) graph.Nodes }

/// Join of PhiTracking State
let join left right =
  let nodes =
    Map.fold
      (fun nodes id node ->
        match Map.tryFind id nodes with
        | None -> Map.add id node nodes
        | Some old ->
          Map.add
            id
            { old with
                Sources = Set.union old.Sources node.Sources }
            nodes)
      left.Nodes
      right.Nodes

  { Enabled = left.Enabled || right.Enabled
    Nodes = nodes
    Demanded = Set.union left.Demanded right.Demanded
    PhiIds = Set.union left.PhiIds right.PhiIds }

/// Handle lost PHI, Copy type constraint due to Join.
/// If some type id exist in Nodes some path, and Demanded other path, then the
/// type constraints corresponding this type id is not inserted into main type
/// constraint.
let reconcile graph types =
  (*
    First, remove type ids existing both Nodes and Demanded from Demanded.
    The `demand` function will check these type ids and insert type constraints
    into main constraint. Then These type ids are inserted Demanded.
  *)
  let ready =
    graph.Nodes
    |> Map.keys
    |> Seq.filter (fun id -> Set.contains id graph.Demanded)
    |> Set.ofSeq

  let graph =
    { graph with
        Demanded = Set.difference graph.Demanded ready }

  demand ready graph types
