module PointerAnalyzer.Platform.ELF.X86_32.Platform

open B2R2
open B2R2.FrontEnd
open B2R2.BinIR.SSA
open PointerAnalyzer.Platform.PlatformTypes
open PointerAnalyzer.Platform.ELF.X86_32

let private wordSize = 4

let private regId register = Intel.Register.toRegID register

let private esp = regId Intel.Register.ESP
let private eax = regId Intel.Register.EAX
let private ecx = regId Intel.Register.ECX
let private edx = regId Intel.Register.EDX
let private ebx = regId Intel.Register.EBX
let private ebp = regId Intel.Register.EBP
let private esi = regId Intel.Register.ESI
let private edi = regId Intel.Register.EDI

let private tryRegisterId (variable: Variable) =
  match variable.Kind with
  | RegVar (_, registerId, _) -> Some registerId
  | _ -> None

let private regParams = [ eax; edx; ecx ]

let private argumentRegisters = []

let private returnRegisters = [ eax ]

/// Ordered machine-word registers that may form an integer return value.
let private returnSlotRegisters = [ eax; edx ]

/// B2R2 represents the 80-bit ST0 as two SSA register components.
let private floatReturnSlotRegisters =
  [ regId Intel.Register.ST0A; regId Intel.Register.ST0B ]

let private x87ValueRegisters =
  [ Intel.Register.ST0A
    Intel.Register.ST0B
    Intel.Register.ST1A
    Intel.Register.ST1B
    Intel.Register.ST2A
    Intel.Register.ST2B
    Intel.Register.ST3A
    Intel.Register.ST3B
    Intel.Register.ST4A
    Intel.Register.ST4B
    Intel.Register.ST5A
    Intel.Register.ST5B
    Intel.Register.ST6A
    Intel.Register.ST6B
    Intel.Register.ST7A
    Intel.Register.ST7B ]
  |> List.map regId
  |> Set.ofList

let private callerSavedRegisters = Set.ofList [ eax; ecx; edx ]

let private calleeSavedRegisters = Set.ofList [ ebx; ebp; esi; edi ]

let private registerName registerId =
  Intel.Register.ofRegID registerId |> Intel.Register.toString

let private stackPointer = esp

let private trivialAddressRegisters = Set.ofList [ stackPointer ]

let private trivialValueRegisters =
  Set.union x87ValueRegisters
  <| Set.ofList
    [ regId Intel.Register.DF
      regId Intel.Register.IF
      regId Intel.Register.TF
      regId Intel.Register.CF
      regId Intel.Register.PF
      regId Intel.Register.AF
      regId Intel.Register.ZF
      regId Intel.Register.SF
      regId Intel.Register.OF ]

let private isTrivialAddress (variable: Variable) =
  match variable.Kind with
  | PCVar _ -> true
  | RegVar (_, registerId, _) -> Set.contains registerId trivialAddressRegisters
  | _ -> false

let private isTrivialValue (variable: Variable) =
  match variable.Kind with
  | RegVar (_, registerId, _) -> Set.contains registerId trivialValueRegisters
  | _ -> false

/// Returns the index of arguments passed by register
let private tryRegisterArgumentIndex (variable: Variable) =
  match tryRegisterId variable with
  | Some registerId -> argumentRegisters |> List.tryFindIndex ((=) registerId)
  | None -> None

/// Returns the index of arguments passed by register
let private tryCallRegisterArgumentIndex
  (_context: CallSiteStackContext)
  (registerId: RegisterID)
  =
  argumentRegisters |> List.tryFindIndex ((=) registerId)

(*
  Callee-side x86-32 stack arguments are represented by B2R2 as:
  arg0 = StackVar(-4), arg1 = StackVar(-8), ...
*)
let private tryParameterStackIndex (variable: Variable) =
  match variable.Kind with
  | StackVar (_, offset) when offset <= -wordSize ->
    Some (argumentRegisters.Length + -offset / wordSize - 1)
  | _ -> None

/// Get index of arguments (passed through stack) of given variable
let private tryCallStackIndex
  (context: CallSiteStackContext)
  (variable: Variable)
  =
  match context.StackPointer.TryDelta, variable.Kind with
  | Some returnAddressOffset, StackVar (_, offset) when
    offset < returnAddressOffset
    ->
    let distance = returnAddressOffset - offset

    if distance % wordSize <> 0 then
      None
    else
      let index = argumentRegisters.Length + distance / wordSize - 1

      if index >= context.ParameterCount then None else Some index
  | _ -> None

/// Get index of arguments (passed through stack) of given offset
let private tryCallStackSlotArgumentIndex
  (context: CallSiteStackContext)
  (offset: int)
  =
  match context.StackPointer.TryDelta with
  | Some returnAddressOffset when offset < returnAddressOffset ->
    let distance = returnAddressOffset - offset

    if distance % wordSize <> 0 then
      None
    else
      let index = argumentRegisters.Length + distance / wordSize - 1

      if index >= context.ParameterCount then None else Some index
  | _ -> None

/// Convert an exact active word-sized stack address to B2R2's canonical stack
/// offset. The x86 stack grows downward, so the active frame is bounded by the
/// current and initial stack pointers.
let private tryActiveStackSlotOffset
  (stackPointer: StackPointerState)
  (address: Addr)
  byteSize
  =
  match stackPointer.Initial, stackPointer.Current with
  | Some initial, Some current when byteSize = wordSize ->
    (* Stack passed argument must be seperated into wordSized Slot *)
    let size = uint64 byteSize

    if
      current <= address
      && address <= System.UInt64.MaxValue - size
      && address + size <= initial
    then
      let offset = initial - address

      if offset <= uint64 System.Int32.MaxValue && offset % size = 0UL then
        Some (int offset)
      else
        None
    else
      None
  | _ -> None

/// Return offset of Return Address is stored.
/// In B2R2, it transforms call instruction into push and jmp,
/// so offset of Return Address is offset of current SP
let private tryCallReturnAddressStackSlot (context: CallSiteStackContext) =
  context.StackPointer.TryDelta

/// Get index of return register of given variabel
let private tryReturnIndex (variable: Variable) =
  match tryRegisterId variable with
  | Some registerId -> returnRegisters |> List.tryFindIndex ((=) registerId)
  | None -> None

/// After call instruction, right next instruction of callsite is executed
let private tryCallReturnAddress (handle: BinHandle) (callSite: Addr) =
  let liftingUnit = handle.NewLiftingUnit ()

  match liftingUnit.TryParseInstruction callSite with
  | Ok instruction -> Some (callSite + uint64 instruction.Length)
  | Error _ -> None

let create () =
  { Kind = ElfX86_32
    Name = "ELF x86-32"

    WordSize = wordSize

    IsStack0Return = true

    StackPointer = stackPointer
    RegParams = regParams
    ArgumentRegisters = argumentRegisters
    MayBeCallArgument = fun variable ->
      match variable.Kind with
      | StackVar (_, offset) -> offset % wordSize = 0
      | RegVar (_, registerId, _) ->
        List.contains registerId argumentRegisters
        || List.contains registerId regParams
      | _ -> false
    ReturnRegisters = returnRegisters
    ReturnSlotRegisters = returnSlotRegisters
    FloatReturnSlotRegisters = floatReturnSlotRegisters
    CallerSavedRegisters = callerSavedRegisters
    CalleeSavedRegisters = calleeSavedRegisters
    RegisterName = registerName
    SyscallABI = Some (Syscall.create ())

    TrivialAddressRegisters = trivialAddressRegisters
    TrivialValueRegisters = trivialValueRegisters
    IsTrivialAddress = isTrivialAddress
    IsTrivialValue = isTrivialValue

    (*
      ToDo
        Since function abstraction already keeps the flow, this function may
        not be needed.
    *)
    TryCallReturnAddress = tryCallReturnAddress

    TryParameterIndex =
      fun variable ->
        tryRegisterArgumentIndex variable
        |> Option.orElseWith (fun () -> tryParameterStackIndex variable)
    TryCallArgumentIndex =
      fun context variable ->
        tryRegisterArgumentIndex variable
        |> Option.orElseWith (fun () -> tryCallStackIndex context variable)
    TryCallRegisterArgumentIndex = tryCallRegisterArgumentIndex
    TryCallStackSlotArgumentIndex = tryCallStackSlotArgumentIndex
    TryActiveStackSlotOffset = tryActiveStackSlotOffset
    TryCallReturnAddressStackSlot = tryCallReturnAddressStackSlot
    TryReturnIndex = tryReturnIndex }
