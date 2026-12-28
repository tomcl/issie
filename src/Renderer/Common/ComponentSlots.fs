module ComponentSlots

(*
    ComponentSlots.fs

    The one place that knows how a parameter slot maps onto a field of a ComponentType.

    A CompSlotName names an integer inside a component: a bus width, the value an input takes when
    undriven, one of a SplitN's output widths, a parameter bound by a custom component instance.

    Three copies of this mapping used to exist - one for the properties pane, one for simulation
    elaboration, one for reading port widths back when a custom component is placed - and they had
    drifted apart. An IO slot on a BusSelection was applied to the canvas but not to the
    simulation, so the sheet drawn and the sheet simulated disagreed. One place, so that cannot
    happen again.

    Compiled before the draw block so that symbol code can use it, and before ParameterAnalysis so
    that parameter propagation can resolve a whole canvas through it.
*)

open ParameterTypes
open CommonTypes

/// The slots whose field is an `int` in ComponentType: a width, an index, a bit position. Split
/// from trySetSlotValue only so that the narrowing from ParamInt happens once, before this is
/// reached, rather than in every case.
/// The component with `f` applied to the memory inside it, or None where it holds no memory.
///
/// The four memory components differ only in when they read and whether they can be written, so
/// every slot that names part of a memory applies to all four. The legacy `RAM`/`ROM`/`AsyncROM`
/// cases are deliberately absent: they carry the old Memory type with no Init field, and
/// FilesIO.getLatestComp turns each into its numbered form as a sheet loads, so nothing a slot can
/// reach is ever one of them.
let private withMemory (f: Memory1 -> Memory1) (compType: ComponentType) : ComponentType option =
    match compType with
    | ROM1 mem -> Some (ROM1 (f mem))
    | RAM1 mem -> Some (RAM1 (f mem))
    | AsyncROM1 mem -> Some (AsyncROM1 (f mem))
    | AsyncRAM1 mem -> Some (AsyncRAM1 (f mem))
    | _ -> None

let private trySetIntSlotValue (slot: CompSlotName) (value: int) (compType: ComponentType) : ComponentType option =
    match slot, compType with
    // the component's own width
    | Buswidth, Viewer _ -> Some (Viewer value)
    | Buswidth, BusCompare1 (_, cv, dt) -> Some (BusCompare1 (value, cv, dt))
    | Buswidth, BusCompare (_, cv) -> Some (BusCompare (value, cv))
    | Buswidth, BusSelection (_, lsb) -> Some (BusSelection (value, lsb))
    | Buswidth, Constant1 (_, cv, dt) -> Some (Constant1 (value, cv, dt))
    | Buswidth, Constant (_, cv) -> Some (Constant (value, cv))
    | Buswidth, NbitsAdder _ -> Some (NbitsAdder value)
    | Buswidth, NbitsAdderNoCin _ -> Some (NbitsAdderNoCin value)
    | Buswidth, NbitsAdderNoCout _ -> Some (NbitsAdderNoCout value)
    | Buswidth, NbitsAdderNoCinCout _ -> Some (NbitsAdderNoCinCout value)
    | Buswidth, NbitsXor (_, op) -> Some (NbitsXor (value, op))
    | Buswidth, NbitsAnd _ -> Some (NbitsAnd value)
    | Buswidth, NbitsNot _ -> Some (NbitsNot value)
    | Buswidth, NbitsOr _ -> Some (NbitsOr value)
    | Buswidth, NbitSpreader _ -> Some (NbitSpreader value)
    | Buswidth, SplitWire _ -> Some (SplitWire value)
    | Buswidth, Register _ -> Some (Register value)
    | Buswidth, RegisterE _ -> Some (RegisterE value)
    | Buswidth, Counter _ -> Some (Counter value)
    | Buswidth, CounterNoLoad _ -> Some (CounterNoLoad value)
    | Buswidth, CounterNoEnable _ -> Some (CounterNoEnable value)
    | Buswidth, CounterNoEnableLoad _ -> Some (CounterNoEnableLoad value)
    // the SHIFT input width follows the bus width
    | Buswidth, Shift (_, _, st) -> Some (Shift (value, shifterWidthFor value, st))
    | Buswidth, Input _ -> Some (Input value)
    | Buswidth, Input1 (_, dv) -> Some (Input1 (value, dv))
    | Buswidth, Output _ -> Some (Output value)
    // an IO port's width
    | IO _, Input1 (_, dv) -> Some (Input1 (value, dv))
    | IO _, Output _ -> Some (Output value)
    // the IO of an array design sheet: each is one port of the sheet, so its width is an IO width
    | IO _, BusOut _ -> Some (BusOut value)
    | IO _, MuxOut _ -> Some (MuxOut value)
    | IO _, JoinOut (_, n) -> Some (JoinOut (value, n))
    | IO _, JoinIn (_, n) -> Some (JoinIn (value, n))
    // which channel a join uses. Its own slot because a join has a width as well, and Buswidth is
    // not it - the width is the IO width above, as it is for every other port of a sheet.
    | JoinNum, JoinOut (w, _) -> Some (JoinOut (w, value))
    | JoinNum, JoinIn (w, _) -> Some (JoinIn (w, value))
    // the field that shares the IO slot for want of anywhere else. The other one, a BusCompare's
    // comparison value, is a bigint and so is set in trySetSlotValue itself.
    | IO _, BusSelection (w, _) -> Some (BusSelection (w, value))
    // the two widths of a memory. The data a memory already holds is left exactly as it is: a
    // width that no longer fits it is reported when the design is simulated, by
    // MemoryData.dataFitsWidths, rather than by throwing away locations the user typed.
    | MemoryAddressWidth, _ -> withMemory (fun mem -> {mem with AddressWidth = value}) compType
    | MemoryWordWidth, _ -> withMemory (fun mem -> {mem with WordWidth = value}) compType
    // one output of a SplitN
    | SplitNWidth idx, SplitN (n, widths, lsbs) when idx >= 0 && idx < List.length widths ->
        Some (SplitN (n, widths |> List.mapi (fun i w -> if i = idx then value else w), lsbs))
    | SplitNLSB idx, SplitN (n, widths, lsbs) when idx >= 0 && idx < List.length lsbs ->
        Some (SplitN (n, widths, lsbs |> List.mapi (fun i l -> if i = idx then value else l)))
    | _ -> None

/// The type with `value` put into the named slot, or None when the component has no such slot.
///
/// `Buswidth` is a component's own width. `IO` is the width of an Input or an Output - and also
/// the LSB of a BusSelection and the comparison value of a BusCompare, because on those two the
/// width has already taken `Buswidth` and the properties pane needs a second slot for a second
/// field (see SelectedComponentView.makeLsbBitNumberField). That overloading is unfortunate but
/// it is what is stored in existing sheets.
///
/// Some integers of a component are deliberately absent, because a parameter records a value and
/// not a change of shape:
///   - the input count of a GateN or a MergeN sets how many ports the component has, so there is
///     no CompSlotName for it and neither component can be parameterised at all;
///   - the output count of a SplitN is the same thing, so it has no slot - but the width and the
///     bit position of a GIVEN output are ordinary values, and SplitNWidth/SplitNLSB name them.
///     Those two are the only slots that can be out of range, and an index past the end of the
///     lists is no slot rather than a silently ignored one.
///
/// This is the one place a parameter value stops being a bigint. The three slots whose field is
/// already a bigint take it as it is - which is why parameter expressions evaluate in bigint at
/// all - and everything else is a width, an index or a bit position, and is narrowed here. A value
/// too large to be an int is no more applicable than a slot the component does not have, so it
/// comes back as None; it should have been stopped by the slot's own constraint before reaching
/// here, so the warning says that it was not.
/// The text a constant's or a bus comparator's symbol draws for `value`: the first of `written`
/// that still says that value, otherwise the value in decimal.
///
/// The symbol draws what the designer TYPED, in whatever notation says the value most clearly -
/// 0xC8 for an opcode, 0b1010 for a mask - and it did, until the value became a parameter box and
/// the text was rewritten as decimal on every change. A text is kept exactly as long as it still
/// means the component's value: an expression in a property, or a value since changed by one, can
/// no longer be read off the text, and the symbol must never draw a number the component has not
/// got.
let valueText (written: string option list) (value: ParamInt) : string =
    let says (text: string) =
        text <> ""
        && (parseExpression text |> Result.bind (evaluateParamExpression Map.empty)) = Ok value
    written
    |> List.choose (Option.map (fun text -> text.Trim()))
    |> List.tryFind says
    |> Option.defaultValue (string value)

/// The text a slot's value is written in on the component, where it has one: a constant's or a bus
/// comparator's value, which the symbol draws. Its properties box shows the same text, so that
/// the box and the schematic agree on how the value is written.
let writtenText (slot: CompSlotName) (compType: ComponentType) : string option =
    match slot, compType with
    | IO _, (Constant1 (_, _, text) | BusCompare1 (_, _, text)) when text.Trim() <> "" -> Some text
    | _ -> None

let trySetSlotValue (slot: CompSlotName) (value: ParamInt) (compType: ComponentType) : ComponentType option =
    match slot, compType with
    // the value a BusCompare compares against, and the value an input takes when undriven: both
    // bigint, so both hold values no int could
    | IO _, BusCompare (w, _) -> Some (BusCompare (w, value))
    | InputDefault, Input1 (w, _) -> Some (Input1 (w, Some value))
    // A constant's value, and what the current bus comparator compares against. Both are the
    // component's SECOND number, so both share the IO slot for the reason BusSelection's LSB does:
    // Buswidth is already the component's own width.
    //
    // The third field is the text the SYMBOL DRAWS, and it follows the value. A value set from a
    // property while the text still said what someone last typed would draw a number the component
    // no longer has - which is exactly what these two components put on the schematic. So the text
    // is kept while it still says the value, and is the value in decimal once it does not: see
    // valueText.
    | IO _, Constant1 (w, _, text) -> Some (Constant1 (w, value, valueText [Some text] value))
    | IO _, BusCompare1 (w, _, text) -> Some (BusCompare1 (w, value, valueText [Some text] value))
    // a parameter of the sheet inside a custom component, bound by this instance. Applying it
    // here is what carries a parameter down the sheet tree: elaboration descends using the
    // bindings of the component as processed.
    | CustomCompParam paramName, Custom cc ->
        let bindings = cc.ParameterBindings |> Option.defaultValue Map.empty
        Some (Custom { cc with ParameterBindings = Some (Map.add (ParamName paramName) (PInt value) bindings) })
    | _ ->
        match tryIntOfParamInt value with
        | Some intValue -> trySetIntSlotValue slot intValue compType
        | None ->
            Log.warn $"Parameter value {value} is too large for slot {slot}, which holds a whole \
                       number: the component is unchanged"
            None

/// True when the component has the named slot, so that a slot can be rejected where it is written
/// rather than quietly doing nothing where it is applied. The value is irrelevant: whether a slot
/// exists depends on the component's type and, for a SplitN output, on the index.
let slotApplies (slot: CompSlotName) (compType: ComponentType) : bool =
    trySetSlotValue slot 0I compType |> Option.isSome

/// The bounds a value must satisfy to be written into this slot of this component.
///
/// The other half of the mapping trySetSlotValue owns, and here for the same reason: what a slot
/// IS includes what may go in it, and the two kept apart is how they drifted. They were built
/// inline at each properties box instead, which had two consequences:
///
///   - a bound computed from the component's width was frozen at the width the box was showing
///     when the expression was typed. Parameterise the width, change the parameter, and an Input's
///     stored "must fit in 8 bits" outlived the 8;
///   - a value that arrived any other way was bounded by nothing. maxIssieBusWidth was enforced
///     only by these lists, so a width bound to a parent's parameter, or written by the sheet
///     description DSL, had no upper limit at all and the first thing to object was the simulator.
///
/// Derived, so it cannot go stale: every caller asks about the component as it is now. The
/// Constraints stored on a slot are still written as they were, for file compatibility, but are no
/// longer what a value is checked against.
///
/// The messages are the ones the boxes used to build, and are written for whoever typed the value:
/// see ParameterView.evaluateConstraints, which hands the author's text straight to the user.
let constraintsFor (slot: CompSlotName) (compType: ComponentType) : ParamConstraint list =
    let maxWidth = bigint CommonTypes.Constants.maxIssieBusWidth
    /// A width, of whatever it is a width of. The name qualifies which width only where the
    /// component has more than one thing that could be meant.
    let widthConstraints (what: string) = [
        MinVal (PInt 1I, $"{what} must be positive")
        MaxVal (PInt maxWidth, $"{what} cannot exceed {CommonTypes.Constants.maxIssieBusWidth}")
    ]
    /// A value that has to fit in a field of the given width. Computed in bigint, so the bound
    /// holds at every width - as `1 <<< width` did not, wrapping at 32 and leaving a wide input's
    /// default unchecked.
    let fitsIn (what: string) (width: int) = [
        MinVal (PInt 0I, $"{what} must be non-negative")
        MaxVal (PInt ((1I <<< width) - 1I), $"{what} must fit in {width} bits")
    ]
    /// A value in a field of the given width read as signed OR unsigned, which is the range
    /// NumberHelpers.checkWidth accepts and so what the text boxes these slots replaced accepted.
    /// A constant of -1 is an ordinary thing to write; refusing it here would take away something
    /// that worked.
    let fitsWidth (what: string) (width: int) =
        let bits = max 1 width
        [ MinVal (PInt -(1I <<< (bits - 1)), $"{what} must be at least {-(1I <<< (bits - 1))} in {bits} bits")
          MaxVal (PInt ((1I <<< bits) - 1I), $"{what} must fit in {bits} bits") ]
    /// The fewest bits that hold `value`: as an unsigned number, or - `signed` - read either way,
    /// as fitsWidth accepts it. A width is never less than 1, so neither is this.
    let bitsFor (signed: bool) (value: bigint) =
        let rec bitLength (n: bigint) = if n <= 0I then 0 else 1 + bitLength (n >>> 1)
        match signed, value < 0I with
        | _, false -> max 1 (bitLength value)
        | true, true -> bitLength (-value - 1I) + 1
        // a negative value never fits unsigned; its own slot says so, so the width adds nothing
        | false, true -> 1
    /// A width that must still hold the value the component already has. The value's own slot is
    /// bounded by the width; this is the same bound seen from the other side, and without it a
    /// width set by a parameter could shrink under a value typed when the component was drawn -
    /// which simulated, silently: a constant of 200 on a 4-bit bus, a comparator that could never
    /// match, an input default that was lost.
    let holds (what: string) (signed: bool) (value: bigint) =
        let bits = bitsFor signed value
        widthConstraints "Width"
        @ [MinVal (PInt (bigint bits), $"Width must be at least {bits} bits to hold the {what} {value}")]
    // a slot the component does not have holds nothing, so there is nothing to bound. Asked first
    // so that the width cases below need not each repeat which components have them.
    match slotApplies slot compType with
    | false -> []
    | true ->
        match slot, compType with
        // the second integer of a BusSelection or a BusCompare, which shares the IO slot because
        // Buswidth is already the component's own width
        | IO _, BusSelection _ -> [MinVal (PInt 0I, "LSB position must be non-negative")]
        | IO _, BusCompare (width, _) -> fitsIn "Comparison value" width
        | IO _, BusCompare1 (width, _, _) -> fitsWidth "Comparison value" width
        | IO _, Constant1 (width, _, _) -> fitsWidth "Constant value" width
        | InputDefault, Input1 (width, _) -> fitsIn "Default value" width
        // a parameter of the sheet inside a custom component instance. Its bounds are the child
        // sheet's, not this one's: the value has to satisfy whatever the slots it feeds require,
        // and those are expressions in the child's parameters, which cannot be evaluated here.
        // ParameterView.instanceBindingProblem checks them by resolving the child sheet.
        | CustomCompParam _, _ -> []
        // a memory's two widths. Both are bus widths - the address port and the data port are
        // buses like any other - so both take the ordinary width bounds, named so that a message
        // says which of the two was too large.
        | MemoryAddressWidth, _ -> widthConstraints "Address width"
        | MemoryWordWidth, _ -> widthConstraints "Data width"
        // which channel a join uses. Non-negative, and that is the whole bound: a channel number is
        // not a width, 0 is an ordinary value for one, and a number past the last copy is how a
        // chain's far end is left unmatched. Refusing negatives here is what keeps every derived
        // port name a valid label - a minus sign is not a character a label may contain - and it
        // costs nothing, since a chain running the other way is written by shifting the numbers up
        // rather than down. The number is checked again for every copy when the sheet is expanded,
        // because this bound sees only the value the sheet is drawn at.
        | JoinNum, _ -> [MinVal (PInt 0I, "Channel number must be non-negative")]
        | SplitNWidth _, _ -> widthConstraints "Width"
        | SplitNLSB _, _ ->
            [ MinVal (PInt 0I, "LSB must be non-negative")
              MaxVal (PInt maxWidth, $"LSB cannot exceed {CommonTypes.Constants.maxIssieBusWidth}") ]
        // every other slot the component can have is a width. The name qualifies which width only
        // on the two components that have more than one thing a width could mean.
        // the width of a component holding a value, which must not shrink under it
        | Buswidth, Constant1 (_, value, _) -> holds "constant value" true value
        | Buswidth, BusCompare1 (_, value, _) -> holds "comparison value" true value
        | Buswidth, BusCompare (_, value) -> holds "comparison value" false value
        | (Buswidth | IO _), Input1 (_, Some value) -> holds "default value" false value
        | _, SplitWire _ -> widthConstraints "Top (LSB) output width"
        | _, NbitSpreader _ -> widthConstraints "Output width"
        | _ -> widthConstraints "Width"

/// Apply `value` to the named slot, leaving the type alone where the component has no such slot.
/// Callers that can report a bad slot should use trySetSlotValue; this is for the paths that
/// cannot, where a slot recorded in an old file must not stop a sheet loading or simulating.
let setSlotValue (slot: CompSlotName) (value: ParamInt) (compType: ComponentType) : ComponentType =
    trySetSlotValue slot value compType |> Option.defaultValue compType

/// The first bound that `value` breaks in this slot of a component of this type, in the words its
/// author wrote for whoever set the value. None when it is within every bound.
///
/// The bounds are constants (see constraintsFor), so they are evaluated with no bindings at all.
let slotValueProblem (slot: CompSlotName) (value: ParamInt) (compType: ComponentType) : string option =
    constraintsFor slot compType
    |> List.tryPick (fun konst ->
        let bound, message, breaks =
            match konst with
            | MinVal (bound, message) -> bound, message, (fun limit -> value < limit)
            | MaxVal (bound, message) -> bound, message, (fun limit -> value > limit)
        match evaluateParamExpression Map.empty bound with
        | Ok limit when breaks limit -> Some message
        | _ -> None)

/// A slot value that its component cannot take: which slot, the value, and why not.
type SlotProblem = {
    Slot: CompSlotName
    Value: ParamInt
    Message: string
    }

/// A component type with all of these slot values applied - or, where any of them breaks a bound of
/// its slot, the first that does.
///
/// Every value is applied BEFORE any is checked, because some bounds depend on the component's
/// other slots: an Input's default has to fit its width, and checked one at a time it would be
/// judged against whatever width the component had before its own width slot was applied.
///
/// The one check of a resolved value against its bounds, so that every place that writes a value
/// worked out from parameters agrees on what may be written. Its cost is the slots of ONE
/// component: it is what a writer can afford to ask every time, and is no substitute for the
/// recursive walk that simulation makes - see GraphMerger.resolveSheet, which reports what this
/// finds there as an error.
let resolveComponent
        (slotValues: (CompSlotName * ParamInt) list)
        (compType: ComponentType)
        : Result<ComponentType, SlotProblem> =
    let resolved =
        (compType, slotValues)
        ||> List.fold (fun compType (slot, value) -> setSlotValue slot value compType)
    slotValues
    |> List.tryPick (fun (slot, value) ->
        slotValueProblem slot value resolved
        |> Option.map (fun message -> {Slot = slot; Value = value; Message = message}))
    |> function
       | None -> Ok resolved
       | Some problem -> Error problem

/// What componentsProblem and componentsProblemInCopies ask of one environment: the component at
/// fault, and the bound it breaks. The slots are sorted into components before the bindings are
/// given, so that asking it of every copy of an array sorts them once.
let private problemsAt
        (reached: (ParamSlot * ConstrainedExpr) list)
        (allSlots: ComponentSlotExpr)
        (typeOf: ComponentId -> ComponentType option)
        : ParamBindings -> (ComponentId * string) option =
    let reachedIds = reached |> List.map (fun (slot, _) -> slot.CompId) |> List.distinct
    let slotsByComp = allSlots |> Map.toList |> List.groupBy (fun (slot, _) -> slot.CompId) |> Map.ofList
    let components =
        reachedIds
        |> List.choose (fun compId ->
            typeOf compId
            |> Option.map (fun compType ->
                compId, compType, Map.tryFind compId slotsByComp |> Option.defaultValue []))
    fun bindings ->
        // an expression the box's value makes impossible to work out is itself the problem
        let unevaluable =
            reached
            |> List.tryPick (fun (slot, exprSpec) ->
                match evaluateParamExpression bindings exprSpec.Expression with
                | Error err -> Some (slot.CompId, $"This value could not be worked out. {err}")
                | Ok _ -> None)
        let outOfBounds () =
            components
            |> List.tryPick (fun (compId, compType, slots) ->
                slots
                |> List.choose (fun (slot, exprSpec) ->
                    evaluateParamExpression bindings exprSpec.Expression
                    |> Result.toOption
                    |> Option.map (fun value -> slot.CompSlot, value))
                |> fun slotValues -> resolveComponent slotValues compType
                |> function
                   | Ok _ -> None
                   | Error problem -> Some (compId, problem.Message))
        unevaluable |> Option.orElseWith outOfBounds

/// The first bound broken, at these bindings, by a component that `reached` names a slot of - in the
/// words its author wrote. None when every one of those components can take its values.
///
/// For the boxes that set a parameter: a sheet's own parameter, and an instance's binding of its
/// child's. Each component is resolved with ALL of its parameterised slots (`allSlots`), not only
/// the slot that uses the parameter, for the reason resolveComponent applies everything before
/// checking anything: checked against the component as it stands, a width and the default that
/// depends on it were each judged against the other's OLD value. Lowering P from 8 to 4 was
/// refused when the width was P and the default 2^P - 1, because 15 was judged against 8 bits'
/// worth of 255.
///
/// The cost is the slots of the components the parameter reaches, on one sheet.
let componentsProblem
        (bindings: ParamBindings)
        (reached: (ParamSlot * ConstrainedExpr) list)
        (allSlots: ComponentSlotExpr)
        (typeOf: ComponentId -> ComponentType option)
        : string option =
    problemsAt reached allSlots typeOf bindings |> Option.map snd

/// Which copy of an array component an environment is for: None on an ordinary sheet, which has
/// only itself.
type CopyEnvironment = {
    Copy: (ParamName * int) option
    Bindings: ParamBindings
    }

/// The bindings a sheet's components hold their values at: its properties and, on an array component,
/// the loop variable at 0. Copy 0 is the copy a sheet is stored as, and the one that stands for the
/// rest wherever the design is looked at without expanding it. The simulator expands every copy.
let inCopyZero (array: CommonTypes.ArrayInfo option) (bindings: ParamBindings) : ParamBindings =
    match array with
    | None -> bindings
    | Some info -> Map.add info.LoopParam (PInt 0I) bindings

/// The environments the hardware of a sheet is built in: one per copy of an array component, the
/// loop variable set to that copy, and the one environment of any other sheet.
///
/// A sequence, so that a check which stops at the first copy that fails builds no more of them.
let copyEnvironments (array: CommonTypes.ArrayInfo option) (bindings: ParamBindings) : CopyEnvironment seq =
    match array with
    | None -> Seq.singleton {Copy = None; Bindings = bindings}
    | Some info ->
        // a count out of range is reported as itself; it must not be walked
        let copies = CommonTypes.copiesOfArray info |> max 1 |> min CommonTypes.Constants.maxArrayCopies
        Seq.init copies (fun copy ->
            { Copy = Some (info.LoopParam, copy)
              Bindings = Map.add info.LoopParam (PInt (bigint copy)) bindings })

/// A complaint, saying which copy it is about.
let inCopy (env: CopyEnvironment) (message: string) : string =
    match env.Copy with
    | None -> message
    | Some (ParamName loop, copy) -> $"In copy {copy} ({loop} = {copy}): {message}"

/// As componentsProblem, for a sheet that may be an array component: every copy is checked, and
/// the component at fault is named.
///
/// Design-time, because it is a fact about ONE sheet: the copy count is a plain number on it, so
/// nothing here walks the design. What values an instance further up gives is the simulator's
/// walk to check, as it is for every sheet. A component none of whose slots uses the loop variable
/// is the same in every copy, so it is checked once. Run on an edit, never while drawing.
let componentsProblemInCopies
        (array: CommonTypes.ArrayInfo option)
        (bindings: ParamBindings)
        (reached: (ParamSlot * ConstrainedExpr) list)
        (allSlots: ComponentSlotExpr)
        (typeOf: ComponentId -> ComponentType option)
        : (ComponentId * string) option =
    match array with
    | None -> problemsAt reached allSlots typeOf bindings
    | Some info ->
        let varyingIds =
            slotsUsingParam info.LoopParam allSlots |> List.map (fun (slot, _) -> slot.CompId) |> Set.ofList
        let varying, steady = reached |> List.partition (fun (slot, _) -> Set.contains slot.CompId varyingIds)
        problemsAt steady allSlots typeOf (Map.add info.LoopParam (PInt 0I) bindings)
        |> Option.orElseWith (fun () ->
            match varying with
            | [] -> None
            | _ ->
                let check = problemsAt varying allSlots typeOf
                copyEnvironments array bindings
                |> Seq.tryPick (fun env ->
                    check env.Bindings |> Option.map (fun (compId, message) -> compId, inCopy env message)))

/// A sheet's canvas with every parameterised slot resolved at the given bindings, and the components
/// that could not be resolved because a value broke a bound of its slot.
///
/// A slot whose expression cannot be evaluated is skipped, so the widths that are known still come
/// out rather than the whole sheet failing. A component with a value out of bounds - a width that
/// comes to 0 or less, or more than Issie allows - is left entirely as it was: nothing derived from
/// this may hold such a value, because what holds it is drawn, and a symbol cannot draw a port of
/// -1 bits. Leaving it is not reporting it. The design is wrong at these bindings, and the
/// simulator's walk, which evaluates every slot of every instance, is what says so.
let resolveCanvasAtBindingsWithProblems
        (bindings: ParamBindings)
        (slots: ComponentSlotExpr)
        ((comps, conns): CanvasState)
        : CanvasState * (ComponentId * SlotProblem) list =
    // ParamSlot names its component by bare integer - those types compile before the id types
    let slotsOf (compId: ComponentId) =
        slots
        |> Map.toList
        |> List.filter (fun (slot, _) -> slot.CompId = compId)
    let resolve (comp: Component) =
        slotsOf comp.Id
        |> List.choose (fun (slot, exprSpec) ->
            evaluateParamExpression bindings exprSpec.Expression
            |> Result.toOption
            |> Option.map (fun value -> slot.CompSlot, value))
        |> fun slotValues -> resolveComponent slotValues comp.Type
        |> function
           | Ok compType -> {comp with Type = compType}, None
           | Error problem -> comp, Some (comp.Id, problem)
    let resolved = List.map resolve comps
    (List.map fst resolved, conns), List.choose snd resolved

/// A sheet's canvas with every parameterised slot resolved at the given bindings: see
/// resolveCanvasAtBindingsWithProblems, for callers with no use for what could not be resolved.
///
/// Here rather than in CanvasExtractor because two callers need it from opposite ends of the
/// compile order: the instance-signature code in CanvasExtractor, and the parameter propagation in
/// ParameterAnalysis that brings every sheet into line with what its design sets.
let resolveCanvasAtBindings
        (bindings: ParamBindings)
        (slots: ComponentSlotExpr)
        (canvas: CanvasState)
        : CanvasState =
    resolveCanvasAtBindingsWithProblems bindings slots canvas |> fst
