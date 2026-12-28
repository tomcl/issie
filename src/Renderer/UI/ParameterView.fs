module ParameterView

open ParameterTypes
open EEExtensions
open VerilogTypes
open Fulma
open Fable.React
open Fable.React.Props

open JSHelpers
open ModelType
open CommonTypes
open PopupHelpers
open Sheet.SheetInterface
open DrawModelType
open Optics
open Optics.Operators
open Optic
open Fulma.Extensions.Wikiki

//------------------------------------------------------------------------------------------------
//------------------------------ Handle parameters defined on design sheets ----------------------
//------------------------------------------------------------------------------------------------

(*
 * Parameters are symbols defined constant values that can be used in the design.
 * Parameter definitions have integer default values given in the sheet definition (properties pane).
 * These can be over-ridden per instance by definitions in the component instance (properties pane).
 * Parameter values can in general be defined using parameter expressions containing in-scope parameters
 * Parameter scope is currently defined to be all component instances on the parameter sheet.
 * Parameters are used in parameter expressions in the properties pane of components.
 *
 * See Common/parameterTypes.fs for the types used to represent parameters and parameter expressions.
 *)



// Lenses & Prisms for accessing sheet parameter information


/// The open sheet's parameter data, which reads as empty on a sheet that declares none and is
/// CREATED by writing to it.
///
/// Composed through lcParameterDefs_, a lens, rather than lcParameterSlots_, a prism. Prism onto
/// prism gives an optic whose setter silently does nothing when the outer get is None, so every
/// write to a sheet with no parameter data yet was dropped - and that is precisely the sheet a
/// first declaration goes to. Two write paths existed because of it: this one, and a hand-written
/// one that special-cased None. There is one now.
let lcParameterInfoOfModel_ = openLoadedComponentOfModel_ >?> lcParameterDefs_
let paramSlotsOfModel_ = lcParameterInfoOfModel_ >?> paramSlots_
/// The open sheet's parameter DECLARATIONS (defaults with descriptions).
/// Use paramBindingsOfModel below where an evaluation environment is wanted.
let defaultBindingsOfModel_ = lcParameterInfoOfModel_ >?> defaultBindings_

/// The open sheet's default bindings as an evaluation environment.
///
/// On an ARRAY DESIGN SHEET the loop variable is in scope too, at 0. It is not a declared property
/// of the sheet - it is named by the array settings and has a value only inside a copy, which is
/// why nothing else in the parameter system has to know about it: it is absent from
/// DefaultBindings, so the properties list does not show it, no instance binds it and propagation
/// never sees it. What it does need is to be in scope HERE, because using it is the whole point -
/// a Bus select whose LSB is `i` is what makes one copy of the sheet differ from the next. Zero is
/// the value the sheet is drawn at, so a box shows what copy 0 would have.
/// Bindings with the open sheet's loop variable added, at 0, when it is an array component.
///
/// Separate from paramBindingsOfModel because the environment is not always the sheet's declared
/// defaults: setting a property evaluates every slot against the value just typed, and doing that
/// without the loop variable skipped exactly the slots the array feature exists for.
let withLoopVariable (model: Model) (bindings: ParamBindings) : ParamBindings =
    match model.CurrentProj with
    | None -> bindings
    | Some proj ->
        proj.LoadedComponents
        |> List.tryFind (fun ldc -> ldc.Name = proj.OpenFileName)
        |> Option.bind (fun ldc -> ldc.ArrayInfo)
        |> function
           | None -> bindings
           | Some info -> bindings |> Map.add info.LoopParam (PInt 0I)

let paramBindingsOfModel (model: Model) : ParamBindings =
    model
    |> get defaultBindingsOfModel_
    |> Option.defaultValue Map.empty
    |> bindingsOf
    |> withLoopVariable model

module Constants =
    /// The most copies of an array component inside another that are checked as a value is typed:
    /// the copies of the one times the copies of the other. See instanceExprProblem.
    let maxNestedCopiesChecked = 4096

let modelToSymbols = sheet_ >-> SheetT.wire_ >-> BusWireT.symbol_ >-> SymbolT.symbols_

/// The kind of component this is, in the words a user would use for it.
///
/// Not Symbol.getComponentLegend, which is the text drawn inside the symbol: that bakes in bit
/// counts and rotation, and the pane shows the width in its own box right below.
/// Legacy types are named rather than refused. This renders above everything else in the pane, so
/// a component that cannot be named must not take the whole pane down with it.
let componentTypeName (ct: ComponentType) : string =
    match ct with
    | Input1 _ | Input _ -> "Input"
    | Output _ -> "Output"
    | BusOut _ -> "Bus output"
    | MuxOut _ -> "Array output"
    | JoinOut _ -> "Join out"
    | JoinIn _ -> "Join in"
    // never selected on a canvas: made by expanding an array sheet, and named here because the
    // waveform viewer shows them and this match is what names a component to the user
    | ArrayMerge _ -> "Array bus merge"
    | ArrayMux _ -> "Array multiplexer"
    | Viewer _ -> "Viewer"
    | IOLabel -> "Net label"
    | NotConnected -> "Not connected"
    | Constant1 _ | Constant _ -> "Constant"
    | BusSelection _ -> "Bus selection"
    | BusCompare _ | BusCompare1 _ -> "Bus compare"
    | Not -> "Not gate"
    | GateN (gateType, n) ->
        let gate = $"{gateType}"
        $"{n}-input {gate[0..0].ToUpper() + gate[1..]} gate"
    | Decode4 -> "Decoder"
    | Mux2 | Mux4 | Mux8 -> "Multiplexer"
    | Demux2 | Demux4 | Demux8 -> "Demultiplexer"
    | NbitsAdder _ | NbitsAdderNoCin _ | NbitsAdderNoCout _ | NbitsAdderNoCinCout _ -> "Adder"
    | NbitsXor (_, Some Multiply) -> "Multiplier"
    | NbitsXor _ -> "Xor-N block"
    | NbitsAnd _ -> "And-N block"
    | NbitsOr _ -> "Or-N block"
    | NbitsNot _ -> "Not-N block"
    | NbitSpreader _ -> "Bus spreader"
    | MergeWires | MergeN _ -> "Merge"
    | SplitWire _ | SplitN _ -> "Split"
    | DFF -> "D flip-flop"
    | DFFE -> "D flip-flop with enable"
    | Register _ -> "Register"
    | RegisterE _ -> "Register with enable"
    | Counter _ | CounterNoLoad _ | CounterNoEnable _ | CounterNoEnableLoad _ -> "Counter"
    | AsyncROM1 _ | AsyncROM _ -> "Asynchronous ROM"
    | ROM1 _ | ROM _ -> "Synchronous ROM"
    | RAM1 _ | RAM _ -> "Synchronous RAM"
    | AsyncRAM1 _ -> "Asynchronous-read RAM"
    | Shift (_, _, LSL) -> "Shift left"
    | Shift (_, _, LSR) -> "Shift right"
    | Shift (_, _, ASR) -> "Arithmetic shift right"
    | Custom custom -> custom.Name

/// What to call a component in a message: its label or, for the kinds that are usually given none
/// (a bus select, a splitter), what kind of component it is.
let componentName (comp: Component) : string =
    match comp.Label with
    | "" -> componentTypeName comp.Type
    | label -> label

/// Evaluates a list of constraints got from slots against a set of parameter bindings to
/// check what values of param are allowed.
///
/// Pure: the constraints that are not met are returned, not dispatched. This used to send a
/// notification from inside a List.filter, and one of its two callers is editParameterBox's
/// isDisabled - which the popup asks, while rendering, whether its button should be greyed out. A
/// constraint that could not be evaluated would have dispatched from there, re-rendered, and
/// dispatched again. It also sent SetPopupDialogText, which is where some popups keep the text the
/// user is typing.
///
/// Everything the caller has to say is carried in the ParamConstraint it gets back, which is where
/// the caller already looks for it: a bound that cannot be worked out comes back as a constraint
/// whose message says so.
let evaluateConstraints
        (paramBindings: ParamBindings)
        (exprSpecs: ConstrainedExpr list)
            : Result<Unit, ParamConstraint list> =

    /// The constraints on one expression that its value does not meet.
    let unmetConstraints (exprSpec: ConstrainedExpr) =
        match ParameterTypes.evaluateParamExpression paramBindings exprSpec.Expression with
        // an expression that cannot be evaluated fails its constraints: returning no failures here
        // would let an undefined value through the guard
        | Error err -> [MinVal (exprSpec.Expression, $"This value could not be worked out. {err}")]
        | Ok value ->
            exprSpec.Constraints
            |> List.choose (fun konst ->
                let bound, message =
                    match konst with
                    | MaxVal (bound, message) | MinVal (bound, message) -> bound, message
                match ParameterTypes.evaluateParamExpression paramBindings bound with
                // a bound that cannot be worked out cannot pass the value it guards
                | Error err -> Some (MinVal (bound, $"{message} - but that limit could not be worked out. {err}"))
                | Ok limit ->
                    match konst with
                    | MaxVal _ when value > limit -> Some konst
                    | MinVal _ when value < limit -> Some konst
                    | _ -> None)

    match exprSpecs |> List.collect unmetConstraints with
    | [] -> Ok ()
    | unmet -> Error unmet


// Generates a ParameterExpression from input text
// Operators are left-associative
// parseExpression has been moved to ParameterTypes module


/// Get LoadedComponent for currently open sheet
/// This cannot fail, because LoadedComponent must be loaded for sheet to be open
let getCurrentSheet model = 
    let sheetName = 
        match model.CurrentProj with
        | Some proj -> proj.OpenFileName
        | None -> failwithf "Cannot find sheet because no project is open"

    model
    |> ModelHelpers.tryGetLoadedComponents
    |> List.tryFind (fun lc -> lc.Name = sheetName)
    |> function
       | Some lc -> lc
       | None -> failwithf "No loaded component with same name as open sheet"


/// The parameter data of a sheet, empty where it declares none. Every reader goes through
/// CommonTypes.lcParameterDefs_, which is also what writing to a sheet goes through.
let getParamDefs (loadedComponent: LoadedComponent) : ParameterDefs =
    loadedComponent ^. lcParameterDefs_

/// Get the parameter declarations (defaults and descriptions) for a LoadedComponent
let getDefaultParamDefs loadedComponent : ParamDefinitions =
    (getParamDefs loadedComponent).DefaultBindings

/// Get default parameter bindings for LoadedComponent, for use as an evaluation environment
let getDefaultParams loadedComponent : ParamBindings =
    getDefaultParamDefs loadedComponent |> bindingsOf


/// Get the parameterised slots of a LoadedComponent
let getParamSlots loadedComponent : ComponentSlotExpr =
    (getParamDefs loadedComponent).ParamSlots

/// Get current loaded component parameter info
/// Returns empty maps for ParamSlots and DefaultBindings if None
let getLCParamInfo (model: Model) =
    model
    |> get lcParameterInfoOfModel_
    |> Option.defaultValue {ParamSlots = Map.empty; DefaultBindings = Map.empty}

/// Update a custom component's input/output label widths based on parameter evaluations.
/// The width rewrite itself is CanvasExtractor.withPortWidths, which propagation also uses, so an
/// instance resized by an edit and one resized by a recomputation come out the same shape.
let updateCustomComponent (labelToEval: Map<string, int>) (newBindings: ParamBindings) (comp: Component) : Component =
    match comp.Type with
    | Custom customComponent ->
        let updatedCustom =
            {CanvasExtractor.withPortWidths labelToEval customComponent with
                ParameterBindings = Some newBindings}
        { comp with Type = Custom updatedCustom }
    | _ -> comp

/// The port widths an instance of `childSheet` has when it binds its parameters as given.
///
/// The work is CanvasExtractor.signatureOfInstance's, which is the one place that knows what an
/// instance's ports are; this only turns its answer into the label-to-width map that
/// updateCustomComponent wants. The label comes from the child sheet's Input or Output COMPONENT,
/// not from the `IO` slot that sets its width, so a port renamed since its slot was created is
/// still sized by that slot - see ParameterTypes.sameSlotName.
let portWidthsOfInstance
        (ldcs: LoadedComponent list)
        (parentBindings: ParamBindings)
        (childSheet: string)
        (instanceBindings: ParamBindings)
        : Map<string, int> =
    // Only widths that could be worked out. A binding that makes a width inside the child 0 or
    // less leaves the instance's ports as they were - see syncInstancePorts, which does the same
    // for the sheets that are not open - and the simulator's walk reports the value.
    match CanvasExtractor.signatureOfInstanceWithCertainty ldcs parentBindings childSheet instanceBindings with
    | Some ((ins, outs), true) -> ins @ outs |> Map.ofList
    | _ -> Map.empty

/// What is wrong, in the words of whoever the message was written for, with setting one parameter
/// of an instance of `childSheet` to `value`.
///
/// An instance binding used to be checked against nothing at all: the boxes that set one pass an
/// empty constraint list, so the bounds a width must satisfy - at least one bit, at most
/// maxIssieBusWidth - applied only to a value typed straight into a component's own box. Binding a
/// child parameter to a hundred thousand sized the child's ports at a hundred thousand bits, and
/// the first thing to object was the simulator allocating them.
///
/// The bounds cannot be handed to paramInputField as a ParamConstraint list, which is why this is
/// a function instead. They belong to the slots of the CHILD sheet, and are expressions in the
/// CHILD's parameters; paramInputField evaluates its constraints in the parameters of the sheet
/// the instance sits on, where those mean nothing. So the check resolves the child sheet at the
/// bindings it would have - the same thing editParameterBox does for the open sheet, and the same
/// constraints, derived by ComponentSlots.constraintsFor from each slot's own component.
///
/// Only the slots that USE the parameter are checked. Every other slot is being evaluated at
/// values this box is not setting, so a complaint from one would name the wrong box.
let instanceBindingProblem
        (ldcs: LoadedComponent list)
        (childSheet: string)
        // The bindings the child sheet resolves at, before this value is applied:
        // CanvasExtractor.effectiveInstanceBindings, so the other parameters hold what the
        // instance actually gives them rather than the sheet's own defaults.
        (baseBindings: ParamBindings)
        (name: ParamName)
        (value: ParamInt)
        : Result<unit, ParamError> =
    match ldcs |> List.tryFind (fun ldc -> ldc.Name = childSheet) with
    // no such sheet, so nothing to check against; the missing dependency is reported elsewhere
    | None -> Ok ()
    | Some childLdc ->
        let slots = ParameterAnalysis.sheetParamSlots childLdc
        let bindings = Map.add name (PInt value) baseBindings
        let typeOfComp =
            fst childLdc.CanvasState
            |> List.map (fun comp -> comp.Id, comp.Type)
            |> Map.ofList
        // as elsewhere, only the first problem: one bad value usually breaks the same bound on
        // several components, and a column of repeated sentences reads as noise
        match ComponentSlots.componentsProblemInCopies
                childLdc.ArrayInfo bindings (ParameterTypes.slotsUsingParam name slots) slots
                (fun compId -> Map.tryFind compId typeOfComp) with
        | None -> Ok ()
        | Some (_, err) -> Error err

/// As instanceBindingProblem, for the EXPRESSION an instance on the open sheet binds a parameter
/// to. Where the open sheet is an array component the expression may name its loop variable, so
/// each copy may give the child a different value and every one is checked - but only once for each
/// different set of values, which for an expression that does not use the loop variable is one.
///
/// `childBindingsAt` is what the child sheet resolves at, given the environment of one copy.
let instanceExprProblem
        (model: Model)
        (ldcs: LoadedComponent list)
        (childSheet: string)
        (childBindingsAt: ParamBindings -> ParamBindings)
        (name: ParamName)
        (expr: ParamExpression)
        : Result<unit, ParamError> =
    let childCopies =
        ldcs
        |> List.tryFind (fun ldc -> ldc.Name = childSheet)
        |> Option.bind (fun ldc -> ldc.ArrayInfo)
        |> Option.map copiesOfArray
        |> Option.defaultValue 1
    let candidates =
        ComponentSlots.copyEnvironments (ModelHelpers.openSheetArrayInfo model) (paramBindingsOfModel model)
        |> Seq.map (fun env ->
            env, ParameterTypes.evaluateParamExpression env.Bindings expr, childBindingsAt env.Bindings)
        |> List.ofSeq
        |> List.distinctBy (fun (_, value, bindings) -> value, Map.toList (Map.remove name bindings))
    // An array inside an array multiplies the two counts. Past a point only the first and last
    // copies out here are checked, which is where a value that grows or shrinks goes wrong; the
    // simulator's walk sees the rest.
    let checkedHere =
        match List.length candidates * childCopies > Constants.maxNestedCopiesChecked with
        | true -> [List.head candidates; List.last candidates]
        | false -> candidates
    let describe env message =
        match candidates with
        | [_] -> message
        | _ -> ComponentSlots.inCopy env message
    checkedHere
    |> List.tryPick (fun (env, value, bindings) ->
        value
        |> Result.bind (instanceBindingProblem ldcs childSheet bindings name)
        |> function
           | Ok () -> None
           | Error message -> Some (describe env message))
    |> function
       | None -> Ok ()
       | Some message -> Error message

/// The open sheet's slots, without those of components that have been deleted from it: a slot whose
/// component has gone stays, in case the deletion is undone, until the sheet is saved.
let paramSlotsOnCanvas (model: Model) : ComponentSlotExpr =
    model
    |> get paramSlotsOfModel_
    |> Option.defaultValue Map.empty
    |> Map.filter (fun slot _ -> Map.containsKey slot.CompId model.Sheet.Wire.Symbol.Symbols)

/// What is wrong with the slots of the open sheet, in any copy where it is an array component,
/// naming the component. `array` and `bindings` are what the sheet would have.
let private slotsProblemAt (model: Model) (array: ArrayInfo option) (bindings: ParamBindings) : string option =
    let symbols = model.Sheet.Wire.Symbol.Symbols
    let slots = paramSlotsOnCanvas model
    ComponentSlots.componentsProblemInCopies array bindings (Map.toList slots) slots
        (fun compId -> Map.tryFind compId symbols |> Option.map (fun sym -> sym.Component.Type))
    |> Option.map (fun (compId, message) -> $"{componentName symbols[compId].Component}: {message}")

/// What would be wrong with the slots of the open sheet if its array settings were these.
let sheetSlotsProblem (model: Model) (array: ArrayInfo option) : string option =
    slotsProblemAt model array (paramBindingsOfModel model)

/// What would be wrong with a component of an array component, in any copy, if these of its slots
/// were set to these expressions: None on an ordinary sheet, where the box's own checks say
/// everything.
///
/// The component is checked whole, since one slot bounds another. So a component that was already
/// wrong in some copy complains whichever of its boxes is edited, and a complaint it had before the
/// edit is not held against the edit: refusing it would refuse the way out.
let private editProblemInCopies
        (model: Model)
        (comp: Component)
        (edits: (CompSlotName * ParamExpression) list)
        : string option =
    match ModelHelpers.openSheetArrayInfo model with
    | None -> None
    | Some info ->
        let problemOf (slots: ComponentSlotExpr) =
            ComponentSlots.componentsProblemInCopies
                (Some info) (paramBindingsOfModel model) (Map.toList slots) slots (fun _ -> Some comp.Type)
            |> Option.map snd
        let before =
            model
            |> get paramSlotsOfModel_
            |> Option.defaultValue Map.empty
            |> Map.filter (fun slot _ -> slot.CompId = comp.Id)
        let after =
            (before, edits)
            ||> List.fold (fun slots (compSlot, expr) ->
                ParameterTypes.addSlot
                    {CompId = comp.Id; CompSlot = compSlot} {Expression = expr; Constraints = []} slots)
        match problemOf after with
        | None -> None
        | found when found = problemOf before -> None
        | found -> found

/// Every join on the open sheet carrying the given channel name, whichever direction it faces.
///
/// A channel is one signal, so its joins are one width: a JoinOut of 8 bits read by a JoinIn of 4
/// is not a design that means anything. Rather than checking for that state and reporting it, the
/// width is set on all of them together and the state never exists.
///
/// `channel` is taken as TYPED and put through the same normalisation a label gets on its way onto
/// a component, so that every caller matches the same way. One asks with a stored label and the
/// other with what someone is typing into a dialog box: labels are uppercased as they are made, so
/// comparing raw text found nothing for 'carry' while 'CARRY' was on the sheet - and the dialog
/// then offered a width for a channel that already had one.
let joinsOnChannel (model: Model) (channel: string) : Component list =
    let wanted = MenuHelpers.extractLabelBase channel
    model.Sheet.Wire.Symbol.Symbols
    |> Map.values
    |> Seq.map (fun sym -> sym.Component)
    |> Seq.filter (fun comp ->
        comp.Label = wanted
        && (match comp.Type with | JoinOut _ | JoinIn _ -> true | _ -> false))
    |> List.ofSeq

/// Push the values of the parameterised slots of ONE component onto the canvas.
/// All of a component's slots are applied together because two of the messages replace a whole
/// field of the component type - a SplitN's width and LSB lists, a custom component's parameter
/// bindings - and are built here from `model`, which is a snapshot: issued one slot at a time
/// they would overwrite each other, leaving all but the last slot at its old value.
/// (ChangeWidth and ChangeInputValue read the live symbol and so do not have this problem.)
/// `typed` is what was typed into the box for a slot, where a box set it. Only a constant's and a
/// bus comparator's value use it: their symbols draw it (ComponentSlots.valueText).
let updateComponentSlots
        dispatch
        (model: Model)
        (compId: ComponentId)
        (typed: Map<CompSlotName, string>)
        (slotValues: (CompSlotName * ParamInt) list) =
    let sheetDispatch sMsg = dispatch (Sheet sMsg)

    let comp = model.Sheet.GetComponentById compId
    let compId = comp.Id
    let valueOf slot = slotValues |> List.tryPick (fun (s, v) -> if s = slot then Some v else None)

    /// A width, an index or a bit position is an int in the component and in the message that sets
    /// it, so a value too large to be one cannot be applied. The slot's own constraint should have
    /// stopped it before here - see ComponentSlots.trySetSlotValue, which says the same.
    let asInt (slot: CompSlotName) (value: ParamInt) =
        match tryIntOfParamInt value with
        | Some intValue -> Some intValue
        | None ->
            Log.warn $"Parameter value {value} is too large for slot {slot}, which holds a whole \
                       number: the component is unchanged"
            None
    let intValueOf slot = valueOf slot |> Option.bind (asInt slot)

    let resolution = ComponentSlots.resolveComponent slotValues comp.Type

    match resolution, comp.Type with
    // A value its slot cannot hold is not put on the canvas. The box that sets a value refuses
    // one out of bounds, but this is also how parameter propagation reaches the open sheet, with
    // values worked out elsewhere - an instance two levels up can make a width here come to -1 -
    // and the checks made while editing look only one sheet deep. A width below 1 cannot even be
    // drawn: the symbol's port label throws, and the whole window went blank. So the component
    // keeps its last good value, and the simulator's walk, which evaluates every slot of every
    // instance, reports the design as wrong at these values.
    | Error problem, _ ->
        Log.warn $"{comp.Label}: {problem.Value} is out of bounds for slot {problem.Slot} - \
                   {problem.Message}. The component is unchanged."
    | Ok _, SplitN (n, widths, lsbs) ->
        let newWidths = widths |> List.mapi (fun i w -> intValueOf (SplitNWidth i) |> Option.defaultValue w)
        let newLsbs = lsbs |> List.mapi (fun i l -> intValueOf (SplitNLSB i) |> Option.defaultValue l)
        model.Sheet.ChangeSplitN sheetDispatch compId n newWidths newLsbs

    | Ok _, Custom customComp ->
        let newBindings =
            (customComp.ParameterBindings |> Option.defaultValue Map.empty, slotValues)
            ||> List.fold (fun bindings (slot, value) ->
                match slot with
                | CustomCompParam paramName -> Map.add (ParamName paramName) (PInt value) bindings
                | _ -> bindings)

        match model.CurrentProj with
        | Some project ->
            // the instance's port widths at the new bindings, from the child sheet's IO slots
            let labelToEval =
                portWidthsOfInstance
                    project.LoadedComponents (paramBindingsOfModel model) customComp.Name newBindings

            let updatedCustom = updateCustomComponent labelToEval newBindings comp
            dispatch <| Sheet (SheetT.Wire (BusWireT.Symbol (SymbolT.ChangeCustom (compId, comp, updatedCustom.Type))))
            // A ChangeCustom leaves the wires at their old widths: unlike ChangeWidth, which runs
            // inference itself, the symbol message returns Cmd.none. Binding a parameter here
            // changes the instance's port widths, so the wires attached to them have to be
            // re-inferred or they keep the widths they had before the edit.
            model.Sheet.DoBusWidthInference sheetDispatch
        | None ->
            // Fallback to just updating bindings if no project context
            let newCustomComp = { customComp with ParameterBindings = Some newBindings }
            dispatch <| Sheet (SheetT.Wire (BusWireT.Symbol (SymbolT.ChangeCustom (compId, comp, Custom newCustomComp))))
            model.Sheet.DoBusWidthInference sheetDispatch

    | Ok _, _ ->
        slotValues
        |> List.iter (fun (slot, value) ->
            match comp.Type, slot with
            // an IO slot is a width only on an Input/Output. On these two the properties pane puts
            // the BusSelection LSB and the BusCompare comparison value in it - see
            // SelectedComponentView.makeLsbBitNumberField - and ChangeLSB is what sets both.
            | (BusSelection _ | BusCompare _), IO _ ->
                model.Sheet.ChangeLSB sheetDispatch compId value
            // A constant's value, and what the current bus comparator compares against, are the
            // other two things the IO slot holds - see ComponentSlots for why they are in it. They
            // have to be named before the width case below, which is where an IO slot otherwise
            // goes: falling through would set the component's WIDTH from its value.
            //
            // The text is what the symbol draws, and follows the value for the same reason it does
            // in ComponentSlots.
            | Constant1 (_, _, text), IO _ ->
                let text = ComponentSlots.valueText [Map.tryFind slot typed; Some text] value
                dispatch <| Sheet (SheetT.Wire (BusWireT.Symbol (SymbolT.ChangeConstant (compId, value, text))))
            | BusCompare1 (_, _, text), IO _ ->
                let text = ComponentSlots.valueText [Map.tryFind slot typed; Some text] value
                dispatch <| Sheet (SheetT.Wire (BusWireT.Symbol (SymbolT.ChangeBusCompare (compId, value, text))))
            // A join's width is an ordinary IO width HERE. That it belongs to the whole channel is
            // applySlotEdit's business: this function is handed one component and one value, and
            // is also what parameter propagation calls once per slot - by which time every join on
            // the channel has a slot of its own and each is set on its own turn.
            | _, Buswidth | _, IO _ ->
                asInt slot value |> Option.iter (model.Sheet.ChangeWidth sheetDispatch compId)
            // a memory's two widths. The new type comes from ComponentSlots, which is the one place
            // that knows what a slot sets, and the memory inside it is what the draw block is given:
            // going through UpdateMemory keeps the symbol and its component in step, as every other
            // change to a memory does. The wires attached to the address and data ports follow the
            // widths, so inference has to run - UpdateMemory, unlike ChangeWidth, does not run it.
            | _, (MemoryAddressWidth | MemoryWordWidth) ->
                match ComponentSlots.trySetSlotValue slot value comp.Type with
                | Some (ROM1 mem | RAM1 mem | AsyncROM1 mem | AsyncRAM1 mem) ->
                    model.Sheet.UpdateMemory sheetDispatch compId (fun _ -> mem)
                    model.Sheet.DoBusWidthInference sheetDispatch
                | _ -> Log.warn $"Memory width slot {slot} does not apply to {comp.Type}"
            | Input1 _, InputDefault -> model.Sheet.ChangeInputValue sheetDispatch compId value
            | _, InputDefault -> failwithf $"Default value cannot be set on {comp.Type}"
            | _, (SplitNWidth _ | SplitNLSB _) -> failwithf $"SplitN slots cannot be applied to {comp.Type}"
            // A join's channel number. ChangeJoinNum, not ChangeWidth: a join carries both and the
            // width is in the IO slot above, so setting one must leave the other alone. No width
            // inference follows, because the number changes which copies join to which and not
            // any width on this sheet.
            | (JoinOut _ | JoinIn _), JoinNum ->
                asInt slot value |> Option.iter (model.Sheet.ChangeJoinNum sheetDispatch compId)
            | _, JoinNum -> failwithf $"A channel number cannot be set on {comp.Type}"
            | _, CustomCompParam _ -> failwithf $"CustomCompParam can only be used with Custom components")

    // Update most recent bus width - only from a value that was applied: one refused above would
    // otherwise become the width the next creation popup offers
    slotValues
    |> List.filter (fun _ -> Result.isOk resolution)
    |> List.iter (fun (slot, value) ->
        match slot, comp.Type with
        | Buswidth, SplitWire _ | Buswidth, BusSelection _ | Buswidth, Constant1 _ -> ()
        | Buswidth, _ | IO _, _ ->
            asInt slot value |> Option.iter (ReloadSelectedComponent >> dispatch)
        | _ -> ())

/// Use sheet component update functions to perform an update to a single slot.
let updateComponent dispatch model (slot: ParamSlot) (value: ParamInt) =
    updateComponentSlots dispatch model slot.CompId Map.empty [slot.CompSlot, value]


// exprContainsParams has been moved to ParameterTypes module


/// The open sheet's parameter data has just changed.
///
/// Nothing in the canvas need have changed with it: declaring a parameter, writing its
/// description, or giving a slot an expression that works out to the width already shown all leave
/// the canvas identical. UpdateHelpers.currentSheetIsOutOfDate compares only the canvas, so
/// without this the save button stays dark, switching sheets does not save, and the work is
/// silently dropped.
///
/// LoadedComponentIsOutOfDate is the flag that survives: SavedSheetIsOutOfDate is recomputed from
/// it on every draw block message, and is set here too only so that the button responds before the
/// next such message arrives. Saving the sheet clears both.
/// The work is ParameterAnalysis.markSheetOutOfDate, which is a function of the loaded components
/// alone and so can be tested without building a Model; this only reaches it.
let markSheetParamsChanged (model: Model) : Model =
    match model.CurrentProj with
    | None -> model
    | Some proj ->
        model
        |> Optic.map (projectOpt_ >?> loadedComponents_) (ParameterAnalysis.markSheetOutOfDate proj.OpenFileName)
        |> Optic.set savedSheetIsOutOfDate_ true

/// Adds or updates a parameter slot in loaded component param slots
/// Removes the entry if the expression does not contain parameters
let updateParamSlot
    (slot: ParamSlot)
    (exprSpec: ConstrainedExpr)
    (model: Model)
    : Model =

    let paramSlots =
        model
        |> get paramSlotsOfModel_
        |> Option.defaultValue Map.empty

    // addSlot and removeSlot rather than Map.add and Map.remove: a slot stored under the
    // component's old label is the same slot, and adding a second one for the same field left the
    // two to fight over the component's width in Map key order. See ParameterTypes.sameSlot.
    let newParamSlots =
        match ParameterTypes.exprContainsParams exprSpec.Expression with
        | true  -> ParameterTypes.addSlot slot exprSpec paramSlots
        | false -> ParameterTypes.removeSlot slot paramSlots

    match newParamSlots = paramSlots with
    | true -> model
    | false ->
        model
        |> set paramSlotsOfModel_ newParamSlots
        |> markSheetParamsChanged
        // a join draws the channel EXPRESSION it is on, which is the slot just written
        |> ModelHelpers.syncArrayTextOfOpenSheet


/// The components whose matching slot must be set whenever this one is.
///
/// A join's WIDTH belongs to the CHANNEL and not to the component: the value passed from one copy
/// to another is one signal, so a JoinOut and every JoinIn reading it are the same number of bits
/// by definition. Setting one therefore sets all of them, which is what keeps a state where they
/// disagree from existing at all. Every other slot governs its own component and nothing else.
///
/// They share a LABEL - that is what being on one channel means - so they share the slot name too,
/// and the caller can use the one it was given for all of them.
let componentsSetTogether (model: Model) (comp: Component) (compSlot: CompSlotName) : Component list =
    match comp.Type, compSlot with
    | (JoinOut _ | JoinIn _), IO _ ->
        // the edited component first and always, whether or not the sheet's symbols have caught up
        comp :: joinsOnChannel model comp.Label
        |> List.distinctBy (fun c -> c.Id)
    | _ -> [comp]

/// Apply one properties box's expression and its value to every slot that box governs, and say so
/// where that reached further than the component being edited.
///
/// **The expression as well as the value, and that is the point.** Setting only the value gave the
/// other joins on a channel the number once and no slot to follow: parameterise a join's width as
/// `N`, change `N`, and the end that was edited resized while the others sat at the number they had
/// been handed - the disagreement the channel rule exists to prevent, arrived at through the
/// mechanism meant to prevent it. One function so that the two cannot be spread by halves again.
///
/// **Several boxes of one component at once**, where an edit to one lets another that was held
/// back go in with it (see paramInputField). They are applied to each component in ONE update,
/// because each is checked against the others: applied one after another, a width of 4 was judged
/// against the old value 200 that the edit beside it had just replaced, and refused.
let applySlotEdits
        (dispatch: Msg -> unit)
        (model: Model)
        (comp: Component)
        // each with the text typed into its box
        (edits: (CompSlotName * ConstrainedExpr * ParamInt * string) list)
        : unit =
    let typed = edits |> List.map (fun (compSlot, _, _, text) -> compSlot, text) |> Map.ofList
    let reached =
        edits
        |> List.collect (fun (compSlot, exprSpec, value, _) ->
            componentsSetTogether model comp compSlot
            |> List.map (fun c -> c, {CompId = c.Id; CompSlot = compSlot}, exprSpec, value))
    reached
    |> List.groupBy (fun (c, _, _, _) -> c.Id)
    |> List.iter (fun (compId, onComp) ->
        updateComponentSlots dispatch model compId typed
            (onComp |> List.map (fun (_, slot, _, value) -> slot.CompSlot, value)))
    dispatch <| UpdateModel (fun m ->
        (m, reached) ||> List.fold (fun m (_, slot, exprSpec, _) -> updateParamSlot slot exprSpec m))
    // Said rather than asked. The box applies on every keystroke, so a modal here would interrupt
    // the user mid-number; and there is nothing to decide - a channel is one signal, so its joins
    // have one width whether or not anyone agrees. What is worth saying is that other components
    // on the sheet moved.
    edits
    |> List.iter (fun (compSlot, _, value, _) ->
        match componentsSetTogether model comp compSlot |> List.filter (fun c -> c.Id <> comp.Id) with
        | [] -> ()
        | others ->
            let names = others |> List.map (fun c -> c.Label) |> List.distinct |> String.concat ", "
            dispatch <| SetPropertiesNotification (Notifications.successPropertiesNotification
                $"Channel {comp.Label} carries one signal, so its other {List.length others} \
                  join(s) ({names}) are now {value} bits too."))

/// Add the parameter information from a newly created component to paramSlots
let addParamComponent
    (newCompSpec: NewParamCompSpec)
    (dispatch: Msg -> Unit)
    (compId: ComponentId)
    : Unit =

    let slot = {CompId = compId; CompSlot = newCompSpec.CompSlot}
    let exprSpec = {
        Expression = newCompSpec.Expression
        Constraints = newCompSpec.Constraints
    }

    updateParamSlot slot exprSpec |> UpdateModel |> dispatch


/// Add the parameter information from several slots of one newly created component.
/// Used when a custom component instance is placed: it binds every parameter its sheet declares
/// at once, so one hook has to create all of their slots.
let addParamComponents
    (newCompSpecs: NewParamCompSpec list)
    (dispatch: Msg -> Unit)
    (compId: ComponentId)
    : Unit =
    newCompSpecs |> List.iter (fun spec -> addParamComponent spec dispatch compId)


/// The grammar of the box above it, offered as a link that opens into the box's own field.
///
/// Belongs to a box rather than to the pane. It appeared once at the foot of the pane, where it
/// explained boxes several inches above it and was read as a footnote to the whole component; and
/// it showed on the sheet-properties pane, which has no box to type an expression into at all.
///
/// Two conditions, and both matter. The open sheet must declare a property - with none, an
/// expression can only be arithmetic on numbers the user has already typed, so the grammar is
/// advertising a feature with no use. And the field must have focus, which CSS decides with
/// :focus-within: the link is one line, but a line under every width box in the pane is a line
/// nobody asked for until they are actually typing in one.
///
/// A `details` with its marker taken off, so the link is a link and the disclosure state costs
/// nothing to keep: it opens and closes by itself and remembers nothing between selections, which
/// is right for a reference someone reads once.
let expressionSyntaxHelp (model: Model) : ReactElement =
    match model.CurrentProj with
    | None -> null
    | Some _ ->
        match getDefaultParamDefs (getCurrentSheet model) |> Map.isEmpty with
        | true -> null
        | false ->
            details [Class "expressionSyntax"] [
                summary [] [str AppMessages.Expressions.title]
                div [Class "expressionSyntaxBody"]
                    // no links in the text, so nothing to open
                    [Markdown.render ignore AppMessages.Expressions.syntax]
            ]

/// The other boxes of this component that were refused, and that the edit just made to one of its
/// slots now lets in: what each comes to, ready for applySlotEdits to apply alongside the edit.
///
/// A box refused for a clash with another box of the same component - a width of 4 under a
/// constant of 200 - keeps its text and its message, and nothing reaches the component. Changing
/// the value to 10 is what the user does to fix that, and it fixed nothing: the width box judged
/// its text once, when it was typed, so it sat showing a message that was no longer true and a
/// width the component did not have. So every edit tries again the boxes it could have freed,
/// against the component with the edit applied, and either applies each one or says what is
/// wrong with it now.
///
/// Tried one at a time, each with the edit and the boxes let in before it, so that two held boxes
/// that would clash with each other are not both applied. A custom component instance is left
/// out: a binding has a check of its own (instanceBindingProblem) that its box was given and this
/// cannot see, and none of its slots bounds another.
let heldBoxesFreedBy
        (dispatch: Msg -> unit)
        (model: Model)
        (bindings: ParamBindings)
        (comp: Component)
        (editedSlot: CompSlotName, editedExpr: ParamExpression, editedValue: ParamInt)
        : (CompSlotName * ConstrainedExpr * ParamInt * string) list =
    match comp.Type with
    | Custom _ -> []
    | _ ->
        let held =
            model.PopupDialogData.DialogState
            |> Option.defaultValue Map.empty
            |> Map.toList
            |> List.filter (fun (key, state) ->
                key.CompId = comp.Id && key.CompSlot <> editedSlot && Result.isError state.Spec)
        (([editedSlot, editedExpr, editedValue], []), held)
        ||> List.fold (fun (accepted, freed) (key, state) ->
            let tried =
                ParameterTypes.parseExpression state.Text
                |> Result.bind (fun expr ->
                    ParameterTypes.evaluateParamExpression bindings expr
                    |> Result.map (fun value -> expr, value))
                |> Result.bind (fun (expr, value) ->
                    let edits = accepted @ [key.CompSlot, expr, value]
                    ComponentSlots.resolveComponent (edits |> List.map (fun (slot, _, value) -> slot, value)) comp.Type
                    |> Result.mapError (fun problem -> problem.Message)
                    |> Result.bind (fun resolved ->
                        match editProblemInCopies model comp (edits |> List.map (fun (slot, expr, _) -> slot, expr)) with
                        | None -> Ok (expr, value, resolved)
                        | Some message -> Error message))
            match tried with
            | Ok (expr, value, resolved) ->
                let exprSpec = {
                    Expression = expr
                    Constraints = ComponentSlots.constraintsFor key.CompSlot resolved }
                let spec = {
                    CompSlot = key.CompSlot
                    Expression = expr
                    Constraints = exprSpec.Constraints
                    Value = value }
                dispatch <| AddPopupDialogParamSpec (key, {Text = state.Text; Spec = Ok spec})
                accepted @ [key.CompSlot, expr, value], freed @ [key.CompSlot, exprSpec, value, state.Text]
            | Error err ->
                // still refused, but perhaps for a different reason: the message must be true now
                dispatch <| AddPopupDialogParamSpec (key, {state with Spec = Error err})
                accepted, freed)
        |> snd

/// Create a generic input field which accepts and parses parameter expressions
/// Validity of inputs is checked by parser
/// Specific constraints can be passed by callee
let paramInputField
    (model: Model)
    (prompt: string)
    (defaultValue: ParamInt)
    (currentValue: Option<ParamInt>)
    // The expression this field is currently set to, where it is held somewhere other than a slot
    // of the open sheet - a custom component instance keeps its bindings on the instance. The box
    // shows what the value IS, so a value set to a symbol reads as that symbol.
    (currentExpr: Option<ParamExpression>)
    (constraints: ParamConstraint list)
    // A check the value must pass that cannot be written as a ParamConstraint, because its bounds
    // are not expressions in THIS sheet's parameters. The one such case is a custom component
    // instance's binding, whose bounds belong to the sheet inside it: see instanceExprProblem.
    // None where the constraint list says everything.
    (extraCheck: (ParamExpression -> Result<unit, ParamError>) option)
    (comp: Component option)
    (compSlotName: CompSlotName)
    (dispatch: Msg -> unit)
    : ReactElement =

    /// Which box this is. The component id is part of it because slot names are shared: every
    /// component with a width has `Buswidth`, so without it one component's box read another's.
    let boxKey = ParameterTypes.paramBoxKey (comp |> Option.map (fun c -> c.Id)) compSlotName

    let onChange inputExpr =
        let paramBindings = paramBindingsOfModel model

        // Only return first violated constraint
        let checkConstraints expr =
            let exprSpec = {Expression = expr; Constraints = constraints}
            match evaluateConstraints paramBindings [exprSpec] with
            | Ok () -> Ok ()
                // Error (ParameterTypes.renderParamExpression expr)
            | Error (firstConstraint :: _) ->
                match firstConstraint with
                | MinVal (_, err) | MaxVal (_, err) -> Error err 
            | Error _ -> failwithf "Cannot have error list with no elements"

        let exprResult = ParameterTypes.parseExpression inputExpr
        let newVal = Result.bind (ParameterTypes.evaluateParamExpression paramBindings) exprResult
        let constraintCheck = Result.bind checkConstraints exprResult

        // Either update component or prepare creation of new component
        let useExpr expr value =
            // Update PopupDialogInfo for new component creation and error messages
            let newCompSpec = {
                CompSlot = compSlotName;
                Expression = expr;
                Constraints = constraints;
                Value = value;
            }
            dispatch <| AddPopupDialogParamSpec (boxKey, {Text = inputExpr; Spec = Ok newCompSpec})
            match comp with
            | Some c ->
                // Update existing component - and every other component this slot governs, which
                // for a join's width is the whole channel - together with any other box of this
                // component that this edit frees. See applySlotEdits and heldBoxesFreedBy.
                let freed = heldBoxesFreedBy dispatch model paramBindings c (compSlotName, expr, value)
                applySlotEdits dispatch model c
                    ((compSlotName, {Expression = expr; Constraints = constraints}, value, inputExpr) :: freed)
            | None -> ()

        /// The box's own constraints are checked above, in the first copy where this is an array
        /// component. This is what they cannot see: the other copies, and the sheet inside an
        /// instance.
        let passesExtraCheck expr =
            let array = ModelHelpers.openSheetArrayInfo model
            match extraCheck, comp with
            | Some check, _ -> check expr
            | None, Some c ->
                match editProblemInCopies model c [compSlotName, expr] with
                | None -> Ok ()
                | Some message -> Error message
            // a component not placed yet: its box is all there is of it
            | None, None ->
                ComponentSlots.copyEnvironments array paramBindings
                |> Seq.tryPick (fun env ->
                    match evaluateConstraints env.Bindings [{Expression = expr; Constraints = constraints}] with
                    | Error ((MinVal (_, err) | MaxVal (_, err)) :: _) -> Some (ComponentSlots.inCopy env err)
                    | _ -> None)
                |> function
                   | None -> Ok ()
                   | Some message -> Error message

        match newVal, constraintCheck, exprResult with
        | Ok value, Ok (), Ok expr ->
            match passesExtraCheck expr with
            | Ok () -> useExpr expr value
            // as with a broken constraint: the text stays in the box with the message, and
            // nothing reaches the component
            | Error err -> dispatch <| AddPopupDialogParamSpec (boxKey, {Text = inputExpr; Spec = Error err})
        // The text is recorded whether or not it means anything yet, because it is what the box
        // shows: an entry that will not parse stays on screen with its message until it is fixed,
        // and nothing reaches the component in the meantime.
        | Error err, _, _
        | _, Error err, _ -> dispatch <| AddPopupDialogParamSpec (boxKey, {Text = inputExpr; Spec = Error err})
        | _ -> failwithf "Value cannot exist with invalid expression"

    let boxState =
        model.PopupDialogData.DialogState
        |> Option.defaultValue Map.empty
        |> Map.tryFind boxKey

    let slots = model |> getCurrentSheet |> getParamSlots
    /// The expression this field is set to, where it is set to one.
    let committedExpr =
        // tryFindSlot, not Map.tryFind: an IO slot created before the component was renamed is
        // stored under the old label and is still this field's slot, so a rename must not blank
        // the expression out of the box. See ParameterTypes.sameSlot.
        comp
        |> Option.bind (fun c ->
            ParameterTypes.tryFindSlot {CompId = c.Id; CompSlot = compSlotName} slots)
        |> Option.map (fun exprSpec -> exprSpec.Expression)
        // a custom component instance may hold its binding on the instance rather than in a slot
        // of the sheet it sits on, and the box must show what the value IS either way: a binding
        // that reads as a number cannot be told from one the user typed
        |> Option.orElse currentExpr

    /// What the box shows: the text being typed where there is any, otherwise the value the
    /// component is actually at. Same shape as the Constant box, which shows
    /// `PopupDialogData.Text` and falls back to the component's own stored text.
    let committedString =
        committedExpr
        |> Option.map (fun expr -> ParameterTypes.renderParamExpression expr 0)
        // a constant's value as it was typed - 0xC8 rather than 200 - which is what its symbol
        // draws too: see ComponentSlots.valueText
        |> Option.orElse (comp |> Option.bind (fun c -> ComponentSlots.writtenText compSlotName c.Type))
        |> Option.defaultValue (currentValue |> Option.defaultValue defaultValue |> string)

    let inputString =
        boxState |> Option.map (fun s -> s.Text) |> Option.defaultValue committedString

    /// What the expression works out to. Where it depends on the loop variable of an array component
    /// that is a different value in each copy, so it is the value in the copy the canvas is showing,
    /// and says so.
    let shownValue =
        match committedExpr, ModelHelpers.arrayCopyShown model with
        | Some expr, Some (info, copy) when List.contains info.LoopParam (ParameterTypes.paramNamesOfExpr expr) ->
            let bindings = paramBindingsOfModel model |> Map.add info.LoopParam (PInt (bigint copy))
            ParameterTypes.evaluateParamExpression bindings expr
            |> Result.toOption
            |> Option.map (fun value -> $"= {value} in copy {copy}")
        | _ ->
            currentValue
            |> Option.filter (fun value -> string value <> inputString)
            |> Option.map (fun value -> $"= {value}")

    let errText =
        boxState
        |> Option.map (fun s -> match s.Spec with | Ok _ -> "" | Error err -> err)
        |> Option.defaultValue ""

    // Field name, input box, and potential error message.
    //
    // An empty prompt means the caller has labelled the field itself and this one must not add a
    // second label: a property block heads itself with the name and what it means, on separate
    // lines, which one label string cannot do.
    Field.div [Field.Props [Class "paramField"]] [
        if prompt <> "" then PropertiesHelp.fieldLabel prompt
        Field.div [Field.Option.HasAddons] [
            Control.div [] [
                Input.text [
                    if errText <> "" then
                        Input.Option.CustomClass "is-danger"
                    Input.Props [
                        OnPaste preventDefault
                        SpellCheck false
                        // stable even when the caller labels the field: the slot names the box
                        Name (if prompt = "" then string compSlotName else prompt)
                        // no AutoFocus - see the name box in SelectedComponentView
                        Style [Width "200px"]
                    ]
                    // Value, not DefaultValue: the box renders from the model, so setting it from
                    // elsewhere - the offer to follow an enclosing sheet's property - is an
                    // ordinary dispatch. That is only safe because the model holds the text AS
                    // TYPED, valid or not; a box rendered from the parsed value would rewrite a
                    // half-typed expression under the caret on every keystroke.
                    Input.Value inputString
                    Input.Type Input.Text
                    Input.OnChange (getTextEventValue >> onChange)
                ]
            ]
            // What the expression works out to, shown only when the box does not already say it -
            // a plain number needs no restating. Written as "= 8" rather than a bare "8", which
            // beside a box reading "W" looked like a second field rather than its value.
            match shownValue with
            | None -> ()
            | Some text -> Control.p [] [ Button.a [Button.Option.IsStatic true] [ str text ] ]
        ]
        div [Class "propertyMessage"] [str errText]
        // under the message rather than above it: what is wrong with what was typed comes before
        // the grammar of what could be typed instead
        expressionSyntaxHelp model
    ]


/// Update the values of all parameterised components with a new set of bindings
/// This can only be called after the validity and constraints of all
/// expressions are checked
let updateComponents
    (newBindings: ParamBindings)
    (model: Model)
    (dispatch: Msg -> Unit)
    : Unit =

    /// A slot naming a component that has gone, or referring to a parameter that has gone, breaks
    /// the sheet invariant and cannot be pushed onto the canvas. Skip it rather than kill the app:
    /// the checks made when parameters and components are deleted are what keep this from happening.
    let liveSlotValue (slot: ParamSlot) (exprSpec: ConstrainedExpr) =
        match Map.containsKey slot.CompId model.Sheet.Wire.Symbol.Symbols with
        | false ->
            Log.warn $"Skipping parameter slot of component {slot.CompId}, which is not on this sheet"
            None
        | true ->
            match ParameterTypes.evaluateParamExpression newBindings exprSpec.Expression with
            | Ok value -> Some value
            | Error err ->
                Log.warn $"Skipping parameter slot of component {slot.CompId}: {err}"
                None

    model
    |> get paramSlotsOfModel_
    |> Option.defaultValue Map.empty
    |> Map.toList
    |> List.choose (fun (slot, exprSpec) ->
        liveSlotValue slot exprSpec |> Option.map (fun value -> slot.CompId, (slot.CompSlot, value)))
    // a component's slots must go together: see updateComponentSlots
    |> List.groupBy fst
    |> List.iter (fun (compIdStr, entries) ->
        updateComponentSlots dispatch model compIdStr Map.empty (List.map snd entries))


//------------------------------------------------------------------------------------------------//
//------------------------------- Propagating parameter values -----------------------------------//
//------------------------------------------------------------------------------------------------//

/// Bring every sheet into line with what its design sets its parameters to.
///
/// The recomputation itself is pure (ParameterAnalysis.propagateParameterValues); this is the part
/// that has to touch the world, and it treats the open sheet differently from the rest because its
/// canvas is not in LoadedComponents but in the draw block:
///
///   - a CLOSED sheet whose values changed is rewritten and written to its file at once, because
///     only the open sheet is ever allowed to be unsaved. A sheet that cannot be written - a
///     library component, which belongs to its library - is still brought into line in memory, so
///     that looking at it shows the right thing, but its file is left alone and it is not called
///     unsaved: the difference is derived and there is nothing for the user to save;
///   - the OPEN sheet's values are pushed through the same symbol-change path the properties pane
///     uses, so symbol size, ports and geometry are recomputed rather than patched, and the change
///     joins that sheet's undo history like any other edit.
let propagateParameters (model: Model) (dispatch: Msg -> unit) : unit =
    match model.CurrentProj with
    | None -> ()
    | Some project ->
        let openName = project.OpenFileName
        let before = (ModelHelpers.getUpdatedLoadedComponents project model).LoadedComponents
        // Two steps, because they live either side of the compile order and neither can do the
        // other's work. propagateParameterValues settles each sheet's values and resolves its
        // slots; that writes a custom component's BINDINGS but cannot touch its port widths, which
        // follow from the binding by way of the child sheet and so need signatureOfInstance.
        // Without the second step a closed sheet reached its file with an instance whose bindings
        // and ports contradicted each other.
        let after =
            ParameterAnalysis.propagateParameterValues before
            |> CanvasExtractor.syncInstancePorts
        // A sheet this recomputation changed differs from its file and so must reach it. Flagging
        // rather than writing here keeps the write in one place - MenuHelpers.saveDirtyClosedSheets
        // is what every path that touches a sheet other than the open one goes through - and picks
        // up sheets the triggering edit dirtied as well, which this recomputation did not touch.
        let updated =
            List.zip before after
            |> List.map (fun (b, a) ->
                match a.CanvasState <> b.CanvasState || a.LCParameterSlots <> b.LCParameterSlots with
                | true -> {a with LoadedComponentIsOutOfDate = true}
                | false -> a)
            |> MenuHelpers.saveDirtyClosedSheets openName
        dispatch <| UpdateModel (fun m ->
            {m with CurrentProj = Some {project with LoadedComponents = updated}})
        // the open sheet's canvas is the draw block's, so its slots go through symbol messages
        let openBindings =
            updated
            |> List.tryFind (fun ldc -> ldc.Name = openName)
            |> Option.bind (fun ldc -> ldc.LCParameterSlots)
            |> Option.map (fun defs -> bindingsOf defs.DefaultBindings)
            |> Option.defaultValue Map.empty
        updateComponents (withLoopVariable model openBindings) model dispatch


/// What a slot is called where the user has to recognise it: the field of the component that the
/// expression fills. Written once, because the messages that name a field and the table of
/// parameterised components all name the same thing and had drifting copies of this.
///
/// "Width", not "Buswidth": the properties box it names is labelled "Width (bits)", and the
/// developer's word for the slot means nothing to whoever is being asked to go and change it. The
/// component's type is needed because an IO slot is a width on some and a value on others: see
/// ComponentSlots.trySetSlotValue.
let slotFieldName (compType: ComponentType option) (slot: CompSlotName) : string =
    match slot, compType with
    | IO _, Some (BusSelection _) -> "LSB"
    | IO _, Some (Constant1 _) -> "Constant value"
    | IO _, Some (BusCompare _ | BusCompare1 _) -> "Comparison value"
    | (Buswidth | IO _), _ -> "Width"
    | SplitNWidth idx, _ -> $"Output {idx} width"
    | SplitNLSB idx, _ -> $"Output {idx} LSB"
    | CustomCompParam paramName, _ -> $"Property {paramName}"
    | InputDefault, _ -> "Default value"
    | MemoryAddressWidth, _ -> "Address width"
    | MemoryWordWidth, _ -> "Data width"
    | JoinNum, _ -> "Channel number"

/// Human readable name of the slot a parameter expression fills, for use in messages.
let describeSlot (model: Model) (slot: ParamSlot) =
    match Map.tryFind slot.CompId model.Sheet.Wire.Symbol.Symbols with
    | Some symbol ->
        $"{componentName symbol.Component}: {slotFieldName (Some symbol.Component.Type) slot.CompSlot}"
    | None -> $"[deleted component]: {slotFieldName None slot.CompSlot}"

/// Declare a parameter on the open sheet, change what it is declared as, or delete it.
///
/// The one path that writes what a sheet DECLARES. It used to take a discriminated union choosing
/// between this and writing a slot, but nothing ever constructed the second case: slots are
/// written by updateParamSlot, through the model, which is where the properties boxes already are.
///
/// The sheet's parameter data is reached through lcParameterDefs_, so a sheet that declares
/// nothing yet needs no special case: it reads as empty and writing to it creates the record.
let modifyDeclaredParam
        (project: CommonTypes.Project)
        (paramName: string)
        (change: ParamDefinitions -> ParamDefinitions)
        dispatch =
    let updatedComponents =
        project.LoadedComponents
        |> List.map (fun lc ->
            match lc.Name = project.OpenFileName with
            | false -> lc
            | true -> lc |> Optic.map (lcParameterDefs_ >-> defaultBindings_) change)
    let newProject = {project with LoadedComponents = updatedComponents}
    // the canvas is untouched by a change to what the sheet declares, so say the sheet needs
    // saving rather than leaving it to be inferred from a canvas that is identical
    ((fun (model: Model) -> {model with CurrentProj = Some newProject}) >> markSheetParamsChanged)
    |> UpdateModel
    |> dispatch
    // what this sheet declares is what its subsheets' values are derived from, so they follow
    dispatch PropagateParameters

/// Declare a parameter, or replace what it is declared as.
let setDeclaredParam (project: CommonTypes.Project) (paramName: string) (value: ParamInt) (description: string) dispatch =
    modifyDeclaredParam project paramName
        (Map.add (ParamName paramName) {Expression = PInt value; Description = description}) dispatch

/// Remove a parameter's declaration from the open sheet.
let removeDeclaredParam (project: CommonTypes.Project) (paramName: string) dispatch =
    modifyDeclaredParam project paramName (Map.remove (ParamName paramName)) dispatch

/// Every instance of a sheet binds every parameter that sheet declares.
///
/// Placing an instance establishes that - customComponentParamPopup asks for a value for each
/// parameter - but a parameter added to a sheet that ALREADY has instances would leave every one
/// of them binding nothing. An unbound parameter is a state the design deliberately does not have:
/// it elaborates at the sheet's own declared value, which is a fact about the sheet and not about
/// the instance, and it makes "default" into a concept the user has to reason about.
///
/// This is the mirror of removeParamFromInstances, which drops a deleted parameter's binding from
/// every instance across the project, and it works the same way: LoadedComponent canvases only,
/// since a sheet cannot instantiate itself and so the open sheet's own canvas can hold no instance
/// of it.
///
/// The value bound is the one just declared, so nothing about the design changes - that is exactly
/// what an unbound parameter elaborated to. What changes is that the binding exists, can be seen
/// and edited, and, being a literal, is what the bind-to-top offer fires on: following an outer
/// parameter of the same name is then offered on each instance rather than having to be found.
/// No slot is created, because a literal needs none (see updateParamSlot).
/// The work itself is ParameterAnalysis.bindParamOnInstances, which is a function of the loaded
/// components alone and so can be tested without building a Model; this only reaches it.
let addParamToInstances (sheetName: string) (name: ParamName) (value: ParamInt) (model: Model) : Model =
    let openName = model.CurrentProj |> Option.map (fun p -> p.OpenFileName) |> Option.defaultValue ""
    model
    |> Optic.map (projectOpt_ >?> loadedComponents_)
        (ParameterAnalysis.bindParamOnInstances sheetName name value
         >> MenuHelpers.saveDirtyClosedSheets openName)

/// How many instances of a sheet the rest of the project holds.
let private instanceCountOf (sheetName: string) (project: Project) =
    project.LoadedComponents
    |> List.filter (fun ldc -> ldc.Name <> sheetName)
    |> List.sumBy (fun ldc ->
        fst ldc.CanvasState
        |> List.filter (fun comp ->
            match comp.Type with
            | Custom cc -> cc.Name = sheetName
            | _ -> false)
        |> List.length)

/// Creates a popup that allows a parameter integer value to be added.
let addParameterBox model dispatch =
    match model.CurrentProj with
    | None -> Log.warn "addParameterBox called when no project is currently open"
    | Some project ->
        // Prepare dialog popup.
        let title = "Add Property"

        let textPrompt =
            fun _ ->
                div []
                    [
                        str "Specify the property name:"
                        br []
                    ]

        let descriptionPrompt =
            fun _ ->
                div []
                    [
                        str "What does this property mean?"
                        br []
                    ]

        let intPrompt =
            fun _ ->
                div []
                    [
                        str "Default value for the property:"
                        br []
                    ]

        let defaultVal = 1I
        /// The parameters this sheet already declares. Read from `project` rather than from the
        /// dialog's own model so that it is the sheet being edited, not whatever is open later.
        let declaredNames =
            project.LoadedComponents
            |> List.tryFind (fun lc -> lc.Name = project.OpenFileName)
            // and the loop variable of an array component, which would hide a property of its name
            |> Option.map (fun lc ->
                (getDefaultParamDefs lc |> Map.toList |> List.map fst)
                @ (lc.ArrayInfo |> Option.map (fun info -> info.LoopParam) |> Option.toList)
                |> List.map (fun (ParamName n) -> n))
            |> Option.defaultValue []
        let nameIsTaken name = List.contains name declaredNames
        let body =
            dialogPopupBodyTextDescriptionAndInt
                textPrompt "example: x"
                descriptionPrompt "example: width of the data bus in bits"
                intPrompt defaultVal nameIsTaken dispatch
        let buttonText = "Add Property"

        // Update the parameter value then close the popup
        let buttonAction =
            fun (model': Model) ->
                let newParamName = getText model'.PopupDialogData
                let newValue = getInt2 model'.PopupDialogData
                let newDescription = getText2 model'.PopupDialogData

                setDeclaredParam project newParamName newValue newDescription dispatch
                // Every instance of this sheet must bind the new parameter: see addParamToInstances.
                // Bound at the value just declared, so the design is unchanged by this.
                let sheetName = project.OpenFileName
                dispatch <| UpdateModel (addParamToInstances sheetName (ParamName newParamName) newValue)
                // Said rather than asked. Filling the bindings silently would leave the user to
                // discover that existing instances had acquired a value; a modal per instance would
                // interrupt for something that changes nothing. The bind button the note points at
                // is the affordance that does the interesting part.
                match instanceCountOf sheetName project with
                | 0 -> ()
                | n ->
                    let plural = if n = 1 then "instance" else "instances"
                    dispatch <| SetPropertiesNotification (Notifications.successPropertiesNotification
                        $"{n} {plural} of {sheetName} now use {newParamName} = {newValue}. Their \
                          properties offer connecting it to a property of an enclosing sheet.")
                // Close popup window
                ClosePopup |> dispatch
                // a new parameter may be the missing ancestor that lets same-named parameters in
                // the sheets below be bound to it; that shows up as a bind button in those
                // instances' properties rather than as a popup raised here

        // A parameter name is a letter followed by letters and numbers, and not the name of a
        // built-in function - the parser's rule, since a name that cannot be written in an
        // expression is of no use - and it must not be one the sheet already declares, since adding
        // it again silently replaced the declaration. Every parameter must be described: the
        // description is what instances of this sheet show when asking for a value. And the value
        // must be a number: the box takes text so that a parameter larger than an int can be typed.
        // The name rule used to be `[a-zA-Z0-9]+` here while the popup's own red text said the name
        // had to start with a letter, so a name beginning with a digit was flagged and accepted.
        let isDisabled =
            fun (model': Model) ->
                 let newParamName = getText model'.PopupDialogData
                 not (ParameterTypes.isValidParamName newParamName)
                 || nameIsTaken newParamName
                 || getText2 model'.PopupDialogData = ""
                 || model'.PopupDialogData.Int2.IsNone

        dialogPopup title body buttonText buttonAction isDisabled [] dispatch

/// Creates a popup that allows a parameter integer value to be edited.
/// TODO: this should be a special cases of a more general popup for parameter expressions?
let editParameterBox model parameterName dispatch   = 
    match model.CurrentProj with
    | None -> Log.warn "editParameterBox called when no project is currently open"
    | Some project ->
        // Prepare dialog popup.
        let currentSheet = project.LoadedComponents
                                   |> List.find (fun lc -> lc.Name = project.OpenFileName)
        let title = "Edit Property"
        match getDefaultParamDefs currentSheet |> Map.tryFind (ParamName parameterName) with
        | None ->
            // the row was rendered from an older model in which the parameter still existed
            Log.warn $"Cannot edit parameter {parameterName}: it is not defined on this sheet"
        // Written as "anything that is not a literal" rather than as a list of the expression
        // cases, so that a case added to ParamExpression cannot slip through into the value editor
        // below and be silently replaced by its `| _ -> 1I` default.
        | Some {Expression = expr} when (match expr with PInt _ -> false | _ -> true) ->
            dispatch <| SetPropertiesNotification (Notifications.errorPropsNotification
                $"{parameterName} is set to an expression. Only whole-number property values can be edited here.")
        | Some currentDef ->
        let currentValue = currentDef.Expression
        let descriptionPrompt =
            fun _ ->
                div []
                    [
                        str $"What does {parameterName} mean?"
                        br []
                    ]

        // The pane no longer names the declared value: where the instances agree it shows the
        // agreed value, and calling that a default only asked the user to reason about something
        // that is nearly always overwritten. But this box edits the DECLARED value, so it has to
        // say so - otherwise a user whose instances all bind a literal would change the number
        // here and see nothing move.
        let intPrompt =
            fun _ ->
                div []
                    [
                        str $"Value of {parameterName} when this sheet has no instances:"
                        br []
                        str $"(currently {renderParamExpression currentValue 0})"
                        br []
                        str "Each instance of this sheet has a separate value, set in the instance \
                             properties."
                    ]

        let defaultVal =
            match currentValue with
            | PInt intVal -> intVal
            | _ -> 1I // non-integer bindings are rejected above

        /// the declarations of this sheet with the edited parameter replaced, as an evaluation
        /// environment
        let editedBindings (model': Model) =
            model'
            |> getLCParamInfo
            |> (fun info -> info.DefaultBindings)
            |> Map.add (ParamName parameterName) {Expression = PInt (getInt2 model'.PopupDialogData); Description = getText2 model'.PopupDialogData}
            |> bindingsOf

        /// What is wrong with the value in the box, in the words of whoever wrote the bound. Every
        /// component of this sheet with a parameterised slot is resolved at the edited bindings and
        /// checked as a whole, in every copy of an array component, against the bounds it requires now
        /// rather than ones stored with the expression: a stored bound was computed from the width
        /// the box was showing when the expression was typed, and outlived it.
        let valueProblem (value: ParamInt) =
            getDefaultParams currentSheet
            |> Map.add (ParamName parameterName) (PInt value)
            |> slotsProblemAt model (ModelHelpers.openSheetArrayInfo model)

        // the existing description is seeded into the dialog so that editing the value alone
        // does not silently blank it
        dispatch <| SetPopupDialogText2 (Some currentDef.Description)
        let body =
            dialogPopupBodyDescriptionAndInt
                descriptionPrompt currentDef.Description intPrompt defaultVal valueProblem dispatch
        let buttonText = "Set value"

        // Update the parameter value then close the popup
        let buttonAction =
            fun (model': Model) ->
                let newValue = getInt2 model'.PopupDialogData
                let newDescription = getText2 model'.PopupDialogData
                setDeclaredParam project parameterName newValue newDescription dispatch

                // Value must meet constraints if able to click button
                updateComponents (withLoopVariable model (editedBindings model')) model dispatch
                dispatch <| ClosePopup

        // Disabled if the value does not parse, the description has been emptied, or any constraint
        // is violated. The last of those is explained by valueProblem above: the button used to grey
        // out saying nothing, leaving the user to work out which component objected.
        let isDisabled =
            fun (model': Model) ->
                model'.PopupDialogData.Int2.IsNone
                || getText2 model'.PopupDialogData = ""
                || model'.PopupDialogData.ValueProblem.IsSome

        dialogPopup title body buttonText buttonAction isDisabled [] dispatch


/// Creates a popup that edits what a parameter is said to mean, and nothing else: for one whose
/// value is set by the instances of the sheet, so that there is no value here to edit.
let editParameterDescriptionBox model (parameterName: string) dispatch =
    match model.CurrentProj with
    | None -> Log.warn "editParameterDescriptionBox called when no project is currently open"
    | Some project ->
        let name = ParamName parameterName
        let description =
            getDefaultParamDefs (getCurrentSheet model)
            |> Map.tryFind name
            |> Option.map (fun def -> def.Description)
        dispatch <| SetPopupDialogText description
        let body =
            dialogPopupBodyOnlyTextWithDefaultValue
                (fun _ -> div [] [str $"What does {parameterName} mean?"; br []]) "" description dispatch
        let buttonAction (model': Model) =
            let newDescription = getText model'.PopupDialogData
            modifyDeclaredParam project parameterName
                (Map.map (fun key def -> if key = name then {def with Description = newDescription} else def))
                dispatch
            dispatch ClosePopup
        let isDisabled (model': Model) = getText model'.PopupDialogData = ""
        dialogPopup "Edit Description" body "Set description" buttonAction isDisabled [] dispatch

/// A binding of a parameter of `sheetName` on an instance of that sheet no longer means anything
/// once the parameter has gone, so drop it from every other sheet in the project.
/// Bindings live in two places: the instance's own ParameterBindings, and a CustomCompParam slot
/// of the sheet the instance sits on.
let removeParamFromInstances (sheetName: string) (name: ParamName) (model: Model) : Model =
    let dropFromSheet (ldc: LoadedComponent) =
        let comps, conns = ldc.CanvasState
        let isInstance (comp: Component) =
            match comp.Type with
            | Custom custom -> custom.Name = sheetName
            | _ -> false
        let dropBinding (comp: Component) =
            match comp.Type with
            | Custom custom when custom.Name = sheetName && Option.exists (Map.containsKey name) custom.ParameterBindings ->
                {comp with Type = Custom {custom with ParameterBindings = Option.map (Map.remove name) custom.ParameterBindings}}
            | _ -> comp
        let instanceIds = comps |> List.filter isInstance |> List.map (fun comp -> comp.Id) |> Set.ofList
        let paramString = match name with | ParamName s -> s
        let dropSlots (slots: ComponentSlotExpr) =
            slots
            |> Map.filter (fun (slot: ParamSlot) _ ->
                match slot.CompSlot with
                | CustomCompParam p -> not (p = paramString && Set.contains slot.CompId instanceIds)
                | _ -> true)
        let ldc' =
            {ldc with
                CanvasState = List.map dropBinding comps, conns
                LCParameterSlots = ldc.LCParameterSlots |> Option.map (Optic.map paramSlots_ dropSlots)}
        match ldc'.CanvasState = ldc.CanvasState && ldc'.LCParameterSlots = ldc.LCParameterSlots with
        | true -> ldc
        | false -> {ldc' with LoadedComponentIsOutOfDate = true}
    let openName = model.CurrentProj |> Option.map (fun p -> p.OpenFileName) |> Option.defaultValue ""
    let updateSheets (ldcs: LoadedComponent list) =
        ldcs
        |> List.map (fun ldc -> if ldc.Name = sheetName then ldc else dropFromSheet ldc)
        |> MenuHelpers.saveDirtyClosedSheets openName
    model
    |> Optic.map (projectOpt_ >?> loadedComponents_) updateSheets

/// Delete a sheet parameter. A slot referring to a parameter that does not exist is an undefined
/// design, so this refuses while any slot on the sheet still refers to it and says which ones.
let deleteParameterBox model parameterName dispatch  =
    match model.CurrentProj with
    | None -> Log.warn "deleteParameterBox called when no project is currently open"
    | Some project ->
        let name = ParamName parameterName
        let sheet = getCurrentSheet model
        // custom component instances are not a special case: their slot expression is in the
        // parameters of the sheet they sit on, like the expression of any other slot.
        // A slot whose component has just been deleted is not a real use: it is pruned on save.
        let users =
            getParamSlots sheet
            |> ParameterTypes.slotsUsingParam name
            |> List.filter (fun (slot, _) -> Map.containsKey slot.CompId model.Sheet.Wire.Symbol.Symbols)
        match users with
        | [] ->
            removeDeclaredParam project parameterName dispatch
            dispatch <| UpdateModel (removeParamFromInstances sheet.Name name)
        | _ ->
            let body =
                div []
                    [ str $"Property {parameterName} cannot be deleted because it is still used by \
                            the following component slots on this sheet:"
                      br []
                      ul [Style [MarginLeft "20px"; ListStyleType "disc"]]
                          (users |> List.map (fun (slot, _) -> li [] [str (describeSlot model slot)]))
                      br []
                      str "Change these to values that do not use this property, then delete the property." ]
            closablePopup $"Cannot delete property {parameterName}" body (div [] []) [] dispatch


/// UI to display and manage parameters for a design sheet.
/// TODO: add structural abstraction.
let private makeParamsField model (comp:LoadedComponent) dispatch =
    let sheetDefaultParams = getDefaultParamDefs comp
    // parameters create dependencies across the whole design, so changing them under a running
    // simulation would leave it describing hardware that no longer exists
    let simIsOpen = ModelHelpers.simulationIsOpen model
    let simWarning =
        match simIsOpen with
        | false -> div [] []
        | true -> p [Style [Color "red"]] [str "Close all simulations to change the properties of this sheet."]
    // What each parameter of this sheet is set to by the instances of it in its own design.
    let displayValues =
        match model.CurrentProj with
        | None -> Map.empty
        | Some proj ->
            let ldcs = (ModelHelpers.getUpdatedLoadedComponents proj model).LoadedComponents
            ParameterAnalysis.displayValues ldcs (ParameterAnalysis.effectiveTopSheetFor ldcs comp.Name) comp.Name
    /// The value to show for a parameter, and whether anything has settled it.
    ///
    /// Where instances set it, that is the value, and the stored one is not mentioned - it has
    /// been overwritten and saying so would only ask the user to reason about something that no
    /// longer applies. Where one design reaches the sheet by paths that set it differently, the
    /// largest is what the sheet is drawn at and the others follow it, at most two before an
    /// ellipsis: `16 (also 8)`, `16 (also 8, 4)`, `16 (also 8, 4, ...)`.
    ///
    /// Where nothing sets it, the stored value is all there is, and the caller shows it as
    /// provisional rather than as a fact - see atDefault.
    let shownFor (key: ParamName) (storedText: string) : string * bool =
        match Map.tryFind key displayValues with
        | Some (ParameterAnalysis.Values (largest :: others)) ->
            let text =
                match others with
                | [] -> string largest
                | _ ->
                    let listed = others |> List.truncate 2 |> List.map string |> String.concat ", "
                    let ellipsis = if List.length others > 2 then ", ..." else ""
                    $"{largest} (also {listed}{ellipsis})"
            text, true
        | _ -> storedText, false
    /// Why a value shown is only a placeholder. A sheet whose instances are all in some other
    /// design than the one chosen as top has nothing setting its values either.
    let placeholderReason =
        match model.CurrentProj |> Option.map (instanceCountOf comp.Name) |> Option.defaultValue 0 with
        | 0 ->
            "This sheet has no instances, so this value is a placeholder. Each instance \
             of the sheet sets a value for the property."
        | _ ->
            "No instance of this sheet in the current top-level design sets this value, so it is a \
             placeholder. Each instance of the sheet sets a value for the property."
    /// Adding a parameter is the way in to the feature, so it is also where the feature gets
    /// explained - once per project, before the first parameter the user declares themselves.
    /// The condition is derived rather than recorded, so there is no flag to keep in step; a
    /// project emptied of parameters becomes eligible again, which is right.
    let addParameterButton =
        let explainFirst () =
            let projectUsesParams =
                model.CurrentProj
                |> Option.map (fun proj -> ParameterAnalysis.projectDeclaresParams proj.LoadedComponents)
                |> Option.defaultValue false
            match projectUsesParams with
            | true -> addParameterBox model dispatch
            | false ->
                let body = UIPopups.helpText AppMessages.Confirm.usingParameters
                confirmationPopup "Using properties" "Add a property" body
                    (fun _ ->
                        dispatch ClosePopup
                        addParameterBox model dispatch)
                    dispatch
        Button.button
            [ Fulma.Button.OnClick(fun _ -> explainFirst ())
              Fulma.Button.Color IsInfo
              Fulma.Button.Disabled simIsOpen
            ]
            [str "Add Property"]
    match sheetDefaultParams.IsEmpty with
    // Nothing at all beyond the way in. A sheet with no parameters used to carry a heading and a
    // sentence about not having any, on every sheet, for ever - which is the plainest possible
    // breach of "users who never touch parameters see no change anywhere".
    | true ->
        div [] [
            simWarning
            addParameterButton
            ]
    | false ->

        /// One property, as three labelled lines and then the buttons that act on it.
        ///
        /// This was a four-column table. A description is the thing a property most needs read, and
        /// it had about a hundred pixels of a four-hundred pixel pane to be read in, so it wrapped
        /// to four lines beside a value that wanted twelve. Laid down the pane instead, each field
        /// gets the width, and the block is what separates one property from the next.
        ///
        /// Each line says which field it is - the table's headings, moved onto the rows now that
        /// there are no columns to head. Without them a name, a sentence and a number in a box
        /// are three unlabelled things, and which one is the value is only a guess.
        let propertyBlock (key: ParamName, definition: ParamDefinition) =
            let paramName =
                match key with
                | ParameterTypes.ParamName s -> s
            // rendered, not `string x`: the F# form of the value printed the raw
            // discriminated union into the table, so a property declared as an
            // expression showed as "PAdd (PInt 1, PInt 2)" rather than as "1+2"
            let storedVal =
                ParameterTypes.renderParamExpression definition.Expression 0
            let paramVal, isSettled = shownFor key storedVal
            /// One `Field: value` row: two cells of the block's grid, not a line of its own.
            /// Wrapping each pair in a div would put the label and the value in one column and
            /// lose the alignment the grid is for.
            let line (fieldName: string) (valueEl: ReactElement) : ReactElement list =
                [ span [Class "propertyLabel"] [str $"{fieldName}:"]
                  valueEl ]
            // Grey and italic where nothing has settled the value, so that a provisional number is
            // never read as a fact about the design. The tooltip says what will settle it.
            let valueSpan =
                match isSettled with
                | true -> span [Class "propertyValue"] [str paramVal]
                | false ->
                    span [
                        // left, not right: the properties pane is at the right edge of the window,
                        // so a tooltip opening rightwards has nowhere to go
                        Class $"propertyValue isPlaceholder {Tooltip.ClassName} \
                                {Tooltip.IsTooltipLeft} {Tooltip.IsMultiline}"
                        Tooltip.dataTooltip
                            placeholderReason
                    ] [str paramVal]
            div [Key paramName; Class "propertyBlock"] [
                div [Class "propertyFields"] (
                    line "Property name" (span [Class "propertyName"] [str paramName])
                    @ (match definition.Description with
                       | "" -> []
                       | d -> line "Description" (span [Class "propertyMeans"] [str d]))
                    @ line "Value" valueSpan)
                div [Class "propertyControls"] [
                    // Editing is offered only while nothing sets the value. Where a
                    // design does, an edit here would be overwritten the moment the
                    // value was recomputed, so there is nothing to offer.
                    if not isSettled then
                        Button.button
                            [ Fulma.Button.OnClick(fun _ -> editParameterBox model (paramName) dispatch)
                              Fulma.Button.Color IsInfo
                              Fulma.Button.Size IsSmall
                              Fulma.Button.Disabled simIsOpen
                            ]
                            [str "Edit Property"]
                    // what the property means is the sheet's own whoever sets the value
                    else
                        Button.button
                            [ Fulma.Button.OnClick(fun _ -> editParameterDescriptionBox model paramName dispatch)
                              Fulma.Button.Color IsInfo
                              Fulma.Button.Size IsSmall
                              Fulma.Button.Disabled simIsOpen
                            ]
                            [str "Edit Description"]
                    Button.button
                        [ Fulma.Button.OnClick(fun _ -> deleteParameterBox model (paramName) dispatch )
                          Fulma.Button.Color IsDanger
                          Fulma.Button.Size IsSmall
                          Fulma.Button.Disabled simIsOpen
                        ]
                        [str "Delete Property"]
                    ]
                ]

        div [] [
            // A sheet DECLARES properties; an instance of a sheet SETS values for them. Both blocks
            // were headed "Parameters" and looked much alike, which was the whole of the confusion.
            // They share a block shape now but not a renderer: this one shows a value and offers
            // Edit/Delete, while the instance's offers a box to type in.
            Label.label [] [str "Properties this sheet declares"]
            simWarning
            div [] (sheetDefaultParams |> Map.toList |> List.map propertyBlock)
            addParameterButton
        ]

//------------------------------------------------------------------------------------------------//
//------------------------------------- Bind-to-top offers ---------------------------------------//
//------------------------------------------------------------------------------------------------//

let private emptyParamDefs : ParameterDefs = {DefaultBindings = Map.empty; ParamSlots = Map.empty}

/// Apply one accepted chain action to the LoadedComponent of the sheet it names.
/// Both stores of an instance binding are kept in step: the CustomCompParam slot on the parent
/// sheet, and the ParameterBindings of the instance component in the parent's canvas.
let private applyChainActionToLdc (action: ParameterAnalysis.ChainAction) (ldc: LoadedComponent) : LoadedComponent =
    match action with
    | ParameterAnalysis.AddSheetParam (sheet, name, defVal, description) when sheet = ldc.Name ->
        let defs = Option.defaultValue emptyParamDefs ldc.LCParameterSlots
        match Map.containsKey name defs.DefaultBindings with
        | true -> ldc
        | false ->
            let definition = {Expression = PInt defVal; Description = description}
            {ldc with LCParameterSlots = Some {defs with DefaultBindings = Map.add name definition defs.DefaultBindings}}
    | ParameterAnalysis.BindInstance (sheet, instId, _, _, name) when sheet = ldc.Name ->
        let (ParamName nameStr) = name
        let defs = Option.defaultValue emptyParamDefs ldc.LCParameterSlots
        let slot = {CompId = instId; CompSlot = CustomCompParam nameStr}
        let defs' = {defs with ParamSlots = Map.add slot {Expression = PParameter name; Constraints = []} defs.ParamSlots}
        let comps, conns = ldc.CanvasState
        let comps' =
            comps
            |> List.map (fun c ->
                match c.Id = instId, c.Type with
                | true, Custom cc ->
                    let bindings = cc.ParameterBindings |> Option.defaultValue Map.empty
                    {c with Type = Custom {cc with ParameterBindings = Some (Map.add name (PParameter name) bindings)}}
                | _ -> c)
        {ldc with LCParameterSlots = Some defs'; CanvasState = comps', conns}
    | _ -> ldc

/// Apply accepted bind-to-top offers: create the parameters and bindings of their chains,
/// update the open sheet's symbols to match, and persist. A sheet whose file was in step with
/// memory is written through immediately; the open sheet (whose canvas belongs to the draw
/// block) is marked as needing saving instead, so accepting an offer never silently commits
/// unrelated circuit edits.
let private applyChainActions (chain: ParameterAnalysis.ChainAction list) (model: Model) (dispatch: Msg -> unit) : unit =
    match model.CurrentProj with
    | None -> ()
    | Some project ->
        let actions = List.distinct chain
        let modifiedSheets = ParameterAnalysis.sheetsModifiedBy actions |> Set.ofList
        let openName = project.OpenFileName
        let updateLdc (ldc: LoadedComponent) =
            match Set.contains ldc.Name modifiedSheets with
            | false -> ldc
            | true ->
                let ldc' = (ldc, actions) ||> List.fold (fun l action -> applyChainActionToLdc action l)
                {ldc' with LoadedComponentIsOutOfDate = true}
        let ldcs' =
            project.LoadedComponents
            |> List.map updateLdc
            |> MenuHelpers.saveDirtyClosedSheets openName
        dispatch <| UpdateModel (fun m ->
            {m with CurrentProj = Some {project with LoadedComponents = ldcs'}}
            |> (fun m' ->
                match Set.contains openName modifiedSheets with
                | true -> Optic.set savedSheetIsOutOfDate_ true m'
                | false -> m'))

        // The open sheet's canvas lives in the draw block: bindings created on its instances
        // must go through symbol messages as well, with the instance's port widths updated to
        // the value the binding takes at this sheet's displayed parameter values.
        // All parameters bound on one instance are combined into a single ChangeCustom - each
        // message replaces the whole custom type, so per-parameter messages built from the same
        // symbol snapshot would overwrite each other.
        let openDefaults =
            ldcs'
            |> List.tryFind (fun ldc -> ldc.Name = openName)
            |> Option.bind (fun ldc -> ldc.LCParameterSlots)
            |> Option.map (fun defs -> bindingsOf defs.DefaultBindings)
            |> Option.defaultValue Map.empty
            |> withLoopVariable model
        actions
        |> List.choose (fun action ->
            match action with
            | ParameterAnalysis.BindInstance (sheet, instId, _, childSheet, name) when sheet = openName ->
                Some ((instId, childSheet), name)
            | _ -> None)
        |> List.groupBy fst
        |> List.iter (fun ((instId, childSheet), namedBinds) ->
            let names = namedBinds |> List.map snd |> List.distinct
            match Map.tryFind instId model.Sheet.Wire.Symbol.Symbols with
            | None -> ()
            | Some symbol ->
                let comp = symbol.Component
                match comp.Type with
                | Custom cc ->
                    let newBindings =
                        (cc.ParameterBindings |> Option.defaultValue Map.empty, names)
                        ||> List.fold (fun bindings name -> Map.add name (PParameter name) bindings)
                    // the sheets are the updated ones: an accepted offer can have just declared a
                    // parameter on the child sheet
                    let labelToEval =
                        portWidthsOfInstance ldcs' openDefaults childSheet newBindings
                    let updated = updateCustomComponent labelToEval newBindings comp
                    dispatch <| Sheet (SheetT.Wire (BusWireT.Symbol (SymbolT.ChangeCustom (comp.Id, comp, updated.Type))))
                | _ -> ())
        let sheetDispatch sMsg = dispatch (Sheet sMsg)
        model.Sheet.DoBusWidthInference sheetDispatch


let applyBindOffers (offers: ParameterAnalysis.BindOffer list) (model: Model) (dispatch: Msg -> unit) : unit =
    applyChainActions (offers |> List.collect (fun offer -> offer.Actions)) model dispatch

let paramPrompt (nameStr: string) (definition: ParamDefinition) : string =
    match definition.Description with
    | "" -> nameStr
    | description -> $"{nameStr}: {description}"

/// The values one custom component instance supplies for the parameters of the sheet inside it.
///
/// One block per property, exactly as a built-in component's width is edited: an instance of a
/// sheet is not a different kind of thing from a Register, and the pane should not make it look
/// like one. Each block heads itself with the property's name and its declared description -
/// compulsory precisely so that it can be read where the value is chosen.
///
/// The name is the CHILD sheet's name for the property, and identifies which slot is being set; it
/// is not a name that can be used in the box, since an instance binding is an expression in the
/// properties of the sheet the instance SITS ON. It is shown because a block with a description
/// and no name says nothing about which of several properties is being set.
///
/// Properties come out in Map order, which is alphabetical by name. With one property - the case
/// component libraries are built around - there is nothing to order. With several the sequence is
/// arbitrary from the user's side, and nothing records an authored order to use instead; that is
/// accepted rather than solved.
let makeParamBindingEntryBoxes model (comp:Component) (custom:CustomComponentType) dispatch =
    let ccParams = custom.ParameterBindings |> Option.defaultValue Map.empty

    /// What the sheet inside declares, descriptions included: the prompts come from here.
    let childDefs =
        model.CurrentProj
        |> Option.bind (fun proj ->
            proj.LoadedComponents |> List.tryFind (fun ldc -> ldc.Name = custom.Name))
        |> Option.map getDefaultParamDefs
        |> Option.defaultValue Map.empty

    let slots = model |> getCurrentSheet |> getParamSlots
    let bindings = paramBindingsOfModel model
    let ldcs = ModelHelpers.tryGetLoadedComponents model

    /// The bindings the sheet inside this instance resolves at, as elaboration makes them. A
    /// candidate value for one property is checked against the child's slots at these, so the
    /// other properties hold what this instance gives them - see instanceExprProblem.
    let childBindingsAt (parentBindings: ParamBindings) =
        ParameterAnalysis.instanceBindingExprs slots comp custom
        |> CanvasExtractor.effectiveInstanceBindings (bindingsOf childDefs) parentBindings

    /// What this instance sets one property to: the slot expression where there is one, otherwise
    /// the binding held on the instance itself. Every instance sets every property its sheet
    /// declares - repaired on load where an old project does not - so there is always one.
    let exprOf (paramName: string) (key: ParamName) : ParamExpression option =
        Map.tryFind {CompId = comp.Id; CompSlot = CustomCompParam paramName} slots
        |> Option.map (fun spec -> spec.Expression)
        |> Option.orElse (Map.tryFind key ccParams)

    /// What that works out to here, for the `= n` beside a box set to a symbol.
    let valueOf (key: ParamName) (paramName: string) : ParamInt option =
        exprOf paramName key
        |> Option.bind (ParameterTypes.evaluateParamExpression bindings >> Result.toOption)

    /// Whether the box for one property has been emptied. Emptying it is how the user says they
    /// have nothing to put there, and is what the offer below answers.
    let boxIsEmptyFor (ParamName nameStr) =
        model.PopupDialogData.DialogState
        |> Option.defaultValue Map.empty
        |> Map.tryFind (ParameterTypes.paramBoxKey (Some comp.Id) (CustomCompParam nameStr))
        |> function
           | Some state -> state.Text = ""
           | None -> false

    /// Offers to bind a parameter of THIS instance up to a same-named parameter on an ancestor
    /// sheet, materialising the chain of parameters and bindings along the way.
    /// Offered as a button rather than raised as a popup: the user meets it when they look at the
    /// instance, so nothing has to guess the moment at which to interrupt them.
    /// Suppressed while a simulation is open, as accepting one changes the design being simulated.
    ///
    /// Computed only when some box is empty, because that is the only state in which an offer can
    /// be shown. Working it out unconditionally walked the whole project's instance tree on every
    /// render of this pane - which is every keystroke in any of its boxes.
    let bindOffers =
        match model.CurrentProj with
        | None -> []
        | Some _ when ModelHelpers.simulationIsOpen model -> []
        | Some _ when not (childDefs |> Map.exists (fun key _ -> boxIsEmptyFor key)) -> []
        | Some proj ->
            let ldcs = (ModelHelpers.getUpdatedLoadedComponents proj model).LoadedComponents
            let top = ParameterAnalysis.effectiveTopSheetFor ldcs proj.OpenFileName
            ParameterAnalysis.findBindOffers ldcs top (Some proj.OpenFileName)
            |> List.filter (fun offer -> offer.InstanceId = comp.Id)

    /// The offer is a suggestion for an empty box, not a second way to set a value that is already
    /// set: emptying the box is how the user says they have nothing to put there, and that is the
    /// moment a name to follow is worth proposing. It names the property it would follow, because
    /// that name is what goes in the box, and says "connect" rather than "bind": what it does is
    /// make this instance track the enclosing sheet's property, which is a wiring idea and not a
    /// word of jargon the user has had to learn anywhere else.
    let bindButton (key: ParamName) (def: ParamDefinition) =
        let (ParamName nameStr) = key
        match boxIsEmptyFor key, bindOffers |> List.tryFind (fun offer -> offer.Param = key) with
        | false, _ | _, None -> null
        | true, Some offer ->
            Button.button
                [ Fulma.Button.OnClick(fun _ ->
                    dispatch <| ExecFuncInMessage(applyBindOffers [offer], dispatch)
                    // The box is showing the empty text that raised this offer. Dropping that text
                    // lets it fall back to what the instance is now set to, which the offer has
                    // just made this property's name - so the box reads `width`, with what it
                    // works out to beside it. An ordinary dispatch: the box's text is model state,
                    // and nothing here needs to know it is a DOM element.
                    dispatch <| ClearPopupDialogParamSpec
                        (ParameterTypes.paramBoxKey (Some comp.Id) (CustomCompParam nameStr)))
                  Fulma.Button.Color IsSuccess
                  Fulma.Button.IsLight
                ]
                [str $"Connect this property to property {offer.BindsTo}.{nameStr}"]

    /// One property of this instance: what it is called, what it means, and the box that sets it.
    ///
    /// Heads itself with `name: description` on one line, the name bold and nothing else about it
    /// different - one sentence to read rather than a heading and a caption. The sheet's own
    /// properties label their lines instead, because there each of the three fields is separately
    /// editable and has to be told apart; here there is one thing to set and the box says so.
    /// Either way the field below is given no label of its own: the block has already said what
    /// this is.
    let entry (key: ParamName) (def: ParamDefinition) =
        let paramName = match key with ParamName s -> s
        div [Key paramName; Class "propertyBlock"] [
            div [Class "propertyHead"] [
                b [] [str paramName]
                if def.Description <> "" then
                    str $": {def.Description}"
            ]
            // The sheet's own default is never offered here. What this instance is set to is the
            // only thing that matters on an instance, and showing a value the instance does not
            // have invites the user to reason about one that cannot apply to it.
            //
            // The empty constraint list is not a missing check: the bounds this value must satisfy
            // belong to the CHILD sheet and are written in the child's own properties, so they are
            // checked by resolving that sheet instead - see instanceExprProblem.
            paramInputField model ""
                (Option.defaultValue 1I (valueOf key paramName)) (valueOf key paramName)
                (exprOf paramName key) []
                (Some (instanceExprProblem model ldcs custom.Name childBindingsAt key))
                (Some comp) (CustomCompParam paramName) dispatch
            div [Class "propertyControls"] [bindButton key def]
        ]

    match Map.isEmpty childDefs with
    // nothing to say rather than a sentence saying there is nothing: a component without
    // parameters should look like one that never had the concept
    | true -> null
    | false ->
        let heading =
            match custom.Form with
            // On a library component these are simply its settings. The sheet they belong to is
            // not one the user works on, so calling them parameters explains nothing and spends a
            // word of vocabulary they do not otherwise need.
            | Some (Library _) -> null
            | _ -> Label.label [] [str "Property values"]
        div [] (heading :: (childDefs |> Map.toList |> List.map (fun (key, def) -> entry key def)))

//------------------------------------------------------------------------------------------------//
//------------------------- Asking for parameters when an instance is placed ---------------------//
//------------------------------------------------------------------------------------------------//

/// The value a parameter of `childLdc` takes when the sheet is viewed on its own.
let private childDefaultValue (childDefs: ParamDefinitions) (name: ParamName) : ParamInt =
    Map.tryFind name childDefs
    |> Option.map (fun def -> ParameterTypes.evaluateParamExpression (bindingsOf childDefs) def.Expression)
    |> Option.bind Result.toOption
    |> Option.defaultValue 1I

/// A popup asking for a value for every parameter the sheet inside a custom component declares,
/// raised when an instance is placed.
/// Placing an instance without asking would silently freeze the child sheet's defaults into it -
/// the stale-chain problem - so the choice is made explicitly instead. Where the sheet the
/// instance is being placed on declares a parameter of the same name, a button binds to that
/// parameter rather than entering a value, and the two then stay in step.
/// `place` receives the model to place it in, the bindings to put on the instance and the slots to
/// create for it.
let customComponentParamPopup
        (childLdc: LoadedComponent)
        (place: Model -> (Msg -> unit) -> ParamBindings -> NewParamCompSpec list -> unit)
        (model: Model)
        (dispatch: Msg -> unit)
        : unit =
    let childDefs = getDefaultParamDefs childLdc
    // This popup is the FIRST parameter UI a novice meets, because placing a parameterised library
    // component raises it. For a library component the values are simply its settings: the sheet
    // they belong to is not one the user works on, so the parameter names and the vocabulary
    // around them explain nothing, and the description alone is what the author wrote to be read
    // here.
    // (The bind-to-parent toggle needs no separate gate: it appears only where the sheet being
    // placed onto declares a parameter of the same name, which cannot happen in a project that has
    // no parameters of its own.)
    let isLibrary, displayName =
        match childLdc.Form with
        | Some (Library (_, compName)) -> true, compName
        | _ -> false, childLdc.Name
    let parentBindings = paramBindingsOfModel model
    let parentSheet = model.CurrentProj |> Option.map (fun p -> p.OpenFileName) |> Option.defaultValue ""
    // the sheet being placed goes at the head, so that a library component just materialised into
    // the project is found whether or not the model has caught up with it - as in
    // CatalogueView.placeCustomComponent, which sizes the instance's ports the same way
    let ldcs =
        childLdc
        :: (ModelHelpers.tryGetLoadedComponents model |> List.filter (fun l -> l.Name <> childLdc.Name))

    let slotOf (ParamName nameStr) = CustomCompParam nameStr

    /// The expression the instances of this sheet already on this sheet agree on for a parameter,
    /// where there are some and they do agree.
    ///
    /// Instances of one sheet beside each other usually want the same value: a design that has four
    /// 16-bit registers wants the fifth to be 16 too, and offering the sheet's own default there is
    /// offering the one number the user is least likely to want. The EXPRESSION is carried rather
    /// than its value, so an instance placed beside ones that follow a parameter of the enclosing
    /// sheet follows it too, instead of freezing the number those currently take.
    let siblingBinding (name: ParamName) : ParamExpression option =
        let slots = model |> getCurrentSheet |> getParamSlots
        model
        |> get modelToSymbols
        |> Map.toList
        |> List.choose (fun (_, sym: SymbolT.Symbol) ->
            match sym.Component.Type with
            | Custom cc when cc.Name = childLdc.Name ->
                ParameterAnalysis.instanceBindingExprs slots sym.Component cc |> Map.tryFind name
            | _ -> None)
        |> function
           | [] -> None
           | first :: rest when List.forall ((=) first) rest -> Some first
           | _ -> None

    /// The spec a parameter starts at: what its siblings say, or the child sheet's own default.
    let literalSpec name : NewParamCompSpec =
        let expr =
            siblingBinding name
            |> Option.defaultValue (PInt (childDefaultValue childDefs name))
        let value =
            ParameterTypes.evaluateParamExpression parentBindings expr
            |> Result.toOption
            |> Option.defaultValue (childDefaultValue childDefs name)
        {CompSlot = slotOf name; Expression = expr; Constraints = []; Value = value}

    /// the spec for a parameter bound to the same-named parameter of the parent sheet
    let boundSpec name : NewParamCompSpec =
        let value =
            ParameterTypes.evaluateParamExpression parentBindings (PParameter name)
            |> Result.toOption
            |> Option.defaultValue (childDefaultValue childDefs name)
        {CompSlot = slotOf name; Expression = PParameter name; Constraints = []; Value = value}

    // every parameter starts at its default, so confirming without touching anything places the
    // instance exactly as the sheet would be viewed standalone
    childDefs
    |> Map.toList
    |> List.iter (fun (name, _) ->
        let spec = literalSpec name
        dispatch <| AddPopupDialogParamSpec (
            ParameterTypes.paramBoxKey None (slotOf name),
            {Text = ParameterTypes.renderParamExpression spec.Expression 0; Spec = Ok spec}))

    let specOf (model': Model) name =
        model'.PopupDialogData.DialogState
        |> Option.defaultValue Map.empty
        |> Map.tryFind (ParameterTypes.paramBoxKey None (slotOf name))
        |> Option.map (fun state -> state.Spec)

    /// The bindings the sheet inside would resolve at, given what the popup is currently set to.
    /// The instance does not exist yet, so its bindings are the boxes; everything else is as
    /// makeParamBindingEntryBoxes does it for one already placed.
    let childBindingsAt (model': Model) (parentBindings: ParamBindings) =
        childDefs
        |> Map.toList
        |> List.choose (fun (name, _) ->
            match specOf model' name with
            | Some (Ok spec) -> Some (name, spec.Expression)
            | _ -> None)
        |> Map.ofList
        |> CanvasExtractor.effectiveInstanceBindings (bindingsOf childDefs) parentBindings

    /// The offer to make a parameter follow a same-named parameter of an enclosing sheet.
    ///
    /// The same offer the properties pane makes for an instance already placed, computed the same
    /// way: any ancestor under the top declaring the name qualifies, and accepting materialises the
    /// parameter on the sheets in between. This used to ask only whether the immediate parent
    /// declared it, which offered the chain in the one case the user did not need it - they could
    /// type the name - and withheld it in the case they did, since parameter scoping is single
    /// level and a name two sheets up cannot be reached by typing anything.
    let bindOffer (name: ParamName) =
        match model.CurrentProj with
        | None -> None
        | Some proj ->
            let ldcs = (ModelHelpers.getUpdatedLoadedComponents proj model).LoadedComponents
            let top = ParameterAnalysis.effectiveTopSheetFor ldcs proj.OpenFileName
            ParameterAnalysis.bindOfferForPlacement ldcs top proj.OpenFileName name

    let body (model': Model) =
        let renderParam (name: ParamName, definition: ParamDefinition) =
            let (ParamName nameStr) = name
            // The box shows what the value is set to, and the offer appears only once the box is
            // emptied - the same rule as the instance's own properties, so the two behave alike.
            // There is no button back to a number: the box is an ordinary one, and deleting a name
            // to type a number needs no telling.
            let boxIsEmpty =
                model'.PopupDialogData.DialogState
                |> Option.defaultValue Map.empty
                |> Map.tryFind (ParameterTypes.paramBoxKey None (slotOf name))
                |> function
                   | Some state -> state.Text = ""
                   | None -> false
            let valueEntry =
                // as on an instance already placed: the bounds belong to the sheet inside, so
                // they are checked by resolving it rather than by a constraint list here
                paramInputField model' (paramPrompt nameStr definition)
                    (childDefaultValue childDefs name) None None []
                    (Some (instanceExprProblem model' ldcs childLdc.Name (childBindingsAt model') name))
                    None (slotOf name) dispatch
            let bindButton =
                match boxIsEmpty, bindOffer name with
                | false, _ | _, None -> null
                | true, Some (bindsTo, _) ->
                    Button.button [
                        Button.Color IsSuccess
                        Button.IsLight
                        Button.OnClick (fun _ ->
                            dispatch <| AddPopupDialogParamSpec (
                                ParameterTypes.paramBoxKey None (slotOf name),
                                {Text = nameStr; Spec = Ok (boundSpec name)})
                            dispatch <| UpdateModel (
                                Optic.map (popupDialogData_ >-> propertiesToConnect_) (Set.add name)))
                    ] [str $"Connect this property to property {bindsTo}.{nameStr}"]
            div [Key nameStr; Style [MarginBottom "12px"]] [
                valueEntry
                bindButton
            ]
        div [] [
            str $"Property values for this instance of {displayName}. Enter a number, or the name of a \
                  property of the enclosing sheet to follow that property."
            br []; br []
            div [] (childDefs |> Map.toList |> List.map renderParam)
        ]

    let buttonAction (model': Model) =
        let specs =
            childDefs
            |> Map.toList
            |> List.choose (fun (name, _) ->
                match specOf model' name with
                | Some (Ok spec) -> Some spec
                | _ -> None)
        let bindings =
            (Map.empty, childDefs |> Map.toList)
            ||> List.fold (fun acc (name, _) ->
                match specOf model' name with
                | Some (Ok spec) -> Map.add name spec.Expression acc
                | _ -> acc)
        /// What the Connect buttons pressed take on the enclosing sheets: declaring the property on
        /// the sheets in between, this one included, and binding their instances to it. Not for a
        /// box that has been changed since.
        let chain =
            model'.PopupDialogData.PropertiesToConnect
            |> Set.toList
            |> List.filter (fun name -> Map.tryFind name bindings = Some (PParameter name))
            |> List.choose bindOffer
            |> List.collect snd
        match chain with
        | [] -> place model dispatch bindings specs
        | _ ->
            applyChainActions chain model' dispatch
            // placed in a later message, in the model the chain has been added to: the instance's
            // ports are sized by the property this sheet has only just been given
            dispatch <| ExecFuncInMessage ((fun m dispatch' -> place m dispatch' bindings specs), dispatch)
        dispatch ClosePopup

    // any parameter whose expression does not parse or breaks a constraint blocks placement
    let isDisabled (model': Model) =
        childDefs
        |> Map.toList
        |> List.exists (fun (name, _) ->
            match specOf model' name with
            | Some (Ok _) -> false
            | _ -> true)

    let title = if isLibrary then displayName else $"Property values for {childLdc.Name}"
    dialogPopup title body "Place" buttonAction isDisabled [] dispatch


/// Generate component slots view for design sheet properties panel
/// This is read-only.
let private makeSlotsField (model: ModelType.Model) (comp:LoadedComponent) dispatch =
    let sheetParamsSlots = getParamSlots comp

    // Define a function to display PConstraint<int>
    let constraintExpression (constraint': ParamConstraint) =
        match constraint' with
        | MaxVal (expr, err) ->
            div [] [str ("Max: " + ParameterTypes.renderParamExpression expr 0)]
        | MinVal (expr, err) ->
            div [] [str ("Min: " + ParameterTypes.renderParamExpression expr 0)]

    let constraintMessage (constraint': ParamConstraint) =
        match constraint' with
            | MaxVal (_, err)  | MinVal (_, err) -> err


    /// UI component to display a single parameterised Component slot definition.
    /// This is read-only.
    let renderSlotSpec (slot: ParamSlot) (expr: ConstrainedExpr) =
        let symbol = Map.tryFind slot.CompId model.Sheet.Wire.Symbol.Symbols
        let name =
            match symbol with
            | Some sym -> componentName sym.Component
            // slots are pruned when the sheet is saved or left, so this should not persist
            | None -> "[Nonexistent]"
        // the bounds the component requires now, not the ones stored with the expression: a stored
        // bound was computed from the width the box was showing when it was typed, so this column
        // could contradict what the box would accept. See ComponentSlots.constraintsFor.
        let constraints =
            symbol
            |> Option.map (fun sym -> ComponentSlots.constraintsFor slot.CompSlot sym.Component.Type)
            |> Option.defaultValue []
        tr [] [
            td [] [
                b [] [str name]
                br []
                str (slotFieldName (symbol |> Option.map (fun sym -> sym.Component.Type)) slot.CompSlot)
            ]
            td [] [str (ParameterTypes.renderParamExpression expr.Expression 0)]
            td [
                Class (Tooltip.ClassName + " " + Tooltip.IsTooltipLeft)
                Tooltip.dataTooltip (List.map constraintMessage constraints |> String.concat "\n")
            ] (List.map constraintExpression constraints)
        ]

    /// UI component to display parametrised Component slot definitions 
    /// on the properties panel of a design sheet.
    /// This is read-only - changes can be made via the properties of the component.
    let slotView (slotMap: ComponentSlotExpr) =
        div [Class "component-slots"] [
            label [Class "label"] [ str "Components using properties"]
            br []
            Table.table [
                Table.IsBordered
                Table.IsNarrow
                Table.IsStriped
                ] [
                thead [] [
                    tr [] [
                        th [] [str "Component"]
                        th [] [str "Expression"]
                        th [] [str "Constraint"]
                    ]
                ]
                tbody [] (slotMap |> Map.toList |> List.map (fun (slot, expr) -> renderSlotSpec slot expr))
                ]
        ]

    // Nothing where there is nothing to list. A sheet with no parameterised components used to
    // carry a heading and a sentence saying so, which is vocabulary spent on a user who may never
    // have met the feature.
    match Map.isEmpty sheetParamsSlots with
    | true -> null
    | false -> slotView sheetParamsSlots

/// The open SHEET's properties: what it declares, and which components on it use those.
/// Only ever drawn where no single component is selected - a selected component shows its own
/// properties instead - so there is no case here for one.
let viewParameters (model: ModelType.Model) dispatch =
    match model.CurrentProj with
    | Some proj ->
        let sheetLdc = proj.LoadedComponents |> List.find (fun ldc -> ldc.Name = proj.OpenFileName)
        div [] [
            makeParamsField model sheetLdc dispatch
            br []
            makeSlotsField model sheetLdc dispatch
        ]
    | None -> null
//------------------------------------------------------------------------------------------------//
//----------------------------------- Top sheet choice on open -----------------------------------//
//------------------------------------------------------------------------------------------------//

/// A popup asking the user to choose the top sheet, or None. It fires only when several
/// top-level sheets exist, none has been chosen, and they disagree about the parameter values
/// the opened sheet displays with - roughly once per project. It never blocks opening.
/// Cancelling records the project in Model.TopSheetChoiceDeclined and the question is not asked
/// for it again, so the popup can never nag.
let topSheetChoiceCheck (model: Model) : ((Msg -> unit) -> Model -> ReactElement) option =
    match model.CurrentProj with
    | None -> None
    | Some proj when Set.contains proj.ProjectPath model.TopSheetChoiceDeclined -> None
    | Some proj when proj.LoadedComponents |> List.exists (fun ldc -> ldc.IsTopSheet) -> None
    | Some proj ->
        let ldcs = proj.LoadedComponents
        let sheetName = proj.OpenFileName
        let rootsContaining = ParameterAnalysis.rootsContaining ldcs sheetName
        let shownValues root =
            ParameterAnalysis.displayValues ldcs root sheetName
            |> Map.map (fun _ display -> ParameterAnalysis.shownValue display)
        match rootsContaining with
        | [] | [_] -> None
        | _ when (rootsContaining |> List.map shownValues |> List.distinct |> List.length) <= 1 -> None
        | _ ->
            let decline (dispatch: Msg -> unit) =
                dispatch <| UpdateModel (Optic.map topSheetChoiceDeclined_ (Set.add proj.ProjectPath))
                dispatch ClosePopup
            let body =
                div [] [
                    str $"Sheet {sheetName} is used in more than one top-level design, and its \
                          property values differ between designs. Choose the design whose values the \
                          editor should display."
                    br []; br []
                    str "You can change this at any time by right-clicking a top-level sheet in the \
                         Sheet menu and choosing 'Set as top'. Cancelling shows the sheet with its \
                         default property values."
                ]
            let foot (dispatch: Msg -> unit) (_: Model) =
                let chooseButton root =
                    Level.item [] [
                        Button.button [
                            Button.Color IsPrimary
                            Button.OnClick (fun _ ->
                                dispatch <| UpdateModel (MenuHelpers.setTopSheetState root)
                                dispatch ClosePopup
                                // the top has (for display purposes) just changed: redraw the
                                // open sheet at the values it now takes
                                dispatch PropagateParameters)
                        ] [str root]
                    ]
                Level.level [Level.Level.Props [Style [Width "100%"]]] [
                    Level.left [] []
                    Level.right [] (
                        [ Level.item [] [
                            Button.button [
                                Button.Color IsLight
                                Button.OnClick (fun _ -> decline dispatch)
                            ] [str "Not now"] ] ]
                        @ List.map chooseButton rootsContaining)
                ]
            Some (buildPopup "Choose the top sheet" (fun _ _ -> body) foot (fun dispatch _ -> decline dispatch) [])
