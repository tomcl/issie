module ArrayCopyView

(*
    ArrayCopyView.fs

    Drawing an array component's sheet as one of its copies.

    The sheet holds one drawing, with every value that depends on the loop variable worked out for
    copy 0. Choosing another copy, in the control at the top right of the canvas, changes what is
    DRAWN and nothing else: the sheet drawn is derived here on every render from the real one, which
    keeps copy 0's values. So nothing has to be put back afterwards, an edit made while looking at
    copy 3 edits the sheet - every copy - and what is saved and simulated cannot depend on which copy
    happened to be on screen.
*)

open CommonTypes
open ParameterTypes
open ModelType
open DrawModelType
open Optics
open Optics.Operators

/// Those of `comps` that are different at these bindings - the open sheet's, with the loop variable
/// set to one copy - as they are there. A component whose value breaks a bound is left out, and so
/// is drawn as it is on the sheet; that is reported where the value is edited.
let componentsInCopy
        (ldcs: LoadedComponent list)
        (slots: ComponentSlotExpr)
        (bindings: ParamBindings)
        (comps: Component list)
        : Component list =
    let resolvedPorts (comp: Component) =
        match comp.Type with
        | Custom cc ->
            CanvasExtractor.signatureOfInstance ldcs bindings cc.Name (ParameterAnalysis.instanceBindingExprs slots comp cc)
            |> Option.map (fun (ins, outs) ->
                {comp with Type = Custom (CanvasExtractor.withPortWidths (Map.ofList (ins @ outs)) cc)})
            |> Option.defaultValue comp
        | _ -> comp
    ComponentSlots.resolveCanvasAtBindings bindings slots (comps, [])
    |> fst
    |> List.map resolvedPorts
    |> List.zip comps
    |> List.filter (fun (before, after) -> before.Type <> after.Type)
    |> List.map snd

/// Whether a slot can change the width of a wire, so that the widths drawn have to be worked out
/// again. The LSB of a bus select, or a constant's value, changes only what its own symbol says.
let private setsAWidth (slot: CompSlotName) =
    match slot with
    | IO _ | InputDefault | JoinNum | SplitNLSB _ -> false
    | Buswidth | CustomCompParam _ | SplitNWidth _ | MemoryAddressWidth | MemoryWordWidth -> true

/// The sheet with its wire widths worked out again, and what is wrong with them. Wires that do not
/// fit are red, as they are when it happens in copy 0. What does not change is the same object.
let private withWidths (sheet: SheetT.Model) : SheetT.Model * string option =
    let wires = sheet.Wire.Wires
    let symbols = sheet.Wire.Symbol.Symbols
    let inferred, problem = BusWireUpdate.calculateBusWidths sheet.Wire
    match problem with
    | Some (BusWireT.ErrorWires bad) ->
        let paint id (wire: BusWireT.Wire) =
            if List.contains id bad then {wire with Color = CommonTypes.HighLightColor.Red} else wire
        Optic.set (SheetT.wire_ >-> BusWireT.wires_) (Map.map paint wires) sheet, inferred.Notifications
    | _ ->
        let wires' =
            inferred.Wires
            |> Map.map (fun id wire -> if wires[id].Width = wire.Width then wires[id] else wire)
        let symbols' =
            inferred.Symbol.Symbols
            |> Map.map (fun id sym ->
                let before = symbols[id]
                let same =
                    before.InWidth0 = sym.InWidth0 && before.InWidth1 = sym.InWidth1 && before.InWidths = sym.InWidths
                if same then before else sym)
        sheet
        |> Optic.set (SheetT.wire_ >-> BusWireT.wires_) wires'
        |> Optic.set (SheetT.wire_ >-> BusWireT.symbol_ >-> SymbolT.symbols_) symbols', None

/// The open sheet as it is drawn: itself, unless it is an array component being viewed at a copy
/// other than 0, and what is wrong with the wires in that copy where that is not wrong in copy 0 too,
/// which is reported already. The very same object then, and the very same symbols wherever a symbol is the same
/// in that copy, since the draw block redraws only what is a different object.
let sheetAsDrawn (model: Model) : SheetT.Model * string option =
    match ModelHelpers.arrayCopyShown model with
    | None | Some (_, 0) -> model.Sheet, None
    | Some (info, copy) ->
        let slots =
            model
            |> Optic.get ParameterView.paramSlotsOfModel_
            |> Option.defaultValue Map.empty
        let varying = slotsUsingParam info.LoopParam slots
        let symbols = model.Sheet.Wire.Symbol.Symbols
        let changed =
            varying
            |> List.map (fun (slot, _) -> slot.CompId)
            |> List.distinct
            |> List.choose (fun compId -> Map.tryFind compId symbols |> Option.map (fun sym -> sym.Component))
            |> componentsInCopy
                (ModelHelpers.tryGetLoadedComponents model) slots
                (ParameterView.paramBindingsOfModel model |> Map.add info.LoopParam (PInt (bigint copy)))
        let symbols' =
            (symbols, changed)
            ||> List.fold (fun acc comp ->
                Map.change comp.Id (Option.map (fun sym ->
                    {sym with Component = {sym.Component with Type = comp.Type}})) acc)
        let drawn = model.Sheet |> Optic.set (SheetT.wire_ >-> BusWireT.symbol_ >-> SymbolT.symbols_) symbols'
        match changed, varying |> List.exists (fun (slot, _) -> setsAWidth slot.CompSlot) with
        | [], _ -> model.Sheet, None
        | _, false -> drawn, None
        | _, true ->
            let sheet, problem = withWidths drawn
            sheet, (if problem = model.Sheet.Wire.Notifications then None else problem)

/// A component of the open sheet as the canvas draws it.
let componentAsDrawn (model: Model) (comp: Component) : Component =
    Map.tryFind comp.Id (fst (sheetAsDrawn model)).Wire.Symbol.Symbols
    |> Option.map (fun sym -> sym.Component)
    |> Option.defaultValue comp
