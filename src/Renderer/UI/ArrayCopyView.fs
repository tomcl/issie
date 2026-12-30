module ArrayCopyView

(*
    ArrayCopyView.fs

    Drawing an array component's sheet as one of its copies.

    The sheet holds one drawing, with every value that depends on the loop variable worked out for
    copy 0. Choosing another copy, in the control at the top right of the canvas, changes what is
    DRAWN and nothing else: the components keep copy 0's values, and those that differ in the copy
    chosen are listed beside them (SymbolT.Model.TypesInCopy). So an edit made while looking at copy 3
    edits the sheet - every copy - and what is saved and simulated cannot depend on which copy happened
    to be on screen.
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

/// The components of the open sheet that differ from what it holds in the copy being shown, at what
/// they are there. Nothing, at no cost, unless the sheet is an array component showing a copy other
/// than 0.
let private typesInCopyShown (model: Model) : Map<ComponentId, ComponentType> =
    match ModelHelpers.arrayCopyShown model with
    | None | Some (_, 0) -> Map.empty
    | Some (info, copy) ->
        let slots = model |> Optic.get ParameterView.paramSlotsOfModel_ |> Option.defaultValue Map.empty
        let symbols = model.Sheet.Wire.Symbol.Symbols
        slotsUsingParam info.LoopParam slots
        |> List.map (fun (slot, _) -> slot.CompId)
        |> List.distinct
        |> List.choose (fun compId -> Map.tryFind compId symbols |> Option.map (fun sym -> sym.Component))
        |> componentsInCopy
            (ModelHelpers.tryGetLoadedComponents model) slots
            (ParameterView.paramBindingsOfModel model |> Map.add info.LoopParam (PInt (bigint copy)))
        |> List.map (fun comp -> comp.Id, comp.Type)
        |> Map.ofList

/// The model with the copy being shown worked out: applied to the result of every message, so that no
/// edit has to know it is one that matters - choosing a copy, an expression, a property's value, undo.
/// Widths are inferred again only where some component's type in the copy has changed.
let withCopyShown (model: Model) : Model =
    let wire = model.Sheet.Wire
    let wire' = BusWireUpdate.withTypesInCopy (typesInCopyShown model) wire
    match LanguagePrimitives.PhysicalEquality wire wire' with
    | true -> model
    | false ->
        model
        |> Optic.set (sheet_ >-> SheetT.wire_) wire'
        // the widths are not the design, so a read-only sheet is held at the new ones
        |> Optic.map readOnlyBaseline_ (Option.map (fun pinned -> {pinned with Wires = wire'.Wires}))

/// A component of the open sheet as the canvas draws it.
let componentAsDrawn (model: Model) (comp: Component) : Component =
    match Map.tryFind comp.Id model.Sheet.Wire.Symbol.TypesInCopy with
    | Some compType -> {comp with Type = compType}
    | None -> comp

/// How each port on an array component's sheet looks in one copy: the name it has there, which for a
/// join left loose is the name of the array component's own port, and what to say about it.
let arrayPortsInCopy
        (info: ArrayInfo)
        (slots: ComponentSlotExpr)
        (comps: Component list)
        (copy: int)
        : Map<ComponentId, ArrayPortDisplay> =
    let copies = copiesOfArray info

    /// The channel as it is written, which the number drawn no longer says.
    let written (comp: Component) =
        match tryFindSlot {CompId = comp.Id; CompSlot = JoinNum} slots with
        | Some spec when exprContainsParams spec.Expression -> $" (channel {renderParamExpression spec.Expression 0})"
        | _ -> ""

    let copiesNamed (meeting: int list) =
        match meeting with
        | [ one ] -> $"copy {one}"
        | several -> "copies " + (several |> List.map string |> String.concat ", ")

    let bits (width: int) = if width = 1 then "1 bit" else $"{width} bits"

    let port label hover = { ShownLabel = label; Legend = None; IsLooseJoin = false; Hover = hover }

    let join (comp: Component) width loosePort looseHover matchedHover =
        match ArrayExpand.joinInCopy info slots comps copy comp with
        | num, [] ->
            let name = loosePort comp.Label num
            { ShownLabel = name; Legend = None; IsLooseJoin = true; Hover = $"{looseHover name} {bits width}.{written comp}" }
        | num, meeting ->
            let name = $"{comp.Label}_{num}"
            { ShownLabel = name
              Legend = Some Symbol.internalJoinLegend
              IsLooseJoin = false
              Hover = $"{matchedHover name (copiesNamed meeting)} {bits width}.{written comp}" }

    comps
    |> List.choose (fun comp ->
        match comp.Type with
        | Input1 _ -> Some (port comp.Label "Input: the same value goes to every copy.")
        | Output _ -> Some (port $"{comp.Label}_{copy}" $"Output of copy {copy}. Each copy has its own.")
        | BusOut w ->
            Some (port comp.Label
                    $"Joins this value from all {copies} copies into one bus. Copy 0 is the lowest bits. \
                       {bits w} from each copy, {bits (w * copies)} in all.")
        | MuxOut w ->
            let select = ArrayExpand.muxSelectPortName comp.Label
            Some (port comp.Label $"Outputs this value from the copy chosen by input {select}. {bits w}.")
        | JoinIn (w, _) ->
            Some (join comp w ArrayExpand.joinInPortName
                    (fun name -> $"No copy drives this, so it is input {name} of the array component.")
                    (fun name from -> $"From Join out {name} in {from}."))
        | JoinOut (w, _) ->
            Some (join comp w ArrayExpand.joinOutPortName
                    (fun name -> $"No copy reads this, so it is output {name} of the array component.")
                    (fun name into -> $"To Join in {name} in {into}."))
        | _ -> None
        |> Option.map (fun display -> comp.Id, display))
    |> Map.ofList

/// How the open sheet's ports look in the copy the canvas is showing: one answer for the whole
/// sheet, and empty at no cost where the sheet is not an array component. Each symbol is given its
/// own part of it, which is what React compares (SymbolView.renderSymbol).
let arrayPortsDrawn (model: Model) : Map<ComponentId, ArrayPortDisplay> =
    match ModelHelpers.arrayCopyShown model with
    | None -> Map.empty
    | Some (info, copy) ->
        let slots = model |> Optic.get ParameterView.paramSlotsOfModel_ |> Option.defaultValue Map.empty
        let ports =
            model.Sheet.Wire.Symbol.Symbols
            |> Map.toList
            |> List.map (fun (_, sym) -> componentAsDrawn model sym.Component)
            |> List.filter (fun comp ->
                match comp.Type with
                | Input1 _ | Output _ -> true
                | other -> ModelHelpers.isArrayOnlyComponent other)
        arrayPortsInCopy info slots ports copy
