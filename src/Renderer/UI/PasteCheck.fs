module PasteCheck

(*
    PasteCheck.fs

    What a paste would do to the meaning of what is pasted, asked BEFORE it is done.

    A component's properties may be expressions, and an expression means something only on a sheet
    that defines the names in it. Some components mean something only on an array component, and an
    instance of a sheet cannot go inside that sheet. So the same clipboard is right on one sheet and
    wrong on another, and the rule here is that a paste which would change what a circuit means is
    refused, or asked about first, and never done and then reported.

    `ask` puts up the popup; Update calls it for every paste, whichever way the paste was asked for.
*)

open Fable.React
open Fable.React.Props
open Fulma

open CommonTypes
open ParameterTypes
open ModelType
open DrawModelType
open PopupHelpers
open ParameterView
open Optics
open Optics.Operators
open Optic

//------------------------------------------------------------------------------------------------//
//------------------------------------- What would go wrong --------------------------------------//
//------------------------------------------------------------------------------------------------//

/// An expression that cannot be used on the sheet being pasted onto, and the number it becomes.
type LostExpression = {
    Slot: ParamSlot
    /// The component's name and the name of the property box, as the user knows them.
    Where: string * string
    Expression: ParamExpression
    /// What it came to where it was copied. None if it had no value there either.
    Value: ParamInt option
    Reason: string
}

/// The expressions among those copied that the sheet being pasted onto cannot use: those naming
/// something it does not define, and those of a component that would not fit, in some copy where
/// the sheet is an array component.
///
/// A component that does not fit loses all of its expressions, not the one at fault: its slots
/// bound each other, and as numbers they are the component that was copied, which is known to work.
let lostExpressions
        (sheetName: string)
        (array: ArrayInfo option)
        (inScope: ParamBindings)
        (copied: CopiedParams)
        (comps: Component list)
        : LostExpression list =
    let lostFrom (comp: Component) =
        let slots = copied.Slots |> Map.filter (fun slot _ -> slot.CompId = comp.Id)
        // an instance may hold an expression on itself, with no slot to say so
        let all =
            match comp.Type with
            | Custom cc ->
                (slots, cc.ParameterBindings |> Option.defaultValue Map.empty)
                ||> Map.fold (fun acc (ParamName name) expr ->
                    let slot = {CompId = comp.Id; CompSlot = CustomCompParam name}
                    match tryFindSlot slot acc with
                    | None when not (List.isEmpty (paramNamesOfExpr expr)) ->
                        Map.add slot {Expression = expr; Constraints = []} acc
                    | _ -> acc)
            | _ -> slots
        let lose reason (slot: ParamSlot, spec: ConstrainedExpr) = {
            Slot = slot
            Where = componentName comp, slotFieldName (Some comp.Type) slot.CompSlot
            Expression = spec.Expression
            Value = evaluateParamExpression copied.Bindings spec.Expression |> Result.toOption
            Reason = reason }
        let undefinedIn (spec: ConstrainedExpr) =
            paramNamesOfSlot spec |> List.filter (fun name -> not (Map.containsKey name inScope)) |> List.distinct
        let usable, undefined = all |> Map.toList |> List.partition (snd >> undefinedIn >> List.isEmpty)
        let doesNotFit =
            ComponentSlots.componentsProblemInCopies array inScope usable (Map.ofList usable) (fun _ -> Some comp.Type)
            |> Option.map (fun (_, message) -> usable |> List.map (lose message))
            |> Option.defaultValue []
        let notDefined =
            undefined
            |> List.map (fun (slot, spec) ->
                let names = undefinedIn spec |> List.map (fun (ParamName n) -> n) |> String.concat ", "
                lose $"{names} is not defined on {sheetName}" (slot, spec))
        notDefined @ doesNotFit
    List.collect lostFrom comps

/// The sheets from `sheet` down to `target`, where `sheet` is `target` or contains it at any depth:
/// what putting an instance of `sheet` on `target` would make circular. None where it would not.
let containmentPath (ldcs: LoadedComponent list) (target: string) (sheet: string) : string list option =
    let instancesOn name =
        ldcs
        |> List.tryFind (fun ldc -> ldc.Name = name)
        |> Option.map (fun ldc ->
            fst ldc.CanvasState
            |> List.choose (fun comp -> match comp.Type with | Custom cc -> Some cc.Name | _ -> None)
            |> List.distinct)
        |> Option.defaultValue []
    /// breadth first, one sheet visited once: each path is held with its newest sheet at the head
    let rec grow seen (paths: string list list) =
        match paths |> List.tryFind (fun path -> List.head path = target) with
        | Some path -> Some (List.rev path)
        | None ->
            let next =
                paths
                |> List.collect (fun path -> instancesOn (List.head path) |> List.map (fun name -> name :: path))
                |> List.filter (fun path -> not (Set.contains (List.head path) seen))
                |> List.distinctBy List.head
            match next with
            | [] -> None
            | _ -> grow (Set.union seen (next |> List.map List.head |> Set.ofList)) next
    grow (Set.singleton sheet) [[sheet]]

/// Why an instance of `sheet` cannot go on `target`, where it cannot.
let containmentProblem (ldcs: LoadedComponent list) (target: string) (sheet: string) : string option =
    containmentPath ldcs target sheet
    |> Option.map (function
        | [_] -> $"This is sheet {target}, and a sheet cannot contain itself."
        | path ->
            let chain = target :: path |> String.concat " → "
            $"{sheet} already contains {target}, so {target} would contain itself: {chain}.")

/// Why these components cannot be pasted at all, one sentence each. Empty where they can.
let refusals
        (ldcs: LoadedComponent list)
        (sheetName: string)
        (array: ArrayInfo option)
        (comps: Component list)
        : string list =
    let arrayOnly =
        match array with
        | Some _ -> []
        | None ->
            comps
            |> List.filter (fun comp -> ModelHelpers.isArrayOnlyComponent comp.Type)
            |> List.map (fun comp ->
                match comp.Label with
                | "" -> componentTypeName comp.Type
                | label -> $"{label} ({componentTypeName comp.Type})")
            |> function
               | [] -> []
               | names ->
                   let listed = String.concat ", " names
                   [$"These can only be used on an array component, and {sheetName} is an ordinary sheet: {listed}."]
    let circular =
        comps
        |> List.choose (fun comp ->
            match comp.Type with
            | Custom cc ->
                containmentProblem ldcs sheetName cc.Name
                |> Option.map (fun problem -> $"{componentName comp}: {problem}")
            | _ -> None)
    arrayOnly @ circular

//------------------------------------------------------------------------------------------------//
//---------------------------------------- Asking the user ---------------------------------------//
//------------------------------------------------------------------------------------------------//

let private footOf (buttons: ReactElement list) =
    Level.level [ Level.Level.Props [ Style [ Width "100%" ] ] ] [
        Level.left [] []
        Level.right [] (buttons |> List.map (fun button -> Level.item [] [ button ]))
    ]

/// A popup saying that something cannot be done, and why.
let refusalPopup (title: string) (sentences: string list) (dispatch: Msg -> unit) =
    let body = div [] (sentences |> List.map (fun sentence -> p [ Style [ MarginBottom "10px" ] ] [ str sentence ]))
    let close =
        Button.button [ Button.Color IsPrimary; Button.OnClick (fun _ -> dispatch ClosePopup) ] [ str "Close" ]
    closablePopup title body (footOf [ close ]) [] dispatch

let private asNumbersPopup (sheetName: string) (copied: CopiedParams) (lost: LostExpression list) (pasteMsg: SheetT.Msg) dispatch =
    let row (item: LostExpression) =
        let comp, field = item.Where
        tr [] [
            td [] [ b [] [ str comp ]; br []; str field ]
            td [] [ str (renderParamExpression item.Expression 0) ]
            td [] [ b [] [ str (item.Value |> Option.map string |> Option.defaultValue "its default") ] ]
            td [] [ str item.Reason ]
        ]
    let usesLoop =
        copied.LoopParam
        |> Option.filter (fun loop -> lost |> List.exists (fun item -> List.contains loop (paramNamesOfExpr item.Expression)))
    let body =
        div [] [
            p [ Style [ MarginBottom "10px" ] ] [
                str $"Some of the property expressions you copied cannot be used on {sheetName}. If you \
                      paste, each of these is replaced by a fixed number." ]
            div [ Style [ MaxHeight "45vh"; OverflowY OverflowOptions.Auto ] ] [
                Table.table [ Table.IsBordered; Table.IsNarrow; Table.IsStriped; Table.IsFullWidth ] [
                    thead [] [ tr [] [ th [] [str "Component"]; th [] [str "Expression"]; th [] [str "Becomes"]; th [] [str "Reason"] ] ]
                    tbody [] (List.map row lost)
                ]
            ]
            match usesLoop with
            | None -> ()
            | Some (ParamName loop) ->
                p [ Style [ MarginTop "10px" ] ] [ str $"Values that depend on {loop} are those of copy 0." ]
        ]
    let cancel = Button.button [ Button.Color IsLight; Button.OnClick (fun _ -> dispatch ClosePopup) ] [ str "Cancel" ]
    let paste =
        Button.button [
            Button.Color IsPrimary
            Button.OnClick (fun _ ->
                dispatch ClosePopup
                dispatch (PasteConfirmed pasteMsg))
        ] [ str "Paste as numbers" ]
    closablePopup "Paste as numbers?" body (footOf [ cancel; paste ]) [ Width "700px" ] dispatch

let private openSheetName (model: Model) =
    model.CurrentProj |> Option.map (fun p -> p.OpenFileName) |> Option.defaultValue "this sheet"

let private copiedComponents (model: Model) =
    BlockHelpers.copiedSymbolsInPasteOrder model.Sheet.Wire.Symbol |> List.map (fun sym -> sym.Component)

let private lostOnOpenSheet (model: Model) =
    lostExpressions
        (openSheetName model) (ModelHelpers.openSheetArrayInfo model) (paramBindingsOfModel model)
        model.CopiedParams (copiedComponents model)

/// The popup a paste must put up instead of pasting: None for one that can simply be done, and for
/// every message that is not a paste.
let ask (msg: SheetT.Msg) (model: Model) : ((Msg -> unit) -> unit) option =
    match msg with
    | SheetT.KeyPress SheetT.KeyboardMsg.CtrlV | SheetT.PasteArray _ ->
        let sheetName = openSheetName model
        let ldcs = ModelHelpers.tryGetLoadedComponents model
        match refusals ldcs sheetName (ModelHelpers.openSheetArrayInfo model) (copiedComponents model) with
        | [] ->
            match lostOnOpenSheet model with
            | [] -> None
            | lost -> Some (asNumbersPopup sheetName model.CopiedParams lost msg)
        | problems -> Some (refusalPopup $"Cannot paste onto {sheetName}" problems)
    | _ -> None

//------------------------------------------------------------------------------------------------//
//-------------------------------------------- The paste -----------------------------------------//
//------------------------------------------------------------------------------------------------//

/// What a copy keeps besides the symbols themselves: see ModelType.CopiedParams.
let paramsOfCopy (compIds: ComponentId list) (model: Model) : CopiedParams = {
    Slots =
        model
        |> get paramSlotsOfModel_
        |> Option.defaultValue Map.empty
        |> Map.filter (fun slot _ -> List.contains slot.CompId compIds)
    Bindings = paramBindingsOfModel model
    LoopParam = ModelHelpers.openSheetArrayInfo model |> Option.map (fun info -> info.LoopParam) }

/// Give each pasted component the parameter slot expressions of the component it was copied from,
/// so that a pasted copy stays parameterised rather than freezing at whatever value it was
/// showing. Slots are keyed by component id, and a paste mints new ids, so without this the
/// parameterisation is silently lost.
///
/// The exceptions are the expressions `ask` has already had the user agree to lose, which stay as
/// the numbers the components were copied with. A name is never translated: a loop variable called
/// j is not taken to be the one called i.
let copyParamSlotsToPastedComponents (pairs: (ComponentId * ComponentId) list) (model: Model) : Model =
    // Opening another sheet while a paste is still being carried settles the paste, and by the time
    // this runs that other sheet is the open one: nothing was pasted on it.
    let pairs =
        pairs |> List.filter (fun (_, pastedId) -> Map.containsKey pastedId model.Sheet.Wire.Symbol.Symbols)
    let lost = lostOnOpenSheet model
    let isLost slot = lost |> List.exists (fun item -> item.Slot = slot)

    // 1. the slot expressions, keyed by component id, copied onto the new ids
    let kept = model.CopiedParams.Slots |> Map.toList |> List.filter (fst >> isLost >> not)
    let pastedSlots =
        pairs
        |> List.collect (fun (sourceId, pastedId) ->
            kept
            |> List.filter (fun (slot, _) -> slot.CompId = sourceId)
            |> List.map (fun (slot, exprSpec) -> {slot with CompId = pastedId}, exprSpec))
    let withSlots =
        match pastedSlots with
        | [] -> model
        | _ ->
            let slots = model |> get paramSlotsOfModel_ |> Option.defaultValue Map.empty
            let slots' = (slots, pastedSlots) ||> List.fold (fun acc (slot, exprSpec) -> Map.add slot exprSpec acc)
            set paramSlotsOfModel_ slots' model

    // 2. a custom component instance stores its bindings twice: in the CustomCompParam slot above
    // and on the component itself, which was copied verbatim. A binding whose expression is lost
    // has to become its number there too, or it would name something this sheet does not define.
    let fixBindings (symbols: Map<ComponentId, SymbolT.Symbol>) (sourceId, pastedId) =
        let lostBindings =
            lost
            |> List.choose (fun item ->
                match item.Slot.CompId = sourceId, item.Slot.CompSlot with
                | true, CustomCompParam name -> Some (ParamName name, item.Value)
                | _ -> None)
        match lostBindings, Map.tryFind pastedId symbols with
        | _ :: _, Some ({Component = {Type = Custom cc}} as sym) ->
            let bindings =
                (cc.ParameterBindings |> Option.defaultValue Map.empty, lostBindings)
                ||> List.fold (fun acc (name, value) ->
                    match value with
                    | Some v -> Map.add name (PInt v) acc
                    | None -> Map.remove name acc)
            let cc' = {cc with ParameterBindings = if Map.isEmpty bindings then None else Some bindings}
            Map.add pastedId {sym with Component = {sym.Component with Type = Custom cc'}} symbols
        | _ -> symbols
    withSlots
    |> map modelToSymbols (fun symbols -> List.fold fixBindings symbols pairs)
    // a join draws the channel expression it is on, which is one of the slots just copied
    |> ModelHelpers.syncArrayTextOfOpenSheet
