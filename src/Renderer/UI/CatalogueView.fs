(*
    CatalogueView.fs

    View for catalogue in the right tab.
*)

module CatalogueView
open EEExtensions
open VerilogTypes
open Fulma
open Fulma.Extensions.Wikiki
open Fable.React
open Fable.React.Props
open DiagramStyle
open NumberHelpers
open ModelType
open ModelHelpers
open CommonTypes
open PopupHelpers
open Sheet.SheetInterface
open DrawModelType
open FilesIO
open NearleyBindings
open ErrorCheck
open CodeEditorHelpers
open Fable.SimpleJson
open Fable.Core.JsInterop
open System
open TopMenuView
open MenuHelpers
open SheetCreator
open ParameterTypes
open Optics
open Optics.Operators

NearleyBindings.importGrammar
NearleyBindings.importFix
NearleyBindings.importParser

module Constants =
    let maxGateInputs = 19
    let maxSplitMergeBranches = 19
    /// The size a library component is carried at before its sheet has been read - see GhostBox.
    let ghostBoxW = 100.
    let ghostBoxH = 60.
    /// The colour the draw block gives a symbol dragged on top of another. A carried component
    /// that would land on one is drawn in it, and for the same reason: it cannot be dropped there.
    let ghostErrorColour = "Red"

/// A catalogue item that opens a dialog rather than placing a component. A press released anywhere
/// is the same as a click, because the items around it are dragged and users will drag this one too.
///
/// Capturing the pointer is all that takes: the browser then sends the click to this item wherever
/// the release happens. The dialog still opens on the click, not on the release, so there is no
/// later click left over to land on the dialog.
let private dialogItem styles label onClick =
    Menu.Item.li
        [ Menu.Item.IsActive false
          Menu.Item.Props [
            // best effort, as in placementItem: without the capture a plain click still works
            OnPointerDown (fun ev ->
                try ev.currentTarget?setPointerCapture (ev.pointerId) |> ignore with _ -> ())
            OnClick onClick
            Style styles ] ]
        [ str label ]

/// An ordinary clickable row, carrying an id so that a right-click on the row can be told from a right-click on
/// anything else. The id is what UpdateHelpers.getContextMenu matches on - it is handed the element
/// under the pointer and nothing else, so a row that wants a context menu has to say what it is.
let menuItemWithId elementId styles label onClick =
    Menu.Item.li
        [ Menu.Item.IsActive false
          Menu.Item.Props [ Id elementId; OnClick onClick; Style styles ] ]
        [ str label ]

/// The id a library's row in the catalogue carries. The name follows the prefix verbatim rather
/// than being separated out later: a library is a directory, and a directory name may contain
/// whatever the platform allows.
let libraryRowId (libraryName: string) = $"CatalogueLibrary:{libraryName}"

/// Where on the sheet a point on the screen is, if it is over the canvas at all. A gesture that
/// ends anywhere else - over the catalogue, the menu bar, outside the window - is over no position
/// on the sheet and places nothing, which is what lets a drag be abandoned by dropping it nowhere.
///
/// This is the conversion the canvas applies to its own mouse events - SheetDisplay.getDrawBlockPos
/// - except that the scroll is read from the canvas rather than from the sheet model. The model's
/// copy of it is refreshed by Sheet.update, and a catalogue drag sends the sheet nothing, so during
/// one it can be as old as the last thing done to the sheet: after opening a project and going
/// straight to the catalogue it still holds the scroll the sheet was created with.
let private sheetPosOfCursor (cursor: XYPos) (sheet: SheetT.Model) : XYPos option =
    match Browser.Dom.document.getElementById "Canvas" with
    | null -> None
    | canvas ->
        let box = canvas.getBoundingClientRect ()
        match cursor.X >= box.left && cursor.X <= box.right
              && cursor.Y >= box.top && cursor.Y <= box.bottom with
        | false -> None
        | true ->
            Some {
                X = (cursor.X + canvas.scrollLeft) / sheet.Zoom
                Y = (cursor.Y - getHeaderHeight () + canvas.scrollTop) / sheet.Zoom
            }

/// The symbol a ghost draws, which is the symbol the drop will create.
///
/// `clocked` is put back afterwards rather than passed in because createNewSymbol works it out
/// from the loaded sheets, and a library component's sheet is not loaded until it is placed - see
/// DragGhost. It is false for everything placed from the project, whose answer createNewSymbol
/// already has.
let private ghostSymbol (model: Model) (compType: ComponentType) (clocked: bool) (pos: XYPos) =
    let theme = model.Sheet.Wire.Symbol.Theme
    let sym = Symbol.createNewSymbol (tryGetLoadedComponents model) pos compType "" theme
    match clocked with
    | false -> sym
    | true ->
        {sym with IsClocked = true}
        |> Optic.set (SymbolT.appearance_ >-> SymbolT.colour_) (Symbol.getSymbolColour compType true theme)

/// The space a carried component would take up on the sheet if it were dropped at `sheetPos`.
///
/// For a symbol this is the box of the symbol that would be created there, worked out by creating
/// it: a component's size depends on its ports and on the text in it, so anything else here would
/// be a second, disagreeing, opinion of how big it is.
let private ghostBoundingBox (model: Model) (ghost: DragGhost) (sheetPos: XYPos) : BoundingBox =
    match ghost with
    | GhostSymbol (compType, clocked) ->
        ghostSymbol model compType clocked sheetPos
        |> Symbol.getSymbolBoundingBox
    | GhostBox _ ->
        {
            TopLeft = { X = sheetPos.X - Constants.ghostBoxW / 2.; Y = sheetPos.Y - Constants.ghostBoxH / 2. }
            W = Constants.ghostBoxW
            H = Constants.ghostBoxH
        }

/// Whether a component carried to this point would land on top of one already on the sheet.
///
/// The sheet refuses to place a component over another, so a drag that would do it is shown as
/// refused - the ghost turns red - and releasing it does nothing at all.
let private ghostOverlaps (model: Model) (ghost: DragGhost) (cursor: XYPos) : bool =
    match sheetPosOfCursor cursor model.Sheet with
    | None -> false
    | Some sheetPos ->
        let box = ghostBoundingBox model ghost sheetPos
        model.Sheet.BoundingBoxes
        |> Map.exists (fun _ symbolBox -> DrawHelpers.boxesIntersect symbolBox box)

/// A catalogue item that places a component. `place` is what the item does when it is asked for -
/// create the component, or open the popup that will - and it runs when the gesture ends.
///
/// Click and drag are one gesture here: a click is a drag that ended somewhere other than the
/// canvas, and both end in the same call to `place`. The exception is a drag released over a
/// component already on the sheet, which is refused and calls nothing. Both are driven from pointer
/// events rather than a click handler because the capture taken on press retargets the click to
/// this item even when the release was over the canvas, so an OnClick would fire a second time for
/// every drop.
///
/// `ghostOf` is asked for what to draw when the press happens rather than when the catalogue is
/// drawn: a library component's ghost is read from its .ldgm, which a render function may not do.
/// It is asked once per gesture, and the answer kept for the release that ends it.
let private placementItem styles (ghostOf: unit -> DragGhost) label (place: unit -> unit) (model: Model) dispatch =
    /// Whether this item is the one being carried, marked on the element by its own press and
    /// unmarked when that press ends.
    ///
    /// The question is put to the DOM rather than to the model because these handlers hold the
    /// model as it was when the catalogue was last drawn: a click quick enough to beat the
    /// re-render would look like a gesture that had never started, and would place nothing.
    /// Being per-element it settles the other direction too - a press that began somewhere else,
    /// on the canvas or on another catalogue item, places nothing here.
    let carryingThis (ev: Browser.Types.PointerEvent) : bool = ev.currentTarget?__issieCarrying = true
    let setCarrying (ev: Browser.Types.PointerEvent) (carrying: bool) =
        ev.currentTarget?__issieCarrying <- carrying
    /// The ghost this press is carrying, kept beside the flag above and for the same reason: the
    /// release must test what was picked up, and working it out a second time would read the disk
    /// again for a library component.
    let setCarriedGhost (ev: Browser.Types.PointerEvent) (ghost: DragGhost) =
        ev.currentTarget?__issieGhost <- ghost
    let carriedGhost (ev: Browser.Types.PointerEvent) : DragGhost option =
        let carried: obj = ev.currentTarget?__issieGhost
        if isNull carried then None else Some (unbox<DragGhost> carried)
    Menu.Item.li [
        Menu.Item.IsActive false
        Menu.Item.Props [
            Style styles
            OnPointerDown (fun ev ->
                setCarrying ev true
                let ghost = ghostOf ()
                setCarriedGhost ev ghost
                // Captured, so the gesture is followed across the whole window. Without this the
                // ghost would stop moving the instant the pointer left this item, which is at
                // once - the canvas it is being dragged to is a few pixels away. Best effort:
                // capture can be refused for a pointer the browser no longer considers active,
                // and losing the ghost is a far smaller thing than losing the ability to place,
                // which is why nothing else here depends on it.
                try ev.currentTarget?setPointerCapture (ev.pointerId) |> ignore with _ -> ()
                dispatch (StartDragPlacement (ghost, { X = ev.clientX; Y = ev.clientY })))
            OnPointerMove (fun ev ->
                // Only while carrying something: hovering over the catalogue must not dispatch
                // on every mouse move.
                if carryingThis ev then
                    dispatch (MoveDragPlacement { X = ev.clientX; Y = ev.clientY }))
            OnPointerUp (fun ev ->
                if carryingThis ev then
                    setCarrying ev false
                    let cursor = { X = ev.clientX; Y = ev.clientY }
                    // no ghost recorded means the press did not come through OnPointerDown, so
                    // there is nothing being carried to land on anything
                    match carriedGhost ev |> Option.map (fun ghost -> ghostOverlaps model ghost cursor) with
                    // The release the red ghost is warning about. Nothing happens at all: `place`
                    // is not called, so a component that asks a popup for its parameters does not
                    // ask for a placement that is not going to happen. The popup belongs to a
                    // placement that succeeds.
                    | Some true -> dispatch EndDragPlacement
                    | Some false | None ->
                        // Released over free canvas the component goes where it was dropped;
                        // released off the canvas this was a click, and the component follows the
                        // cursor as it always has.
                        match sheetPosOfCursor cursor model.Sheet with
                        | Some pos -> dispatch (DropDragPlacement pos)
                        | None -> dispatch EndDragPlacement
                        place ())
            // A gesture the system takes away - a touch turning into a scroll, the window losing
            // the pointer - places nothing, exactly as a release off the canvas does.
            OnPointerCancel (fun ev ->
                if carryingThis ev then
                    setCarrying ev false
                    dispatch EndDragPlacement)
        ]
    ] [ str label ]

/// Hand a placement to the sheet. The component follows the cursor until it is clicked into
/// place, except when the placement came from a catalogue drag that has already been dropped:
/// then it goes where it was dropped, put there by the move-then-click the user would otherwise
/// have performed by hand.
///
/// Driving the drop through the ordinary mouse path rather than placing directly is what keeps
/// the two gestures identical in everything that follows - snapping, the overlap check, the undo
/// entry - and it means a drop onto an occupied space settles into the same follow-the-cursor
/// state a click would have left it in, rather than being refused.
let private startPlacement (placeMsg: SheetT.Msg) (model: Model) dispatch =
    // Nothing can be added to a library component's sheet, which is here to be looked at. Refused
    // at the one place every placement starts, rather than by disabling the catalogue: the ghost
    // that follows the cursor is drawn by the sheet, so a placement begun and then held at the
    // pinned state would leave a component visibly there and then gone.
    if ModelHelpers.openSheetIsReadOnly model then
        dispatch EndDragPlacement
    else

    dispatch (Sheet placeMsg)
    match model.DragPlacement with
    | Some (DroppedAt pos) ->
        let atDropPoint op : DrawHelpers.MouseT = {
            Pos = pos
            ScreenMovement = { X = 0.; Y = 0. }
            ScreenPage = { X = 0.; Y = 0. }
            ShiftKeyDown = false
            Op = op
        }
        dispatch EndDragPlacement
        dispatch (Sheet (SheetT.MouseMsg (atDropPoint DrawHelpers.Move)))
        dispatch (Sheet (SheetT.MouseMsg (atDropPoint DrawHelpers.Down)))
    | _ -> ()

let private createComponent compType label createParam model dispatch =
    // The IO that says how the copies of an array design sheet join up belongs only on one. The
    // catalogue does not offer these anywhere else, so this cannot be reached from the UI as it
    // stands - it is here because every placement comes through this one function, which is the
    // only way to be sure a later one is refused too. Simulating a sheet that got one some other
    // way is refused by CanvasStateAnalyser, which is where a paste is caught.
    if ModelHelpers.isArrayOnlyComponent compType && (ModelHelpers.openSheetArrayInfo model).IsNone then
        dispatch EndDragPlacement
    else

    startPlacement
        (SheetT.InitialiseCreateComponent (tryGetLoadedComponents model, compType, label, createParam))
        model dispatch

// Anything requiring a standard label should be checked and updated with the correct number suffix in Symbol/Sheet, 
// so give the label ""
let createCompStdLabel comp createParam model dispatch =
    createComponent comp "" createParam model dispatch

/// Place an instance of `loadedComponent` with the given parameter bindings, whose ports are
/// sized at the values those bindings give. `createParam`, if any, records the instance's
/// parameter slots once the component has an id.
let private placeCustomComponent
        (loadedComponent: LoadedComponent)
        (bindings: ParamBindings)
        (createParam: (ComponentId -> Unit) option)
        model
        dispatch =
    // The instance's ports are the child sheet resolved at these bindings, which is
    // CanvasExtractor.signatureOfInstance's job: a binding may be an expression in the parameters
    // of the sheet being placed ONTO - that is what the popup's bind-to-parent button writes - and
    // it has to be evaluated there before it can size a port. Evaluating it in the child's own
    // environment instead makes a parameter bound to a same-named parent parameter look
    // self-referential, and the instance is placed with the child's default widths.
    // The sheet is put at the head of the list so that a library component just materialised into
    // the project is found whether or not the model has caught up with it.
    let ldcs =
        loadedComponent
        :: (tryGetLoadedComponents model |> List.filter (fun l -> l.Name <> loadedComponent.Name))
    let inputLabels, outputLabels =
        CanvasExtractor.signatureOfInstance ldcs (ParameterView.paramBindingsOfModel model) loadedComponent.Name bindings
        |> Option.defaultValue (loadedComponent.InputLabels, loadedComponent.OutputLabels)

    let custom = Custom {
        Name = loadedComponent.Name
        InputLabels = inputLabels
        OutputLabels = outputLabels
        Form = loadedComponent.Form
        Description = loadedComponent.Description
        ParameterBindings = if Map.isEmpty bindings then None else Some bindings
    }

    startPlacement (SheetT.InitialiseCreateComponent (tryGetLoadedComponents model, custom, "", createParam)) model dispatch

/// Start placing an instance of a sheet. A sheet that declares parameters asks for a value for
/// each of them first: placing without asking would silently freeze the sheet's defaults into the
/// instance, which is exactly the stale-chain problem.
let startPlacingCustomComponent (loadedComponent: LoadedComponent) model dispatch =
    let sheetName = model.CurrentProj |> Option.map (fun p -> p.OpenFileName) |> Option.defaultValue ""
    match PasteCheck.containmentProblem (tryGetLoadedComponents model) sheetName loadedComponent.Name with
    | Some problem ->
        dispatch EndDragPlacement
        PasteCheck.refusalPopup $"Cannot place {loadedComponent.Name} on {sheetName}" [problem] dispatch
    | None ->
    match ParameterView.getDefaultParamDefs loadedComponent |> Map.isEmpty with
    | true -> placeCustomComponent loadedComponent Map.empty None model dispatch
    | false ->
        let place (model': Model) (dispatch': Msg -> unit) bindings specs =
            placeCustomComponent
                loadedComponent bindings
                (Some (ParameterView.addParamComponents specs dispatch'))
                model' dispatch'
        ParameterView.customComponentParamPopup loadedComponent place model dispatch

/// An instance of `loadedComponent` as it is drawn before any parameters have been chosen: the
/// sheet at its own declared defaults, which is what the instance would be if the popup were
/// simply accepted.
///
/// Clocked is left to the draw block: the sheet is one of the project's, so createNewSymbol finds
/// it and answers for itself.
let private customGhost (loadedComponent: LoadedComponent) =
    GhostSymbol (
        Custom {
            Name = loadedComponent.Name
            InputLabels = loadedComponent.InputLabels
            OutputLabels = loadedComponent.OutputLabels
            Form = loadedComponent.Form
            Description = loadedComponent.Description
            ParameterBindings = None
        },
        false)

/// Placing a sheet reads the model as it is when the gesture ends rather than as it was when the
/// catalogue was drawn, because the drop position is written into it moments earlier - by the
/// pointer-up that leads here.
let private placeSheetOnGesture (loadedComponent: LoadedComponent) dispatch =
    fun () ->
        dispatch <| ExecFuncInMessage (
            (fun model' dispatch' -> startPlacingCustomComponent loadedComponent model' dispatch'),
            dispatch)

let private makeCustom styles model dispatch (loadedComponent: LoadedComponent)  =
    placementItem styles (fun () -> customGhost loadedComponent) loadedComponent.Name
        (placeSheetOnGesture loadedComponent dispatch) model dispatch

//------------------------------------------------------------------------------------------------//
//---------------------------------- Shipped component libraries ---------------------------------//
//------------------------------------------------------------------------------------------------//

/// Materialise a library component and everything it needs into the project, and return the
/// LoadedComponent to instantiate - the last one, since dependencies come first.
///
/// Three things happen to each sheet on the way in, and all of them are needed:
///   - it is renamed to L<n>_<name>, so it cannot clash with a user sheet
///   - its ids are regenerated, so two projects using the same library share nothing
///   - every custom component in it that names another component OF THIS LIBRARY is repointed at
///     that component's new name. Dependencies are referenced by name, so without this a
///     multi-sheet component would be placed holding instances of sheets that are not there.
let private materialiseLibraryComponent
        (libName: string)
        (files: ComponentLibraries.LibraryFile list)
        (project: Project)
        : Result<LoadedComponent list, string> =
    let index = ComponentLibraries.libraryIndexFor project.LoadedComponents libName
    let inLibrary = files |> List.map (fun (header, _) -> header.Name) |> Set.ofList
    let renameDependencies (ldc: LoadedComponent) =
        let comps, conns = ldc.CanvasState
        let comps =
            comps
            |> List.map (fun comp ->
                match comp.Type with
                | Custom cc when Set.contains cc.Name inLibrary ->
                    {comp with Type = Custom {cc with Name = ComponentLibraries.sheetNameFor index cc.Name}}
                | _ -> comp)
        {ldc with CanvasState = comps, conns}

    let materialiseOne (existing: LoadedComponent list) ((header, body): ComponentLibraries.LibraryFile) =
        let sheetName = ComponentLibraries.sheetNameFor index header.Name
        match existing |> List.tryFind (fun ldc -> ldc.Name = sheetName) with
        | Some already -> Ok already
        | None ->
            let destPath = pathJoin [| project.ProjectPath; sheetName + ".dgm" |]
            // the body IS a .dgm, so it goes to disk verbatim and comes back through the ordinary
            // loader: nothing here has to understand the canvas format
            match writeFile destPath body with
            | Error msg -> Error $"Could not write {sheetName}: {msg}"
            | Ok () ->
                match tryLoadComponentFromPath destPath with
                | Error msg -> Error $"Could not add {header.Name} from library {libName}: {msg}"
                | Ok ldc ->
                    let ldc =
                        {Helpers.RegenerateIds.regenerateSheetIds ldc with
                            Name = sheetName
                            Form = Some (Library (libName, header.Name))}
                        |> renameDependencies
                    writeComponentToFile ldc |> ignore
                    Ok ldc

    // every sheet, dependencies first, with the component to instantiate last
    (([]: LoadedComponent list), files)
    ||> Helpers.ResultList.fold (fun got file ->
        materialiseOne (project.LoadedComponents @ got) file |> Result.map (fun ldc -> got @ [ldc]))
    |> Result.bind (fun ldcs ->
        match ldcs with
        | [] -> Error $"Library {libName} has no component to place"
        | _ -> Ok ldcs)

/// A library component as it will be drawn once it is placed, for the drag to carry.
///
/// The same symbol a sheet of this project gets - see customGhost - reached differently, because
/// the sheet is not in the project yet: its ports and whether it is clocked are read from the
/// .ldgm here, when the press happens. That read is the one the placement is about to do anyway,
/// and doing it when the library was listed would read every component of it to draw one.
///
/// The name is the one the sheet will take, prefix and all, since that is what the symbol will
/// say. A sheet that will not read leaves a named box to carry: the placement will fail in its
/// turn, with a message that says why.
let private libraryGhost
        (library: ComponentLibraries.OpenedLibrary)
        (listing: ComponentLibraries.LibraryListing)
        (model: Model)
        : DragGhost =
    match model.CurrentProj, ComponentLibraries.tryReadComponentShape library.Path listing.Header.Name with
    | Some project, Ok shape ->
        let index = ComponentLibraries.libraryIndexFor project.LoadedComponents library.Name
        GhostSymbol (
            Custom {
                Name = ComponentLibraries.sheetNameFor index listing.Header.Name
                InputLabels = shape.InputLabels
                OutputLabels = shape.OutputLabels
                Form = Some (Library (library.Name, listing.Header.Name))
                Description = Some listing.Header.Description
                ParameterBindings = None
            },
            shape.IsClocked)
    | _ -> GhostBox listing.Header.Name

/// Place an instance of a library component, adding its sheet - and any it needs - to the project
/// first. The .ldgm files are read here, when the user asks for the component, not when the
/// library was listed: listing reads headers only.
let private startPlacingLibraryComponent
        (library: ComponentLibraries.OpenedLibrary)
        (listing: ComponentLibraries.LibraryListing)
        model
        dispatch =
    match model.CurrentProj with
    | None -> ()
    // A library opened as a project is being MAINTAINED, and materialising a component into it
    // would write .dgm sheets into the library directory - files the library loader does not read,
    // sitting beside the components they were meant to join. The library section stays in the
    // catalogue, since it is also the way to open a DIFFERENT library for editing; what is refused
    // is the one action that would make a mess. Its own sheets are still offered under "This
    // project", which is how a multi-sheet component is built.
    | Some project when ComponentLibraries.isLibraryProject project ->
        dispatch <| SetFilesNotification (Notifications.errorFilesNotification
            $"{listing.Header.Name} cannot be placed in a library. Sheets of this library are \
              offered under 'This project'.")
    | Some project ->
        let placed =
            ComponentLibraries.readComponentAndDependencies library.Path listing.Header.Name
            |> Result.bind (fun files -> materialiseLibraryComponent library.Name files project)
        match placed with
        | Error msg -> dispatch <| SetFilesNotification (Notifications.errorFilesNotification msg)
        | Ok [] -> ()
        | Ok ldcs ->
            // EVERY new sheet must reach the model, not just the one being instantiated: a
            // multi-sheet component's dependencies were written to disk but left out of
            // LoadedComponents, so simulating before the project was reloaded failed with
            // DependencyNotFound on a sheet that was sitting right there in the directory.
            dispatch <| UpdateModel (fun m ->
                match m.CurrentProj with
                | None -> m
                | Some p ->
                    let added =
                        (p.LoadedComponents, ldcs)
                        ||> List.fold (fun known ldc ->
                            match known |> List.exists (fun c -> c.Name = ldc.Name) with
                            | true -> known
                            | false -> known @ [ldc])
                    {m with CurrentProj = Some {p with LoadedComponents = added}})
            // the component itself is last; the sheets before it are what it needs
            let toPlace = List.last ldcs
            dispatch <| ExecFuncInMessage ((fun model' dispatch' ->
                startPlacingCustomComponent toPlace model' dispatch'), dispatch)

/// `keep` is the catalogue's search filter, applied to a sheet's name and its description.
let private makeCustomList keep styles model dispatch =
    match model.CurrentProj with
    | None -> []
    | Some project ->
        // Do no show the open component in the catalogue.
        project.LoadedComponents
        |> List.filter (fun comp -> comp.Name <> project.OpenFileName)
        |> List.filter (fun comp ->
            match JSHelpers.debugLevel <> 0 with
            |true -> (comp.Form = Some User || comp.Form = Some ProtectedTopLevel || comp.Form = Some ProtectedSubSheet)
            |false -> (comp.Form = Some User || comp.Form = Some ProtectedTopLevel)
        )
        |> List.filter (fun comp -> keep comp.Name (Option.defaultValue "" comp.Description))
        |> List.sortBy (fun x -> x.Name)
        |> List.map (makeCustom styles model dispatch)

/// A Verilog-generated sheet is placed exactly as any other sheet is, parameters included.
let private makeVerilog styles model dispatch (loadedComponent: LoadedComponent)  =
    placementItem styles (fun () -> customGhost loadedComponent) loadedComponent.Name
        (placeSheetOnGesture loadedComponent dispatch) model dispatch

let private makeVerilogList keep styles model dispatch =
    match model.CurrentProj with
    | None -> []
    | Some project ->
        // Do no show the open component in the catalogue.
        project.LoadedComponents
        |> List.filter (fun comp -> comp.Name <> project.OpenFileName)
        |> List.filter (fun comp -> match comp.Form with Some (Verilog _)-> true |_ -> false)
        |> List.filter (fun comp -> keep comp.Name (Option.defaultValue "" comp.Description))
        |> List.map (makeVerilog styles model dispatch)



//-----------------------------------------------------------------------------------------------//
//----------- Parameter-capable boxes in the popups that place a built-in component -------------//
//-----------------------------------------------------------------------------------------------//

(*
    The Properties pane has taken parameter expressions in every parameterisable box for as long as
    parameters have existed. The boxes that PLACE a component did not: a width had to be typed as a
    number, the component dropped, and the width typed again as an expression in Properties. That is
    the kind of two-step that makes a feature look like an afterthought, and it is unnecessary - the
    box in Properties and the box in the popup set the same slot of the same component.

    So a creation popup uses the same box: ParameterView.paramInputField, expression help and all.
    Two things differ from a Properties box, and both are handled here rather than at each popup.

    There is no component to key the box by, since it does not exist yet, so it is keyed by its slot
    alone - paramBoxKey None - and what it holds lives in PopupDialogData.DialogState until the
    button is pressed.

    And the state has to be SEEDED before the popup opens. Both the button's action and its
    isDisabled read that state, so a box the user never touched - which is every box of a dialog
    accepted at its defaults - would otherwise hold nothing at all.
*)

/// One parameter-capable box of a component-creation popup.
type private CreationParam = {
    Slot: CompSlotName
    /// What the box asks for. Empty where the caller lays out its own label.
    Prompt: string
    Default: ParamInt
    /// The EXPRESSION the box starts at, where a number is not the useful default. `Default` is
    /// then what that expression comes to, and is still what the placed component's field holds -
    /// this is what gets written into the parameter slot beside it, so a box left untouched places
    /// a component that follows the expression rather than one frozen at today's value.
    ///
    /// The one use is an array component's join, whose channel number is nearly always an
    /// expression in the sheet's loop variable: see createJoinPopup.
    DefaultExpr: ParamExpression option
    Constraints: ParamConstraint list
}

/// A box for one slot of the component about to be placed, bounded exactly as the Properties box
/// for that same slot is bounded. ComponentSlots.constraintsFor is where those bounds live; a popup
/// that spelled out its own would drift from the pane that edits the same field a moment later, and
/// the two would disagree about the same component.
///
/// `proto` need only be the right KIND of component - a width bound does not depend on the width it
/// is bounding. The bounds that DO depend on the component's contents belong to slots checked
/// against another box in the same dialog (an input's default value against its width), and those
/// are given no bounds here: see createInputPopup for why a bound taken from the width as it
/// currently stands would be worse than none.
let private slotParam (proto: ComponentType) (slot: CompSlotName) (prompt: string) (defaultValue: int) : CreationParam =
    { Slot = slot
      Prompt = prompt
      Default = bigint defaultValue
      DefaultExpr = None
      Constraints = ComponentSlots.constraintsFor slot proto }

/// The same box, starting at an EXPRESSION rather than at a number. `value` is what the expression
/// comes to where the box is being shown, which is what the component is placed at; the expression
/// is what its parameter slot is given, so the two must agree.
let private slotParamExpr
        (proto: ComponentType)
        (slot: CompSlotName)
        (prompt: string)
        (expr: ParamExpression)
        (value: int)
        : CreationParam =
    { slotParam proto slot prompt value with DefaultExpr = Some expr }

/// Takes the dialog data rather than the model, so that it can be asked from inside a popup body's
/// own callbacks - which are handed that and not the whole model.
///
/// A box with nothing in the dialog state holds its DEFAULT, which is also what it is showing:
/// paramInputField renders the default until something is typed, and only records a state when it
/// is. Reading it as an error instead would disable the button on every dialog accepted as it
/// stands - and would make a dialog whose boxes come and go, as the split's do with the number of
/// outputs, impossible to satisfy without touching each new box.
let private paramBoxValues (dialog: PopupDialogData) (boxes: CreationParam list) : Result<NewParamCompSpec list, ParamError> =
    boxes
    |> List.map (fun box ->
        dialog.DialogState
        |> Option.bind (Map.tryFind (ParameterTypes.paramBoxKey None box.Slot))
        |> function
           | Some state -> state.Spec
           | None ->
               Ok { CompSlot = box.Slot
                    // the expression the box is SHOWING, which is a number unless the caller gave
                    // it one - a box accepted as it stands must place what it says it will
                    Expression = box.DefaultExpr |> Option.defaultValue (PInt box.Default)
                    Constraints = box.Constraints
                    Value = box.Default })
    |> Helpers.ResultList.sequence

/// What was typed into a box, where anything has been: a constant's symbol draws it, in the notation
/// it was typed in (ComponentSlots.valueText).
let private typedText (dialog: PopupDialogData) (box: CreationParam) : string option =
    dialog.DialogState
    |> Option.bind (Map.tryFind (ParameterTypes.paramBoxKey None box.Slot))
    |> Option.map (fun state -> state.Text)

/// What every box holds, as paramBoxValues - and then the component those values make, checked as
/// a whole (ComponentSlots.resolveComponent).
///
/// For a popup whose boxes bound EACH OTHER: a value has to fit the width typed in the box beside
/// it. Each box checks itself as it is typed, against the other as it stood then, and keeps that
/// verdict - so a value of 200 accepted at width 8 stayed accepted when the width was then changed
/// to 4, and the component was placed with 200 on a 4-bit wire. This is the check made when the
/// button is pressed, of the values together.
///
/// The value boxes should come FIRST in `boxes`: the first bound broken is the one reported, and
/// "Constant value must fit in 4 bits" says more at that moment than the same fact seen from the
/// width.
///
/// On an array component the values are checked in every copy: see
/// ComponentSlots.componentsProblemInCopies.
let private componentBoxValues
        (model: Model)
        (proto: ComponentType)
        (dialog: PopupDialogData)
        (boxes: CreationParam list)
        : Result<NewParamCompSpec list, ParamError> =
    paramBoxValues dialog boxes
    |> Result.bind (fun specs ->
        specs
        |> List.map (fun spec -> spec.CompSlot, spec.Value)
        |> fun slotValues -> ComponentSlots.resolveComponent slotValues proto
        |> function
           | Error problem -> Error problem.Message
           | Ok _ ->
               // the component does not exist yet, so any id will do as long as it is one
               let slots =
                   specs
                   |> List.map (fun spec ->
                       {CompId = ComponentId 0; CompSlot = spec.CompSlot},
                       {Expression = spec.Expression; Constraints = []})
               ComponentSlots.componentsProblemInCopies
                   (ModelHelpers.openSheetArrayInfo model) (ParameterView.paramBindingsOfModel model)
                   slots (Map.ofList slots) (fun _ -> Some proto)
               |> function
                  | Some (_, message) -> Error message
                  | None -> Ok specs)

/// The complaint componentBoxValues has about the component as a whole, for the popup to show:
/// a box's own complaint is already shown beside the box, so only one about the boxes TOGETHER is.
let private componentProblemNote (model: Model) (proto: ComponentType) (dialog: PopupDialogData) (boxes: CreationParam list) =
    match paramBoxValues dialog boxes, componentBoxValues model proto dialog boxes with
    | Ok _, Error message -> span [Style [Color Red]] [str message]
    | _ -> null

/// Draw one box, against the dialog's own model.
///
/// The value it currently comes out at is handed back to it so that an expression shows its answer
/// - "= 7" beside "2*3+1" - which is what the same box does in Properties, and the only way to see
/// what a width is going to be before the component is placed at it.
let private paramBox (dispatch: Msg -> unit) (box: CreationParam) (model': Model) : ReactElement =
    let current =
        match paramBoxValues model'.PopupDialogData [box] with
        | Ok [spec] -> Some spec.Value
        | _ -> None
    // DefaultExpr as the box's current expression: paramInputField renders an expression where it
    // is given one and the value otherwise, so a box that starts at `i+1` shows that rather than 1
    ParameterView.paramInputField
        model' box.Prompt box.Default current box.DefaultExpr box.Constraints None None box.Slot dispatch

/// What every box holds, or the first complaint any of them is showing. Error is what disables the
/// button, so a popup never places a component from a box it is refusing.
/// The whole numbers those boxes hold, in the order they were given.
let private paramBoxInts (specs: NewParamCompSpec list) : int list =
    specs |> List.map (fun spec -> intOfParamInt 1 spec.Value)

/// What createCompStdLabel is handed so that the slots exist on the component it places. None where
/// no box holds an expression: a component whose width is the number 8 has no parameterised slot,
/// and addParamComponent would only remove one that is not there.
let private paramSlotsOf (dispatch: Msg -> unit) (specs: NewParamCompSpec list) =
    Some (ParameterView.addParamComponents specs dispatch)

let private createInputPopup typeStr (compType: int * bigint option -> ComponentType) (model:Model) (dispatch: Msg -> unit) =
    let title = sprintf "Add %s node" typeStr
    let beforeText =
        fun _ -> str <| sprintf "How do you want to name your %s?" typeStr
    let placeholder = "Component name"
    let width =
        slotParam (compType (1, None)) Buswidth
            (sprintf "How many bits should the %s node have?" typeStr)
            model.LastUsedDialogWidth
    // Unbounded here, deliberately. What bounds it is that it must fit the width, and the width is
    // the box above - possibly an expression, so there is no number to bound against while both are
    // being typed. The two are checked together, as the component they make, when the button is
    // pressed: see componentBoxValues.
    let defaultValue =
        { slotParam (compType (1, None)) InputDefault
              "If the input is undriven, what should the default value be?" 0 with
            // ComponentSlots would bound this by the width of the prototype above, which is not the
            // width being typed into the box before it. A bound taken from a stale width is worse
            // than none: widen the input and a value that now fits would still be refused. The
            // bound that matters is applied to the two boxes together: see componentBoxValues.
            Constraints = [] }
    let proto = compType (1, None)
    // the default first, so that a clash is reported as the default not fitting the width; the
    // specs come back in the order [width; default] the code below reads them in
    let checkedValues (dialog: PopupDialogData) =
        componentBoxValues model proto dialog [defaultValue; width] |> Result.map List.rev
    let textBody = dialogPopupBodyOnlyText beforeText placeholder dispatch
    let body =
        fun (model': Model) ->
            div [] [
                textBody model'
                paramBox dispatch width model'
                paramBox dispatch defaultValue model'
                componentProblemNote model proto model'.PopupDialogData [defaultValue; width] ]
    let buttonText = "Add"
    let buttonAction =
        fun (model': Model) ->
            match checkedValues model'.PopupDialogData with
            | Error _ -> ()             // the button is disabled in this case
            | Ok specs ->
                // TODO: format text for only uppercase and allowed chars (-, not number start)
                // TODO: repeat this throughout this file and selectedcomponentview (use functions)
                let inputText = getText model'.PopupDialogData
                let widthInt = intOfParamInt 1 specs.Head.Value
                // the default value is a bigint and stays one: it holds values no int could
                let comp = compType (widthInt, Some specs.Tail.Head.Value)
                createComponent
                    comp
                    (MenuHelpers.formatLabelFromType comp inputText)
                    (paramSlotsOf dispatch specs)
                    model
                    dispatch
                dispatch ClosePopup
    let isDisabled =
        fun (model': Model) ->
            let notGoodLabel =
                getText model'.PopupDialogData
                |> (fun s -> s = "" || not (String.startsWithLetter s))
            notGoodLabel || (checkedValues model'.PopupDialogData |> Result.isError)
    dialogPopup title body buttonText buttonAction isDisabled [] dispatch


/// A Join out or a Join in: a width and the channel it uses. Two boxes rather than one, on the same
/// pattern as an Input's width and default value, because the channel number is the interesting
/// half - it is what decides which copy of the array sheet joins to which, and it is nearly always
/// an expression in the sheet's loop variable.
let private createJoinPopup typeStr (compType: int * int -> ComponentType) (model: Model) (dispatch: Msg -> unit) =
    let title = sprintf "Add %s node" typeStr
    let beforeText = fun _ -> str <| sprintf "What channel name should this %s use?" typeStr
    let placeholder = "Channel name"
    // One bit, and not the width last used in a dialog: a join is most often a carry, and the
    // width someone last gave an Input or a bus says nothing about the width of a chain between
    // copies. The other IO popups follow the last width because they usually are that bus.
    let width =
        slotParam (compType (1, 0)) (IO "")
            (sprintf "How many bits should the %s carry?" typeStr)
            1
    /// What the channel box starts at: the chain the two joins make between neighbouring copies,
    /// written out. Copy i publishes on channel i+1 and copy i takes channel i, so they meet when
    /// one is the next of the other - which is what a carry chain is, and the reason joins exist.
    ///
    /// An EXPRESSION and not the number it comes to, because the number alone is the mistake this
    /// avoids: a join left at a plain 0 puts every copy on one channel, which is a legal sheet and
    /// almost never the one wanted. Starting at the expression means the ordinary case needs
    /// nothing typed, and someone wanting `i/2` or a constant is editing an example of the shape
    /// rather than guessing at it.
    ///
    /// The loop variable is the OPEN SHEET's, whatever it was named - these components are offered
    /// only on an array component, so there is one. Where somehow there is not, the box falls back
    /// to the plain number and behaves as it did.
    let channelDefault =
        ModelHelpers.openSheetArrayInfo model
        |> Option.map (fun info ->
            match compType (1, 0) with
            | JoinOut _ -> PAdd (PParameter info.LoopParam, PInt 1I), 1
            | _ -> PParameter info.LoopParam, 0)
    let channelPrompt =
        "Which channel? Usually an expression in this sheet's loop variable, such as i or i+1."
    let channel =
        match channelDefault with
        | Some (expr, value) -> slotParamExpr (compType (1, 0)) JoinNum channelPrompt expr value
        | None -> slotParam (compType (1, 0)) JoinNum channelPrompt 0
    let boxes = [width; channel]
    let textBody = dialogPopupBodyOnlyText beforeText placeholder dispatch

    /// The width the channel already carries, where the name typed names one that exists. A channel
    /// is one signal, so every join on it is the same number of bits: the second join on a channel
    /// does not get to choose, and is given the width rather than being refused one.
    let existingWidth (model': Model) =
        ParameterView.joinsOnChannel model' (getText model'.PopupDialogData)
        |> List.tryPick (fun comp ->
            match comp.Type with
            | JoinOut (w, _) | JoinIn (w, _) -> Some w
            | _ -> None)

    let body =
        fun (model': Model) ->
            div [] [
                textBody model'
                match existingWidth model' with
                // the width box is still shown, but says what it will be overridden with rather
                // than letting the user set a value that cannot hold
                | Some w ->
                    p [Style [FontSize "0.85em"; Color "grey"]] [
                        str $"This channel already carries {w} bits, so this will too."
                    ]
                | None -> paramBox dispatch width model'
                paramBox dispatch channel model'
            ]
    let buttonAction =
        fun (model': Model) ->
            match paramBoxValues model'.PopupDialogData boxes with
            | Error _ -> ()             // the button is disabled in this case
            | Ok specs ->
                let inputText = getText model'.PopupDialogData
                let comp =
                    match paramBoxInts specs, existingWidth model' with
                    | [_; numInt], Some w -> compType (w, numInt)
                    | [widthInt; numInt], None -> compType (widthInt, numInt)
                    | _ -> failwithf "createJoinPopup: two boxes must give two numbers"
                createComponent
                    comp
                    (MenuHelpers.formatLabelFromType comp inputText)
                    (paramSlotsOf dispatch specs)
                    model
                    dispatch
                dispatch ClosePopup
    let isDisabled =
        fun (model': Model) ->
            let notGoodLabel =
                getText model'.PopupDialogData
                |> (fun s -> s = "" || not (String.startsWithLetter s))
            notGoodLabel || (paramBoxValues model'.PopupDialogData boxes |> Result.isError)
    dialogPopup title body "Add" buttonAction isDisabled [] dispatch

let private createIOPopup hasInt typeStr compType (model:Model) dispatch =
    let title = sprintf "Add %s node" typeStr
    let beforeText =
        fun _ -> str <| sprintf "How do you want to name your %s?" typeStr
    let placeholder = "Component name"
    let width =
        slotParam (compType 1) Buswidth
            (sprintf "How many bits should the %s node have?" typeStr)
            model.LastUsedDialogWidth
    // The name box is the dialog's own; only the width is a parameter slot. Composed rather than
    // taken from dialogPopupBodyTextAndInt, which draws a plain int box.
    let textBody = dialogPopupBodyOnlyText beforeText placeholder dispatch
    let body =
        match hasInt with
        | true -> fun (model': Model) -> div [] [textBody model'; paramBox dispatch width model']
        | false -> textBody
    let labelIsBad (model': Model) =
        getText model'.PopupDialogData
        |> fun s -> s = "" || not (String.startsWithLetter s)
    let buttonText = "Add"
    let buttonAction =
        fun (model': Model) ->
            // TODO: format text for only uppercase and allowed chars (-, not number start)
            // TODO: repeat this throughout this file and selectedcomponentview (use functions)
            let inputText = getText model'.PopupDialogData
            let place widthInt createParam =
                createComponent
                    (compType widthInt)
                    (MenuHelpers.formatLabelFromType (compType widthInt) inputText)
                    createParam
                    model
                    dispatch
                dispatch ClosePopup
            match hasInt with
            | false -> place 1 None
            | true ->
                match paramBoxValues model'.PopupDialogData [width] with
                | Error _ -> ()         // the button is disabled in this case
                | Ok specs -> place (paramBoxInts specs |> List.head) (paramSlotsOf dispatch specs)
    let isDisabled =
        fun (model': Model) ->
            labelIsBad model'
            || (hasInt && paramBoxValues model'.PopupDialogData [width] |> Result.isError)
    if hasInt then    dialogPopup title body buttonText buttonAction isDisabled [] dispatch


/// The nets on this sheet that already have a name. A net IS its name - every net label carrying
/// it is the same net - so the names, and not the components carrying them, are what a new label
/// has to choose between.
let private netLabelNames (model: Model) : string list =
    model.Sheet.Wire.Symbol.Symbols
    |> Map.toList
    |> List.choose (fun (_, sym) ->
        match sym.Component.Type with
        | IOLabel -> Some sym.Component.Label
        | _ -> None)
    |> List.distinct
    |> List.sort

/// The name a label would carry if the text in the box were accepted. Comparing anything against
/// what was typed rather than against this would let "data" through as a new net beside DATA.
let private typedNetName (model: Model) : string =
    MenuHelpers.formatLabelFromType IOLabel (getText model.PopupDialogData)

/// What is wrong with the name in the box, if anything - the message to show, and the reason the
/// Add button is dead.
///
/// A name that an existing net already has is refused rather than quietly joined: joining is what
/// the pills are for, and a name that collided by accident would otherwise make two nets that were
/// never meant to be one into a single net, silently and some way from where the user was looking.
let private newNetProblem (model: Model) : string option =
    match getText model.PopupDialogData with
    | "" -> None
    | typed when not (String.startsWithLetter typed) -> Some "Name must start with a letter"
    | _ ->
        let name = typedNetName model
        match List.contains name (netLabelNames model) with
        | true -> Some $"{name} is already a net on this sheet - join it above instead"
        | false -> None

/// Placing a net label.
///
/// A net label is a name rather than a component that happens to have one, and the thing a user
/// wants to do with it is nearly always join a net that already exists. So the nets on the sheet
/// come first, as pills: clicking one places a label on that net and is the whole of the gesture.
/// The box below is for the other case, a net that does not exist yet, and refuses any name that
/// does.
let private createNetLabelPopup (model: Model) dispatch =
    let title = "Add net label"
    /// Place one net label carrying this name and close the popup - what both the pills and the
    /// button do, and the only thing this dialog exists to do.
    ///
    /// The model is the one the popup was opened with rather than the one it is drawn with, because
    /// that is where a drop position lives: opened by a drop, the label goes where it was dropped.
    let placeNetLabel (name: string) =
        createComponent IOLabel (MenuHelpers.formatLabelFromType IOLabel name) None model dispatch
        dispatch ClosePopup
    let body =
        fun (model': Model) ->
            let netPill (name: string) =
                Tag.tag [
                    Tag.Color IsInfo
                    Tag.Props [
                        // one of a list of siblings, so React is told which is which
                        Key name
                        Style [Cursor "pointer"]
                        OnClick (fun _ -> placeNetLabel name) ]
                ] [ str name ]
            let nets = netLabelNames model'
            let problem = newNetProblem model'
            div [] [
                match nets with
                | [] -> null
                | names ->
                    div [Style [MarginBottom "10px"]] [
                        str "Join a net on this sheet:"
                        Tag.list [Tag.List.Props [Style [MarginTop "6px"]]] (List.map netPill names)
                    ]
                str (match nets with [] -> "Name the net:" | _ -> "Or name a new net:")
                Input.text [
                    Input.Props [AutoFocus true; SpellCheck false]
                    Input.Placeholder "Net name"
                    Input.OnChange (JSHelpers.getTextEventValue >> Some >> SetPopupDialogText >> dispatch)
                ]
                match problem with
                | None -> null
                | Some message -> span [Style [FontStyle "Italic"; Color "Red"]] [str message]
                hr [Style [MarginTop "12px"; MarginBottom "8px"]]
                div [Style [FontSize "0.9em"]] [
                    str "In a digital schematic a set of connected wires is called a net."
                    br []
                    str "Every net label with the same name is one net, so a signal can be picked \
                         up anywhere on the sheet with no wire drawn to it."
                    br []
                    str "Use net labels instead of a wire that would cross the sheet, and for high \
                         fan-out: drive the net once, then join it at each input it feeds."
                    br []
                    str "Exactly one label in a net may be driven; the rest drive inputs."
                ]
            ]
    let buttonText = "Add"
    let buttonAction = fun (model': Model) -> placeNetLabel (getText model'.PopupDialogData)
    let isDisabled =
        fun (model': Model) ->
            getText model'.PopupDialogData = "" || (newNetProblem model').IsSome
    dialogPopup title body buttonText buttonAction isDisabled [] dispatch


let createSheetDescriptionPopup (model:Model) previousDescr sheetName dispatch =
    let title = sprintf "Sheet Description"
    let beforeText =
        fun _ -> str <| sprintf "Add description for sheet '%s'" sheetName
    let body =  dialogPopupBodyOnlyTextWithDefaultValue beforeText "Description" previousDescr dispatch
    let buttonText = "Save"
    let buttonAction =
        fun (model': Model) ->
            let dialogData = model'.PopupDialogData
            let descr = getText dialogData
            let descrToSave =
                match descr with
                |"" -> None
                |_ -> Some descr
            
            match model.CurrentProj with
            |None -> failwithf "Can't happen"
            |Some p ->
                let target_ldc = p.LoadedComponents |> List.find (fun x -> x.Name = sheetName)
                let other_ldc = p.LoadedComponents |> List.filter (fun x -> x.Name <> sheetName)
                let target_ldc' = {target_ldc with Description=descrToSave}  //add description to ldc
                
                let other_ldc' =  //find all custom comps originating from that sheet and update their description
                    other_ldc 
                    |> List.map (fun ldc -> 
                        let newComps = 
                            ldc.CanvasState
                            |> fst
                            |> List.map (fun comp ->
                                match comp.Type with
                                |Custom x when x.Name = sheetName -> 
                                    let newCompType = Custom {x with Description = descrToSave} 
                                    {comp with Type = newCompType}
                                |_ -> comp
                        )
                        let newCS = newComps,(ldc.CanvasState |> snd)
                        {ldc with CanvasState = newCS}
                    )

                let fixed_ldcs = other_ldc'@[target_ldc'] 
                let p' = {p with LoadedComponents=fixed_ldcs}
                let model' = {model with CurrentProj = Some p'}
                dispatch <| SetProject p'
                saveOpenFileActionWithModelUpdate model' dispatch |> ignore
            dispatch ClosePopup
    let isDisabled =
        fun (model: Model) ->
            false  //allow all
    dialogPopup title body buttonText buttonAction isDisabled [] dispatch

let private createGateNPopup (gateType: GateComponentType) (model: Model) dispatch =
    let title = $"Add N input {gateType} gate"
    let beforeInt =
        fun _ -> str "How many inputs should the gate have?"
    let intDefault = 2
    let body = dialogPopupBodyOnlyInt beforeInt intDefault dispatch
    let buttonText = "Add"
    let buttonAction =
        fun (model': Model) ->
            let dialogData = model'.PopupDialogData
            let inputInt = getInt dialogData
            createCompStdLabel (GateN (gateType, inputInt)) None model dispatch
            dispatch ClosePopup
    let isDisabled =
        fun (model': Model) ->
            let intIn = getInt model'.PopupDialogData
            intIn < 2 || intIn > Constants.maxGateInputs
    dialogPopup title body buttonText buttonAction isDisabled [] dispatch

let private createMergeNPopup (model: Model) dispatch =
    let title = $"Add N input merge"
    let beforeInt =
        fun _ -> str "How many inputs should the merge component have?"
    let intDefault = 2
    let body = dialogPopupBodyOnlyBoundedInt beforeInt intDefault 2 Constants.maxSplitMergeBranches dispatch
    let buttonText = "Add"
    let buttonAction =
        fun (model': Model) ->
            let dialogData = model'.PopupDialogData
            let inputInt = getInt dialogData
            createCompStdLabel (MergeN inputInt) None model dispatch
            dispatch ClosePopup
    let isDisabled =
        fun (model': Model) ->
            let intIn = getInt model'.PopupDialogData
            intIn < 2 || intIn > Constants.maxSplitMergeBranches
    dialogPopup title body buttonText buttonAction isDisabled [] dispatch


let private createSplitNPopup (model: Model) dispatch =
    let title = $"Add N output split"
    let beforeInt =
        fun _ -> str "How many outputs should the split component have?"
    let numInputsDefault = 2
    // Only the KIND matters: a width bound does not depend on the widths it is bounding, and the
    // index is what picks out which output a slot belongs to.
    let proto = SplitN (2, [1; 1], [0; 1])
    let widthBox index defaultWidth = paramBox dispatch (slotParam proto (SplitNWidth index) "" defaultWidth)
    let lsbBox index defaultLSB = paramBox dispatch (slotParam proto (SplitNLSB index) "" defaultLSB)
    /// The boxes this dialog currently has: two per output, and the number of outputs is itself
    /// something the user is typing. The defaults are the lists the body maintains as that number
    /// changes, so a box that has just appeared is read at the value it is showing.
    let boxesOf (dialog: PopupDialogData) =
        let widths = getIntList dialog numInputsDefault 1
        let lsbs = getIntList2 dialog numInputsDefault 0
        List.mapi2
            (fun index width lsb ->
                [slotParam proto (SplitNWidth index) "" width; slotParam proto (SplitNLSB index) "" lsb])
            widths lsbs
        |> List.concat
    let body =
        dialogPopupBodyNInts beforeInt numInputsDefault 1 Constants.maxSplitMergeBranches
            widthBox lsbBox dispatch
    let buttonText = "Add"
    let buttonAction =
        fun (model': Model) ->
            let dialogData = model'.PopupDialogData
            match paramBoxValues dialogData (boxesOf dialogData) with
            | Error _ -> ()             // the button is disabled in this case
            | Ok specs ->
                // interleaved width, lsb, width, lsb... as boxesOf built them
                let widths, lsbs =
                    specs
                    |> List.indexed
                    |> List.partition (fun (i, _) -> i % 2 = 0)
                    |> fun (ws, ls) -> List.map snd ws, List.map snd ls
                createCompStdLabel
                    (SplitN (getInt dialogData, paramBoxInts widths, paramBoxInts lsbs))
                    (paramSlotsOf dispatch (widths @ lsbs))
                    model
                    dispatch
                dispatch ClosePopup
    let isDisabled =
        fun (model': Model) ->
            let dialogData = model'.PopupDialogData
            let intIn = getInt dialogData
            intIn < 2
            || intIn > Constants.maxSplitMergeBranches
            || (paramBoxValues dialogData (boxesOf dialogData) |> Result.isError)
    dialogPopup title body buttonText buttonAction isDisabled [] dispatch


/// Component creation popup box for n-bit arithmetic components
let private createArithmeticPopup compType (model: Model) dispatch =
    let compName, toComp =
        match compType with
        | NbitsAdder _ -> "adder", NbitsAdder
        | NbitsXor _ -> "XOR", fun n -> NbitsXor (n, None)
        | NbitsAnd _ -> "AND", NbitsAnd
        | NbitsOr _ -> "OR", NbitsOr
        | NbitsNot _ -> "NOT", NbitsNot
        | _ -> failwithf $"Invalid component type {compType} for arithmetic popup"

    let title = $"Add N bits {compName}"
    let prompt = "How many bits should the input/output have?"
    let buttonText = "Add"
    let intDefault = model.LastUsedDialogWidth
    let slot = Buswidth
    
    let widthDefault = bigint intDefault
    let constraints = [
        MinVal (PInt 1I, $"Number of bits in {compName} must be positive")
        MaxVal (PInt (bigint NumberHelpers.Constants.maxIssieBusWidth),
                $"Number of bits in {compName} cannot exceed {NumberHelpers.Constants.maxIssieBusWidth}")
    ]

    let defaultParamSpec = {
        CompSlot = slot
        Expression = PInt widthDefault
        Constraints = constraints
        Value = widthDefault
    }

    let inputField model' =
        ParameterView.paramInputField model' prompt widthDefault None None constraints None None slot dispatch

    let buttonAction =
        fun (model': Model) ->
            let inputFieldDialog = 
                match model'.PopupDialogData.DialogState with
                | Some inputSpec -> (Map.find (ParameterTypes.paramBoxKey None slot) inputSpec).Spec
                | None -> failwithf "Param input field must set new param info"
            let compParamSpec =
                match inputFieldDialog with
                | Ok paramSpec -> paramSpec
                | Error err ->
                    failwithf $"Received error message '{err}' when creating N-bits {compName}"
            let width = intOfParamInt 1 compParamSpec.Value
            let comp = toComp width
            let addParamCompFunction =
                Some <| ParameterView.addParamComponent compParamSpec dispatch

            createCompStdLabel comp addParamCompFunction model dispatch
            dispatch <| ReloadSelectedComponent width
            dispatch ClosePopup

    let isDisabled =
        fun model' ->
            model'.PopupDialogData.DialogState
            |> function
               | Some specs -> (Map.find (ParameterTypes.paramBoxKey None slot) specs).Spec |> Result.isError
               | None -> failwithf "Dialog state must exist for input box"

    dispatch <| AddPopupDialogParamSpec (
        ParameterTypes.paramBoxKey None slot,
        {Text = ParameterTypes.renderParamExpression defaultParamSpec.Expression 0
         Spec = Ok defaultParamSpec})
    dialogPopup title inputField buttonText buttonAction isDisabled [] dispatch


/// Component creation popup for the shifter: bus width plus a choice of shift kind.
/// The chosen kind is held in PopupDialogData.Int2 (0 = LSL, 1 = LSR, 2 = ASR).
let private createShiftPopup (model: Model) dispatch =
    let title = "Add N bits shift"
    let buttonText = "Add"
    let intDefault = model.LastUsedDialogWidth
    let slot = Buswidth
    let widthDefault = bigint intDefault
    let constraints = [
        MinVal (PInt 1I, "Number of bits in shift must be positive")
        MaxVal (PInt (bigint NumberHelpers.Constants.maxIssieBusWidth),
                $"Number of bits in shift cannot exceed {NumberHelpers.Constants.maxIssieBusWidth}")
    ]

    let defaultParamSpec = {
        CompSlot = slot
        Expression = PInt widthDefault
        Constraints = constraints
        Value = widthDefault
    }

    let shiftKinds = [ LSL, 0I, "LSL", "logical shift left"
                       LSR, 1I, "LSR", "logical shift right"
                       ASR, 2I, "ASR", "arithmetic shift right" ]

    let chosenKind (model': Model) =
        shiftKinds
        |> List.tryPick (fun (kind, tag, _, _) ->
            if model'.PopupDialogData.Int2 = Some tag then Some kind else None)
        |> Option.defaultValue LSL

    let body (model': Model) =
        div [] [
            ParameterView.paramInputField model' "How many bits should the input/output have?" widthDefault None None constraints None None slot dispatch
            br []
            str "Which kind of shift?"
            br []; br []
            Field.div [Field.HasAddons] (
                shiftKinds
                |> List.map (fun (kind, tag, short, descr) ->
                    Control.div [] [
                        Button.button [
                            Button.Color (if chosenKind model' = kind then IsPrimary else IsLight)
                            Button.OnClick (fun _ -> dispatch <| SetPopupDialogInt2 (Some tag))
                        ] [ str $"{short}: {descr}" ]
                    ]))
        ]

    let buttonAction =
        fun (model': Model) ->
            let inputFieldDialog =
                match model'.PopupDialogData.DialogState with
                | Some inputSpec -> (Map.find (ParameterTypes.paramBoxKey None slot) inputSpec).Spec
                | None -> failwithf "Param input field must set new param info"
            let compParamSpec =
                match inputFieldDialog with
                | Ok paramSpec -> paramSpec
                | Error err ->
                    failwithf $"Received error message '{err}' when creating N-bits shift"
            let w = intOfParamInt 1 compParamSpec.Value
            let comp = Shift (w, shifterWidthFor w, chosenKind model')
            let addParamCompFunction =
                Some <| ParameterView.addParamComponent compParamSpec dispatch

            createCompStdLabel comp addParamCompFunction model dispatch
            dispatch <| ReloadSelectedComponent w
            dispatch ClosePopup

    let isDisabled =
        fun (model': Model) ->
            model'.PopupDialogData.DialogState
            |> function
               | Some specs -> (Map.find (ParameterTypes.paramBoxKey None slot) specs).Spec |> Result.isError
               | None -> failwithf "Dialog state must exist for input box"

    dispatch <| SetPopupDialogInt2 (Some 0I)
    dispatch <| AddPopupDialogParamSpec (
        ParameterTypes.paramBoxKey None slot,
        {Text = ParameterTypes.renderParamExpression defaultParamSpec.Expression 0
         Spec = Ok defaultParamSpec})
    dialogPopup title body buttonText buttonAction isDisabled [] dispatch


let private createNbitSpreaderPopup (model:Model) dispatch =
    let title = sprintf "Add 1-to-N bit spreader"
    let width =
        slotParam (NbitSpreader 1) Buswidth
            "How many bits should the output bus contain?" model.LastUsedDialogWidth
    let buttonAction =
        fun (model': Model) ->
            match paramBoxValues model'.PopupDialogData [width] with
            | Error _ -> ()             // the button is disabled in this case
            | Ok specs ->
                let outputWidth = paramBoxInts specs |> List.head
                createCompStdLabel
                    (NbitSpreader outputWidth)
                    (paramSlotsOf dispatch specs)
                    {model with LastUsedDialogWidth = outputWidth}
                    dispatch
                dispatch ClosePopup
    let isDisabled = fun (model': Model) -> paramBoxValues model'.PopupDialogData [width] |> Result.isError
    dialogPopup title (paramBox dispatch width) "Add" buttonAction isDisabled [] dispatch


let private createSplitWirePopup model dispatch =
    let title = sprintf "Add SplitWire node" 
    let topWidth =
        slotParam (SplitWire 1) Buswidth
            ("How many bits should go to the top (LSB) wire? The remaining bits will go to the bottom (MSB) wire. \
                      Use Edit -> Flip Vertically after placing component to swap top and bottom")
            1
    let buttonAction =
        fun (model': Model) ->
            match paramBoxValues model'.PopupDialogData [topWidth] with
            | Error _ -> ()             // the button is disabled in this case
            | Ok specs ->
                createCompStdLabel
                    (SplitWire (paramBoxInts specs |> List.head))
                    (paramSlotsOf dispatch specs)
                    model
                    dispatch
                dispatch ClosePopup
    let isDisabled = fun (model': Model) -> paramBoxValues model'.PopupDialogData [topWidth] |> Result.isError
    dialogPopup title (paramBox dispatch topWidth) "Add" buttonAction isDisabled [] dispatch

/// two react text lines in red
let private twoErrorLines errMsg1 errMsg2 =
    span [Style [Color Red]] [str errMsg1; br []; str errMsg2; br [] ]

/// two line message giving constant value
let constantValueMessage w (cVal:bigint) =
    let mask = (1I <<< w) - 1I 
    let uVal = cVal &&& mask
    let sVal = if cVal &&& (1I <<< (w-1)) <> 0I then  uVal - (1I <<< w) else uVal
    let hVal = NumberHelpers.BigIntToPaddedString Constants.maxNumericCharsBeforeTruncation Hex w uVal
    let line1 = $"Decimal value: {uVal} ({sVal} signed)"
    let line2 = $"Hex value: %s{hVal}"
    span [] [str line1; br [] ; str line2; br [] ]

/// Two line message giving what a bus comparator compares against: the same reading as a
/// constant's. It was a copy of constantValueMessage that worked the signed value out as
/// 2^w - u rather than u - 2^w, so 200 in 8 bits read as "56 signed" instead of -56.
let busCompareValueMessage w (cVal:bigint) = constantValueMessage w cVal

/// check constant parameters and return two react lines with
/// error message or value details.
let parseConstant wMax w cText =
    if w < 1 || w > wMax then
            twoErrorLines $"Constant width must be in the range 1..{wMax}" "", None
    else
        match NumberHelpers.strToIntCheckWidth w cText with
        | Ok n ->
            constantValueMessage w n, Some (Constant1 (w,n,cText))
        | Error msg ->
            twoErrorLines msg "", None

let parseBusCompareValue wMax w cText =
    if w < 1 || w > wMax then
            twoErrorLines $"Bus Compare width must be in the range 1..{wMax}" "", None
    else
        match NumberHelpers.strToIntCheckWidth w cText with
        | Ok n ->
            busCompareValueMessage w n, Some (BusCompare1 (w,n,cText))
        | Error msg ->
            twoErrorLines msg "", None

/// create react popup to set a constant
let private createConstantPopup model dispatch =
    let title = sprintf "Add Constant" 
    let intDefault = 1
    let width =
        slotParam (Constant1 (1, 0I, "")) Buswidth
            ("How many bits has the wire carrying the constant?")
            intDefault
    /// Unbounded by the width, deliberately, as an Input's default is (createInputPopup). It was
    /// bounded by the width box as it stood when the value was typed, and a box keeps its verdict:
    /// 200 typed at width 4 was refused, and stayed refused - with the button disabled - after the
    /// width was changed to 8. What bounds the value is the width, and the two are judged together,
    /// afresh each time the popup is drawn: see componentBoxValues.
    let value =
        { slotParam (Constant1 (1, 0I, "")) (IO "value")
              "Constant value (decimal, 0x hex, 0b binary, or a property expression)" 0 with
            Constraints = [] }
    let boxesOf (_: PopupDialogData) = [width; value]
    /// The two boxes checked TOGETHER, as the component they make - value first, so that a clash is
    /// reported as the value not fitting the width. See componentBoxValues.
    let checkedOf (dialog: PopupDialogData) =
        componentBoxValues model (Constant1 (1, 0I, "")) dialog [value; width] |> Result.map List.rev
    let body =
        fun (model': Model) ->
            let dialog = model'.PopupDialogData
            div [] [
                paramBox dispatch width model'
                paramBox dispatch value model'
                // What the value comes to, signed, unsigned and in hex. It matters more than it
                // did: the box now holds an expression rather than the notation it was typed in,
                // so this is where the hex reading of a constant lives.
                // what the value comes to only when it fits: a value too wide for the width would
                // be shown cut down to it, contradicting the complaint below
                match paramBoxValues dialog (boxesOf dialog), checkedOf dialog with
                | _, Ok [w; v] -> constantValueMessage (intOfParamInt intDefault w.Value) v.Value
                // the boxes are each fine, but not together
                | Ok _, Error message -> span [Style [Color Red]] [str message]
                | _ -> null
            ]
    let buttonText = "Add"
    let buttonAction =
        fun (model': Model) ->
            let dialog = model'.PopupDialogData
            match checkedOf dialog with
            | Ok [w; v] ->
                let widthInt = intOfParamInt intDefault w.Value
                // the third field is what the symbol draws: the value as it was typed, so in
                // whatever notation the designer chose, unless that is an expression in a property
                createCompStdLabel
                    (Constant1 (widthInt, v.Value, ComponentSlots.valueText [typedText dialog value] v.Value))
                    (paramSlotsOf dispatch [w; v])
                    model
                    dispatch
                dispatch ClosePopup
            | _ -> ()                   // the button is disabled in this case
    let isDisabled =
        fun (model': Model) ->
            checkedOf model'.PopupDialogData |> Result.isError
    dialogPopup title body buttonText buttonAction isDisabled [] dispatch

let private createBusSelectPopup model dispatch =
    let title = sprintf "Add Bus Selection node" 
    let width =
        slotParam (BusSelection (1, 0)) Buswidth
            ("How many bits width is the output bus?")
            1
    // A bus selection's least significant bit shares the IO slot: see ComponentSlots, where the
    // want of anywhere else to put it is explained. Zero is a legal value, unlike a width.
    let lsb =
        slotParam (BusSelection (1, 0)) (IO "LSB")
            "Which input bit is the least significant output bit?" 0
    let boxes = [width; lsb]
    let body = fun (model': Model) -> div [] (boxes |> List.map (fun box -> paramBox dispatch box model'))
    let buttonText = "Add"
    let buttonAction =
        fun (model': Model) ->
            match paramBoxValues model'.PopupDialogData boxes with
            | Error _ -> ()             // the button is disabled in this case
            | Ok specs ->
                match paramBoxInts specs with
                | [widthInt; lsbInt] ->
                    createCompStdLabel
                        (BusSelection(widthInt, lsbInt))
                        (paramSlotsOf dispatch specs)
                        model
                        dispatch
                    dispatch ClosePopup
                | _ -> failwithf "Bus selection has exactly two boxes"
    let isDisabled =
        fun (model': Model) -> paramBoxValues model'.PopupDialogData boxes |> Result.isError
    dialogPopup title body buttonText buttonAction isDisabled [] dispatch

let private createBusComparePopup (model:Model) dispatch =
    let title = sprintf "Add Bus Compare node" 
    let intDefault = 1
    let width =
        slotParam (BusCompare1 (1, 0I, "")) Buswidth
            ("How many bits width is the input bus?")
            intDefault
    /// Unbounded by the width, for the reason createConstantPopup's value is: the two are judged
    /// together, afresh on every draw, rather than the value against a width that has since changed.
    let value =
        { slotParam (BusCompare1 (1, 0I, "")) (IO "value")
              "Compare with (decimal, 0x hex, 0b binary, or a property expression)" 0 with
            Constraints = [] }
    let boxesOf (_: PopupDialogData) = [width; value]
    /// The two boxes checked TOGETHER, as the component they make - value first, so that a clash is
    /// reported as the value not fitting the width. See componentBoxValues.
    let checkedOf (dialog: PopupDialogData) =
        componentBoxValues model (BusCompare1 (1, 0I, "")) dialog [value; width] |> Result.map List.rev
    let body =
        fun (model': Model) ->
            let dialog = model'.PopupDialogData
            div [] [
                paramBox dispatch width model'
                paramBox dispatch value model'
                // what the value comes to only when it fits: a value too wide for the width would
                // be shown cut down to it, contradicting the complaint below
                match paramBoxValues dialog (boxesOf dialog), checkedOf dialog with
                | _, Ok [w; v] -> busCompareValueMessage (intOfParamInt intDefault w.Value) v.Value
                // the boxes are each fine, but not together
                | Ok _, Error message -> span [Style [Color Red]] [str message]
                | _ -> null
            ]
    let buttonText = "Add"
    let buttonAction =
        fun (model': Model) ->
            let dialog = model'.PopupDialogData
            match checkedOf dialog with
            | Ok [w; v] ->
                let widthInt = intOfParamInt intDefault w.Value
                createCompStdLabel
                    (BusCompare1 (widthInt, v.Value, ComponentSlots.valueText [typedText dialog value] v.Value))
                    (paramSlotsOf dispatch [w; v])
                    model
                    dispatch
                dispatch ClosePopup
            | _ -> ()                   // the button is disabled in this case
    let isDisabled =
        fun (model': Model) ->
            checkedOf model'.PopupDialogData |> Result.isError
    dialogPopup title body buttonText buttonAction isDisabled [] dispatch

let private createRegisterPopup regType (model:Model) dispatch =
    let title = match regType with
                    | Register _ -> sprintf "Add Register" 
                    | RegisterE _ -> sprintf "Add Register with Enable"
                    | Counter _-> sprintf "Add Counter"
                    | _ -> failwithf "Invalid register type"

    let prompt = match regType with
                    | Register _ -> "How wide should the register be (in bits)?"
                    | RegisterE _ -> "How wide should the register be (in bits)?"
                    | Counter _ -> "How wide should the counter be (in bits)?"
                    | _ -> failwithf "Invalid register type"
    let intDefault = model.LastUsedDialogWidth
    let slot = Buswidth

    let widthDefault = bigint intDefault
    let constraints = [
        MinVal (PInt 1I, "Register width must be positive")
        MaxVal (PInt (bigint NumberHelpers.Constants.maxIssieBusWidth),
                $"Register width cannot exceed {NumberHelpers.Constants.maxIssieBusWidth}")
    ]

    let defaultParamSpec = {
        CompSlot = slot
        Expression = PInt widthDefault
        Constraints = constraints
        Value = widthDefault
    }

    let inputField model' =
        ParameterView.paramInputField model' prompt widthDefault None None constraints None None slot dispatch

    let buttonText = "Add"
    let buttonAction =
        fun model' ->
            let inputFieldDialog = 
                match model'.PopupDialogData.DialogState with
                | Some inputSpec -> (Map.find (ParameterTypes.paramBoxKey None slot) inputSpec).Spec
                | None -> failwithf "Param input field must set new param info"
            let compParamSpec =
                match inputFieldDialog with
                | Ok paramSpec -> paramSpec
                | Error err -> failwithf $"Received error message {err} when creating N-bits XOR"
            let addParamCompFunction = 
                Some <| ParameterView.addParamComponent compParamSpec dispatch

            let regWidth = intOfParamInt 1 compParamSpec.Value

            match regType with
            | Register _ -> createCompStdLabel (Register regWidth) addParamCompFunction model dispatch
            | RegisterE _ -> createCompStdLabel (RegisterE regWidth) addParamCompFunction model dispatch
            | Counter _ -> createCompStdLabel (Counter regWidth) addParamCompFunction model dispatch
            | _ -> failwithf "Invalid register type"
            dispatch ClosePopup

    let isDisabled =
        fun model' ->
            model'.PopupDialogData.DialogState
            |> function
               | Some specs -> (Map.find (ParameterTypes.paramBoxKey None slot) specs).Spec |> Result.isError
               | None -> failwithf "Dialog state must exist for input box"

    dispatch <| AddPopupDialogParamSpec (
        ParameterTypes.paramBoxKey None slot,
        {Text = ParameterTypes.renderParamExpression defaultParamSpec.Expression 0
         Spec = Ok defaultParamSpec})
    dialogPopup title inputField buttonText buttonAction isDisabled [] dispatch

let private createMemoryPopup memType model (dispatch: Msg -> Unit) =
    let title = "Create memory"
    let intDefault = model.LastUsedDialogWidth
    let addError errorOpt (memSetup:(int*int*InitMemData*string option) option) : (int*int*InitMemData*string option) option =
        match memSetup with
        | Some (n1,n2,mem, _) ->
            Some (n1,n2,mem,errorOpt)
        | _ -> None
    // Both of a memory's widths are ordinary bus widths and have slots of their own, so both take
    // an expression here exactly as they do in Properties. The prototype only has to BE a memory:
    // what bounds a width does not depend on the width it is bounding.
    let protoMemory =
        memType {Init = FromData; AddressWidth = 1; WordWidth = 1; Data = Map.empty; Comments = None}
    // 4, as getMemorySetup has always defaulted it - a memory of 16 locations. Only the WORD width
    // follows the last width the user typed, which is what intDefault is.
    let addressWidth =
        slotParam protoMemory MemoryAddressWidth
            "How many bits should be used to address the data in memory?" 4
    let wordWidth =
        slotParam protoMemory MemoryWordWidth
            "How many bits should each memory word contain?" intDefault
    let boxes = [addressWidth; wordWidth]
    let widthsOf (dialog: PopupDialogData) =
        match paramBoxValues dialog boxes with
        | Ok specs ->
            match paramBoxInts specs with
            | [addr; word] -> Some (addr, word)
            | _ -> None
        | Error _ -> None
    let body =
        dialogPopupBodyMemorySetup
            intDefault
            (paramBox dispatch addressWidth)
            (paramBox dispatch wordWidth)
            widthsOf
            dispatch
    let buttonText = "Add"
    let buttonAction =
        fun (model': Model) ->
            let dialogData = model'.PopupDialogData
            let addressWidth, wordWidth, source, msgOpt = getMemorySetup dialogData intDefault
            let initMem = {
                AddressWidth = addressWidth
                WordWidth = wordWidth
                Init = source
                Data = Map.empty
                // initialiseMem fills these in from the .ram file when there is one
                Comments = None
                }

            let memory = FilesIO.initialiseMem  initMem dialogData.ProjectPath
            match memory, paramBoxValues dialogData boxes with
            | Ok mem, Ok specs ->
                createCompStdLabel (memType mem) (paramSlotsOf dispatch specs) model dispatch
                dispatch ClosePopup
            | _, Error _ -> ()          // the button is disabled in this case
            | Error mess, _ ->
                dispatch <| SetPopupDialogMemorySetup (addError (Some mess) dialogData.MemorySetup)
    let isDisabled =
        fun (model': Model) ->
            let dialogData = model'.PopupDialogData
            let addressWidth, wordWidth, source,_ = getMemorySetup dialogData 1
            let error = 
                match dialogData.MemorySetup with 
                | Some(_,_,ToFileBadName _,_) ->
                    Some "File name must be alphanumeric without prefix"
                | None -> 
                    Some ""
                | Some (_,_,SignedMultiplier,_) 
                | Some(_,_,UnsignedMultiplier,_) ->
                    if addressWidth % 2 <> 0 then
                        Some "The address width must be even for a multiplier"
                    elif addressWidth > 16 then
                        Some "The maximum multiplier size is 8X8 - 16 address bits"
                    else None
                | _ -> 
                    None
            match error with
            | Some msg when msg <> "" ->
                match dialogData.MemorySetup with
                | Some (_,_,_,e) when e = Some msg -> ()
                | _ -> dispatch <| SetPopupDialogMemorySetup (addError (Some msg) dialogData.MemorySetup)
            | _ -> ()
            // The widths are the boxes' business now - they carry their own bounds and say so in
            // their own message - so what is left here is the memory's own rules about them.
            error <> None || (paramBoxValues dialogData boxes |> Result.isError)
    dialogPopup title body buttonText buttonAction isDisabled [] dispatch



let rec createVerilogPopup model showExtraErrors correctedCode moduleName (origin:CodeEditorOpen) dispatch =
    let title = sprintf "Create Combinational or Synchronous Components using Verilog" 
    let beforeText =
        fun _ -> str <| sprintf "ISSIE Component Name"
    let noErrors = List.isEmpty model.PopupDialogData.VerilogErrors
    let errorDiv = if noErrors then null else getErrorDiv model.PopupDialogData.VerilogErrors
    let errorList = if showExtraErrors then model.PopupDialogData.VerilogErrors else [] 

    let saveButtonAction =
        fun (dialogData : PopupDialogData) ->
            match model.CurrentProj with
            | None -> failwithf "What? current project cannot be None at this point in writing Verilog Component"
            | Some project ->
                let name = (Option.get moduleName)
                let folderPath = project.ProjectPath
                let path = pathJoin [| folderPath; name + ".v" |]
                let path2 = pathJoin [| folderPath; name + ".dgm" |]
                let code = getCode dialogData
                
                match writeFile path code with
                | Ok _ -> ()
                | Error _ -> failwithf "Writing verilog file FAILED"

                let parsedCodeNearley = parseFromFile(code)
                let output = Json.parseAs<ParserOutput> parsedCodeNearley
                let result = Option.get output.Result
                let fixedAST = fix result
                let parsedAST = fixedAST |> Json.parseAs<VerilogInput>

                let cs = SheetCreator.createSheet parsedAST project model dispatch
                let toSaveCanvasState = Helpers.JsonHelpers.stateToJsonString (cs, None, Some {
                                Form = Some (Verilog name);
                                Description=None;
                                ParameterDefinitions = None
                                IsTopSheet = None
                                ArrayInfo = None
                                MinIssieVersion = None})

                match toSaveCanvasState |> Result.bind (writeFile path2) with
                | Ok _ -> 
                    let newComponent = 
                        match tryLoadComponentFromPath path2 with
                        |Ok comp -> comp
                        |Error _ -> failwithf "failed to load the created Verilog file"
                    let updatedProject =
                        {project with LoadedComponents = newComponent :: project.LoadedComponents}
                    openFileInProject project.OpenFileName updatedProject model dispatch
                | Error _ -> failwithf "Writing .dgm file FAILED"
            dispatch ClosePopup

    let updateButton = 
        fun (dialogData : PopupDialogData) ->
            match model.CurrentProj with
            | None -> failwithf "What? current project cannot be None at this point in writing Verilog Component"
            | Some project ->
                let name = (Option.get moduleName)
                let folderPath = project.ProjectPath
                let path = pathJoin [| folderPath; name + ".v" |]
                let code = getCode dialogData
                match writeFile path code with
                | Ok _ -> ()
                | Error _ -> failwithf "Writing verilog file FAILED"
                
                let parsedCodeNearley = parseFromFile(code)
                let output = Json.parseAs<ParserOutput> parsedCodeNearley
                let result = Option.get output.Result
                let fixedAST = fix result
                let parsedAST = fixedAST |> Json.parseAs<VerilogInput>
                let newCS = SheetCreator.createSheet parsedAST project model dispatch

                dispatch (StartUICmd SaveSheet)               
                updateVerilogFileActionWithModelUpdate newCS name model dispatch |> ignore
                dispatch <| Sheet(SheetT.DoNothing)


    let compile =
        fun (dialogData : PopupDialogData) ->
            match model.CurrentProj with
            | None -> failwithf "What? current project cannot be None at this point in compiling Verilog Component"
            | Some project ->
                let code = getCode dialogData
                let parsedCodeNearley = parseFromFile(code)
                let output = Json.parseAs<ParserOutput> parsedCodeNearley
                if isNullOrUndefined output.Error then
                    match Option.isNone output.Result with 
                    |true-> () //do nothing if parser failed for some reason
                    |false ->
                        let result = Option.get output.Result
                        let fixedAST = fix result
                        let linesIndex = Option.get output.NewLinesIndex |> Array.toList
                        let parsedAST = fixedAST |> Json.parseAs<VerilogInput>                        
                        let moduleName = parsedAST.Module.ModuleName.Name
                        let errorList = ErrorCheck.getSemanticErrors parsedAST linesIndex origin project
                        let dataUpdated = {dialogData with VerilogErrors = errorList; VerilogCode=Some code}
                        let showErrors' = 
                            match List.isEmpty errorList with
                            | true -> showExtraErrors
                            | false -> showExtraErrors 
                        createVerilogPopup {model with PopupDialogData = dataUpdated } showErrors' None (Some moduleName) origin dispatch
                else
                    let error = Option.get output.Error
                    let error'= CodeEditorHelpers.getSyntaxErrorInfo error
                    let dataUpdated = {dialogData with VerilogErrors = [error'] }
                    createVerilogPopup {model with PopupDialogData = dataUpdated } showExtraErrors None moduleName origin dispatch
 

    let addButton =
        fun (dialogData : PopupDialogData) ->
            fun (suggestion,replaceType,line, col) -> 
                
                let findLastIOAndAssignment (oldCode:string) =
                    let isSmallerThan x y = y <= x

                    let parsedCodeNearley = parseFromFile(oldCode)
                    let output = Json.parseAs<ParserOutput> parsedCodeNearley
                    let result = Option.get output.Result
                    let fixedAST = fix result
                    let linesIndex = Option.get output.NewLinesIndex |> Array.toList
                    let parsedAST = fixedAST |> Json.parseAs<VerilogInput>      
                    let ioDecls = parsedAST.Module.ModuleItems.ItemList |> Array.filter (fun item -> Option.isSome item.IODecl)
                    let lastIODecl = Array.tryLast ioDecls
                    let lastIOLocation =
                        match lastIODecl with
                        |Some d -> d.Location
                        |None -> 1
                    let prevIndexIO = List.findIndexBack (fun x -> isSmallerThan lastIOLocation x) linesIndex
                    
                    let assignments = parsedAST.Module.ModuleItems.ItemList |> Array.filter (fun item -> Option.isSome item.Statement)
                    let lastAssignment = Array.tryLast assignments
                    let lastAssignmentLocation =
                        match lastAssignment with
                        |Some d -> d.Location
                        |None -> lastIOLocation
                    let prevIndexA = List.findIndexBack (fun x -> isSmallerThan lastAssignmentLocation x) linesIndex                    
                    
                    (prevIndexIO,prevIndexA)
                let replaceSubstringAtLocation (originalString: string) (replacement: string) (startIndex: int) (length: int) =
                    let prefix = originalString.[..(startIndex-1)]
                    let suffix = originalString.[(startIndex+length)..]
                    prefix + replacement + suffix

                // need to update the variable at the specific location
                let putToCorrectPlace (oldCode:string) suggestion replaceType line =
                    let sepCode = oldCode.Split([|"\n"|],StringSplitOptions.RemoveEmptyEntries)
                    let linesList = Seq.toList sepCode
                    match replaceType with
                    |IODeclaration |Assignment ->
                        let untilError = (linesList[0],[2..line+1])||> List.fold (fun s v -> s+"\n"+linesList[v-1])
                        let fixedError = untilError+"\n  "+ suggestion
                        (fixedError,[line+1..(List.length linesList)-1])||> List.fold (fun s v -> s+"\n"+linesList[v])
                    |Variable error ->
                        let untilError = ("",[1..line-1])||> List.fold (fun s v -> 
                            match v with
                            |1 -> linesList[v-1]
                            |_ -> s+"\n"+linesList[v-1]
                        )
                        let fixedLine = replaceSubstringAtLocation linesList[line-1] suggestion (col-1) error.Length
                        let fixedError = 
                            match line with
                            |1 -> fixedLine
                            |_ -> untilError+"\n"+ fixedLine
                        (fixedError,[line..(List.length linesList)-1])||> List.fold (fun s v -> s+"\n"+linesList[v])
                    |NoReplace ->
                        oldCode

                let lineToPut =
                    match replaceType with
                    |IODeclaration -> fst <| findLastIOAndAssignment (Option.defaultValue "" dialogData.VerilogCode)
                    |Assignment -> snd <| findLastIOAndAssignment (Option.defaultValue "" dialogData.VerilogCode)
                    |_ -> line
                let replacedCode = putToCorrectPlace (Option.defaultValue "" dialogData.VerilogCode) suggestion replaceType lineToPut
                createVerilogPopup model showExtraErrors (Some replacedCode) moduleName origin dispatch
    
    let moreInfoButton = 
        fun (dialogData : PopupDialogData) ->
            match model.CurrentProj with
            | None -> failwithf "What? current project cannot be None at this point in compiling Verilog Component"
            | Some project ->
                let errors = dialogData.VerilogErrors
                createVerilogPopup model (not showExtraErrors) None moduleName origin dispatch
    
    let body= dialogVerilogCompBody beforeText moduleName errorDiv errorList showExtraErrors correctedCode compile addButton dispatch

    let isDisabled =
        fun (dialogData : PopupDialogData) ->   //OverflowX OverflowOptions.Hidden;OverflowY OverflowOptions.Hidden
            not noErrors
    
    let extra = if showExtraErrors then [Width "80%";Height "75%";OverflowX OverflowOptions.Hidden;Position PositionOptions.Fixed;] else [Width "50%";Height "75%";OverflowX OverflowOptions.Hidden;Position PositionOptions.Fixed;]
    let saveUpdateText = match origin with |NewVerilogFile -> "Save" |UpdateVerilogFile _ -> "Update"
    let saveUpdateButton = match origin with |NewVerilogFile -> saveButtonAction |UpdateVerilogFile _ -> updateButton

    /// Leaving the editor without saving throws away everything typed since it was opened, and the
    /// code exists nowhere else - so it asks first, as Issie does before anything irrecoverable.
    ///
    /// What "unchanged" means depends on where the editor was opened from: for a new component the
    /// code is untouched while it is still the starting template, and for an existing one while it
    /// still matches the .v file that component was last saved to. Both are read here, at the
    /// moment of the click, rather than carried along - createVerilogPopup re-enters itself on
    /// every compile, so anything threaded through would have to survive a path that does not
    /// know about it.
    let cancelAction =
        fun (dialogData: PopupDialogData) ->
            let code = getCode dialogData
            let savedCode =
                match origin, model.CurrentProj with
                | NewVerilogFile, _ -> Some verilogEditorTemplate
                | UpdateVerilogFile name, Some project ->
                    match tryReadFileSync (pathJoin [| project.ProjectPath; name + ".v" |]) with
                    | Ok text -> Some text
                    | Error _ -> None
                | UpdateVerilogFile _, None -> None
            // An unreadable .v file leaves savedCode as None: with nothing to compare against, ask
            // rather than assume there is nothing to lose.
            let nothingToLose = code = "" || savedCode = Some code
            let close () =
                dispatch ClosePopup
                dispatch FinishUICmd
            match nothingToLose with
            | true -> close ()
            | false ->
                // Issie shows one popup at a time, so this replaces the editor rather than sitting
                // over it - and ClosePopup, which the discard branch reaches, clears VerilogCode.
                // Hence `code`, captured above: it is what reopens the editor as it was.
                choicePopup
                    "Discard your Verilog code?"
                    (str "This component has not been saved, so your code will be lost. To keep the \
                          code, compile first.")
                    "Discard"
                    "Keep editing"
                    (fun discard _ ->
                        match discard with
                        | true -> close ()
                        | false -> createVerilogPopup model showExtraErrors (Some code) moduleName origin dispatch)
                    dispatch

    dialogVerilogPopup title body saveUpdateText noErrors showExtraErrors saveUpdateButton moreInfoButton cancelAction isDisabled extra dispatch


/// One section of the catalogue.
///
/// `isOpen` is true while a search is running, so that what matched is visible without the user
/// opening nine sections to find it. A section whose items have all been filtered out is not drawn
/// at all - a row of empty headings tells the user nothing about where their component is.
let private makeMenuGroupOpen isOpen title menuList =
    match menuList with
    | [] -> null
    | menuList ->
        details [Open isOpen] [
            summary [menuLabelStyle] [ str title ]
            Menu.list [] menuList
        ]

let private makeMenuGroup title menuList = makeMenuGroupOpen false title menuList

let private makeMenuGroupWithTipOpen isOpen styles title tip menuList =
    match menuList with
    | [] -> null
    | menuList ->
        details [
            Open isOpen;
            HTMLAttr.ClassName $"{Tooltip.ClassName} {Tooltip.IsMultiline}"
            Tooltip.dataTooltip tip
            Style styles
        ] [
            summary [menuLabelStyle] [ str title ]
            Menu.list [] menuList
        ]

let private makeMenuGroupWithTip styles title tip menuList =
    makeMenuGroupWithTipOpen false styles title tip menuList

/// The component a catalogue drag is carrying, drawn following the cursor.
///
/// This is the draw block's own drawing - createNewSymbol and drawComponent, the pair the canvas
/// itself uses - and not a picture of one, so what is being carried cannot fall out of step with
/// what will be placed: a symbol whose look depends on its ports, its size or the theme comes out
/// right here for nothing, and stays right when that drawing changes. It is scaled by the sheet's
/// zoom for the same reason.
///
/// Nothing is added to any model. The symbol is built, drawn and discarded on each mouse move,
/// which is what lets the popup still stand in front of the component being created.
///
/// Carried over a component already on the sheet it is drawn red, because there it cannot be
/// dropped - see ghostOverlaps.
let viewDragGhost (model: Model) : ReactElement =
    match model.DragPlacement with
    | None | Some (DroppedAt _) -> null
    | Some (Dragging (ghost, cursor)) ->
        let theme = model.Sheet.Wire.Symbol.Theme
        let zoom = model.Sheet.Zoom
        let overlapping = ghostOverlaps model ghost cursor
        /// Room around the symbol for what the drawing puts outside its own box - port labels
        /// above all - so that the ghost is not clipped by the svg holding it.
        let pad = 40.
        let drawing, w, h =
            match ghost with
            | GhostSymbol (compType, clocked) ->
                let placed = ghostSymbol model compType clocked {X = 0.; Y = 0.}
                let sym =
                    match overlapping with
                    | true -> placed |> Optic.set (SymbolT.appearance_ >-> SymbolT.colour_) Constants.ghostErrorColour
                    | false -> placed
                SymbolView.drawComponent sym theme None, sym.Component.W, sym.Component.H
            | GhostBox name ->
                // Only a library component whose sheet would not read gets here: everything else
                // is carried as the symbol it will become. Drawn as a named box so that the
                // gesture still works - the placement will fail in its turn, and say why.
                let w, h = Constants.ghostBoxW, Constants.ghostBoxH
                let fill = if overlapping then Constants.ghostErrorColour else "lightgray"
                [ rect [
                    SVGAttr.Width w; SVGAttr.Height h; SVGAttr.Rx 5.
                    SVGAttr.Fill fill; SVGAttr.Stroke "black"; SVGAttr.StrokeWidth 1. ] []
                  text [
                    SVGAttr.X (w / 2.); SVGAttr.Y (h / 2.)
                    SVGAttr.TextAnchor "middle"
                    SVGAttr.Custom ("dominantBaseline", "middle")
                    SVGAttr.FontSize "12px" ] [ str name ] ],
                w, h
        let svgW = (w + 2. * pad) * zoom
        let svgH = (h + 2. * pad) * zoom
        div [
            Style [
                Position PositionOptions.Fixed
                // Centred on the cursor, as the symbol will be when it is created: createNewSymbol
                // centres a component on the position it is given.
                // qualified: Left and Top are also Edge cases, from DrawModelType
                CSSProp.Left $"{cursor.X - svgW / 2.}px"
                CSSProp.Top $"{cursor.Y - svgH / 2.}px"
                Width $"{svgW}px"
                Height $"{svgH}px"
                // The ghost must never be what the pointer is over. The drop is decided by what
                // is under the cursor, and something drawn at the cursor would always be it.
                CSSProp.PointerEvents "none"
                Opacity 0.65
                // Above the right-hand pane, which is 31, and far below a popup.
                ZIndex 32
            ]
        ] [
            svg [ Style [ Width $"{svgW}px"; Height $"{svgH}px" ] ] [
                g [ Style [ Transform $"scale({zoom})" ] ] [
                    g [ Style [ Transform $"translate({pad}px, {pad}px)" ] ] drawing
                ]
            ]
        ]

let compareModelsApprox (m1:Model) (m2:Model) =

    let m1r = reduceApprox m1
    let m2r = reduceApprox m2
    let b = m1r = m2r
    b




let viewCatalogue model dispatch =

        let dispatchAsFunc (func: Model -> (Msg -> Unit) -> Unit) =
            dispatch <| ExecFuncInMessage (func, dispatch)


        let muxTipMessage (numBusses:string) = $"Selects the one of its {numBusses} input busses numbered by the value of the select input 
                                to be the output. Adjusts bus width to match"

        let deMuxTipMessage (numBits:string) = $"The output numbered by the binary value 
        of the {numBits} sel inputs is equal to Data, the others are 0"

        let viewCatOfModel = fun model ->
            let styles =
                match model.Sheet.Action with
                | SheetT.InitialisedCreateComponent _ -> [Cursor "grabbing"]
                | _ -> []

            /// Memory contents for a ghost only. A memory symbol is one fixed size whatever it
            /// holds, so these values are never seen: the real ones are asked for by the popup.
            let ghostMemory = { Init = FromData; AddressWidth = 4; WordWidth = 8; Data = Map.empty; Comments = None }

            /// What the user has typed, lower-cased once.
            let searchTerm = model.CatalogueSearch.Trim().ToLower()
            let searching = searchTerm <> ""

            /// Whether a component is shown. The tooltip is searched as well as the name, because
            /// the name is Issie's word for the thing and the tooltip is usually the user's: a
            /// search for "subtract" finds the N bits XOR, and "invert" finds Not.
            let keep (name: string) (tip: string) =
                not searching
                || name.ToLower().Contains searchTerm
                || tip.ToLower().Contains searchTerm

            /// One catalogue component. `ghost` is what the item draws while it is being carried:
            /// the component it places, at the parameters that component would have if the popup,
            /// where there is one, were simply accepted.
            ///
            /// A list rather than one element, so that a component filtered out by the search
            /// contributes nothing to its section and a section left with nothing in it can tell.
            let catTip1 name (ghost: ComponentType) func (tip:string) : ReactElement list =
                match keep name tip with
                | false -> []
                | true ->
                    let react = placementItem styles (fun () -> GhostSymbol (ghost, false)) name (fun () -> func ()) model dispatch
                    [ div [ HTMLAttr.ClassName $"{Tooltip.ClassName} {Tooltip.IsMultiline}"
                            Tooltip.dataTooltip tip
                            Style styles
                          ]
                          [ react ] ]

            /// A catalogue section. Open while a search is running, so what matched can be seen.
            let group title items = makeMenuGroupOpen searching title (List.concat items)
            let groupWithTip title tip items =
                makeMenuGroupWithTipOpen searching styles title tip items

            /// The search box. Kept outside the scrolling menu below it so that it stays put while
            /// the components scroll.
            let searchBox =
                div [Style [Padding "0 6px 6px 6px"]] [
                    Input.text [
                        Input.Placeholder "Search components"
                        Input.Value model.CatalogueSearch
                        Input.Size IsSmall
                        Input.OnChange (fun ev ->
                            let text: string = JSHelpers.getTextEventValue ev
                            dispatch <| UpdateModel (Optics.Optic.set catalogueSearch_ text))
                    ]
                ]

            /// Said instead of an empty catalogue, which otherwise looks like a fault.
            let noMatches =
                div [Style [Padding "10px"; Color "grey"]]
                    [str $"No component matches '{model.CatalogueSearch.Trim()}'."]

            /// An Input and an Output mean something else on an array component's sheet.
            let ioTip onArraySheet otherwise =
                if (openSheetArrayInfo model).IsSome then onArraySheet else otherwise

            let sections = [
                    group
                        "Input / Output"
                        [ catTip1 "Input" (Input1 (1, None))  (fun _ -> dispatchAsFunc (createInputPopup "input" Input1)) (ioTip "An input shared by every copy." "Input connection to current sheet: one or more bits")
                          catTip1 "Output" (Output 1) (fun  _ -> dispatchAsFunc (createIOPopup true "output" Output)) (ioTip "One output for each copy." "Output connection from current sheet: one or more bits")
                          catTip1 "Viewer" (Viewer 1) (fun  _ -> dispatchAsFunc (createIOPopup true "viewer" Viewer)) "Viewer to expose value in step simulation: works in subsheets. \
                                                                                                         Can also be used to terminate an unused output."
                          catTip1 "Constant" (Constant1 (1, 0I, "0")) (fun  _ -> dispatchAsFunc (createConstantPopup)) "Define a one or more bit constant value of specified width, \
                                                                                            e.g. 0 or 1, to drive an input. Values can be written \
                                                                                            in hex, decimal, or binary."
                          catTip1 "Net Label" (IOLabel) (fun  _ -> dispatchAsFunc createNetLabelPopup) "Every net label with the same name is one net, \
                                                                                                                         connected within a sheet without wires: use them for \
                                                                                                                         long connections and high fan-out. Each net must have \
                                                                                                                         exactly one driving input. A net label can also be used \
                                                                                                                         to terminate an unused output"
                          catTip1 "Not Connected" (NotConnected) (fun  _ -> dispatchAsFunc (createComponent (NotConnected) "" None)) "Not connected component to terminate unused output."]                          
                    group
                        "Buses"
                        [ 
                        catTip1 "MergeWires" (MergeWires)  (fun  _ -> dispatchAsFunc (createComponent MergeWires "" None)) "Use Mergewires when you want to \
                                                                                       join the bits of two busses to make a wider bus. \
                                                                                       Default has LS bits connected to top arm. Use Edit -> Flip Vertically \
                                                                                       after placing component to change this."
                            
                        catTip1 "MergeN" (MergeN 2)  (fun  _ -> dispatchAsFunc (createMergeNPopup))
                                $"Use MergeN when you want to join the bits of between 2 \
                                 and {Constants.maxSplitMergeBranches} busses to make a wider bus."
                        catTip1 "SplitWire" (SplitWire 1) (fun  _ -> dispatchAsFunc (createSplitWirePopup)) "Use Splitwire when you want to split the \
                                                                                             bits of a bus into two sets. \
                                                                                             Default has LS bits connected to top arm. Use Edit -> Flip Vertically \
                                                                                             after placing component to change this."
                        catTip1 "SplitN" (SplitN (2, [1; 1], [0; 1])) (fun  _ -> dispatchAsFunc (createSplitNPopup))
                            $"Use SplitN when you want to split \
                              between 2 and {Constants.maxSplitMergeBranches} separate fields from a bus."                                                                          
                        catTip1 "Bus Select" (BusSelection (1, 0)) (fun  _ -> dispatchAsFunc (createBusSelectPopup))
                            "Bus Select output connects to one or \
                             more selected bits of its input"
                        catTip1 "Bus Compare" (BusCompare1 (1, 0I, "0")) (fun  _ -> dispatchAsFunc (createBusComparePopup)) "Bus compare outputs 1 if the input bus \
                                                                                                 matches a constant value as written in decimal, hex, or binary." 
                        catTip1 "N bits spreader" (NbitSpreader 1) (fun  _ -> dispatchAsFunc (createNbitSpreaderPopup)) "Replicates a 1 bit input onto all N bits of an output bus"]
                    group
                        "Gates"
                        [ catTip1 "Not" (Not)  (fun  _ -> dispatchAsFunc (createCompStdLabel Not None) ) "Invertor: output is negation of input"
                          catTip1 "And" (GateN (And, 2))  (fun  _ -> dispatchAsFunc (createCompStdLabel (GateN (And, 2)) None))
                                                "Output is 1 if all the inputs are 1. Use Properties to add more inputs"
                          catTip1 "Or" (GateN (Or, 2))   (fun  _ -> dispatchAsFunc (createCompStdLabel (GateN (Or, 2)) None))
                                                "Output is 1 if any of the inputs are 1. Use Properties to add more inputs"
                          catTip1 "Xor" (GateN (Xor, 2))  (fun  _ -> dispatchAsFunc (createCompStdLabel (GateN (Xor, 2)) None))
                                                "Output is 1 if an odd number of inputs are 1. Use Properties to add more inputs"
                          catTip1 "Nand" (GateN (Nand, 2)) (fun  _ -> dispatchAsFunc (createCompStdLabel (GateN (Nand, 2)) None))
                                                "Output is 0 if all the inputs are 1. Use Properties to add more inputs"
                          catTip1 "Nor" (GateN (Nor, 2))  (fun  _ -> dispatchAsFunc (createCompStdLabel (GateN (Nor, 2)) None))
                                                "Output is 0 if any of the inputs are 1. Use Properties to add more inputs"
                          catTip1 "Xnor" (GateN (Xnor, 2)) (fun  _ -> dispatchAsFunc (createCompStdLabel (GateN (Xnor, 2)) None))
                                                "Output is 1 if an even number of inputs are 1. Use Properties to add more inputs"
                          // The bus-wide versions belong beside the gates they repeat, not under
                          // Arithmetic where they used to sit: a wide AND is a row of AND gates,
                          // and someone wanting one looks for it here.
                          catTip1 "N bits NOT" (NbitsNot 1) (fun  _ -> dispatchAsFunc (createArithmeticPopup <| NbitsNot 1)) "N bit NOT gates: one per bit of the input and output busses"
                          catTip1 "N bits AND" (NbitsAnd 1) (fun  _ -> dispatchAsFunc (createArithmeticPopup <| NbitsAnd 1)) "N bit AND gates: one per bit of the input and output busses"
                          catTip1 "N bits OR" (NbitsOr 1) (fun  _ -> dispatchAsFunc (createArithmeticPopup <| NbitsOr 1)) "N bit OR gates: one per bit of the input and output busses"
                          catTip1 "N bits XOR" (NbitsXor (1, None)) (fun  _ -> dispatchAsFunc (createArithmeticPopup <| NbitsXor (1, None))) "N bit XOR gates - use to make subtractor or comparator"]
                    group
                        "Mux / Demux"
                        [ catTip1 "2-Mux" (Mux2) (fun  _ -> dispatchAsFunc (createCompStdLabel Mux2 None)) <| muxTipMessage "two"
                          catTip1 "4-Mux" (Mux4) (fun  _ -> dispatchAsFunc (createCompStdLabel Mux4 None)) <| muxTipMessage "four"
                          catTip1 "8-Mux" (Mux8) (fun  _ -> dispatchAsFunc (createCompStdLabel Mux8 None)) <| muxTipMessage "eight"                                                             
                          catTip1 "2-Demux" (Demux2) (fun  _ -> dispatchAsFunc (createCompStdLabel Demux2 None))  <| deMuxTipMessage "two"  
                          catTip1 "4-Demux" (Demux4) (fun  _ -> dispatchAsFunc (createCompStdLabel Demux4 None))  <| deMuxTipMessage "four"
                          catTip1 "8-Demux" (Demux8) (fun  _ -> dispatchAsFunc (createCompStdLabel Demux8 None))  <| deMuxTipMessage "eight" ]
                    group
                        "Arithmetic"
                        // The N-bit AND, OR, NOT and XOR that used to be here are under Gates,
                        // which is where someone looking for a wide gate goes. What is left is
                        // what actually computes on the value of a bus rather than bit by bit.
                        [ catTip1 "N bits adder" (NbitsAdder 1) (fun  _ -> dispatchAsFunc (createArithmeticPopup <| NbitsAdder 1)) "N bit Binary adder with carry in to bit 0 and carry out from bit N-1"
                          catTip1 "N bits shift" (Shift (1, 1, LSL)) (fun  _ -> dispatchAsFunc (createShiftPopup)) "N bit shifter: shifts the input by the number of positions on the SHIFT input. \
                                                    The kind of shift - logical left (LSL), logical right (LSR) or arithmetic right (ASR) - is chosen when the component is created"]

                    group
                        "Flip Flops and Registers"
                        [ catTip1 "D-flip-flop" (DFF) (fun  _ -> dispatchAsFunc (createCompStdLabel DFF None)) "D flip-flop - note that clock is assumed always connected to a global clock, \
                                                                                                   so ripple counters cannot be implemented in Issie"
                          catTip1 "D-flip-flop with enable" (DFFE) (fun  _ -> dispatchAsFunc (createCompStdLabel DFFE None)) "D flip-flop: output will remain unchanged when En is 0"
                          catTip1 "Register" (Register 1) (fun  _ -> dispatchAsFunc (createRegisterPopup (Register 0))) "N D flip-flops with inputs and outputs combined into single N bit busses"
                          catTip1 "Register with enable" (RegisterE 1) (fun  _ -> dispatchAsFunc (createRegisterPopup (RegisterE 0))) "As register but outputs stay the same if En is 0"
                          catTip1 "Counter" (Counter 1) (fun  _ -> dispatchAsFunc (createRegisterPopup (Counter 0))) "N-bits counter with customisable enable and load inputs"]
                    group
                        "Memories"
                        [ catTip1 "ROM (asynchronous)" (AsyncROM1 ghostMemory) (fun  _ -> dispatchAsFunc (createMemoryPopup AsyncROM1)) "This is combinational: \
                                                    the output is available in the same clock cycle that the address is presented"
                          catTip1 "ROM (synchronous)" (ROM1 ghostMemory) (fun  _ -> dispatchAsFunc (createMemoryPopup ROM1)) "A ROM whose output contains \
                                                    the addressed data in the clock cycle after the address is presented"
                          catTip1 "RAM (synchronous)" (RAM1 ghostMemory) (fun  _ -> dispatchAsFunc (createMemoryPopup RAM1))  "A RAM whose output contains the addressed \
                                                   data in the clock cycle after the address is presented" 
                          catTip1 "RAM (async read)" (AsyncRAM1 ghostMemory) (fun  _ -> dispatchAsFunc (createMemoryPopup AsyncRAM1))  "A RAM whose output contains the addressed \
                                                   data in the same clock cycle as address is presented" ]

                    groupWithTip
                        "This project"
                        "Every design sheet can be used in other sheets as a custom component, any \
                        number of times. Each instance replicates the sheet logic"
                        (makeCustomList keep styles model dispatch)

                    // One section, not two. An array component is MADE here and, on such a sheet,
                    // the components that say how its copies join up are here too - which is where
                    // somebody looks for them, having just made the thing they belong to. It is
                    // PLACED from This project, because it is a sheet like any other sheet: it was
                    // listed here as well, which said it was two different things.
                    groupWithTip
                        "Array components"
                        (match openSheetArrayInfo model with
                         | None ->
                            "Make sheets whose hardware is an array of copies of what is drawn."
                         | Some _ ->
                            "This sheet defines an array component: multiple copies of what is drawn, \
                             one per value of the loop variable. \
                             Components here define how the copies join to each other and to the outside. \
                             An ordinary Input goes to every copy, and an ordinary Output gives one \
                             port per copy.")
                        (List.concat [
                            // "New array component sheet" makes one rather than placing one, so it is not
                            // something a search for a component should turn up.
                            (if searching then [] else
                                [dialogItem styles "New array component sheet" (
                                    fun _ -> dispatchAsFunc (fun model _ -> ArraySheetView.newArrayComponentPopup model dispatch)) ])
                            // Only on an array component: these four are legal nowhere else, and
                            // every other sheet would otherwise carry components its user can make
                            // no use of. startPlacement refuses the gesture too, since a component
                            // can also be dragged, and analyseState refuses one that arrived by
                            // paste or by hand.
                            (match openSheetArrayInfo model with
                             | None -> []
                             | Some _ ->
                                List.concat [
                                    catTip1 "BusOut" (BusOut 1) (fun _ -> dispatchAsFunc (createIOPopup true "BusOut" BusOut))
                                        "Joins one value from each copy into a single output bus."
                                    catTip1 "MuxOut" (MuxOut 1) (fun _ -> dispatchAsFunc (createIOPopup true "MuxOut" MuxOut))
                                        "Outputs the value from one copy, chosen by a select input."
                                    catTip1 "Join out" (JoinOut (1, 0)) (fun _ -> dispatchAsFunc (createJoinPopup "join out" JoinOut))
                                        "Sends a value to another copy's Join in. If unmatched, it is an output."
                                    catTip1 "Join in" (JoinIn (1, 0)) (fun _ -> dispatchAsFunc (createJoinPopup "join in" JoinIn))
                                        "Receives a value from another copy's Join out. If unmatched, it is an input." ]) ])

                    groupWithTip
                        "Verilog"
                        "Write combinational or synchronous logic in Verilog and use it as a Custom Component.
                         To edit/delete a verilog component add it in a sheet and click on 'properties'"
                        (List.append
                            // "New Verilog Component" makes a component rather than placing one, so
                            // it is not something a search for a component should turn up.
                            (if searching then [] else
                                [dialogItem styles "New Verilog Component" (
                                    fun _ -> dispatchAsFunc(fun model _ -> createVerilogPopup model true None None NewVerilogFile dispatch)) ])
                            (makeVerilogList keep styles model dispatch))

                    // A library's components are not read until it is opened, so there are no
                    // component names here to search: the libraries themselves are matched instead.
                    groupWithTip
                        "Library"
                        "Ready-made parameterised components. Choosing a component adds a sheet to this \
                         project and asks for parameter values."
                        (model.ComponentLibraries
                         |> List.filter (fun lib -> keep lib.Name "")
                         |> List.map (fun lib ->
                            // the components are read HERE, when the library is opened. This
                            // is an event handler, not the render function, so it may read the
                            // disk; startup knows only that the library exists.
                            menuItemWithId (libraryRowId lib.Name) styles lib.Name (fun _ ->
                                let opened = ComponentLibraries.openLibrary lib
                                dispatch <| UpdateModel (Optics.Optic.set openLibrary_ (Some opened)))))
                    ]

            div [Style styles] [
                searchBox
                Menu.menu [Props [Class "py-1"; Style ([Height "calc(100vh - 240px)"; OverflowY OverflowOptions.Auto] @ styles)]]
                    (match sections |> List.filter (fun s -> not (isNull (box s))) with
                     | [] -> [noMatches]
                     | drawn -> drawn)
            ]

        /// The catalogue body replaced by one opened library's components, grouped into sections
        /// as the catalogue itself is. Back returns to the catalogue.
        let viewLibrary (library: ComponentLibraries.OpenedLibrary) = fun (model: Model) ->
            let styles =
                match model.Sheet.Action with
                | SheetT.InitialisedCreateComponent _ -> [Cursor "grabbing"]
                | _ -> []
            let componentItem (listing: ComponentLibraries.LibraryListing) =
                div [ HTMLAttr.ClassName $"{Tooltip.ClassName} {Tooltip.IsMultiline}"
                      Tooltip.dataTooltip listing.Header.Description
                      Style styles ]
                    [ placementItem styles (fun () -> libraryGhost library listing model) listing.Header.Name
                        (fun () -> dispatchAsFunc (startPlacingLibraryComponent library listing))
                        model dispatch ]
            Menu.menu [Props [Class "py-1"; Style ([Height "calc(100vh - 200px)"; OverflowY OverflowOptions.Auto] @ styles)]] [
                div [Style [Display DisplayOptions.Flex; AlignItems AlignItemsOptions.Center; JustifyContent "space-between"; MarginBottom "6px"]] [
                    b [] [str $"{library.Name} library"]
                    div [] [
                        // Editing the library opens it as a project, which closes this one - so it
                        // goes through the same save-first dialog every other way of leaving a
                        // project does. Only shown where the library could be saved again
                        // afterwards: see ComponentLibraries.libraryIsEditable.
                        if ComponentLibraries.libraryIsEditable {Name = library.Name; Path = library.Path} then
                            Button.button [
                                Button.Size IsSmall
                                Button.Props [
                                    HTMLAttr.Title "Open this library as a project to edit the \
                                                    components. Each component is a sheet; saving a \
                                                    sheet updates the library." ]
                                Button.OnClick (fun _ ->
                                    dispatch <| UpdateModel (Optics.Optic.set openLibrary_ None)
                                    dispatch <| FileCommand (FileOpenLibrary {Name = library.Name; Path = library.Path}, dispatch))
                            ] [str "Edit"]
                        Button.button [
                            Button.Size IsSmall
                            Button.Props [Style [MarginLeft "4px"]]
                            Button.OnClick (fun _ -> dispatch <| UpdateModel (Optics.Optic.set openLibrary_ None))
                        ] [str "Back"]
                    ]
                ]
                // a component that will not read costs that component, not the library: the rest
                // are still offered, and the trouble is said out loud rather than swallowed
                match library.Problems with
                | [] -> null
                | problems ->
                    div [Style [Color "red"; FontSize "11px"; MarginBottom "6px"]]
                        (problems |> List.map (fun problem -> div [] [str problem]))
                yield!
                    library.Components
                    |> List.groupBy (fun listing -> listing.Header.Section)
                    |> List.sortBy fst
                    |> List.map (fun (section, comps) ->
                        makeMenuGroup section (comps |> List.map componentItem))
            ]

        match model.OpenLibrary with
        | Some library -> viewLibrary library model
        | None -> viewCatOfModel model
