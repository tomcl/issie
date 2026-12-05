module WaveSimSelectHelpers

//---------------------------------------------------------------------------------------//
//-------------Waveform Selection Popup and RAM Selection Helpers------------------------//
//---------------------------------------------------------------------------------------//

// Functions to make modal popups that allows waveforms and RAMs
// to be selected or deselected for display in the waveform simulator.
open EEExtensions
open Fable.React
open Fable.React.Props
open Fulma
open Fulma.Extensions.Wikiki
open JSHelpers
open NumberHelpers
open ModelType
open CommonTypes
open MemoryEditorView
open PopupHelpers
open UIPopups
open Notifications
open Sheet.SheetInterface
open DrawModelType
open FilesIO
open CatalogueView
open TopMenuView
open MenuHelpers
open MiscMenuView
open Constants
open Browser.Types
open WaveSimStyle
open WaveSimHelpers
open SimGraphTypes
open SimTypes
open DiagramStyle
open Optics

// -----------------------------------------
// Helper Functions & Filtering Logic
// -----------------------------------------

module Constants =
    let numPortColumns = 4
    let maxWarningViewerWaves = 25
    let maxRecommendedViewerWaves = 50
    /// Above this many selected waveforms Done refuses rather than warns: the modal stays open and
    /// the user has to deselect. Twice the recommended number - far enough above the warning that
    /// reaching it takes deliberate work, and low enough that the viewer that opens still scrolls.
    let maxAllowedViewerWaves = 100
    /// Below this many waves on offer the selector opens every row, on the grounds that a list this
    /// short is quicker to read than to click through.
    let maxAutoExpandWaves = 50
    /// The two scrolling panes of the wave selector, named so that the hint line above them can ask
    /// the browser whether either is having to scroll.
    let hierarchyPaneId = "WaveSelectHierarchyPane"
    let wavesPaneId = "WaveSelectWavesPane"

/// What leaving the wave selection dialog with a given number of waveforms selected does.
type SelectionVerdict =
    /// the dialog closes and the viewer shows them
    | SelectionOk
    /// the user is warned, and may go on
    | SelectionWarn
    /// the dialog stays open until some are deselected
    | SelectionRefuse

let selectionVerdict (numWaves: int) =
    if numWaves > Constants.maxAllowedViewerWaves then SelectionRefuse
    elif numWaves > Constants.maxRecommendedViewerWaves then SelectionWarn
    else SelectionOk

type TableRow = TableRow of ReactElement

let waveRowIProps props rowItems : TableRow =
    tr props (rowItems |> List.map (fun cell -> td [Style [BorderStyle "none"]] [ cell ]))
    |> TableRow

let waveRow props rowItems = waveRowIProps [Style props] rowItems
    

let wavePropsTable (rows: TableRow list) =
    table [ Style [ Background "#f0f0f0"] ] [
        tbody
            [Style []]
            (rows |> List.map (function | TableRow row -> row))
        ]

    

/// The waves offered inside ONE instance.
///
/// Worked out from the DESIGN: the sheet that instance is a copy of names its own components, and
/// each is looked up in the simulation to get its ports and their step arrays. So this costs the
/// size of one sheet, however many times that sheet is instantiated.
///
/// It replaces an index of every wave in the simulation grouped by instance, which cost the whole
/// expansion to build - 208,896 entries on largeTest - to answer a question only ever asked about
/// the handful of instances on screen. The rule deciding which ports carry a wave is
/// FastCreate.portCarriesWave, the same one the wave index itself is built from, so the two
/// cannot disagree.
/// The waves of one instance, each paired with something read off the DESIGN component it belongs
/// to - its label, its type, whatever the caller needs to rank or filter on.
///
/// The ports come from `PortView.ofInstance`, which is the narrow question a remote simulator can
/// answer; the components they belong to come from the design. Both are the size of one sheet,
/// however many times that sheet is instantiated.
let waveIndicesOfInstanceBy
    (pick: Component -> 'a option)
    (fs: FastSimulation)
    (instance: InstancePath)
    : ('a * WaveIndexT) list =
    let comps =
        Map.tryFind (fs.Design.SheetOfInstance instance) fs.Design.DesignComponentsById
        |> Option.defaultValue Map.empty

    (PortView.ofInstanceCached fs instance).ViewPorts
    |> List.choose (fun port ->
        Map.tryFind port.PortComp comps
        |> Option.bind pick
        |> Option.map (fun picked -> picked, PortView.waveIndexOf instance port))

let waveIndicesOfInstance (fs: FastSimulation) (instance: InstancePath) : WaveIndexT list =
    (PortView.ofInstanceCached fs instance).ViewPorts |> List.map (PortView.waveIndexOf instance)

/// The selected waves the simulation still has, which is what Show Only Selected shows and what the
/// ticks in the dialog are drawn from.
///
/// A selection outliving what it names is the ordinary consequence of the simulation being rebuilt,
/// and refreshWaveSim re-resolves it - but the dialog is drawn from whatever the model holds at that
/// moment, so it has to be able to read a selection that has not been re-resolved yet. Says so when
/// it happens, since a selection quietly shrinking is worth knowing about.
///
/// It used to check the CANDIDATES against the simulation as well. They are read out of WaveIndex or
/// out of WaveDetails, both of which the simulation is what defines, so there was nothing there to
/// find.
let consistentSelectedWaves (ws: WaveSimModel) =
    let okSelectedWaves =
        ws.SelectedWaves |> List.filter (fun selW -> Map.containsKey selW ws.WaveDetails)
    if okSelectedWaves.Length <> ws.SelectedWaves.Length then
        Log.dbg Log.Wave $"wave consistency: {okSelectedWaves.Length} valid selected waves of {ws.SelectedWaves.Length}"
    okSelectedWaves

/// Whether a sheet instance is one of `sheets`, or lies inside one.
///
/// An instance is the path of custom components between it and the root, innermost first, so an
/// enclosing instance is a SUFFIX of it - the same path with the inner steps taken off - and
/// containment is answered without consulting the simulation at all. This used to walk a stored
/// instance-to-parent map one level at a time, and needed a note about instances the simulation no
/// longer holds; a suffix test has nothing to look up and so nothing to miss.
let isSubSheetOf (InstancePath sub) (sheets: Set<InstancePath>) =
    let isAncestor (InstancePath outer) =
        outer.Length <= sub.Length && List.skip (sub.Length - outer.Length) sub = outer

    sheets |> Set.exists isAncestor

let updateSheetString (newSheetName: string) (ws: WaveSimModel) =
    let s = ws.SheetSearchString.Trim().ToUpperInvariant()
    if s.EndsWith "*" then
        newSheetName + "*"
    else
        newSheetName

/// Filtering function that applies an AND operation across four search criteria.
/// OfSheet is used to return the waves that match the sheet box
/// All returns all filtered waves without any sheet filtering.
///
/// `shown` is the sheet instances the two panes are going to draw - the handful the collapsed
/// hierarchy resolved to, one per node. A wave of any other instance cannot appear in either pane,
/// so it is dropped before anything else looks at it. That is the difference between work
/// proportional to the design somebody wrote and work proportional to what it expands to: main6 of
/// largeTest is seven sheets and tens of thousands of instances, carrying 208,896 waves between
/// them, and the dialog draws seven rows.
///
/// None means Show Only Selected, which is not restricted to the instances the hierarchy resolved
/// to: a wave already chosen inside an instance no combo box is currently showing must stay
/// reachable, or it could never be deselected. It is restricted to the waves that were CHOSEN,
/// which is a shorter list than any of them.
///
/// Every membership test here is against a Set. They were lists as long as the expansion, tested
/// once per wave, which is a product of two numbers that both grow with the design - the reason
/// opening this dialog on a large design took minutes. The worst case was the DEFAULT one: an empty
/// sheet box matches every instance, since every string contains the empty string.
let filterWaves (shown: Set<InstancePath>) (wsModel: WaveSimModel) =
    let fs = Simulator.getFastSim()
    // Only the instances on show are enumerated. This is the step that makes the cost the design's
    // rather than its expansion's: everything below works on what it returns, and working out what
    // one instance offers costs one sheet.
    //
    // Described as they are drawn, rather than looked up in a map of every wave the simulation
    // offers. A library component is opaque in the hierarchy, so no instance inside one is ever on
    // show and none of their waves can reach this.
    let onShow =
        shown
        |> Set.toList
        |> List.collect (waveIndicesOfInstance fs)
        |> List.map (makeWave wsModel fs)

    // ...and every wave already selected in an instance that no combo box is currently showing.
    //
    // A selection is not confined to the slice: it is saved and reloaded as label paths naming any
    // instance of the design, and moving one combo box moves the slice out from under waves chosen
    // through another. Listing only the slice would draw the viewer full of waveforms whose ticks
    // are nowhere in the dialog - deselectable at the label, but with the selector disagreeing
    // about what is selected, which is the surprise this avoids. Bounded by the selection, so it
    // costs the design nothing: there are at most maxAllowedViewerWaves of them, and a wave with no
    // record yet is not one of them, exactly as for a wave that cannot be drawn.
    let elsewhere =
        wsModel.SelectedWaves
        |> List.filter (fun wi -> not (Set.contains (InstancePath(snd wi.Id)) shown))
        |> List.choose (fun wi -> Map.tryFind wi wsModel.WaveDetails)

    let candidates = onShow @ elsewhere
    let selectedIds = Set.ofList (consistentSelectedWaves wsModel)
    let matchWithBox (searchString: string) (matcher:string) =
        let s = searchString.Trim().ToUpperInvariant()
        s = "" || s = "*" || matcher.ToUpperInvariant().Contains s

    let searchFilteredWaves =
        candidates
        |> List.filter (fun wave ->
            matchWithBox wsModel.ComponentSearchString wave.CompLabel
            && matchWithBox wsModel.PortSearchString wave.PortLabel
            && (not wsModel.ShowOnlySelected || Set.contains wave.WaveId selectedIds)
        )
    let sheetBox = wsModel.SheetSearchString.Trim().ToUpperInvariant()
    let sheet = sheetBox.TrimEnd '*'
    let allSubSheets = sheetBox.EndsWith "*"
    // The sheet box is matched against the instances on show, for the same reason: what it decides
    // is which pills are highlighted and which rows are drawn, and both are drawn from those.
    //
    // The instances a wave was selected in are matched too, since they are drawn too -
    // makeInstanceRows groups by exactly this. Not every instance the design has: that used to be
    // every key of the instance-to-parent map, one per sheet INSTANCE and so tens of thousands on a
    // design that expands, each then tested against a list of the same length below, making a
    // single click on the checkbox quadratic in the expansion. largeTest is seven sheets and 49,152
    // instances of the innermost one.
    let allSheets =
        Set.toList shown @ (elsewhere |> List.map (fun wave -> wave.SheetId) |> List.distinct)
        |> List.distinct

    // Matched against the SHEET's name, not the instance's identity. The identity is the path of
    // labels down to the instance, which is what makes it unique and what makes it unreadable: the
    // box shows what it is filtering by, so filtering by an identity put main6.main5.main4 in front
    // of the user. The panel already says which instance, by the row's place in it and by the combo
    // box beside it, so there is nothing here for the path to add.
    let nameOfSheet (instance: InstancePath) = (fs.getSheetNameOfInstance instance).ToUpperInvariant()

    let filteredSheets =
        (match allSheets |> List.filter (fun instance -> nameOfSheet instance = sheet) with
         | [] -> allSheets |> List.filter (fun instance -> (nameOfSheet instance).Contains sheet)
         | exact -> exact)
        |> Set.ofList

    // The instance, not the search string: naming the lambda's argument `sheet` shadowed the box's
    // contents, which is what the two tests inside it look as though they are about.
    let searchSheets =
        allSheets
        |> List.filter (fun instance -> Set.contains instance filteredSheets ||
                                        (allSubSheets && isSubSheetOf instance filteredSheets))
        |> Set.ofList

    let sheetFilteredWaves =
        searchFilteredWaves
        |> List.filter (fun wave -> Set.contains wave.SheetId searchSheets)

    {| All = searchFilteredWaves; Sheets = searchSheets; OfSheet = sheetFilteredWaves|}



// -----------------------------------------
// Search Box UI Components
// -----------------------------------------

/// A style to add some margin between search boxes.
let searchBoxContainerStyle = Style [ MarginRight "10px" ]

/// Search box for sheet names.
let sheetSearchBox (wsModel: WaveSimModel) (dispatch: Msg -> unit) : ReactElement =
    div [ searchBoxContainerStyle ] [
        Input.text [
            Input.Option.Value wsModel.SheetSearchString  // Bind current value
            Input.Option.Props [ Style [ MarginBottom "1rem"; Width "100%" ] ]
            Input.Option.Placeholder "Filter sheet names..."
            Input.Option.OnChange (fun value ->
                dispatch (UpdateWSModel (fun wsm -> 
                    { wsm with SheetSearchString = value.Value.ToUpper() }
                ))
            )
        ]
    ]

/// A checkbox over one piece of the wave sim model, shown ticked or not by `isChecked` and toggled
/// by `toggle`.
///
/// `toggle` is given the state as it is when the update runs, not as it was when the box was drawn.
/// A box is drawn once and clicked later, and the model may have moved in between - the same reason
/// every handler here dispatches UpdateWSModel rather than replacing the model wholesale.
let waveCheckBox
        (state_: Lens<WaveSimModel,'STATE>)
        (isChecked: 'STATE -> bool)
        (toggle: 'STATE -> 'STATE)
        (name: string)
        (ws:WaveSimModel)
        dispatch =
    div [ Style [ MarginLeft "15px"; Display DisplayOptions.Flex; AlignItems AlignItemsOptions.Center; MarginBottom "20px" ] ] [
        Checkbox.checkbox [] [
            Checkbox.input [
                Props [
                    Checked (isChecked (Optic.get state_ ws))
                    OnChange (fun _ -> dispatch (UpdateWSModel <| Optic.map state_ toggle))
                ]
            ]
            str name
        ]
    ]

/// A sheet filter ending in '*' means that sheet and everything inside it.
let selectAllSubsheetsBox (ws:WaveSimModel) dispatch =
    waveCheckBox
        sheetSearchString_
        (fun (s:string) -> s.EndsWith "*")
        (fun (s:string) -> if s.EndsWith "*" then s.TrimEnd('*') else s + "*")
        "All Subsheets"
        ws
        dispatch

let showOnlySelectedBox (ws:WaveSimModel) dispatch =
    waveCheckBox
        showOnlySelected_
        id
        not
        "Show Only Selected"
        ws
        dispatch

/// Search box for component names.
let componentSearchBox (wsModel: WaveSimModel) (dispatch: Msg -> unit) : ReactElement =
    div [ searchBoxContainerStyle ] [
        Input.text [
            Input.Option.Value wsModel.ComponentSearchString
            Input.Option.Props [ Style [ MarginBottom "1rem"; Width "100%" ] ]
            Input.Option.Placeholder "Filter component labels..."
            Input.Option.OnChange (fun value ->
                dispatch (UpdateWSModel (fun wsm -> { wsm with ComponentSearchString = value.Value.ToUpper() }))
            )
        ]
    ]

/// Search box for port names.
let portSearchBox (wsModel: WaveSimModel) (dispatch: Msg -> unit) : ReactElement =
    div [ searchBoxContainerStyle ] [
        Input.text [
            Input.Option.Value wsModel.PortSearchString
            Input.Option.Props [ Style [ MarginBottom "1rem"; Width "100%" ] ]
            Input.Option.Placeholder "Filter port names..."
            Input.Option.OnChange (fun value ->
                dispatch (UpdateWSModel (fun wsm -> { wsm with PortSearchString = value.Value.ToUpper() }))
            )
        ]
    ]



// -----------------------------------------
// Breadcrumb Display
// -----------------------------------------

/// Displays a breadcrumb of sheets based on the current search and wave matches.
///
/// One pill per NODE of the collapsed hierarchy, not per instance: a sheet instantiated four times
/// inside one parent is one pill, and which of the four it stands for is the combo box in the
/// other pane. Both panes are drawn from the same hierarchy, so they cannot disagree about it.
let waveSelectBreadcrumbs
        (wsModel: WaveSimModel)
        (hierarchy: WaveSimHierarchy.SelectorHierarchy)
        (filteredWaves: {| All: Wave list; Sheets: Set<InstancePath>; OfSheet: Wave list|})
        (dispatch: Msg -> unit)
        (model: Model) : ReactElement =
    match model.CurrentProj with
    | None -> div [] [ str "No project open" ]
    | Some _ ->
        let fs = Simulator.getFastSim()
        // Extract sheet names from wave names.
        let sheetCounts =
            filteredWaves.All |> List.countBy (fun wave -> wave.SheetId)
        /// The instance a pill stands for. None where the simulation has nothing there - an empty
        /// sheet, or a simulation of an earlier version of the design - and such a pill is inert.
        let instanceOf (sheet: SheetTree) =
            WaveSimHierarchy.nodeOf hierarchy sheet |> Option.bind (fun node -> node.NodeInstance)
        let sheetColor (sheet: SheetTree) =
            match instanceOf sheet with
            | Some instance when Set.contains instance filteredWaves.Sheets -> IColor.IsCustomColor "pink"
            | _ -> IColor.IsCustomColor "darkslategrey"
        let sheetMatches (sheet: SheetTree) =
            match instanceOf sheet with
            | None -> 0
            | Some instance ->
                match List.tryFind (fun (name, _) -> name = instance) sheetCounts with
                | Some (_, count) -> count
                | None -> 0
        /// Clicking a pill filters the signals by that sheet, and opens the node so that what it
        /// filtered to is on screen rather than behind a closed row.
        let updateSearchStringHelper (sheet: SheetTree) : (Msg -> unit) -> unit =
            fun dispatch ->
                match instanceOf sheet with
                | None -> ()
                | Some _ ->
                    // By the sheet's name, which is what the box then shows. Filtering by the
                    // instance would have put the whole path to it in the box.
                    dispatch (UpdateWSModel (fun ws ->
                        { ws with SheetSearchString = updateSheetString sheet.SheetName ws }
                        |> fun ws -> setWaveSheetSelectionOpen ws [sheet.SheetPath] true))
        let breadcrumbConfig = {
            MiscMenuView.Constants.defaultConfig with
                ClickAction = updateSearchStringHelper
                ColorFun = sheetColor
                NoWaves = sheetMatches
                // The design-time sheet name and nothing else. A pill's place in the tree is what
                // says which occurrence it is, and the combo box in the other pane says which
                // instance - so naming the instance here repeated one and pre-empted the other.
                BreadcrumbText = Some (fun sheet -> sheet.SheetName)
                IsCollapsible = fun sheet ->
                    WaveSimHierarchy.nodeOf hierarchy sheet
                    |> Option.map (fun node -> node.NodeCollapsible)
                    |> Option.defaultValue false
                ExpandAction = fun sheet dispatch ->
                    let show = not (Set.contains sheet.SheetPath wsModel.ShowSheetDetail)
                    dispatch (UpdateWSModel (fun ws -> setWaveSheetSelectionOpen ws [sheet.SheetPath] show))
        }
        // The box holds a sheet name, so this reads it back as one. It used to check the name
        // against every sheet instance in the design first - Map.keysL over tens of thousands of
        // them, on every render - and then say the same thing whichever way the check went.
        let hierarchyText =
            let sheetFilter = wsModel.SheetSearchString.ToUpperInvariant().Trim()
            let withSubsheets = sheetFilter.EndsWith "*"
            match sheetFilter.TrimEnd '*' with
            | "" -> "Design hierarchy: click to filter by sheet"
            | sheet when withSubsheets -> $"Design hierarchy: filtered by {sheet} with subsheets"
            | sheet -> $"Design hierarchy: filtered by {sheet} without subsheets"

        let breadcrumbs = [
            // Heading and tree share the panel, as in the Sheet menu - the same tree should not
            // sit on two different backgrounds depending on where it is shown.
            div [ HTMLAttr.ClassName "treePanel"
                  Style [Display DisplayOptions.Flex; FlexDirection "column"; AlignItems AlignItemsOptions.Center
                         // As wide as the tree, and never narrower than the pane it scrolls in. A
                         // hierarchy wider than the pane used to leave the panel at the pane's
                         // width, so its background - and the padding that keeps the tree off its
                         // edge - stopped partway across the tree, and centring the rows inside
                         // that box pushed them off the left of the pane where no scroll reaches.
                         Width "max-content"; MinWidth "100%"]] [
                div [ Style [ TextAlign TextAlignOptions.Center; FontSize "20px" ; FontWeight 600; PaddingBottom "10px"] ] [
                    str hierarchyText
                    ]
                MiscMenuView.breadcrumbsOfTree breadcrumbConfig hierarchy.HierTree dispatch
                ]
        ]
        div [] breadcrumbs

// -----------------------------------------
// Wave Selection UI (Left Column)
// -----------------------------------------

// The following functions handle the UI for selecting and deselecting waves. The pieces they are
// built from - summaryProps, detailsProps and the CheckBoxStyle keys - are in WaveSimStyle, and the
// naming and grouping of components in WaveSimHelpers.

let toggleWaveSelection (index: WaveIndexT) (wsModel: WaveSimModel) (dispatch: Msg -> unit) =
    // a transform, so two quick toggles compose instead of the second undoing the first
    dispatch
    <| GenerateWaveforms(fun wsModel ->
        let selectedWaves =
            if List.contains index wsModel.SelectedWaves then
                List.except [index] wsModel.SelectedWaves
            else
                index :: wsModel.SelectedWaves

        { wsModel with SelectedWaves = selectedWaves })

/// Select or deselect every wave a row covers.
///
/// All of them. Both this and the checkbox above it used to keep only the waves at the shallowest
/// access path they were given, from when a sheet's row could hold the waves of its whole subtree
/// and ticking it had to mean that sheet's own signals rather than its children's. A row is now the
/// waves of one component group within one sheet INSTANCE, or of one instance, so they are all at
/// one depth and the shallowest of them is all of them.
let toggleSelectSubGroup (wsModel: WaveSimModel) (dispatch: Msg -> unit) (selected: bool) (waves: WaveIndexT list) =
    dispatch
    <| GenerateWaveforms(fun wsModel ->
        let selectedWaves =
            if selected then
                List.append wsModel.SelectedWaves waves
            else
                List.except waves wsModel.SelectedWaves

        { wsModel with SelectedWaves = selectedWaves })

let waveCheckBoxItem (wsModel: WaveSimModel) (waveIds: WaveIndexT list) dispatch =
    let checkBoxState = List.exists (fun w -> List.contains w wsModel.SelectedWaves) waveIds
    Checkbox.checkbox  [] [
        Checkbox.input [
            Props [
                Checked checkBoxState
                OnChange (fun _ -> toggleSelectSubGroup wsModel dispatch (not checkBoxState) waveIds)
                Style [MarginRight "10px"]
            ]
        ]
    ]

                        

/// One row of the selection table: a checkbox over all of `waves`, and a summary that opens to show
/// `rows` - each of which is a group of components, or a whole sheet, and may open in turn.
///
/// `aboveRows` goes in the body, between the summary and the table. For a sheet that is the combo
/// box choosing which of its instances the rows belong to, which belongs there rather than in the
/// summary, since a click on the summary opens and closes the row. `null` where there is nothing.
///
/// In general waves.Length > rows.Length, since one row typically holds several ports.
let makeSummaryItem
        showDetails
        (ws: WaveSimModel)
        (summaryItem: ReactElement)
        (aboveRows: ReactElement)
        (rows: TableRow list)
        (cBox: CheckBoxStyle)
        (waves: Wave list)
        (dispatch: Msg -> unit) =
    waveRowIProps
        (summaryProps false cBox ws dispatch)
        [
            waveCheckBoxItem ws (wavesToIds waves) dispatch
            details
                (detailsProps showDetails cBox ws dispatch)
                [
                    summary (summaryProps true cBox ws dispatch) [ summaryItem ]
                    aboveRows
                    wavePropsTable rows
                ]
        ]

let makeFlatGroupRow
        showDetails
        (ws: WaveSimModel)
        (nodeKey: string list)
        (grp: ComponentGroup)
        (wavesInGroup: Wave list)
        (dispatch: Msg -> unit) =
    let portsPerRow = Constants.numPortColumns
    // Keyed by the node the group sits in, so that opening the gates of one sheet does not open
    // the gates of every other sheet in the list.
    let cBox = GroupItem (grp, nodeKey)
    let summaryReact = groupHeading grp
    let rowItems =
        wavesInGroup
        |> List.groupBy (fun (wave:Wave) -> wave.CompLabel)
        |> List.collect (fun (comp, waves) ->
            waves
            |> List.mapi (fun i wave -> {|W=wave; Column = i|})
            |> List.groupBy (fun waves -> waves.Column / portsPerRow)
            |> List.map (fun (portCol, waves) ->
                let isFirst = waves[0].Column = 0
                let portCells (wave:{|W:Wave;Column:int|}) =
                    let isSelected = isWaveSelected wave.W.WaveId ws
                    let fontStyle = if isSelected then boldFontStyle else normalFontStyle

                    [
                        div [Style [Display DisplayOptions.Flex; AlignItems AlignItemsOptions.Center ]] [
                            input [
                                Type "Checkbox"
                                OnChange (fun _ -> toggleWaveSelection wave.W.WaveId ws dispatch)
                                Checked isSelected
                                Style (MarginLeft "10px" :: MarginRight "5px" :: fontStyle)
                            ]
                            p [Style (MarginRight "10px" :: fontStyle)] [str $"{wave.W.PortLabel}"]
                        ]
                    ]
                let compNameCell =
                    p
                        [Style ([MarginRight "10px"; MarginLeft "10px"; Color "blue"] @ boldFontStyle)]
                        [str <| if isFirst then $"{waves[0].W.CompLabel}" else ""]

                let portNameCells =
                    [0..portsPerRow-1]
                    |> List.collect (fun i ->
                        List.tryItem i waves
                        |> function | None -> [str ""] | Some wave -> portCells wave)
                waveRow [] (compNameCell :: portNameCells)))

                    
            
    makeSummaryItem showDetails ws summaryReact null rowItems cBox wavesInGroup dispatch

/// The combo box choosing which instance of a sheet the signals below it belong to. Shown only
/// where there is a choice to make - most sheets in most designs are instantiated once.
let private instanceSelector (node: WaveSimHierarchy.SelectorNode) (dispatch: Msg -> unit) =
    // The instance is chosen by its label on the canvas above it - what the user drew. The value
    // behind each option is the instance PATH, written as a key, since a DOM option can carry only
    // a string; it is an identifier and not something to show anyone.
    let design = (Simulator.getFastSim()).Design

    let labelOf instance =
        design.LabelOfInstance instance
        |> Option.defaultValue (WaveSimHierarchy.pathKey instance)
    match node.NodeInstances, node.NodeInstance with
    | _ :: _ :: _, Some shown ->
        div [Style [Display DisplayOptions.Flex; AlignItems AlignItemsOptions.Center; MarginLeft "10px"]] [
            p [Style (MarginRight "8px" :: normalFontStyle)] [str "Instance"]
            Select.select [Select.Size IsSmall] [
                select [
                    // Bulma gives the control a height and 5px of vertical padding, and something
                    // in the app's CSS leaves select at content-box - so the box it is drawn in is
                    // 10px taller than the box it is laid out in, and it covers the first group of
                    // signals under it. Said here rather than in the CSS: this is the only select
                    // inside a table row, which is what makes the overspill land on something.
                    Style [BoxSizing BoxSizingOptions.BorderBox]
                    Value shown
                    OnChange (fun ev ->
                        let chosen = WaveSimHierarchy.pathOfKey ev.Value
                        dispatch <| UpdateWSModel (fun ws ->
                            { ws with SelectedSheetInstance = Map.add node.NodeKey chosen ws.SelectedSheetInstance }))
                ] (node.NodeInstances |> List.map (fun instance -> option [Value (WaveSimHierarchy.pathKey instance)] [str (labelOf instance)]))
            ]
        ]
    | _ -> null

/// One row per sheet instance, which is what the pane showed before the hierarchy was collapsed.
///
/// What it draws now is the tail of every list: the waves selected in instances no combo box is
/// showing. They have no node to sit under - a node holds the waves of the ONE instance it is
/// showing - so they are drawn as themselves, below the tree, in whichever mode the dialog is in.
/// They are reachable at their label in the viewer either way; what this is for is that the
/// selector should not disagree with the viewer about what is selected.
let private makeInstanceRows showDetails (ws: WaveSimModel) (fs: FastSimulation) waves dispatch =
    waves
    |> List.groupBy (fun (w: Wave) -> w.SheetId)
    |> List.map (fun (instance, wavesOfInstance) ->
        let groupRows =
            wavesOfInstance
            |> List.groupBy (fun wave ->
                // the component's KIND is a fact about the design, so it is the design that is
                // asked - the expansion map is empty when the .NET sidecar simulates, and this
                // dialog draws from the design in that mode like everything else in it
                fs.Design.ComponentOfInstance wave.WaveId.Id
                |> Option.map (fun comp -> getCompGroup comp.Type)
                |> Option.defaultValue (Component "unknown"))
            |> List.map (fun (grp, groupWaves) ->
                makeFlatGroupRow showDetails ws [WaveSimHierarchy.pathKey instance] grp groupWaves dispatch)
        // The sheet's name, as everywhere else. This is the one place a row can stand for an
        // instance no combo box is showing, so which instance cannot be read off the panel - it is
        // on hover, where a path is something the user asked for rather than something in the way.
        let title =
            span [HTMLAttr.Title(WaveSimHierarchy.labelPathOf fs instance)] [str (fs.getSheetNameOfInstance instance)]
        // SheetItem is a key for whether this row is open, not a reference to the instance - the
        // other caller passes a node's path of sheet names. The instance goes in as its key form.
        makeSummaryItem showDetails ws title null groupRows (SheetItem [WaveSimHierarchy.pathKey instance]) wavesOfInstance dispatch)

/// One row per sheet of the collapsed hierarchy, holding the signals of the instance that row is
/// showing. A row whose instance has no waves left after filtering is left out, which is how the
/// search boxes and the sheet filter narrow the list.
///
/// The list is flat for a sheet only one route reaches: wherever it sits in the design it appears
/// at top level, once, and a combo box says which of the instances inside its one parent it is
/// showing. A sheet SEVERAL routes reach cannot be there - at top level there is nothing to say
/// which route it stands for - so its row sits inside each parent that instantiates it, and the
/// combo boxes down that chain settle the occurrence between them. That is what keeps the rows
/// drawn proportional to the sheets somebody wrote rather than to what the design expands to:
/// largeTest is seven sheets and 49,152 instances of the innermost one.
let private makeNodeRows
        showDetails
        (ws: WaveSimModel)
        (fs: FastSimulation)
        (hierarchy: WaveSimHierarchy.SelectorHierarchy)
        (waves: Wave list)
        dispatch =
    let wavesByInstance = waves |> List.groupBy (fun w -> w.SheetId) |> Map.ofList

    /// The row for this sheet, and the rows of the sheets below it that belong at top level. The
    /// second is in the order the nodes are walked, parents first, which is the order the flat
    /// list had when every node was in it.
    let rec rowsOf (sheet: SheetTree) =
        match WaveSimHierarchy.nodeOf hierarchy sheet with
        | None -> None, []
        | Some node ->
            // A sheet reached more than one way is drawn here, inside its parent. One reached only
            // this way is drawn at top level, and so are the ones it in turn sends there.
            let nested, flat =
                sheet.SubSheets
                |> List.map (fun sub ->
                    let own, flat = rowsOf sub
                    match WaveSimHierarchy.nodeOf hierarchy sub with
                    | Some child when child.NodeMultiRoute -> Option.toList own, flat
                    | _ -> [], Option.toList own @ flat)
                |> List.unzip
                |> fun (nested, flat) -> List.concat nested, List.concat flat

            let wavesOfNode =
                node.NodeInstance
                |> Option.bind (fun instance -> Map.tryFind instance wavesByInstance)
                |> Option.defaultValue []
            let groupRows =
                wavesOfNode
                |> List.groupBy (fun wave ->
                // the component's KIND is a fact about the design, so it is the design that is
                // asked - the expansion map is empty when the .NET sidecar simulates, and this
                // dialog draws from the design in that mode like everything else in it
                fs.Design.ComponentOfInstance wave.WaveId.Id
                |> Option.map (fun comp -> getCompGroup comp.Type)
                |> Option.defaultValue (Component "unknown"))
                |> List.map (fun (grp, groupWaves) ->
                    makeFlatGroupRow showDetails ws node.NodeKey grp groupWaves dispatch)

            // Nothing of its own and nothing underneath it means nothing to draw. Signals of its
            // own are not required: a sheet that only passes wires through still has to be drawn
            // when something inside it matched, since its row is the only way to reach that.
            if List.isEmpty groupRows && List.isEmpty nested then
                None, flat
            else
                // A node the user opens and closes is never opened by the auto-expand: only one
                // node of a sheet is meant to be showing at a time, and forcing them all open
                // would say otherwise.
                let autoOpen = showDetails && not node.NodeCollapsible
                // The sheet's own name, not its path and not its instance. Where the row sits says
                // which occurrence it is and the combo box beside it says which instance, so the
                // path was only ever length: main6.main5.main4.main3 to say main3.
                let row =
                    makeSummaryItem
                        autoOpen ws (str sheet.SheetName) (instanceSelector node dispatch)
                        (groupRows @ nested) (SheetItem node.NodeKey) wavesOfNode dispatch
                Some row, flat

    let top, flat = rowsOf hierarchy.HierTree
    Option.toList top @ flat

let makeSelectionTable
        (ws: WaveSimModel)
        (hierarchy: WaveSimHierarchy.SelectorHierarchy)
        (waves: Wave list)
        (dispatch: Msg -> unit)
        =
    let fs = Simulator.getFastSim()
    let waves = List.sortBy (fun wave -> wave.ViewerDisplayName) waves
    let sheetNum = waves |> List.distinctBy (fun w -> w.SheetId) |> List.length
    /// Whether to open every row rather than leaving the user to. A short list is quicker to read
    /// than to click through, and so is one that is all in one sheet or has already been narrowed
    /// to what was selected.
    let showDetails =
        List.length waves < Constants.maxAutoExpandWaves
        || ws.ShowOnlySelected
        || sheetNum < 2
    // The tree, then the instances that are not in it - which are exactly the ones holding a wave
    // selected outside the slice, since nothing else reaches this. Same split in both modes: Show
    // Only Selected narrows which waves are listed, not which instances may hold one.
    let shown =
        hierarchy.HierOrder |> List.choose (fun node -> node.NodeInstance) |> Set.ofList
    let onShow, elsewhere = waves |> List.partition (fun wave -> Set.contains wave.SheetId shown)
    let subSheetRows =
        makeNodeRows showDetails ws fs hierarchy onShow dispatch
        @ makeInstanceRows showDetails ws fs elsewhere dispatch
    let messageColour =
        match ws.SelectedWaves.Length with
        | n when n > Constants.maxAllowedViewerWaves -> "darkred"
        | n when n > Constants.maxRecommendedViewerWaves -> "red"
        | n when n > Constants.maxWarningViewerWaves -> "orange"
        | _ -> "green"
    // As wide as the widest row, and never narrower than the pane it scrolls in: the rows are
    // centred, so a table wider than the pane would otherwise hang off BOTH sides of it, and the
    // left overflow of a scrolling box cannot be scrolled to.
    div [Style [Display DisplayOptions.Flex; FlexDirection "column"; AlignItems AlignItemsOptions.Center
                Width "max-content"; MinWidth "100%"]]
        [
            p [Style [FontSize "20px"; FontWeight "600"; Color messageColour; PaddingBottom "15px"]] [str $"{ws.SelectedWaves.Length} waveforms selected"]
            wavePropsTable subSheetRows
        ]
    



// -----------------------------------------
// Modal Display for Wave Selection
// -----------------------------------------

/// The line of small text in the gap between the search boxes and the two panes.
///
/// Which line it is depends on whether either pane is having to scroll sideways - a fact about how
/// wide the browser laid its content out, which nothing in the model knows, so it is read off the
/// panes themselves as the code editor reads its own scroll container. The read is of the DOM the
/// last render left, so the dialog's first frame has nothing to measure and a change of filter is
/// followed a frame late. For a hint that is fine, and it is the price of not keeping a copy of a
/// browser measurement in the model, where it would have to be kept true.
///
/// Sideways only. Scrolling down is what a list of waveforms normally does, so counting it would
/// leave the warning permanently up and the tip under it never read.
let paneHintLine () =
    let scrollsSideways paneId =
        let el = Browser.Dom.document.getElementById paneId
        not (isNull el) && el.scrollWidth > el.clientWidth

    // The keys are drawn as keys, from the shortcut table, as they are in the window size warning
    // and in the shortcut list in Info: a chord named in prose can be wrong - these two are Cmd and
    // Opt on a Mac - and set in running text it is missed.
    let colour, line =
        if scrollsSideways Constants.hierarchyPaneId || scrollsSideways Constants.wavesPaneId then
            "red", [ str "App Zoom-out "; keysOf KeyTypes.ScAppZoomOut; str " to reduce scrolling" ]
        else
            "black",
            [ str "NB: You can exit this dialog and select waveforms directly from the canvas, using right-click on a symbol or wire." ]

    div [ Style [ Color colour; FontSize "12px"; MarginLeft "10px" ] ] line

/// Displays the modal for wave selection. The top row shows the serach boxes.
/// Below a two‑column grid shows the wave selection (left) and breadcrumbs (right).
let selectWavesModal (wsModel: WaveSimModel) (dispatch: Msg -> unit) (model: Model) : ReactElement =
    // Helper to close the modal and reset search string.
    let resetSearchFilters (ws: WaveSimModel) =
        { ws with
             SheetSearchString = ""
             ComponentSearchString = ""
             PortSearchString = ""
             ShowOnlySelected = false
        }

    let closeModal () =
        dispatch (UpdateWSModel (fun ws ->
            resetSearchFilters { ws with WaveModalActive = false }
        ))

    /// Leaving the dialog - Done, the X in the header, or a click on the background. Above the
    /// recommended number of waveforms this warns; above what the viewer can show at all it
    /// refuses and the dialog stays open. The filters are not reset on that path: they are what
    /// finds the waveforms to deselect, which is what the refusal asks the user to do.
    let handleModalClose _ =
        let numWaves = List.length wsModel.SelectedWaves
        match selectionVerdict numWaves with
        | SelectionRefuse ->
            UIPopups.viewWaveSelectRefusalPopup Constants.maxAllowedViewerWaves numWaves dispatch
        | SelectionWarn ->
            UIPopups.viewWaveSelectConfirmationPopup
                Constants.maxRecommendedViewerWaves
                numWaves
                (fun finish _ ->
                    dispatch ClosePopup
                    if finish then closeModal ())
                dispatch
        | SelectionOk ->
            closeModal ()

    if not wsModel.WaveModalActive then div [] []
    else
        // Both panes are drawn from one hierarchy, worked out here: which nodes there are and
        // which instance each of them is showing has to be one answer, not two.
        //
        // Before the waves are filtered, not after: what it resolves to is the handful of instances
        // the panes will draw, and that is what stops the filter reading every wave in the design.
        //
        // Built from the simulation, which is where its instances and its waves come from. It used
        // to be built from the project with the open canvas merged into it, so an edit to the
        // schematic moved the tree while everything else in the dialog stayed as it was simulated -
        // and extracting that canvas was paid for on every keystroke in the search boxes.
        let fs = Simulator.getFastSim()
        let hierarchy =
            // Nothing simulated means nothing to draw and nothing to look up. The test used to be
            // for an open project, which was the same question only because this dialog is opened
            // over a running simulation.
            if fs.SimulatedTopSheet = "" then WaveSimHierarchy.emptyHierarchy
            else WaveSimHierarchy.getSelectorHierarchy fs wsModel
        let shownInstances =
            hierarchy.HierOrder |> List.choose (fun node -> node.NodeInstance) |> Set.ofList
        let filteredWaves = filterWaves shownInstances wsModel
        Modal.modal [
            Modal.IsActive wsModel.WaveModalActive
            Modal.Props [ Style [ ZIndex 20000 ] ]
        ] [
            // Modal background to allow closing on click. Through the same handler as Done: this
            // used to close the dialog directly, which dodged the warning about how many
            // waveforms were selected, and would now dodge the refusal as well.
            Modal.background [
                Props [ OnClick handleModalClose ]
            ] []
            // Main modal card.
            Modal.Card.card [ Props [ Style [ MinWidth "95%" ] ] ] [
                // Header with title and delete button.
                Modal.Card.head [] [
                    Modal.Card.title [] [
                        Level.level [] [
                            Level.left
                                [Props [Style [FontSize "20px"; FontWeight "600"]]]
                                [ str "Select Waveforms using selection pane checkboxes. Filter using top boxes or clicking hierarchy" ]
                            Level.right [] [
                                Delete.delete [
                                    Delete.Option.Size IsMedium
                                    Delete.Option.OnClick handleModalClose
                                ] []
                            ]
                        ]
                    ]
                ]
                // Body with info row, search boxes row, then two columns for selection and breadcrumbs.
                Modal.Card.head [
                    Props [
                        Style [
                            BackgroundColor "white"
                            Border "none"
                            Margin "0"
                            Padding "0"
                            Height "auto"
                            BorderTopLeftRadius "0"
                            BorderTopRightRadius "0"
                            // A column, so the hint sits in the gap under the search boxes rather
                            // than beside them: a modal-card-head is a row by default.
                            FlexDirection "column"
                            AlignItems AlignItemsOptions.FlexStart
                        ]
                    ]
                ] [
                    div [
                        Style [
                            GridColumn "1 / span 2"
                            MarginBottom "15px"
                            MarginTop "15px"
                            Display DisplayOptions.Flex
                            FlexDirection "row"
                            FlexWrap "wrap"
                            MarginLeft "10px"
                        ]
                    ] [
                        // search boxes
                        componentSearchBox wsModel dispatch
                        portSearchBox wsModel dispatch
                        sheetSearchBox wsModel dispatch
                        // Select All Subsheets checkbox
                        selectAllSubsheetsBox wsModel dispatch
                        showOnlySelectedBox wsModel dispatch
                    ]

                    paneHintLine ()

                    // Why the list below may be empty or short, when the simulator is the reason.
                    // The waveforms listed come from the .NET simulator describing the design, so
                    // when it cannot, this dialog used to say "0 waveforms selected" over an empty
                    // pane and nothing else - which is what a student reported, on a machine
                    // where the simulator could not start.
                    match ModelHelpers.sidecarBuildFailure model with
                    | Some reason -> Notifications.simulatorProblemBanner reason
                    | None when model.FailedFetch.IsSome && not model.SimulateInRenderer ->
                        Notifications.simulatorProblemBanner
                            "The .NET simulator could not describe this design's signals, so the list below may be incomplete. Info > Bug Reports has the reason."
                    | None -> Notifications.simulatorStatusLine None (ModelHelpers.sidecarWaitingMessage model)

                ]

                // Body with info row, search boxes row, then two columns for selection and breadcrumbs.
                Modal.Card.body [
                    Props [
                        Style [
                            Height "70vh"
                            OverflowY OverflowOptions.Visible
                            Display DisplayOptions.Grid
                            GridTemplateColumns "1fr 1fr"
                            GridGap "10px"
                            Width "100%"
                        ]
                    ]
                ] [
                
                    // Left column: breadcrumbs with its own scrollbars. Both axes, and said so:
                    // overflow-y alone already made this a scrolling box in x as well (a visible
                    // axis paired with one that is not computes to auto), and a design hierarchy
                    // is as likely to be too wide as too tall.
                    div [
                        HTMLAttr.Id Constants.hierarchyPaneId
                        Style [
                            Height "100%"
                            CSSProp.Custom("overflow", "auto")
                        ]
                    ] [ 
                        waveSelectBreadcrumbs wsModel hierarchy filteredWaves dispatch model
                    ]

                    // Right column: wave selection with its own scrollbars, in both axes as above.
                    div [
                        HTMLAttr.Id Constants.wavesPaneId
                        Style [
                            Height "100%"
                            CSSProp.Custom("overflow", "auto")
                        ]
                    ] [
                        makeSelectionTable wsModel hierarchy filteredWaves.OfSheet dispatch
                    ]
                ]
                // Footer with Done button.
                Modal.Card.foot [ Props [ Style [ Display DisplayOptions.InlineBlock; Float FloatOptions.Right ] ] ] [
                    Fulma.Button.button [
                        Fulma.Button.OnClick (fun _ -> handleModalClose ())
                        Fulma.Button.Color IsSuccess
                        Fulma.Button.Props [ Style [ Display DisplayOptions.InlineBlock; Float FloatOptions.Right ] ]
                    ] [ str "Done" ]
                ]
            ]
        ]
