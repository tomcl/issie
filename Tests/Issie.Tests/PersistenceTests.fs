/// Persistence tests: the .dgm save path must produce JSON that the load path can
/// read back, and a serialisation failure must surface as an Error rather than as
/// placeholder text that would overwrite the sheet file.
module PersistenceTests

open Expecto
open CommonTypes
open Helpers.JsonHelpers
open CanvasBuilder

let private sheetInfo: SheetInfo =
    { Form = Some User; Description = None; ParameterDefinitions = None; IsTopSheet = Some false; ArrayInfo = None; MinIssieVersion = None }

/// Run `body` against a fresh empty directory, which is removed afterwards.
let private withTempDir (body: string -> unit) =
    let folder =
        System.IO.Path.Combine(System.IO.Path.GetTempPath(), $"issie-proj-{System.Guid.NewGuid()}")
    System.IO.Directory.CreateDirectory folder |> ignore
    try body folder
    finally try System.IO.Directory.Delete(folder, true) with _ -> ()

let private touch (folder: string) (name: string) =
    System.IO.File.WriteAllText(System.IO.Path.Combine(folder, name), "")

/// A two-level design: TOP holds an input, an instance of MID labelled M1, and a RAM labelled R1;
/// MID holds a NOT gate labelled N1. So TOP/M1/N1 is a two-label path and TOP/R1 a one-label one.
///
/// Component ids deliberately COLLIDE between the sheets - both use 1 and 2 - which is what makes
/// an id-named selection ambiguous and a label-named one not.
let private nested () =
    let inner = makeComp 1 1 1 (NbitsNot 3) "N1"
    let mid = makeLdc "MID" None ([ inner ], [])
    let topIn = makeComp 1 0 1 (Input1(3, None)) "I0"
    let instance = makeComp 2 1 1 (customOf mid [ "N1", 3 ] [ "N1", 3 ] None) "M1"
    let ram =
        makeComp
            3 1 1
            (RAM1 { Init = FromData; AddressWidth = 2; WordWidth = 3; Data = Map.empty; Comments = None })
            "R1"
    let top = makeLdc "TOP" None ([ topIn; instance; ram ], [])
    [ top; mid ]

//---------------------------------------------------------------------------------------------//
// Whether an id survives being written and read back
//
// The whole point of ids being integers written into the file: a project saved and loaded with no
// edit in between must come back with the ids it had. That is what lets anything - a wave
// selection, a RAM the user picked, an error highlighted on the canvas - name a component by id
// and still mean it after a reload. It failed for the uuid form, which is why WavePath names
// signals by label instead.
//---------------------------------------------------------------------------------------------//

let private demo name =
    System.IO.Path.GetFullPath(
        System.IO.Path.Combine(__SOURCE_DIRECTORY__, "..", "..", "static", "demos", name))

let private loadFrom (folder: string) =
    match FilesIO.loadAllComponentFiles folder with
    | Error msg -> failtest msg
    | Ok statuses ->
        statuses
        |> List.map (function
            | FilesIO.OkComp ldc
            | FilesIO.OkAuto ldc
            | FilesIO.Resolve(ldc, _) -> ldc)
        |> Helpers.RegenerateIds.admitDesign

/// every id a sheet holds, in one comparable shape
let private idsOf (ldcs: LoadedComponent list) =
    ldcs
    |> List.map (fun ldc ->
        let comps, conns = ldc.CanvasState
        ldc.Name,
        (comps |> List.map (fun c -> cToInt c.Id) |> List.sort),
        (comps
         |> List.collect (fun c -> c.InputPorts @ c.OutputPorts)
         |> List.map (fun p -> pToInt p.Id)
         |> List.sort),
        (conns |> List.map (fun (c: Connection) -> let (ConnectionId n) = c.Id in n) |> List.sort))
    |> List.sortBy (fun (n, _, _, _) -> n)

/// save every sheet the way the app saves one
let private saveAll (folder: string) (ldcs: LoadedComponent list) =
    ldcs
    |> List.iter (fun ldc ->
        let sheetInfo: SheetInfo =
            { Form = ldc.Form
              Description = ldc.Description
              ParameterDefinitions = ldc.LCParameterSlots
              IsTopSheet = Some ldc.IsTopSheet
              ArrayInfo = ldc.ArrayInfo
              MinIssieVersion = ldc.MinIssieVersion }

        FilesIO.saveStateToFile folder ldc.Name (ldc.CanvasState, ldc.WaveInfo, Some sheetInfo)
        |> function
            | Ok() -> ()
            | Error e -> failtest e)

/// Copy a project into a scratch folder.
///
/// **The .ram files as well as the .dgm files.** A memory component records the file it was
/// initialised from and reloads it whenever the sheet is loaded, so copying only the sheets
/// builds a project whose ROM points at nothing - which Issie reports as an error, correctly,
/// and which is not what either of these tests is about.
let private copyProject (source: string) (folder: string) =
    [| "*.dgm"; "*.ram" |]
    |> Array.collect (fun pattern -> System.IO.Directory.GetFiles(source, pattern))
    |> Array.iter (fun p ->
        System.IO.File.Copy(p, System.IO.Path.Combine(folder, System.IO.Path.GetFileName p)))

let tests =
    testList "Persistence" [

        test "a new-form project keeps every id through save and load" {
            let folder =
                System.IO.Path.Combine(System.IO.Path.GetTempPath(), $"issie-ids-{System.Guid.NewGuid()}")
            System.IO.Directory.CreateDirectory folder |> ignore

            try
                copyProject (demo "3cpu") folder

                let first, changedOnFirst = loadFrom folder
                printfn "  first load renumbered: %A" changedOnFirst

                saveAll folder first
                let second, changedOnSecond = loadFrom folder
                printfn "  second load renumbered: %A" changedOnSecond

                Expect.equal (idsOf second) (idsOf first)
                    "save then load leaves every component, port and connection id as it was"

                saveAll folder second
                let third, changedOnThird = loadFrom folder
                printfn "  third load renumbered: %A" changedOnThird

                Expect.equal (idsOf third) (idsOf first) "and a second round changes nothing either"
                Expect.isEmpty changedOnSecond "no sheet needs renumbering on reload"
                Expect.isEmpty changedOnThird "nor on the round after that"
            finally
                try System.IO.Directory.Delete(folder, true) with _ -> ()
        }

        test "a legacy project is renumbered once, and is stable from then on" {
            let folder =
                System.IO.Path.Combine(System.IO.Path.GetTempPath(), $"issie-legacy-{System.Guid.NewGuid()}")
            System.IO.Directory.CreateDirectory folder |> ignore

            try
                // the fixture copy of 3cpu, still in the uuid form
                let legacy =
                    System.IO.Path.GetFullPath(
                        System.IO.Path.Combine(__SOURCE_DIRECTORY__, "..", "fixtures", "3cpu"))

                copyProject legacy folder

                let first, _ = loadFrom folder
                Expect.all first (fun ldc -> ldc.LoadedComponentIsOutOfDate)
                    "every sheet came out of an old-form file"

                saveAll folder first
                let second, changedOnSecond = loadFrom folder

                Expect.all second (fun ldc -> not ldc.LoadedComponentIsOutOfDate)
                    "and is written in the new form"
                Expect.equal (idsOf second) (idsOf first)
                    "the ids the conversion chose are the ids that come back"
                Expect.isEmpty changedOnSecond "with nothing left to renumber"

                saveAll folder second
                let third, _ = loadFrom folder
                Expect.equal (idsOf third) (idsOf first) "and they stay put"
            finally
                try System.IO.Directory.Delete(folder, true) with _ -> ()
        }

        // Whether the open sheet differs from the saved one, which is what decides that it needs
        // saving or backing up. Rerouting a wire changes how many segments it has, so comparing
        // vertex lists of different lengths is the ordinary case.
        test "a rerouted wire compares as a change rather than raising" {
            let a = makeComp 1 0 1 (Input1(1, None)) "A"
            let b = makeComp 2 1 0 (Output 1) "B"
            let routedAs (vs: (float * float * bool) list) : CanvasState =
                [ a; b ], [ { conn a 0 b 0 with Vertices = vs } ]
            let threeSegments = routedAs [ 0., 0., false; 10., 0., false; 10., 10., false ]
            let fourSegments = routedAs [ 0., 0., false; 5., 0., false; 5., 10., false; 10., 10., false ]
            Expect.isFalse (CanvasExtractor.compareCanvas 100. threeSegments fourSegments)
                "a wire routed with a different number of segments is a change"
            Expect.isTrue (CanvasExtractor.compareCanvas 100. threeSegments threeSegments)
                "and an unchanged sheet is not"
            // What a connection with no vertices at all means is a separate rule, and it is asserted
            // below - here it only has to not raise, having no position to measure the whole-sheet
            // offset from.
            let noVertices = routedAs []
            Expect.isTrue (CanvasExtractor.compareCanvas 100. noVertices noVertices)
                "two connections that both assert no route are the same"
        }

        // What the New Project form asks of every keystroke, so that a name is refused while the
        // user is still typing it rather than by an error box after the fact.
        test "a project name is refused for exactly the characters it may not hold" {
            let refused name =
                Expect.isSome (FilesIO.projectNameError name) $"'{name}' should not be a project name"
            let accepted name =
                Expect.isNone (FilesIO.projectNameError name) $"'{name}' should be a project name"
            accepted "adder"
            accepted "Adder_4bit"
            accepted "cpu2"
            refused ""            // nothing typed is not a name, and Create must stay disabled
            refused "my adder"    // spaces
            refused "adder-4bit"  // hyphens: the message calls both out by name
            refused "adder.dgm"
            refused "../escape"
        }

        // A project is a directory, so opening one means judging a directory. Both the open path
        // and the "would this new project be inside an existing one?" check read this.
        test "a directory is told to be a project, sheets without a marker, or neither" {
            withTempDir (fun folder ->
                Expect.equal (FilesIO.inspectProjectDirectory folder) FilesIO.NotAProject
                    "an empty folder holds no project"

                touch folder "main.dgm"
                Expect.equal (FilesIO.inspectProjectDirectory folder) FilesIO.SheetsButNoMarker
                    "sheets alone are loadable, but nothing says the folder is a project"

                touch folder (System.IO.Path.GetFileName folder + ".dprj")
                Expect.equal (FilesIO.inspectProjectDirectory folder) FilesIO.IsProject
                    "the marker is what makes it a project")
        }

        // A component library opens as a project of its components, which is how one is maintained.
        // It is told by what is in it: a library never has a marker, and must never be offered one.
        test "a folder of library components is a library" {
            withTempDir (fun folder ->
                touch folder "adder.ldgm"
                touch folder "carry.ldgm"
                Expect.equal (FilesIO.inspectProjectDirectory folder) FilesIO.IsLibrary
                    "components with no sheets beside them are a library"
                Expect.equal (FilesIO.inspectFolder folder) (FilesIO.IsLibrary, 2)
                    "and the count is of components, not of sheets"

                touch folder "main.dgm"
                Expect.equal (FilesIO.inspectProjectDirectory folder) FilesIO.SheetsButNoMarker
                    "a sheet beside them makes it a project with a stray file in it, not a library")
        }

        test "the marker still wins over anything else in the folder" {
            withTempDir (fun folder ->
                touch folder "adder.ldgm"
                touch folder "anything.dprj"
                Expect.equal (FilesIO.inspectProjectDirectory folder) FilesIO.IsProject
                    "a folder somebody put a component in is still their project")
        }

        // Backups accumulate one per few edits and are never removed, so a project worked on for a
        // term ends up with a backup folder far larger than the project. Closing is where they are
        // cleared out, and how old a file is comes from the filesystem: the date in a backup's NAME
        // is written with ToShortDateString, whose format is the user's locale.
        test "closing a project removes the backups over the age limit and keeps the rest" {
            withTempDir (fun folder ->
                let backup = System.IO.Directory.CreateDirectory(System.IO.Path.Combine(folder, "backup"))
                let aged (name: string) (hoursOld: float) =
                    let path = System.IO.Path.Combine(backup.FullName, name)
                    System.IO.File.WriteAllText(path, "")
                    System.IO.File.SetLastWriteTimeUtc(path, System.DateTime.UtcNow.AddHours -hoursOld)
                    path
                let old1 = aged "main-000-old.dgm" 49.
                let old2 = aged "main-001-older.dgm" 500.
                let recent = aged "main-002-recent.dgm" 47.
                touch folder "main.dgm"

                Expect.equal (FilesIO.removeBackupsOlderThan 48. folder) 2 "the two over the limit"
                Expect.isFalse (System.IO.File.Exists old1) "49 hours is over 48"
                Expect.isFalse (System.IO.File.Exists old2) "and so is 500"
                Expect.isTrue (System.IO.File.Exists recent) "47 hours is not"
                Expect.isTrue (System.IO.File.Exists (System.IO.Path.Combine(folder, "main.dgm")))
                    "the project's own sheets are not backups and are never touched")
        }

        test "a project with no backups to remove is left alone and says so" {
            withTempDir (fun folder ->
                touch folder "main.dgm"
                Expect.equal (FilesIO.removeBackupsOlderThan 48. folder) 0
                    "no backup directory is the ordinary case, not an error"

                System.IO.Directory.CreateDirectory(System.IO.Path.Combine(folder, "backup")) |> ignore
                Expect.equal (FilesIO.removeBackupsOlderThan 48. folder) 0 "nor is an empty one")
        }

        test "a folder holding only the marker still counts as a project" {
            // an emptied project is still a project: it has a marker, and Issie must not offer to
            // create another one inside it
            withTempDir (fun folder ->
                touch folder "anything.dprj"
                Expect.equal (FilesIO.inspectProjectDirectory folder) FilesIO.IsProject
                    "the marker alone is enough")
        }

        // What the project browser draws. A native folder picker cannot say which folders are
        // projects, which is the whole reason Issie lists them itself.
        test "a folder is listed with what each thing in it is, projects first" {
            withTempDir (fun folder ->
                let sub name =
                    let p = System.IO.Path.Combine(folder, name)
                    System.IO.Directory.CreateDirectory p |> ignore
                    p
                let marked = sub "zebra"                // named last, to prove projects sort first
                touch marked "zebra.dprj"
                touch marked "main.dgm"
                touch marked "alu.dgm"
                let unmarked = sub "orphan"
                touch unmarked "main.dgm"
                let library = sub "adders"              // a library, which opens as a project too
                touch library "fullAdd.ldgm"
                touch library "halfAdd.ldgm"
                touch library "carry.ldgm"
                sub "notes" |> ignore                   // an ordinary folder: navigable, so listed
                sub ".hidden" |> ignore                 // hidden: nobody keeps projects there
                touch folder "loose.dgm"                // a file, so not a folder in the listing

                let listed =
                    FilesIO.browseFolderForOpening folder
                    |> function
                        | Ok entries -> entries
                        | Error msg -> failtest $"a folder that is there should list: {msg}"
                Expect.equal (listed |> List.map (fun e -> System.IO.Path.GetFileName e.Path))
                    ["adders"; "orphan"; "zebra"; "notes"]
                    "openable folders first in name order, then ordinary ones; hidden and files omitted"
                Expect.equal (listed |> List.map (fun e -> e.Kind))
                    [FilesIO.IsLibrary; FilesIO.SheetsButNoMarker; FilesIO.IsProject; FilesIO.NotAProject]
                    "each says what it is, so the browser can mark it"
                Expect.equal (listed |> List.map (fun e -> e.SheetCount)) [3; 1; 2; 0]
                    "and how many things in it Issie can open - components for the library")
        }

        test "a folder holding nothing lists nothing, and says so as an empty listing" {
            // An empty folder and a folder that cannot be listed are different things to be told:
            // the browser draws "Nothing in this folder" for one and the reason for the other, and
            // reporting a folder Issie could not read as empty is what this distinguishes.
            withTempDir (fun folder ->
                match FilesIO.browseFolderForOpening folder with
                | Ok entries -> Expect.isEmpty entries "an empty folder lists nothing"
                | Error msg -> failtest $"an empty folder is still a folder: {msg}")
        }

        test "a path that is not a folder is an error rather than an empty listing" {
            withTempDir (fun folder ->
                touch folder "a.dgm"
                let notAFolder = System.IO.Path.Combine(folder, "a.dgm")
                Expect.isError (FilesIO.browseFolderForOpening notAFolder)
                    "a file is not somewhere to browse"
                Expect.isError (FilesIO.browseFolderForOpening (System.IO.Path.Combine(folder, "nope")))
                    "nor is a path that is not there")
        }

        // The recent projects list is user data that survives restarts, so a list one too long, or
        // one holding the same project twice, is a fault that outlives the session that caused it.
        test "opening a project puts it at the top of the recents, once, within the limit" {
            let limit = MenuHelpers.Constants.numberOfRecentProjects
            // written the way the list stores them, which is this platform's separator: the list
            // normalises so that one folder is one entry however its path was spelled
            let paths =
                [1..limit + 3] |> List.map (fun i -> FilesIO.normalisePath $"/projects/p{i}")
            let recents = paths |> List.fold (fun acc path -> MenuHelpers.addToRecents path acc) None
            match recents with
            | None -> failtest "opening a project must produce a list"
            | Some recents ->
                Expect.equal (List.length recents) limit
                    "the list is capped: it used to keep one more than the limit, since it made \
                     room before adding rather than after"
                Expect.equal (List.head recents) (List.last paths) "newest first"
                Expect.equal recents (List.distinct recents) "no project appears twice"
                // reopening the oldest one still listed moves it up rather than duplicating it
                let reopened = MenuHelpers.addToRecents (List.last recents) (Some recents)
                Expect.equal (Option.map List.length reopened) (Some limit) "still capped"
                Expect.equal (Option.map List.head reopened) (Some (List.last recents))
                    "the reopened project is now the newest"
        }

        test "a project's marker is named after its folder" {
            let path = FilesIO.projectMarkerPath (FilesIO.pathJoin [| "some"; "where"; "adder" |])
            Expect.equal (FilesIO.baseName path) "adder.dprj" "the marker takes the folder's name"
        }

        // Every .dgm that exists was written by the app, that is by Fable.SimpleJson, whose
        // encoding of unions and options Thoth cannot read - so for a long time no sheet at all
        // could be opened outside Electron. This is what holds that open: the shipped demos, read
        // by the production loader, with nothing running.
        test "FilesIO reads every demo project's sheets under .NET" {
            let demosDir =
                System.IO.Path.GetFullPath(
                    System.IO.Path.Combine(__SOURCE_DIRECTORY__, "..", "..", "static", "demos"))
            let projects = System.IO.Directory.GetDirectories demosDir |> Array.sort
            Expect.isGreaterThan projects.Length 0 $"no demo projects under {demosDir}"
            projects
            |> Array.iter (fun projectPath ->
                let project = System.IO.Path.GetFileName projectPath
                match FilesIO.loadAllComponentFiles projectPath with
                | Error msg -> failtest $"{project}: {msg}"
                | Ok statuses ->
                    Expect.isGreaterThan statuses.Length 0 $"{project} loaded no sheets"
                    statuses
                    |> List.iter (fun status ->
                        let ldc =
                            match status with
                            | FilesIO.OkComp ldc
                            | FilesIO.OkAuto ldc
                            | FilesIO.Resolve(ldc, _) -> ldc
                        // a decoder that quietly produced an empty canvas would pass a mere
                        // "it did not throw" check
                        Expect.isNonEmpty (fst ldc.CanvasState)
                            $"{project}/{ldc.Name} loaded with no components"))
        }

        test "stateToJsonString round-trips a canvas through jsonStringToState" {
            let inComp = makeComp 1 0 1 (Input1(3, None)) "I0"
            let dut = makeComp 2 1 1 (NbitsNot 3) "N1"
            let outComp = makeComp 3 1 0 (Output 3) "O0"
            let canvas: CanvasState =
                [ inComp; dut; outComp ], [ conn inComp 0 dut 0; conn dut 0 outComp 0 ]
            match stateToJsonString (canvas, None, Some sheetInfo) with
            | Error e -> failtest $"serialisation failed: {e}"
            | Ok json ->
                match jsonStringToState json with
                | Error e -> failtest $"parse of freshly saved JSON failed: {e}"
                | Ok saved ->
                    let jsonComps, conns = saved.getCanvas
                    // the freshly saved ids are decimal strings of the int ids, so plain
                    // parsing is the whole mapping back
                    let comps =
                        List.map (convertFromJSONComponent (int >> ComponentId) (int >> PortId)) jsonComps
                    Expect.equal (List.length conns) 2 "connection count"
                    Expect.equal
                        (comps |> List.map (fun c -> c.Id, c.Type) |> List.sort)
                        ([ ComponentId 1, Input1(3, None); ComponentId 2, NbitsNot 3; ComponentId 3, Output 3 ]
                         |> List.sort)
                        "component ids and types survive the round trip"
        }

        test "an array sheet's settings survive save and load" {
            let arrayInfo =
                { LoopParam = ParameterTypes.ParamName "i"; Copies = 8 }
            let canvas: CanvasState = [ makeComp 1 0 1 (Input1(3, None)) "I0" ], []
            match stateToJsonString (canvas, None, Some { sheetInfo with ArrayInfo = Some arrayInfo }) with
            | Error e -> failtest $"serialisation failed: {e}"
            | Ok json ->
                match jsonStringToState json with
                | Error e -> failtest $"parse of freshly saved JSON failed: {e}"
                | Ok saved ->
                    match saved.getSheetInfo with
                    | None -> failtest "the sheet info did not survive the round trip"
                    | Some si ->
                        // ArrayInfo holds no id, so its file form IS its memory form
                        Expect.equal si.ArrayInfo (Some arrayInfo)
                            "the loop variable and the copy count come back unchanged"
        }

        test "a sheet saved before array sheets existed loads as an ordinary sheet" {
            // Both forms a sheet file takes, because the two writers differ: the .NET writer
            // (Thoth) OMITS a None option, so its output already IS a pre-feature file, while the
            // app's writer (SimpleJson, under Fable) emits the key as null. A file written by an
            // older Issie is the first form; this version's own saves are the second. Both must
            // load, and neither can be checked by round-tripping alone - hence the text surgery.
            let canvas: CanvasState = [ makeComp 1 0 1 (Input1(3, None)) "I0" ], []
            match stateToJsonString (canvas, None, Some sheetInfo) with
            | Error e -> failtest $"serialisation failed: {e}"
            | Ok json ->
                Expect.isFalse (json.Contains "\"ArrayInfo\"")
                    "the .NET writer omits a None option, so its output is already the older form"
                let withNull = json.Replace("\"IsTopSheet\":false", "\"IsTopSheet\":false,\"ArrayInfo\":null")
                Expect.notEqual withNull json "the substitution must have found somewhere to go"
                for form, name in [ json, "field absent"; withNull, "field present as null" ] do
                    match jsonStringToState form with
                    | Error e -> failtest $"a sheet with the {name} must load: {e}"
                    | Ok saved ->
                        match saved.getSheetInfo with
                        | None -> failtest $"the sheet info did not load with the {name}"
                        | Some si -> Expect.isNone si.ArrayInfo $"{name} means no array settings"
        }

        test "a sheet's minimum Issie version survives save and load, and may be absent" {
            // the three-digit patch is the point: truncating floats to 2 d.p. on the way out took
            // the ".119" for the end of a float and saved 6.3.11
            let canvas: CanvasState = [ { makeComp 1 0 1 (Input1(3, None)) "I0" with X = 12.34567 } ], []
            for version in [ Some "6.3.119"; Some "100.200.300"; None ] do
                match stateToJsonString (canvas, None, Some { sheetInfo with MinIssieVersion = version }) with
                | Error e -> failtest $"serialisation failed: {e}"
                | Ok json ->
                    Expect.stringContains json "12.34" "coordinates are still written"
                    Expect.isFalse (json.Contains "12.345") "and still cut to 2 d.p."
                    // the .NET writer omits None, so that case is also a file from an older Issie;
                    // the app's writer puts null there, and both have to load
                    let withNull = json.Replace("\"IsTopSheet\":false", "\"IsTopSheet\":false,\"MinIssieVersion\":null")
                    for form in (if version = None then [ json; withNull ] else [ json ]) do
                        match FilesIO.tryLoadComponentFromText "sheet.dgm" form with
                        | Error e -> failtest $"load failed: {e}"
                        | Ok ldc -> Expect.equal ldc.MinIssieVersion version "the version comes back unchanged"
        }

        test "saving cuts numbers to 2 d.p. and leaves the content of strings alone" {
            let canvas: CanvasState = [ { makeComp 1 0 1 (Input1(3, None)) "I0" with X = 12.34567 } ], []
            for text in
                [ "pi is 3.14159"
                  "a \"quoted 1.23456\" value 2.34567"
                  "ends in a backslash 4.56789\\"
                  "two\nlines, 5.67891" ] do
                match stateToJsonString (canvas, None, Some { sheetInfo with Description = Some text }) with
                | Error e -> failtest $"serialisation failed: {e}"
                | Ok json ->
                    match FilesIO.tryLoadComponentFromText "sheet.dgm" json with
                    | Error e -> failtest $"load failed: {e}"
                    | Ok ldc ->
                        Expect.equal ldc.Description (Some text) "the description is what was typed"
                        Expect.equal (fst ldc.CanvasState).Head.X 12.34 "and the coordinate is cut"
        }

        test "only sheets that need a later Issie are reported when a design is opened" {
            let needing version name = { makeLdc name None ([], []) with MinIssieVersion = version }
            [ needing None "unmarked"
              needing (Some "1.0.0") "old"
              needing (Some Version.VersionString) "same"
              needing (Some "not a version") "unreadable"
              needing (Some "v999.0.0") "late" ]
            |> MenuHelpers.sheetsNeedingLaterIssie
            |> fun found -> Expect.equal found [ "late", "999.0.0" ] "the running version is itself enough"

            for current, required, later in
                [ "6.9.0", "6.10.0", true
                  "6.10.0", "6.9.0", false
                  "v6.3.19", "6.3.20", true
                  "6.3.19", "7.0", true
                  "6.3.19", "6.3", false ] do
                Expect.equal (Version.isLaterThan current required) later $"{required} against {current}"
        }

        test "a wave selection saved as a label path resolves back to the same signal" {
            let ldcs = nested ()
            // the NOT gate's output, inside the MID instance labelled M1
            let signal: WaveIndexT =
                { SimArrayIndex = DriverIndex 17   // a build number, which must not survive
                  Id = ComponentId 1, [ ComponentId 2 ]
                  PortType = PortType.Output
                  PortNumber = 0 }

            match WavePath.pathOfSignal ldcs "TOP" signal with
            | None -> failtest "a signal of the design did not name a path"
            | Some path ->
                Expect.equal path.WPLabels [ "M1"; "N1" ] "the instance's label, then the component's"
                match WavePath.signalOfPath ldcs "TOP" path with
                | None -> failtest "the path did not resolve back"
                | Some back ->
                    Expect.equal back.Id signal.Id "component and access path come back"
                    Expect.equal back.PortType signal.PortType "port type comes back"
                    Expect.equal back.PortNumber signal.PortNumber "port number comes back"
                    Expect.equal back.SimArrayIndex (DriverIndex -1)
                        "the build's array index must NOT come back: there is no build here"
        }

        test "a component on the simulated sheet has a one-label path" {
            let ldcs = nested ()
            let ramId: FComponentId = ComponentId 3, []
            Expect.equal (WavePath.pathOfComponent ldcs "TOP" ramId) (Some [ "R1" ])
                "a top-level component is named by its own label alone"
            Expect.equal (WavePath.componentOfPath ldcs "TOP" [ "R1" ]) (Some ramId)
                "and resolves back to itself"
        }

        // The reason the selection is saved this way: it has to survive the design being edited
        // between saves, and be dropped rather than silently point somewhere else when it cannot.
        test "a renamed or deleted component drops its saved wave instead of resolving elsewhere" {
            let ldcs = nested ()
            let renamed =
                ldcs
                |> List.map (fun ldc ->
                    if ldc.Name <> "MID" then ldc
                    else
                        let comps, conns = ldc.CanvasState
                        { ldc with
                            CanvasState = comps |> List.map (fun c -> { c with Label = "N2" }), conns })

            let path: WavePath =
                { WPLabels = [ "M1"; "N1" ]; WPPortType = PortType.Output; WPPortNumber = 0 }
            Expect.isSome (WavePath.signalOfPath ldcs "TOP" path) "resolves against the design it names"
            Expect.isNone (WavePath.signalOfPath renamed "TOP" path)
                "and against a design where the component was renamed, resolves to nothing"

            // a path that leaves the design part way down, and one that never enters it
            Expect.isNone (WavePath.signalOfPath ldcs "TOP" { path with WPLabels = [ "M9"; "N1" ] })
                "an instance the design no longer holds"
            Expect.isNone (WavePath.signalOfPath ldcs "TOP" { path with WPLabels = [] })
                "and a path naming no component at all"
            // I0 is a component, not a custom one, so nothing lies inside it
            Expect.isNone (WavePath.signalOfPath ldcs "TOP" { path with WPLabels = [ "I0"; "N1" ] })
                "a path descending through a component that is not a sheet instance"
        }

        // The saved selection changed shape with no legacy reader, which is only safe because a
        // file this version cannot parse loses its SELECTION and keeps its SHEET. This is the
        // real legacy data: alu.dgm holds a selection of uuid-named waves written years ago.
        //
        // The demo-loading test above covers the same fallback across every shipped project; this
        // one names the case, so that the day it starts failing says what broke.
        test "a sheet holding a legacy wave selection loads its canvas without it" {
            // The fixture copy, not the shipped demo: the demos are written in the current form
            // now, so the old shape survives only where it is KEPT on purpose, which is here.
            let alu =
                System.IO.Path.GetFullPath(
                    System.IO.Path.Combine(__SOURCE_DIRECTORY__, "..", "fixtures", "3cpu", "alu.dgm"))
            let json = System.IO.File.ReadAllText alu
            Expect.stringContains json "\"SimArrayIndex\""
                "alu.dgm is meant to hold a selection in the old shape - pick another sheet if it no longer does"
            match jsonStringToState json with
            | Error e -> failtest $"a sheet with unreadable wave info failed to load: {e}"
            | Ok saved ->
                Expect.isNone saved.getWaveInfo "the unreadable selection is dropped"
                Expect.isNonEmpty (fst saved.getCanvas) "and the canvas is kept"
        }

        //-----------------------------------------------------------------------------------//
        // Putting a project's files into the current id form
        //-----------------------------------------------------------------------------------//

        // The fixture projects are deliberately in the OLD form - uuids, as written before ids
        // were integers - which is what makes them the corpus for this. They are copied out
        // before being converted, so the corpus survives the test.

        // The common case, and the one that must cost nothing: ids already in the current form.
        // Opening such a project must not rewrite a single file - every sheet would show as
        // modified to anyone keeping their work under version control, for having opened it.
        test "a project whose ids need no conversion is not written at all" {
            withTempDir (fun folder ->
                let write (name: string) (state: CanvasState) =
                    match FilesIO.saveStateToFile folder name (state, None, Some sheetInfo) with
                    | Ok () -> ()
                    | Error msg -> failtest msg
                write "main" ([ makeComp 1 0 1 (Input1(1, None)) "IN" ], [])
                write "other" ([ makeComp 1 1 0 (Output 1) "OUT" ], [])

                let load () =
                    match FilesIO.loadAllComponentFiles folder with
                    | Error msg -> failtest msg
                    | Ok statuses ->
                        statuses
                        |> List.map (function
                            | FilesIO.OkComp ldc | FilesIO.OkAuto ldc | FilesIO.Resolve(ldc, _) -> ldc)
                        |> Helpers.RegenerateIds.admitDesign
                        |> fst

                let loaded = load ()
                Expect.all loaded (fun ldc -> not ldc.LoadedComponentIsOutOfDate)
                    "these were written by this version, so nothing is in the old form"

                let before =
                    System.IO.Directory.GetFiles(folder, "*.dgm")
                    |> Array.map (fun f -> f, System.IO.File.ReadAllText f, System.IO.File.GetLastWriteTimeUtc f)

                let _, written = MenuHelpers.convertProjectIdsOnDisk loaded
                Expect.isEmpty written "nothing was converted, so nothing was written"
                Expect.equal
                    (System.IO.Directory.GetFiles(folder, "*.dgm")
                     |> Array.map (fun f -> f, System.IO.File.ReadAllText f, System.IO.File.GetLastWriteTimeUtc f))
                    before
                    "and the files are untouched, down to when they were last written")
        }

        test "a project written before ids were integers is converted when it is opened" {
            withTempDir (fun folder ->
                let source =
                    System.IO.Path.GetFullPath(
                        System.IO.Path.Combine(__SOURCE_DIRECTORY__, "..", "fixtures", "1fulladder"))

                System.IO.Directory.GetFiles(source, "*.dgm")
                |> Array.iter (fun path ->
                    System.IO.File.Copy(path, System.IO.Path.Combine(folder, System.IO.Path.GetFileName path)))

                let load () =
                    match FilesIO.loadAllComponentFiles folder with
                    | Error msg -> failtest msg
                    | Ok statuses ->
                        statuses
                        |> List.map (function
                            | FilesIO.OkComp ldc | FilesIO.OkAuto ldc | FilesIO.Resolve(ldc, _) -> ldc)
                        |> Helpers.RegenerateIds.admitDesign
                        |> fst

                let loaded = load ()
                Expect.isNonEmpty loaded "the fixture project has sheets"
                Expect.all loaded (fun ldc -> ldc.LoadedComponentIsOutOfDate)
                    "every sheet came out of a file whose ids are in the old form"

                let converted, written = MenuHelpers.convertProjectIdsOnDisk loaded
                Expect.isNonEmpty written "it says which sheets it wrote, which is what the user is told"
                Expect.all converted (fun ldc -> not ldc.LoadedComponentIsOutOfDate)
                    "and once written none of them is waiting to be written"

                let reloaded = load ()

                Expect.all reloaded (fun ldc -> not ldc.LoadedComponentIsOutOfDate)
                    "reading the files back finds ids that need no converting"

                // the point of the whole thing: what the file says is now what the app holds
                let idsOf (ldcs: LoadedComponent list) =
                    ldcs
                    |> List.map (fun ldc -> ldc.Name, fst ldc.CanvasState |> List.map (fun comp -> comp.Id))
                    |> List.sortBy fst

                Expect.equal (idsOf reloaded) (idsOf converted)
                    "the ids on disk are the ones the design was using"

                // Which sheet is newest is what decides the sheet a project opens on, so a
                // rewrite that is not the user's edit must not touch the ranking. The ORDER
                // rather than the stamps themselves: the .NET writer these tests run against
                // normalises the time zone the app's writer keeps, which moves every stamp by
                // the same offset and so is not what this is about.
                let ranked (ldcs: LoadedComponent list) =
                    ldcs |> List.sortBy (fun ldc -> ldc.TimeStamp) |> List.map (fun ldc -> ldc.Name)

                Expect.equal (ranked reloaded) (ranked loaded)
                    "the sheets still rank by when they were last saved as they did before"

                Expect.all reloaded
                    (fun ldc -> ldc.TimeStamp < System.DateTime.Now.AddMinutes -1.0)
                    "and none of them is stamped with the moment of the conversion"

                Expect.equal
                    (reloaded |> List.map (fun ldc -> ldc.Name, ldc.Form) |> List.sortBy fst)
                    (loaded |> List.map (fun ldc -> ldc.Name, ldc.Form) |> List.sortBy fst)
                    "the sheet info is written back as it was read")
        }

        test "a project that cannot be written keeps its old ids" {
            // Nothing is asked in advance about whether a directory can be written - the refusal
            // is the answer - so a project Issie may only read is left exactly as it was, rather
            // than half converted.
            withTempDir (fun folder ->
                let source =
                    System.IO.Path.GetFullPath(
                        System.IO.Path.Combine(__SOURCE_DIRECTORY__, "..", "fixtures", "1fulladder"))

                System.IO.Directory.GetFiles(source, "*.dgm")
                |> Array.iter (fun path ->
                    System.IO.File.Copy(path, System.IO.Path.Combine(folder, System.IO.Path.GetFileName path)))

                let loaded =
                    match FilesIO.loadAllComponentFiles folder with
                    | Error msg -> failtest msg
                    | Ok statuses ->
                        statuses
                        |> List.map (function
                            | FilesIO.OkComp ldc | FilesIO.OkAuto ldc | FilesIO.Resolve(ldc, _) -> ldc)
                    // a directory that is not there stands in for one that may not be written
                    |> List.map (fun ldc ->
                        { ldc with
                            FilePath =
                                System.IO.Path.Combine(folder, "not-a-folder", ldc.Name + ".dgm") })

                let before =
                    System.IO.Directory.GetFiles(folder, "*.dgm")
                    |> Array.map System.IO.File.ReadAllText

                let after, written = MenuHelpers.convertProjectIdsOnDisk loaded
                Expect.isEmpty written "nothing was written, so there is nothing to tell the user about"

                Expect.equal
                    (System.IO.Directory.GetFiles(folder, "*.dgm") |> Array.map System.IO.File.ReadAllText)
                    before
                    "the files are exactly as they were - not one of them half converted"
                Expect.isFalse
                    (System.IO.Directory.Exists(System.IO.Path.Combine(folder, "not-a-folder")))
                    "and nothing was created to write into"
                // Not left waiting to be written either: a project that cannot be written would
                // otherwise say it had unsaved changes at every close, about something the user
                // never did and cannot act on.
                Expect.all after
                    (fun ldc -> not ldc.LoadedComponentIsOutOfDate)
                    "and the sheets are not left claiming to be unsaved")
        }

        // compareConns decides whether the open sheet differs from the one on disk, which is what
        // currentSheetIsOutOfDate asks. A connection can reach it with no vertices - the sheet DSL
        // writes them that way so Issie routes them on load, and extractReducedState strips them -
        // and treating that as a difference made such a sheet report unsaved changes from the
        // moment it opened.
        test "a connection with no vertices is not a difference" {
            let a = makeComp 1 0 1 (Input1(1, None)) "A"
            let b = makeComp 2 1 0 (Output 1) "B"
            let routed = { conn a 0 b 0 with Vertices = [ 0., 0., false; 50., 0., false; 100., 0., false ] }
            let bare = conn a 0 b 0
            Expect.isTrue (CanvasExtractor.compareConns 100. [ routed ] [ bare ])
                "a stored route against none asserted is not a change"
            Expect.isTrue (CanvasExtractor.compareConns 100. [ bare ] [ routed ])
                "nor the other way round"
            Expect.isTrue (CanvasExtractor.compareConns 100. [ bare ] [ bare ])
                "and neither side asserting one is certainly not"
        }

        // The other half of the same rule: where both sides do say where the wire runs, a move is
        // still a change. Without this the fix above would make every wire edit invisible to the
        // save prompt.
        test "two routes that differ are still a difference" {
            let a = makeComp 1 0 1 (Input1(1, None)) "A"
            let b = makeComp 2 1 0 (Output 1) "B"
            let straight = { conn a 0 b 0 with Vertices = [ 0., 0., false; 50., 0., false; 100., 0., false ] }
            let detour = { conn a 0 b 0 with Vertices = [ 0., 0., false; 50., 80., false; 100., 0., false ] }
            Expect.isFalse (CanvasExtractor.compareConns 100. [ straight ] [ detour ])
                "a wire that has moved is a change"
            Expect.isTrue (CanvasExtractor.compareConns 100. [ straight ] [ straight ])
                "and one that has not is not"
        }

        // The offset is what lets a translated circuit compare equal. It used to be read off the
        // FIRST pair, so one connection with no vertices at the head of the list meant no offset
        // for the whole sheet - and a moved circuit then compared as changed.
        test "a translated circuit compares equal even when the first connection has no vertices" {
            let a = makeComp 1 0 1 (Input1(1, None)) "A"
            let b = makeComp 2 1 0 (Output 1) "B"
            let c = makeComp 3 1 0 (Output 1) "C"
            let shift dx (x, y, m) = (x + dx, y, m)
            let bare = conn a 0 b 0
            let routed = { conn a 0 c 0 with Vertices = [ 0., 200., false; 50., 200., false; 100., 200., false ] }
            let moved = { routed with Vertices = routed.Vertices |> List.map (shift 40.) }
            Expect.isTrue (CanvasExtractor.compareConns 100. [ bare; routed ] [ bare; moved ])
                "the offset is taken from the first pair that both give one"
        }
    ]
