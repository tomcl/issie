/// An Input's default value is part of the design (issue #715). It is what the input holds at cycle
/// 0 of every simulation, and in the waveform simulator, whose inputs nothing else sets, what it
/// holds for all time. These tests pin that down for every way a simulation is built - in the
/// renderer with and without wave tables, and in the .NET sidecar, which builds through the same
/// function and is what the waveform simulator reads by default - and that a changed default is a
/// design change, so the step simulator's Refresh notices it.
module InputDefaults

open Expecto
open CommonTypes
open SimGraphTypes
open SimTypes
open CanvasBuilder

let private arraySize = 40

/// IN (8 bits, default 0x5A) drives a register and a NOT gate, each to an Output.
let private defaulted = 90I // 0x5A
let private input = makeComp 1 0 1 (Input1(8, Some defaulted)) "IN"
let private reg = makeComp 2 1 1 (Register 8) "REG"
let private regOut = makeComp 3 1 0 (Output 8) "Q"
let private notGate = makeComp 4 1 1 (NbitsNot 8) "INV"
let private notOut = makeComp 5 1 0 (Output 8) "NQ"

let private sequentialSheet =
    makeLdc
        "defaults"
        None
        ([ input; reg; regOut; notGate; notOut ],
         [ conn input 0 reg 0; conn reg 0 regOut 0; conn input 0 notGate 0; conn notGate 0 notOut 0 ])

let private build waveTables (ldc: LoadedComponent) =
    match Simulator.startCircuitSimulationWith waveTables arraySize ldc.Name ldc.CanvasState [ ldc ] with
    | Ok simData -> simData
    | Error e -> failtest $"simulation build failed: %A{e.ErrType}"

/// The value on output 0 of a top-level component at a cycle still in the buffer.
let private valueAt (fs: FastSimulation) (comp: Component) (tick: int) =
    match FastExtract.extractFastSimulationOutput fs tick (comp.Id, []) (OutputPortNumber 0) with
    | IData fd -> fd.GetBigInt
    | IAlg _ -> failtest "algebraic value"

/// What the sequential sheet must show at each cycle when its input is left at its default.
let private expectSequential (read: Component -> int -> bigint) (lastCycle: int) (where: string) =
    for cycle in 0 .. lastCycle do
        Expect.equal (read input cycle) defaulted $"{where}: IN at cycle {cycle} is its default"
        Expect.equal (read notGate cycle) (255I - defaulted) $"{where}: INV at cycle {cycle} follows the default"
        // a register shows its reset value at cycle 0 and what it was given from then on
        let regExpected = if cycle = 0 then 0I else defaulted
        Expect.equal (read reg cycle) regExpected $"{where}: REG at cycle {cycle}"

let tests =
    testList "InputDefaults" [

        test "a renderer build starts every input at its default, with or without wave tables" {
            [ WithWaveTables, "with wave tables"; NoWaveTables, "without wave tables" ]
            |> List.iter (fun (waveTables, name) ->
                let simData = build waveTables sequentialSheet
                FastRun.runFastSimulation None 5 simData.FastSim |> ignore
                expectSequential (valueAt simData.FastSim) 5 name)
        }

        test "the .NET sidecar's build starts every input at its default" {
            // the path the waveform simulator reads by default, and the one that showed every
            // input at 0: its build never had the defaults applied
            let design = CanvasExtractor.simpleDesignOfLoadedComponents [ sequentialSheet ]
            let buildReply = Issie.Sidecar.SimSession.build design 250
            Expect.isFalse (buildReply.Contains "error") $"build failed: {buildReply}"
            let epoch = Issie.Sidecar.SimSession.currentEpoch ()
            Issie.Sidecar.SimSession.run epoch 5 0 |> ignore

            let u32s (values: int list) =
                values |> List.collect (System.BitConverter.GetBytes >> Array.toList) |> Array.ofList

            /// cycles 0..5 of one top-level component's output 0, read as the viewer reads them
            let samples (comp: Component) =
                let (ComponentId cid) = comp.Id
                match Issie.Sidecar.SimSession.read epoch (u32s [ 0; 1; 6; 1; cid; 0; 0 ]) with
                | Error e -> failtest $"read of {comp.Label} failed: {e}"
                | Ok reply ->
                    let wordsPerSample = int (System.BitConverter.ToUInt32(reply, 8))
                    Expect.equal wordsPerSample 1 "an 8-bit signal is one word a sample"
                    [ for cycle in 0..5 -> bigint (System.BitConverter.ToUInt32(reply, 16 + 4 * cycle)) ]

            let byComp = [ input; reg; notGate ] |> List.map (fun c -> c.Id, samples c) |> Map.ofList
            Issie.Sidecar.SimSession.endSession epoch |> ignore
            expectSequential (fun comp cycle -> byComp[comp.Id][cycle]) 5 "sidecar"
        }

        test "a purely combinational design starts at its defaults" {
            let ldc =
                makeLdc "comb" None ([ input; notGate; notOut ], [ conn input 0 notGate 0; conn notGate 0 notOut 0 ])
            let simData = build WithWaveTables ldc
            Expect.isFalse simData.IsSynchronous "the design has no clocked component"
            Expect.equal (valueAt simData.FastSim notGate 0) (255I - defaulted) "INV follows the default"
        }

        test "a default wider than 32 bits is applied whole" {
            let wide = (1I <<< 37) + 305419896I
            let wideIn = makeComp 1 0 1 (Input1(40, Some wide)) "W"
            let wideOut = makeComp 2 1 0 (Output 40) "WO"
            let simData = build WithWaveTables (makeLdc "wide" None ([ wideIn; wideOut ], [ conn wideIn 0 wideOut 0 ]))
            Expect.equal (valueAt simData.FastSim wideIn 0) wide "the whole 40-bit default"
        }

        test "a restart puts every input back at its default, an input with none at 0" {
            // A restart happens when the step simulator asks for a cycle that has left the
            // circular buffer. Slot 0 then holds a LATER cycle, and an input with no default used
            // to keep that cycle's value instead of going back to 0.
            let noDefault = makeComp 1 0 1 (Input1(8, None)) "A"
            let withDefault = makeComp 2 0 1 (Input1(8, Some 3I)) "B"
            let outA = makeComp 3 1 0 (Output 8) "OA"
            let outB = makeComp 4 1 0 (Output 8) "OB"
            let ldc =
                makeLdc "restart" None ([ noDefault; withDefault; outA; outB ], [ conn noDefault 0 outA 0; conn withDefault 0 outB 0 ])
            let simData = build WithWaveTables ldc
            let fs = simData.FastSim
            [ noDefault; withDefault ]
            |> List.iter (fun comp ->
                FastExtract.changeInput comp.Id (IData(NumberHelpers.convertBigintToFastData 8 7I)) 0 fs)
            FastRun.runFastSimulation None 100 fs |> ignore
            Expect.equal (valueAt fs noDefault 100) 7I "the value set at cycle 0 is carried forward"

            FastRun.runFastSimulation None 0 fs |> ignore
            Expect.equal fs.ClockTick 0 "going back past the buffer restarts"
            Expect.equal (valueAt fs noDefault 0) 0I "an input with no default restarts at 0"
            Expect.equal (valueAt fs withDefault 0) 3I "an input with a default restarts at it"
        }

        test "a changed default is a design change to the step simulator" {
            let withDefault (d: bigint) =
                let comp = makeComp 1 0 1 (Input1(8, Some d)) "IN"
                makeLdc "sheet" None ([ comp; notGate; notOut ], [ conn comp 0 notGate 0; conn notGate 0 notOut 0 ])
            let cache = { Simulator.simCacheInit () with StoredState = [ withDefault 1I ] }
            Expect.isTrue (Simulator.storedstateisEqual cache [ withDefault 1I ]) "the same default is the same design"
            Expect.isFalse (Simulator.storedstateisEqual cache [ withDefault 2I ]) "a different default is a different design"
        }
    ]
