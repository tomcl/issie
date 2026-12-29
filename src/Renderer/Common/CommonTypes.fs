(*
These are types used throughout the application
*)

module CommonTypes

module Constants =
    let equalityCheckTolerance = 0.0001
    let labelPosTolerance = 0.00001
    /// Max width of an Issie bus. There is no real need for any restriction,
    /// since all code is bigint based, but this is a reasonable limit.
    /// There are performance & UI issues for very large busses.
    ///
    /// Here rather than in NumberHelpers, which is compiled after ComponentSlots: the bound a
    /// width must satisfy is part of what a slot IS, and ComponentSlots.constraintsFor is where
    /// that now lives. NumberHelpers.Constants.maxIssieBusWidth aliases this one.
    let maxIssieBusWidth = 16384
    /// The most copies an array component may have: see ArrayElaborate.Constants.maxArrayCopies,
    /// which aliases this one. Here because the design-time checks of every copy, in
    /// ComponentSlots, are compiled before ArrayElaborate.
    let maxArrayCopies = 1024


open Fable.Core               
open Optics
#if FABLE_COMPILER
open Thoth.Json
#else
open Thoth.Json.Net
#endif

/// Position on SVG canvas
/// Positions can be added, subtracted, scaled using overloaded +,-, *  operators
/// currently these custom operators are not used in Issie - they should be!
type XYPos =
    {
        X : float
        Y : float
    }

    static member inline zero: XYPos = {X=0.; Y=0.}
    
    /// allowed tolerance when comparing positions with floating point errors for equality
    static member inline epsilon = 0.0000001
    
    /// Add postions as vectors (overlaoded operator)
    static member inline ( + ) (left: XYPos, right: XYPos) =
        { X = left.X + right.X; Y = left.Y + right.Y }
    
    /// Subtract positions as vectors (overloaded operator)
    static member inline ( - ) (left: XYPos, right: XYPos) =
        { X = left.X - right.X; Y = left.Y - right.Y }
    
    /// Scale a position by a number (overloaded operator).
    static member inline ( * ) (pos: XYPos, scaleFactor: float) =
        { X = pos.X*scaleFactor; Y = pos.Y * scaleFactor }
    
    /// Compare positions as vectors. Comparison is approximate so 
    /// it will work even with floating point errors. New infix operator.
    static member inline ( =~ ) (left: XYPos, right: XYPos) =
        abs (left.X - right.X) <= XYPos.epsilon && abs (left.Y - right.Y) <= XYPos.epsilon
    
let inline euclideanDistance (pos1: XYPos) (pos2:XYPos) = 
    let vec = pos1 - pos2
    sqrt(vec.X**2 + vec.Y**2)
    
/// example use of comparison operator: note that F# type inference will not work without at least
/// one of the two operator arguments having a known XYPos type.
let private testXYPosComparison a  (b:XYPos) = 
    a =~ b

/// display XYPos as string nicely for debugging
let pXY ({X=x;Y=y}:XYPos) =
    if max (abs x) (abs y) > 20. then
        $"(%.0f{x},%.0f{y})"
    else
        $"(%.2f{x},%.2f{y})" 


//==========================================//
// Canvas state mapped to f# data structure //
//==========================================//

/// Specify the type of a port in a Component.
type PortType = Input | Output

(*
Note on Ports. Ports are used throughout Issie to represent I/Os of components.
Because a design sheet can be instantiated as a component they can also represent I/Os of a sheet.

1. Port records are used on both connections and components, a connection
    source or target port will have port Id matching that of the port on the
    component it connects to. All ports also specify the componentId of the
    component they are on (HostID).
2. Port records on connections do NOT have port numbers, note this means that connection ports
    cannot be the same as the corresponding component port.
3. Port numbers on components are contiguous from 0 separtely for input
    and output ports.
4. Port numbers must match with the index of the port in the corresponding component
    InputPorts or OutputPorts list
5. For custom components port numbers match index of the port in InputPortNames,OutputPortNames
6. For symbols port numbers determine the vertical order in which ports are displayed.
7. Thus when changing the order of number of I/Os on a custom component port numbers can be changed
    as long as port lists and port name lists are similarly re-ordered.
8. In the simulation port numbers are not relevant for custom comps - connections match port names with the 
    sheet input or output component for the port
9. In the simulation port numbers matter for all other ports: the simulator defines operation based on them.
10.In model.Symbol ports are kept in a single global map, including port numbers. If port numbers are permuted on
    custom components the port numbers in this map must be changed. However this will normally happen since
    model.Symbol symbols and ports are changed at the same time by AddSymbol or deleteSymbol or LoadComponents
    messages.
*)


/// A component I/O.
///
/// Id (like any other Id) is a string generated with 32 random hex charactes,
/// so it is (practically) globally unique. These Ids are used 
/// to uniquely refer to ports and components. They are generated via uuid().
///
/// PortNumber is used to identify which port is which on a component, contiguous from 0
/// separately for inputs and outputs. See comments above type definition for details
///
/// HostId is the unique Id of the component where the port is. For example,
/// all three ports on the same And component will have the same HostId.
let componentIdEncoder (cid: ComponentId) =
    match cid with
    | ComponentId n -> Encode.int n

let componentIdDecoder: Decoder<ComponentId> =
    Decode.int |> Decode.map ComponentId


type Port = {
    Id : PortId
    // For example, an And would have input ports 0 and 1, and output port 0.
    // If the port is used in a Connection record as Source or Target, the Number is None. 
    PortNumber : int option
    PortType : PortType 
    HostId : ComponentId
}

    

// NB - this.Text() is not currently used.

/// This width is for wire displaying, >8 buswires displayed with 8px thickness. Actual size stored in Port type
type Width = One | Two | Three | Four | Five | Six | Seven | Eight
with
    member this.Text() = // the match statement is used for performance
        match this with
        | One -> "1px"
        | Two -> "2px"
        | Three -> "3px"
        | Four -> "4px"
        | Five -> "5px"
        | Six -> "6px"
        | Seven -> "7px"
        | Eight -> "8px"
            
            
/// Type to specify the origin of a custom component
type CCForm =
    |User
    /// A sheet materialised into the project from a shipped component library. The sheet is named
    /// L<n>_<CompName> so that it cannot clash with a user sheet, and that name is what the user
    /// sees on the canvas and in the waveform simulator; the library and component names are kept
    /// here so the catalogue can show the real name and the origin stays recoverable.
    /// Library sheets are hidden from the Sheets menu, and are reached only by asking to view one
    /// from an instance's right-click menu - which opens it read-only, and only until the project
    /// is closed (Model.OpenedLibrarySheets). They are otherwise ordinary sheets: parameter
    /// analysis, width inference and simulation all see them.
    |Library of LibName: string * CompName: string
    |ProtectedTopLevel
    |ProtectedSubSheet
    |Verilog of string


/// Name identifies the LoadedComponent used.
/// The labels define legends on symbol designating inputs or outputs: and are the names of the Input or Output components of the CC sheet.
/// Label strings are unique per CustomComponent.
/// Label position in list determines inputPortNumber or outputPortNumber of label.
/// Multiple CustomComponent instances are differentiated by Component data.
type CustomComponentType = {
    Name: string
    // Tuples with (label * connection width).
    InputLabels: (string * int) list
    OutputLabels: (string * int) list
    Form : CCForm option
    ParameterBindings: ParameterTypes.ParamBindings option
    Description : string option
}

/// Note that any memory addresses which have not been explicitly set when printing
/// out memory data.
type Memory = {
    // How many bits the address should have.
    // The memory will have 2^AddressWidth memory locations.
    AddressWidth : int 
    // How wide each memory word should be, in bits.
    WordWidth : int
    /// Sparse representation: elements not in Map are assumed zero
    Data : Map<bigint,bigint>
}

   
type InitMemData = 
    | FromData // old method (from data field)
    | FromFile of string // FromFile fName => read a file fName.ram for data
    | ToFile of string // ToFile fName => write data to a file fName.ram
    | ToFileBadName of string // as ToFile but the name does not validate
    | UnsignedMultiplier
    | SignedMultiplier


type Memory1 = {
/// Is the data initialised from a file name.ram in the project directory, or some other way?
Init: InitMemData
/// How many bits the address should have.
/// The memory will have 2^AddressWidth memory locations.
AddressWidth : int 
/// How wide each memory word should be, in bits.
WordWidth : int
/// Sparse represnetation: addresses not in map contain zero
Data : Map<bigint,bigint>
/// Comments written against locations in a .ram file, as "0 10 // what this word is for".
/// Addresses with no comment are absent. Optional so that designs saved before comments
/// existed still load: a missing field reads back as None.
Comments : Map<bigint,string> option
}

    
type ShiftComponentType =
    |LSL
    |LSR
    |ASR

/// Number of bits needed on a shifter's SHIFT input to express every shift
/// amount 0 .. busWidth-1. Must be recomputed whenever the bus width changes.
///
/// This is ceil(log2 busWidth), clamped to 1 so that a one-bit bus still has a shift input. It
/// used to count the bits of busWidth-1 itself; ParameterTypes.clog2 is the same count, exported
/// because `clog2` in a parameter expression must mean exactly what the SHIFT input does. The one
/// difference is at busWidth <= 0, where counting the bits of -1 shifted for ever.
let shifterWidthFor (busWidth: int) =
    max 1 (int (ParameterTypes.clog2 (bigint busWidth)))

[<StringEnum>]
type GateComponentType =
    | And
    | Or
    | Xor
    | Nand
    | Nor
    | Xnor

/// Option of this qualifies NBitsXOr to allow many different components
/// None => Xor
/// TODO to reduce technical debt: 
///     Rename NbitsXor as NBitsCustom, put all the Nbits ops into this D.U.
///     Change catalog entries for all NBits ops to use NBitsCustom, alter load to remain compatibility.
type NBitsArithmetic =
    | Multiply
    //Divide   uncomment or add new cases to implement additional N bit operations. (match warnings will show what must be added)
    //Modulo
    
// Each case contains the data needed to define a digital component of given Type
// Used to read .dgm files, which may contain legacy ComponentType D.U. cases no longer used
// Any NEW case added here must also be added (with identical from) to JSONComponentType
// Cases DELETED here, should be kept in JSONComponentType, with a conversion added to convert the
// deleted case into a case here which still exists.
type ComponentType =
    // Legacy component: to be deleted
    | Input1 of BusWidth: int * DefaultValue: bigint option
    | Output of BusWidth: int
    | Viewer of BusWidth: int
    | IOLabel
    | NotConnected
    | BusCompare1 of BusWidth: int * CompareValue: bigint * DialogTextValue: string
    | BusSelection of OutputWidth: int * OutputLSBit: int
    | Constant1 of Width: int * ConstValue: bigint * DialogTextValue: string
    | Not | Decode4
    | GateN of GateType: GateComponentType * NumInputs: int
    | Mux2 | Mux4 | Mux8 | Demux2 | Demux4 | Demux8
    | NbitsAdder of BusWidth: int | NbitsAdderNoCin of BusWidth: int 
    | NbitsAdderNoCout of BusWidth: int | NbitsAdderNoCinCout of BusWidth: int 
    | NbitsXor of BusWidth:int * ArithmeticOp: NBitsArithmetic option
    | NbitsAnd of BusWidth: int 
    | NbitsNot of BusWidth: int
    | NbitsOr of BusWidth: int | NbitSpreader of BusWidth: int
    | Custom of CustomComponentType // schematic sheet used as component
    | MergeWires | SplitWire of BusWidth: int // int is bus width
    | MergeN of NumInputs: int
    | SplitN of NumInputs: int * OutputWdiths: int list * OutputLSBits: int list
    // DFFE is a DFF with an enable signal.
    // No initial state for DFF or Register? Default 0.
    | DFF | DFFE | Register of BusWidth: int | RegisterE of BusWidth: int
    | Counter of BusWidth:int | CounterNoLoad of BusWidth:int
    | CounterNoEnable of BusWidth:int | CounterNoEnableLoad of BusWidth:int
    | AsyncROM1 of Memory1 | ROM1 of Memory1 | RAM1 of Memory1 | AsyncRAM1 of Memory1
    // legacy components - to be deleted
    | AsyncROM of Memory | ROM of Memory | RAM of Memory
    | Shift of BusWidth: int * ShifterWidth: int * ShiftType: ShiftComponentType
    // legacy cases to be deleted?
    | BusCompare of BusWidth: int * CompareValue: bigint
    | Input of BusWidth: int
    | Constant of Width: int * ConstValue: bigint
    //-------------------------------------------------------------------------------------------//
    // The IO of an ARRAY DESIGN SHEET - see CommonTypes.ArrayInfo. Such a sheet's hardware is
    // EndValue+1 copies of what is drawn on it, and these say how the copies join to each other and
    // to the outside. They are legal ONLY on an array sheet, and an array sheet is the only place
    // they may be placed - CanvasStateAnalyser refuses either way round.
    //
    // Two ordinary components have an array reading on such a sheet and are unchanged by it: an
    // Input1 is driven to EVERY copy, and an Output gives one port per copy.
    //
    // None of them reaches the simulator. ArrayExpand rewrites them away when it expands the sheet,
    // before any graph is built - which is why the evaluators, Verilog and the truth table have
    // nothing to say about them.
    //
    // Appended rather than grouped with the other IO components because a saved file keys a DU case
    // by its NAME (SimpleJson/Json.Converter.fs), and appending is the shape that has been checked.
    //-------------------------------------------------------------------------------------------//
    /// One value per copy of an array sheet, concatenated into a single bus on the sheet's outline:
    /// one output of width copies*BusWidth, with copy 0 in the least significant bits.
    | BusOut of BusWidth: int
    /// One value per copy of an array sheet, read back through a multiplexer. It puts a pair of
    /// ports on the sheet: a select input of clog2(copies) bits, and an output as wide as this.
    /// A select naming no copy - possible when the copy count is not a power of two - gives 0.
    | MuxOut of BusWidth: int
    /// Publishes this copy's value on channel Num of the channel named by the component's label.
    /// A JoinOut and a JoinIn with the same label and the same Num are one wire between two copies;
    /// a JoinOut no copy's JoinIn matches becomes an output on the sheet's outline.
    | JoinOut of BusWidth: int * Num: int
    /// Takes this copy's value from channel Num of the channel named by the component's label.
    /// A JoinIn no copy's JoinOut matches becomes an input on the sheet's outline.
    | JoinIn of BusWidth: int * Num: int
    //-------------------------------------------------------------------------------------------//
    // Created ONLY by expanding an array design sheet, and legal nowhere else - not in the
    // catalogue, not drawn, and refused by CanvasStateAnalyser on any sheet at all. They exist so
    // that an array's glue is one component per BusOut and one per mux, rather than a tree of
    // MergeN bounded at 19 inputs and a tree of Mux2.
    //
    // Neither carries a width, as MergeN does not: width inference requires the inputs to agree
    // and works the rest out. "Any fixed number of inputs, all of one width" is the whole of what
    // makes these different from the components Issie already has.
    //-------------------------------------------------------------------------------------------//
    /// NumInputs inputs, all of one width, concatenated: input 0 in the least significant bits,
    /// so the output is NumInputs times the width they share.
    | ArrayMerge of NumInputs: int
    /// NumInputs data inputs, all of one width, on ports 0 .. NumInputs-1, and a select input on
    /// port NumInputs of width max(clog2 NumInputs, 1) - the select LAST, as Mux2's is. The output
    /// is the selected input, and a select value at or above NumInputs gives 0.
    | ArrayMux of NumInputs: int




/// Active pattern which matches 2-input gate component types.
/// NB - NOT gates are not included here.
let (|IsBinaryGate|NotBinaryGate|) cType =
    match cType with
        | GateN (_, n) when n = 2 -> IsBinaryGate
        | _ -> NotBinaryGate
    
let inline isNegated gateType =
    match gateType with
    | Nand | Nor | Xnor -> true
    | And | Or | Xor -> false
    
let (|IsGate|NoGate|) cType =
    match cType with
    | GateN _ -> IsGate
    | _ -> NoGate

/// get memory component type constructor
/// NB only works with new-style memory components
let getMemType (cType: ComponentType) =
    match cType with
    | RAM1 _ -> RAM1
    | AsyncRAM1 _ -> AsyncRAM1
    | ROM1 _ -> ROM1
    | AsyncROM1 _ -> AsyncROM1
    | _ -> failwithf $"Can't get memory type from {cType}"

let (|Memory|_|) (typ:ComponentType) =
    match typ with
    | RAM1 mem 
    | AsyncRAM1 mem
    | ROM1 mem
    | AsyncROM1 mem -> Some mem
    | _ -> None

let (|MemoryAndType|_|) (typ:ComponentType) =
    match typ with
    | RAM1 mem -> Some(RAM1, mem)
    | AsyncRAM1 mem -> Some(AsyncRAM1,mem)
    | ROM1 mem -> Some(ROM1, mem)
    | AsyncROM1 mem -> Some(AsyncROM1, mem)
    | _ -> None


// --------------- Types needed for symbol ---------------- //
/// Represents the rotation of a symbol in degrees, Degree0 is the default symbol rotation.
/// Angle is anticlockwise
   
type Rotation = | Degree0 | Degree90 | Degree180 | Degree270
    
/// Stores the rotation and the flip of the symbol, flipped false by default
type STransform = {Rotation: Rotation; flipped: bool}
    
/// Represents the sides of a component

type Edge =
    | Top
    | Bottom
    | Left
    | Right
        
    /// HLP23: AUTHOR dgs119
    member this.Opposite =
        match this with
        | Top -> Bottom
        | Bottom -> Top
        | Left -> Right
        | _ -> Left

/// Holds possible directions to sort ports.
/// HLP23: AUTHOR dgs119
    
type Direction =
    | Clockwise
    | AntiClockwise

    member this.Opposite =
        match this with
        | Clockwise -> AntiClockwise
        | _ -> Clockwise

type BoundingBox = {
    /// Top left corner of the bounding box
    TopLeft: XYPos
    /// Width
    W: float
    /// Height
    H: float
}
    with member this.Centre() = this.TopLeft + {X=this.W/2.; Y=this.H/2.}


let topLeft_ = Lens.create (fun a -> a.TopLeft) (fun s a -> {a with TopLeft = s})

[<StringEnum>]
type ScaleAdjustment =
    | Horizontal
    | Vertical
    
type SymbolInfo = {
    LabelBoundingBox: BoundingBox option
    LabelRotation: Rotation option
    STransform: STransform
    ReversedInputPorts: bool option
    PortOrientation: Map<PortId, Edge>
    PortOrder: Map<Edge, PortId list>
    HScale: float option
    VScale: float option
}



let portOrder_ = Lens.create (fun c -> c.PortOrder) (fun n c -> {c with PortOrder = n})
let portOrientation_ = Lens.create (fun c -> c.PortOrientation) (fun n c -> {c with PortOrientation = n})


let getSTransformWithDefault (infoOpt: SymbolInfo option) =
    match infoOpt with
    | None ->{Rotation=Degree0; flipped=false}
    | Some inf -> inf.STransform

// ---------------------------------------------------------------------------------------------
// The Simple design types: the wire format for sending a design to the dotnet sidecar, before
// parameter resolution and simulation-graph expansion. Deliberately minimal and electrical-only:
// geometry is gone, ports exist only as numbers on connection endpoints, and ids are the dense
// whole-design integers the id reducer (Helpers.RegenerateIds.reduceLoadedComponents) produces -
// so the receiving side can use them as array indices. These types are the CONTRACT, not the
// .NET simulator's working types: that side derives whatever richer structures it wants.
//
// Everything here must stay within what SimpleJsonDotNet.tryDeserialise can read back from the
// vendored SimpleJson encoding: records, DU cases, option, list, bigint, Map (structural keys
// included). No tuples, no floats, no int64/Guid/Set - SimpleDesignTests pins this.
// ---------------------------------------------------------------------------------------------

/// Reduced version of Component: id, type and label are all a simulation needs. A custom
/// component's port names and instance parameter bindings ride inside TypeS
/// (CustomComponentType.InputLabels/OutputLabels/ParameterBindings), where port number n is by
/// definition index n of the label list - so port names are never duplicated here.
/// The array settings of an ARRAY COMPONENT; absent on an ordinary sheet.
///
/// An array component is a sheet whose hardware is `Copies` copies of what is drawn on it, one per
/// value of the loop variable. What joins the copies to each other and to the outside is the array
/// IO components - see ComponentType's BusOut, MuxOut, JoinOut and JoinIn.
///
/// Copies is a plain integer and deliberately NOT a parameter expression. It fixes how many copies
/// there are, and so fixes the ports of every instance of this sheet: an array component has ONE
/// signature per set of bindings, exactly as any other sheet does. Making it an expression would
/// make a sheet's port LIST depend on who instantiated it, which nothing else in Issie has to cope
/// with. Widths remain parameterisable as they are everywhere else.
type ArrayInfo = {
    /// The name of the loop variable, which takes the values 0 .. Copies-1, one per copy.
    ///
    /// NOT a declared property of this sheet: it is declared here, it has a value only inside a
    /// copy, and no instance may bind it - so it is absent from DefaultBindings and every part of
    /// the parameter system that walks a sheet's declared properties ignores it without being
    /// asked to. It IS in scope in the slot expressions of components on this sheet, which is what
    /// makes one copy differ from the next; but not in a slot that sets a width, since every copy
    /// must have the same ports, and in a join's number it is the only name allowed.
    LoopParam: ParameterTypes.ParamName
    /// How many copies of the sheet the component is. At least 1.
    ///
    /// The number of COPIES rather than the last value of the loop variable, which is the same
    /// number minus one: the box that sets it says "copies", and storing what the box says is what
    /// stops the two drifting by one.
    Copies: int
}

/// Lenses for ArrayInfo
let loopParam_ = Lens.create (fun a -> a.LoopParam) (fun s a -> {a with LoopParam = s})
let copies_ = Lens.create (fun a -> a.Copies) (fun s a -> {a with Copies = s})

/// How many copies an array component has.
let copiesOfArray (info: ArrayInfo) = info.Copies

type SimpleComponent = {
    /// the reduced id, parsed to int
    CompId : int
    TypeS : ComponentType
    Label : string
}

/// Reduced version of Connection: two endpoints, each a component id and a port NUMBER
/// (output-side number at the source, input-side number at the destination).
type SimpleConnection = {
    /// reduced connection id, kept so results and errors can be mapped back
    ConnId : int
    SrcComp : int
    SrcPort : int
    DestComp : int
    DestPort : int
}

/// One sheet of a design. Sheet IO *order* is not carried (in Issie it derives from component
/// geometry, which is gone): the receiving side recovers ordering from any instance's TypeS
/// labels, and the top sheet needs none.
type SimpleSheet = {
    /// how Custom instances on other sheets name this one
    SheetName: string
    Components : SimpleComponent list
    Connections : SimpleConnection list
    /// the sheet's parameter declarations - LCParameterSlots.DefaultBindings
    DefaultBindings : ParameterTypes.ParamDefinitions
    /// the sheet's parameterised slots - LCParameterSlots.ParamSlots, with every
    /// ParamSlot.CompId being a reduced-int string, so int slot.CompId matches CompId above
    ParamSlots : ParameterTypes.ComponentSlotExpr
}

// NB there is deliberately no ArrayInfo here. A design crosses this boundary already EXPANDED -
// see Simulator.designForSidecar - so every sheet on the wire is an ordinary one, and the process
// at the far end needs to know nothing about array components. Adding it back would let an
// unexpanded design cross, which puts a second expansion at the far end; the two would then have
// to mint the same ids for everything they make, and SimSetInputs names a component by id.

/// A whole design: the sheets and which one is the top.
type SimpleDesign = {
    TopSheet : string
    Sheets : SimpleSheet list
}


/// JSComponent mapped to F# record.
/// Id uniquely identifies the component within a sheet.
/// Label is optional descriptor displayed on schematic.
type Component = {
    Id : ComponentId
    Type : ComponentType
    /// All components have a label that may be empty: label is not unique
    Label : string 
    // position on this list determines inputPortNumber
    InputPorts : Port list 
    /// position in this list determines OutputPortNumber
    OutputPorts : Port list 
    X : float
    Y : float
    /// Height
    H : float
    /// Width
    W : float
    /// Field used only when sheet is saved from Draw Block: Symbol info is copied here
    /// This field is not uptodate when symbol is being edited in Draw Block
    SymbolInfo : SymbolInfo option
    /// Information about parameter expressions that may override conponent slot values
    SlotInfo : ParameterTypes.ComponentSlotExpr option
}

with
    member this.getPort (portId: PortId) =
        List.tryFind (fun (port: Port) -> port.Id = portId) (this.InputPorts @ this.OutputPorts)

    /// Equality function for components, includes all geometry except component position
    member c1.isSame(c2: Component) =
        c1.Id = c2.Id && c1.Type = c2.Type && c1.Label = c2.Label && c1.SlotInfo = c2.SlotInfo &&
        c1.InputPorts = c2.InputPorts && c1.OutputPorts = c2.OutputPorts &&
        match c1.SymbolInfo,  c2.SymbolInfo with
        | Some s1, Some s2->
            let dx = c1.X - c2.X
            let dy = c1.Y - c2.Y
            // check if label positions are equal
            let labelPosEq =
                match s1.LabelBoundingBox, s2.LabelBoundingBox with
                | Some l1, Some l2 -> (l1.TopLeft.X - l2.TopLeft.X - dx)**2. + (l1.TopLeft.Y - l2.TopLeft.Y - dy)**2. < Constants.labelPosTolerance
                | None, None -> true
                | _ -> false
            s1.HScale = s2.HScale && s1.VScale = s2.VScale && s1.LabelRotation = s2.LabelRotation &&
            s1.PortOrder = s2.PortOrder &&
            s1.PortOrientation = s2.PortOrientation && s1.ReversedInputPorts = s2.ReversedInputPorts &&
            labelPosEq
        | None, None -> true
        | _ -> false

     
     
let type_ = Lens.create (fun c -> c.Type) (fun n c -> {c with Type = n})
let inputPorts_ = Lens.create (fun c -> c.InputPorts) (fun n c -> {c with InputPorts = n})
let outputPorts_ = Lens.create (fun c -> c.OutputPorts) (fun n c -> {c with OutputPorts = n})
let h_ = Lens.create (fun c -> c.H) (fun n c -> {c with H= n})
let w_ = Lens.create (fun c -> c.W) (fun n c -> {c with W= n})
let slotInfo_ = Lens.create (fun c -> c.SlotInfo) (fun n c -> {c with SlotInfo = n})


/// JSConnection mapped to F# record.
/// Id uniquely identifies connection globally and is used by library.
type Connection = {
    Id : ConnectionId
    Source : Port
    Target : Port
    Vertices : (float * float * bool) list
}

/// F# data describing the contents of a single schematic sheet.
type CanvasState = Component list * Connection list

    

/// reduced version of CanvasState for electrical comparison, all geometry removed, components ordered
type ReducedCanvasState = | ReducedCanvasState of CanvasState

let unreduced (ReducedCanvasState(rComps,rConns)) = rComps,rConns



//===================================================================================================//
//                                         LEGACY TYPES                                              //
//===================================================================================================//

//------------------------START of ComponentType Conversion------------------------------------------//
//------------------------Used when component efinitions are upgraded

module JSONComponent =

    /// Used only to read/write .dgm files, which may contain legacy ComponentType D.U. cases no longer used
    /// Any NEW case added to ComponentType must also be added here
    /// Cases DELETED from ComponentType should remain here, with a conversion added.
    type ComponentType =
        // Legacy component: to be deleted
        //-----The cases here must be identical, and same order, as the main ComponentType (just copy the code!)----//
        // This allows unboxing to implement JSONComponent.Component <--> Component type conversion
        | Input1 of BusWidth: int * DefaultValue: bigint option
        | Output of BusWidth: int
        | Viewer of BusWidth: int
        | IOLabel
        | NotConnected
        | BusCompare1 of BusWidth: int * CompareValue: bigint * DialogTextValue: string
        | BusSelection of OutputWidth: int * OutputLSBit: int
        | Constant1 of Width: int * ConstValue: bigint * DialogTextValue: string
        | Not | And | Or | Xor | Nand | Nor | Xnor | Decode4
        | GateN of GateType: GateComponentType * NumInputs: int
        | Mux2 | Mux4 | Mux8 | Demux2 | Demux4 | Demux8
        | NbitsAdder of BusWidth: int | NbitsAdderNoCin of BusWidth: int 
        | NbitsAdderNoCout of BusWidth: int | NbitsAdderNoCinCout of BusWidth: int 
        | NbitsXor of BusWidth:int * ArithmeticOp: NBitsArithmetic option
        | NbitsAnd of BusWidth: int 
        | NbitsNot of BusWidth: int
        | NbitsOr of BusWidth: int | NbitSpreader of BusWidth: int
        | Custom of CustomComponentType // schematic sheet used as component
        | MergeWires | SplitWire of BusWidth: int // int is bus width
        | MergeN of NumInputs: int
        | SplitN of NumInputs: int * OutputWdiths: int list * OutputLSBits: int list
        // DFFE is a DFF with an enable signal.
        // No initial state for DFF or Register? Default 0.
        | DFF | DFFE | Register of BusWidth: int | RegisterE of BusWidth: int
        | Counter of BusWidth:int | CounterNoLoad of BusWidth:int
        | CounterNoEnable of BusWidth:int | CounterNoEnableLoad of BusWidth:int
        | AsyncROM1 of Memory1 | ROM1 of Memory1 | RAM1 of Memory1 | AsyncRAM1 of Memory1
        // legacy components - to be deleted
        | AsyncROM of Memory | ROM of Memory | RAM of Memory
        | Shift of BusWidth: int * ShifterWidth: int * ShiftType: ShiftComponentType
        //---------------Legacy cases not in the Issie ComponentType here-------------------//
        | BusCompare of BusWidth: int * CompareValue: bigint
        | Input of BusWidth: int
        | Constant of Width: int * ConstValue: bigint
        //-----------------The IO of an array design sheet - see ComponentType--------------//
        | BusOut of BusWidth: int
        | MuxOut of BusWidth: int
        | JoinOut of BusWidth: int * Num: int
        | JoinIn of BusWidth: int * Num: int
        //---------Created only by expanding an array design sheet - see ComponentType---------//
        | ArrayMerge of NumInputs: int
        | ArrayMux of NumInputs: int



    /// The FILE form of a Port. Saved .dgm files hold ids as strings - uuids in old files,
    /// integers written as strings in new ones - while the in-memory types hold integers; the
    /// converters below are where one becomes the other. Field names match the in-memory type
    /// exactly, so the on-disk JSON is unchanged by the int move.
    type Port = {
        Id : string
        PortNumber : int option
        PortType : PortType
        HostId : string
    }

    /// The FILE form of SymbolInfo: port ids (map keys and PortOrder values) as strings.
    type SymbolInfo = {
        LabelBoundingBox: BoundingBox option
        LabelRotation: Rotation option
        STransform: STransform
        ReversedInputPorts: bool option
        PortOrientation: Map<string, Edge>
        PortOrder: Map<Edge, string list>
        HScale: float option
        VScale: float option
    }

    /// Like Component, but with legacy cases added to ComponentType
    /// Used only to read/write JSON versions of circuits
    type Component = {
        Id : string
        Type : ComponentType // This is JSONComponent.ComponentType!
        Label : string // All components have a label that may be empty.
        InputPorts : Port list // position on this list determines inputPortNumber
        OutputPorts : Port list // position in this lits determines OutputPortNumber
        SlotInfo : ParameterTypes.JSONParams.ComponentSlotExpr option
        X : float
        Y : float
        H : float
        W : float
        SymbolInfo : SymbolInfo option
    }

    /// The FILE form of a Connection: ids as strings.
    type Connection = {
        Id : string
        Source : Port
        Target : Port
        Vertices : (float * float * bool) list
    }

/// Transforms JSON components (parsed from JSON) to current components: legacy ComponentType
/// cases are upgraded, and the file's string ids become integers through the mapping functions
/// the loader supplies - which is where a uuid in an old file gets its integer allocated.
let convertFromJSONComponent (mapCompId: string -> ComponentId) (mapPortId: string -> PortId) (comp: JSONComponent.Component) : Component =
    let newType (ct: JSONComponent.ComponentType) : ComponentType = 
        match ct with
        | JSONComponent.ComponentType.Input1 (a,b) -> Input1 (a,b)
        | JSONComponent.ComponentType.Output x -> Output x
        | JSONComponent.ComponentType.Viewer x -> Viewer x
        | JSONComponent.ComponentType.IOLabel -> IOLabel
        | JSONComponent.ComponentType.NotConnected -> NotConnected
        | JSONComponent.ComponentType.BusCompare1 (a,b,c) -> BusCompare1 (a,b,c)
        | JSONComponent.ComponentType.BusSelection (a,b) -> BusSelection (a,b)
        | JSONComponent.ComponentType.Constant1 (a,b,c) -> Constant1 (a,b,c)
        | JSONComponent.ComponentType.Not -> Not
        | JSONComponent.ComponentType.And -> GateN (And, 2)
        | JSONComponent.ComponentType.Or -> GateN (Or, 2)
        | JSONComponent.ComponentType.Xor -> GateN (Xor, 2)
        | JSONComponent.ComponentType.Nand -> GateN (Nand, 2)
        | JSONComponent.ComponentType.Nor -> GateN (Nor, 2)
        | JSONComponent.ComponentType.Xnor -> GateN (Xnor, 2)
        | JSONComponent.ComponentType.GateN (gateType, n) -> GateN (gateType, n)
        | JSONComponent.ComponentType.Decode4 -> Decode4
        | JSONComponent.ComponentType.Mux2 -> Mux2
        | JSONComponent.ComponentType.Mux4 -> Mux4
        | JSONComponent.ComponentType.Mux8 -> Mux8
        | JSONComponent.ComponentType.Demux2 -> Demux2
        | JSONComponent.ComponentType.Demux4 -> Demux4
        | JSONComponent.ComponentType.Demux8 -> Demux8
        | JSONComponent.ComponentType.NbitsAdder x -> NbitsAdder x
        | JSONComponent.ComponentType.NbitsAdderNoCin x -> NbitsAdderNoCin x
        | JSONComponent.ComponentType.NbitsAdderNoCout x -> NbitsAdderNoCout x
        | JSONComponent.ComponentType.NbitsAdderNoCinCout x -> NbitsAdderNoCinCout x
        | JSONComponent.ComponentType.NbitsXor (a,b) -> NbitsXor (a,b)
        | JSONComponent.ComponentType.NbitsAnd x -> NbitsAnd x
        | JSONComponent.ComponentType.NbitsNot x -> NbitsNot x
        | JSONComponent.ComponentType.NbitsOr x -> NbitsOr x
        | JSONComponent.ComponentType.NbitSpreader x -> NbitSpreader x
        | JSONComponent.ComponentType.Custom x -> Custom x // schematic sheet used as component
        | JSONComponent.ComponentType.MergeWires -> MergeWires
        | JSONComponent.ComponentType.MergeN x -> MergeN x
        | JSONComponent.ComponentType.SplitWire x -> SplitWire x // int is bus width
        | JSONComponent.ComponentType.SplitN (a, b, c) -> SplitN (a, b, c)
        | JSONComponent.ComponentType.DFF -> DFF
        | JSONComponent.ComponentType.DFFE -> DFFE
        | JSONComponent.ComponentType.Register x -> Register x
        | JSONComponent.ComponentType.RegisterE x -> RegisterE x 
        | JSONComponent.ComponentType.Counter x -> Counter x
        | JSONComponent.ComponentType.CounterNoLoad x -> CounterNoLoad x
        | JSONComponent.ComponentType.CounterNoEnable x -> CounterNoEnable x
        | JSONComponent.ComponentType.CounterNoEnableLoad x -> CounterNoEnableLoad x
        | JSONComponent.ComponentType.AsyncROM1 x -> AsyncROM1 x
        | JSONComponent.ComponentType.ROM1 x -> ROM1 x
        | JSONComponent.ComponentType.RAM1 x -> RAM1 x
        | JSONComponent.ComponentType.AsyncRAM1 x -> AsyncRAM1 x
        // legacy components - to be deleted
        | JSONComponent.ComponentType.AsyncROM x -> AsyncROM x
        | JSONComponent.ComponentType.ROM x -> ROM x
        | JSONComponent.ComponentType.RAM x -> RAM x
        | JSONComponent.ComponentType.Shift (a,b,c) -> Shift (a,b,c)
        // the IO of an array design sheet
        | JSONComponent.ComponentType.BusOut w -> BusOut w
        | JSONComponent.ComponentType.MuxOut w -> MuxOut w
        | JSONComponent.ComponentType.JoinOut (w,n) -> JoinOut (w,n)
        | JSONComponent.ComponentType.JoinIn (w,n) -> JoinIn (w,n)
        | JSONComponent.ComponentType.ArrayMerge n -> ArrayMerge n
        | JSONComponent.ComponentType.ArrayMux n -> ArrayMux n
        //-----------------------Changes are made in these conversions---------------------------//
        | JSONComponent.Constant(w,v) -> Constant1(w,v,sprintf "%A" v)
        | JSONComponent.Input n -> Input1(n, None)
        | JSONComponent.BusCompare(w,v) -> BusCompare1(w,v, sprintf "%A" v)
    let newPort (port: JSONComponent.Port) : Port =
        { Id = mapPortId port.Id
          PortNumber = port.PortNumber
          PortType = port.PortType
          HostId = mapCompId port.HostId }

    let newSymbolInfo (info: JSONComponent.SymbolInfo) : SymbolInfo =
        { LabelBoundingBox = info.LabelBoundingBox
          LabelRotation = info.LabelRotation
          STransform = info.STransform
          ReversedInputPorts = info.ReversedInputPorts
          PortOrientation =
            info.PortOrientation |> Map.toList |> List.map (fun (id, edge) -> mapPortId id, edge) |> Map.ofList
          PortOrder = info.PortOrder |> Map.map (fun _ ids -> List.map mapPortId ids)
          HScale = info.HScale
          VScale = info.VScale }

    // explicit construction, not unbox: the records only share a JS runtime representation,
    // and this code also runs under dotnet where unboxing between them is an invalid cast
    { Id = mapCompId comp.Id
      Type = newType comp.Type
      Label = comp.Label
      InputPorts = List.map newPort comp.InputPorts
      OutputPorts = List.map newPort comp.OutputPorts
      SlotInfo = comp.SlotInfo |> Option.map (ParameterTypes.slotsOfJson mapCompId)
      X = comp.X
      Y = comp.Y
      H = comp.H
      W = comp.W
      SymbolInfo = Option.map newSymbolInfo comp.SymbolInfo }

/// A file connection to a live one, through the same id mappings.
let convertFromJSONConnection
    (mapConnId: string -> ConnectionId)
    (mapCompId: string -> ComponentId)
    (mapPortId: string -> PortId)
    (conn: JSONComponent.Connection)
    : Connection =
    let newPort (port: JSONComponent.Port) : Port =
        { Id = mapPortId port.Id
          PortNumber = port.PortNumber
          PortType = port.PortType
          HostId = mapCompId port.HostId }

    { Id = mapConnId conn.Id
      Source = newPort conn.Source
      Target = newPort conn.Target
      Vertices = conn.Vertices }

/// Transforms normal Components into JSON Components which can be saved.
/// This is always an identity transformation since the normal ComponentType
/// muts be strict subset of teh JSON ComponentType.
/// unboxing is ok here because we do not use equality in the conversion to JSON.
let convertToJSONComponent (comp: Component) : JSONComponent.Component =
    let newType =
        match comp.Type with
        | Input1 (a, b) -> JSONComponent.ComponentType.Input1 (a, b)
        | Output w -> JSONComponent.ComponentType.Output w
        | Viewer w -> JSONComponent.ComponentType.Viewer w
        | IOLabel -> JSONComponent.ComponentType.IOLabel
        | NotConnected -> JSONComponent.ComponentType.NotConnected
        | BusCompare1 (w, v, d) -> JSONComponent.ComponentType.BusCompare1 (w, v, d)
        | BusSelection (w, b) -> JSONComponent.ComponentType.BusSelection (w, b)
        | Constant1 (w, v, d) -> JSONComponent.ComponentType.Constant1 (w, v, d)
        | Not -> JSONComponent.ComponentType.Not
        | Decode4 -> JSONComponent.ComponentType.Decode4
        | GateN (t, n) -> JSONComponent.ComponentType.GateN (t, n)
        | Mux2 -> JSONComponent.ComponentType.Mux2
        | Mux4 -> JSONComponent.ComponentType.Mux4
        | Mux8 -> JSONComponent.ComponentType.Mux8
        | Demux2 -> JSONComponent.ComponentType.Demux2
        | Demux4 -> JSONComponent.ComponentType.Demux4
        | Demux8 -> JSONComponent.ComponentType.Demux8
        | NbitsAdder w -> JSONComponent.ComponentType.NbitsAdder w
        | NbitsAdderNoCin w -> JSONComponent.ComponentType.NbitsAdderNoCin w
        | NbitsAdderNoCout w -> JSONComponent.ComponentType.NbitsAdderNoCout w
        | NbitsAdderNoCinCout w -> JSONComponent.ComponentType.NbitsAdderNoCinCout w
        | NbitsXor (w, op) -> JSONComponent.ComponentType.NbitsXor (w, op)
        | NbitsAnd w -> JSONComponent.ComponentType.NbitsAnd w
        | NbitsNot w -> JSONComponent.ComponentType.NbitsNot w
        | NbitsOr w -> JSONComponent.ComponentType.NbitsOr w
        | NbitSpreader w -> JSONComponent.ComponentType.NbitSpreader w
        | Custom t -> JSONComponent.ComponentType.Custom t // schematic sheet used as component
        | MergeWires -> JSONComponent.ComponentType.MergeWires
        | MergeN x -> JSONComponent.ComponentType.MergeN x
        | SplitWire w -> JSONComponent.ComponentType.SplitWire w // int is bus width
        | SplitN (a, b, c) -> JSONComponent.ComponentType.SplitN (a, b, c)
        // DFFE is a DFF with an enable signal.
        // No initial state for DFF or Register? Default 0.
        | DFF -> JSONComponent.ComponentType.DFF
        | DFFE -> JSONComponent.ComponentType.DFFE
        | Register w -> JSONComponent.ComponentType.Register w
        | RegisterE w -> JSONComponent.ComponentType.RegisterE w
        | Counter w -> JSONComponent.ComponentType.Counter w
        | CounterNoLoad w -> JSONComponent.ComponentType.CounterNoLoad w
        | CounterNoEnable w -> JSONComponent.ComponentType.CounterNoEnable w
        | CounterNoEnableLoad w -> JSONComponent.ComponentType.CounterNoEnableLoad w
        | AsyncROM1 m -> JSONComponent.ComponentType.AsyncROM1 m
        | ROM1 m -> JSONComponent.ComponentType.ROM1 m
        | RAM1 m -> JSONComponent.ComponentType.RAM1 m
        | AsyncRAM1 m -> JSONComponent.ComponentType.AsyncRAM1 m
        // legacy components - to be deleted
        | AsyncROM m -> JSONComponent.ComponentType.AsyncROM m
        | ROM m -> JSONComponent.ComponentType.ROM m
        | RAM m -> JSONComponent.ComponentType.RAM m
        | Shift (w1, w2, t) -> JSONComponent.ComponentType.Shift (w1, w2, t)
        // legacy cases to be deleted?
        | BusCompare (w, v) -> JSONComponent.ComponentType.BusCompare (w, v)
        | Input w -> JSONComponent.ComponentType.Input w
        | Constant (w, v) -> JSONComponent.ComponentType.Constant (w, v)
        // the IO of an array design sheet
        | BusOut w -> JSONComponent.ComponentType.BusOut w
        | MuxOut w -> JSONComponent.ComponentType.MuxOut w
        | JoinOut (w, n) -> JSONComponent.ComponentType.JoinOut (w, n)
        | JoinIn (w, n) -> JSONComponent.ComponentType.JoinIn (w, n)
        | ArrayMerge n -> JSONComponent.ComponentType.ArrayMerge n
        | ArrayMux n -> JSONComponent.ComponentType.ArrayMux n
    let jsonPort (port: Port) : JSONComponent.Port =
        { Id = string (pToInt port.Id)
          PortNumber = port.PortNumber
          PortType = port.PortType
          HostId = string (cToInt port.HostId) }

    let jsonSymbolInfo (info: SymbolInfo) : JSONComponent.SymbolInfo =
        { LabelBoundingBox = info.LabelBoundingBox
          LabelRotation = info.LabelRotation
          STransform = info.STransform
          ReversedInputPorts = info.ReversedInputPorts
          PortOrientation =
            info.PortOrientation |> Map.toList |> List.map (fun (id, edge) -> string id, edge) |> Map.ofList
          PortOrder = info.PortOrder |> Map.map (fun _ ids -> List.map string ids)
          HScale = info.HScale
          VScale = info.VScale }

    // explicit construction, not unbox: the records only share a JS runtime representation,
    // and this code also runs under dotnet where unboxing between them is an invalid cast
    { Id = string (cToInt comp.Id)
      Type = newType
      Label = comp.Label
      InputPorts = List.map jsonPort comp.InputPorts
      OutputPorts = List.map jsonPort comp.OutputPorts
      SlotInfo = comp.SlotInfo |> Option.map ParameterTypes.slotsToJson
      X = comp.X
      Y = comp.Y
      H = comp.H
      W = comp.W
      SymbolInfo = Option.map jsonSymbolInfo comp.SymbolInfo }

/// A live connection to its file form, ids written as decimal strings.
let convertToJSONConnection (conn: Connection) : JSONComponent.Connection =
    let jsonPort (port: Port) : JSONComponent.Port =
        { Id = string (pToInt port.Id)
          PortNumber = port.PortNumber
          PortType = port.PortType
          HostId = string (cToInt port.HostId) }

    // the INTEGER, written as a string: `string` of an id is the wrapper's name under .NET and
    // the bare number under Fable, which would put two different things in the file
    let (ConnectionId connId) = conn.Id

    { Id = string connId
      Source = jsonPort conn.Source
      Target = jsonPort conn.Target
      Vertices = conn.Vertices }

//---------------------------------------------------------------------------------------------------------------//
//--------------------------END OF ComponentType CONVERSION - used when upgarding Component definitions----------//
//---------------------------------------------------------------------------------------------------------------//



// OLDER LEGACY TYPES, for VERY OLD Circuit compatibility

module LegacyCanvas =
    /// JSComponent mapped to F# record.
    /// Id uniquely identifies the component within a sheet.
    /// Label is optional descriptor displayed on schematic.
    type LegacyComponent = {
        Id : string
        Type : JSONComponent.ComponentType
        Label : string // All components have a label that may be empty.
        InputPorts : JSONComponent.Port list // position on this list determines inputPortNumber
        OutputPorts : JSONComponent.Port list // position in this lits determines OutputPortNumber
        X : float
        Y : float
        H : float
        W : float
    }

    /// JSConnection mapped to F# record.
    /// Id uniquely identifies connection globally and is used by library.
    type LegacyConnection = {
        Id : string
        Source : JSONComponent.Port
        Target : JSONComponent.Port
        Vertices : (float * float) list
    }

    /// F# data describing the contents of a single schematic sheet.
    type LegacyCanvasState = LegacyComponent list * LegacyConnection list



        

            
            
// This code is for VERY OLD circuits...
let legacyTypesConvert (lComps, lConns) =
    let convertConnection (c:LegacyCanvas.LegacyConnection) : JSONComponent.Connection =
        {
            Id=c.Id; 
            Source=c.Source;
            Target=c.Target;
            Vertices = 
                c.Vertices
                |> List.map (function 
                    | (x,y) when x >= 0. && y >= 0. -> (x,y,false)
                    | (x,y) -> (abs x, abs y, true))
        }
    let convertComponent (comp:LegacyCanvas.LegacyComponent) : JSONComponent.Component =

        {
            Id = comp.Id
            Type = comp.Type
            Label = comp.Label // All components have a label that may be empty.
            InputPorts = comp.InputPorts // position on this list determines inputPortNumber
            OutputPorts = comp.OutputPorts // position in this lits determines OutputPortNumber
            SlotInfo = None
            X = comp.X
            Y = comp.Y
            H = comp.H
            W = comp.W
            SymbolInfo = None
                    
        }
    let comps = List.map convertComponent lComps
    let conns = List.map convertConnection lConns
    (comps,conns)


//=========================================================================================================//
//-------------------------------------MISCELLANEOUS------------------------------------------------------ //
//=========================================================================================================//

///unconfigured replaces Some -1, Error replaces None, Configured of int replaces Some (positive int)
type WireWidth = | Configured of int | Unconfigured | ErrorWidth

type NumberBase = | Hex | Dec | Bin | SDec

/// Colors to highlight components
/// Case name is used as HTML color name.
/// See JSHelpers.getColorString
/// lots of colors can be added, see https://www.w3schools.com/colors/colors_names.asp
/// The Text() method converts it to the correct HTML string
/// Where speed matters the color must be added as a case in the match statement
type HighLightColor = Red | Blue | Yellow | Green | Orange | Grey | White | Purple | DarkSlateGrey | Thistle | Brown |SkyBlue
with 
    member this.Text() = // the match statement is used for performance
        match this with
        | Red -> "Red"
        | Blue -> "Blue"
        | SkyBlue -> "Skyblue"
        | Yellow -> "Yellow"
        | Green -> "Green"
        | Grey -> "Grey"
        | Purple -> "Purple"
        | DarkSlateGrey -> "darkslategrey"
        | Thistle -> "thistle"
        | c -> sprintf "%A" c
            
            

// Why none of the id types heved wavesim configuartion

    
/// Uniquely identifies a wave by the component it comes from, and the port on which that
/// wave is from. Two waves can be identical but have a different index (e.g. a wave with
/// PortType Input must be driven by another wave of PortType Output).
type WaveIndexT = {
    SimArrayIndex: DriverIndex
    Id: FComponentId
    PortType: PortType
    PortNumber: int
}

/// The stable NAME of a signal: which port of which component of which instance.
///
/// This is WaveIndexT without SimArrayIndex, and that omission is the point. SimArrayIndex is a
/// step-array index handed out by one build of one simulation and means nothing outside it,
/// which is why a selection has to be re-resolved by the other three fields whenever the
/// simulation is rebuilt. A SignalId survives a rebuild by construction, so it is what the model
/// should hold.
type SignalId =
    { SigComp: FComponentId
      SigPortType: PortType
      SigPort: int }

/// A simulator's handle for reading one signal: dense within one build, meaningless outside it,
/// and issued by whichever simulator is running.
///
/// Never stored in the model. The renderer asks the simulator to turn SignalIds into handles
/// after each build and quotes handles back when reading data. Keeping it distinct from SignalId
/// is what stops a handle from one simulation being used to read another - which is exactly the
/// mistake an exposed SimArrayIndex makes possible.
[<Erase>]
type SignalHandle = | SignalHandle of DriverIndex

/// Bumped by every simulation build. Every cached entry and every reply in flight carries the
/// epoch it belongs to, so an answer from a superseded build is discarded rather than displayed.
[<Erase>]
type SimEpoch = | SimEpoch of int

type WSConfig = {
    /// This is the last clock cycle number possibly needed by a waveform simulation
    LastClock: int
    /// currently this is always 0
    /// TODO (maybe): implement simulation windows allowing this to be non-zero
    FirstClock: int
    /// The size of the waveform sdispaly font
    FontSize: int
    /// The weight of the waveform display font: 300 = normal, 600 = bold.
    FontWeight: int
}

/// The zoom multipliers the waveform viewer can sample at. Zooming out samples every Nth cycle,
/// so the step arrays carry a margin past WSConfig.LastClock of up to the largest multiplier,
/// plus a few overflow steps - ModelHelpers.waveSimRequiredArraySize computes the exact size a
/// configuration implies. These live here, beside WSConfig, because the simulator's memory check
/// (FastCreate) and the configuration dialog sit on opposite sides of the UI boundary and must
/// agree about what a configuration costs: each once had its own idea of the margin, so a last
/// clock the dialog allowed could be refused the moment the simulation was built.
let waveSimMultipliers = [1; 2; 5; 10; 20; 50; 100; 200; 500; 1000]

/// Extra simulation steps the waveform viewer may run past the last sampled cycle.
let waveSimStepsOverflow = 3

/// The most step-array cycles a WSConfig.LastClock can imply beyond LastClock itself: the
/// worst-case zoom margin plus the overflow steps. The largest configurable last clock and the
/// largest array that fits differ by exactly this.
let waveSimMaxArrayMargin = waveSimStepsOverflow + List.max waveSimMultipliers
    


/// One saved waveform: a component named by the LABELS of the custom component instances entered
/// to reach it, then its own label, and which of its ports.
///
/// Not ids and not array indices, because this is written to a file and read back against a design
/// that has been edited since. See `WavePath.fs`, which resolves it both ways.
///
/// The field names are prefixed because F# resolves an unannotated record field to the last type
/// declaring it, and `PortType`/`PortNumber` are `WaveIndexT`'s.
type WavePath =
    { /// outermost instance first; a component on the sheet being simulated has one label
      WPLabels: string list
      WPPortType: PortType
      WPPortNumber: int }

/// Info saved by Wave Sim.
/// This info is not necessarilu uptodate with deletions or additions in the Diagram.
/// The wavesim code processing this will not fail if non-existent nets are referenced.
type SavedWaveInfo = {
    /// Waves which are selected to be shown in the waveform viewer, named so that the selection
    /// survives the ids being reallocated on load and the design being edited between saves
    SelectedWaves: WavePath list option
    /// Radix in which values are displayed in the wave simulator
    Radix: NumberBase option
    /// Width of the waveform column
    WaveformColumnWidth: float option
    /// RAMs which are selected to be shown in the RAM tables. Legacy: still read out of old files
    /// and carried along, but nothing writes it and nothing loads it into the wave sim model.
    /// Superseded by SelectedFRams, which can name a RAM inside a subsheet.
    SelectedRams: Map<ComponentId, string> option
    /// RAMs which are selected to be shown in the RAM tables, each a label path and the name it
    /// is shown under. Named the same way as SelectedWaves and for the same reason.
    SelectedFRams: (string list * string) list option
    /// configuration options for waveform simulator
    WSConfig: WSConfig option

    /// The below fields are legacy values and no longer used.
    ClkWidth: float option
    Cursor: uint32 option
    LastClk: uint32 option
    DisplayedPortIds: string array option
}


/// Is this the name of a sheet the EXPANSION made, rather than one somebody drew?
///
/// A sheet name is a file name, so a path separator can never be typed into one - which is what
/// ArrayElaborate builds its generated names out of, and what makes this test exact rather than a
/// guess about naming. What it is asked for: such a sheet and the instances of it were made
/// together in one pass, so the checks that catch an instance drifting from a sheet somebody
/// edited have nothing to say about them.
let isGeneratedSheetName (sheetName: string) = sheetName.Contains "/"

/// Info regarding sheet saved in the .dgm file
type SheetInfo = {
    Form: CCForm option
    Description: string option
    ParameterDefinitions: ParameterTypes.ParameterDefs option
    /// True on the sheet the user has chosen as the current top of the design for display
    /// purposes. View state, not semantics: it changes what the editor displays, never what
    /// anything means. Optional so files saved by older Issie versions load unchanged.
    IsTopSheet: bool option
    /// The array settings, on a sheet that is an array design sheet. Optional both because most
    /// sheets are not, and so that files saved by older Issie versions load unchanged.
    ArrayInfo: ArrayInfo option
    /// The oldest Issie version that handles this sheet correctly, as "6.4.0". None, which is what
    /// every sheet saved by an older Issie loads as, means any version will do. Opening a design
    /// warns about each sheet asking for a later Issie than this one: see Version.isLaterThanThis.
    MinIssieVersion: string option
}

// ---------------------------------------------------------------------------------------------
// The FILE forms of the wave-viewer selection and the sheet info. Saved .dgm files hold every
// id as a string (uuids in old files, integers written as strings in new ones); the in-memory
// types above hold integers. Field names match the in-memory types exactly, so the on-disk
// JSON is unchanged. The converters take the loader's id mapping, which the sheet info and the
// legacy SelectedRams field still need. The selection itself no longer does: it is label paths,
// which have no ids to map and so no file form distinct from the memory one.
// ---------------------------------------------------------------------------------------------

module JSONWave =

    // No WaveIndexT here: a saved selection is a WavePath, which is labels and ints already, so
    // there is nothing for the id mapping to do to it and no file form distinct from the memory
    // one.

    type SavedWaveInfo = {
        SelectedWaves: WavePath list option
        Radix: NumberBase option
        WaveformColumnWidth: float option
        SelectedRams: Map<string, string> option
        SelectedFRams: (string list * string) list option
        WSConfig: WSConfig option
        ClkWidth: float option
        Cursor: uint32 option
        LastClk: uint32 option
        DisplayedPortIds: string array option
    }

    // ArrayInfo has no id in it, so it needs no file form distinct from the memory one.
    type SheetInfo = {
        Form: CCForm option
        Description: string option
        ParameterDefinitions: ParameterTypes.JSONParams.ParameterDefs option
        IsTopSheet: bool option
        ArrayInfo: ArrayInfo option
        MinIssieVersion: string option
    }

let waveInfoToJson (wi: SavedWaveInfo) : JSONWave.SavedWaveInfo =
    { SelectedWaves = wi.SelectedWaves
      Radix = wi.Radix
      WaveformColumnWidth = wi.WaveformColumnWidth
      SelectedRams =
        wi.SelectedRams
        |> Option.map (Map.toList >> List.map (fun (ComponentId cid, v) -> string cid, v) >> Map.ofList)
      SelectedFRams = wi.SelectedFRams
      WSConfig = wi.WSConfig
      ClkWidth = wi.ClkWidth
      Cursor = wi.Cursor
      LastClk = wi.LastClk
      DisplayedPortIds = wi.DisplayedPortIds }

let waveInfoOfJson (mapCompId: string -> ComponentId) (wi: JSONWave.SavedWaveInfo) : SavedWaveInfo =
    { SelectedWaves = wi.SelectedWaves
      Radix = wi.Radix
      WaveformColumnWidth = wi.WaveformColumnWidth
      SelectedRams =
        wi.SelectedRams
        |> Option.map (Map.toList >> List.map (fun (cid, v) -> mapCompId cid, v) >> Map.ofList)
      SelectedFRams = wi.SelectedFRams
      WSConfig = wi.WSConfig
      ClkWidth = wi.ClkWidth
      Cursor = wi.Cursor
      LastClk = wi.LastClk
      DisplayedPortIds = wi.DisplayedPortIds }

let sheetInfoToJson (si: SheetInfo) : JSONWave.SheetInfo =
    { Form = si.Form
      Description = si.Description
      ParameterDefinitions = si.ParameterDefinitions |> Option.map ParameterTypes.paramDefsToJson
      IsTopSheet = si.IsTopSheet
      ArrayInfo = si.ArrayInfo
      MinIssieVersion = si.MinIssieVersion }

let sheetInfoOfJson (mapCompId: string -> ComponentId) (si: JSONWave.SheetInfo) : SheetInfo =
    { Form = si.Form
      Description = si.Description
      ParameterDefinitions = si.ParameterDefinitions |> Option.map (ParameterTypes.paramDefsOfJson mapCompId)
      IsTopSheet = si.IsTopSheet
      ArrayInfo = si.ArrayInfo
      MinIssieVersion = si.MinIssieVersion }

(*--------------------------------------------------------------------------------------------------*)

/// Static data describing a schematic sheet loaded as a custom component.
/// Every sheet is always identified with a file from which it is loaded/saved. 
/// Name is human readable (and is the filename - without extension) and identifies sheet.
/// File path is the sheet directory and name (with extension).
/// InputLabels, OutputLabels are the I/O connections.
/// The I/O connection integers are bus widths.
/// The I/O connection strings are human readable. The strings are guaranteed
/// to be unique in the I/O connection list. I.e. An input label may be the same
/// as an output label, but two input (or output) labels cannot be the same.
/// The position in the I/O connections list is important as it implicitly
/// indicates the port number. For example, the first element in the InputLabels
/// list is related to the Component's Port with PortNumber 0.
/// Two instances of a loaded component have the same LoadedComponent data.
type LoadedComponent = {
    /// File name without extension = sheet name
    Name: string
    /// When the component was last saved
    TimeStamp: System.DateTime 
    /// Complete file path, including name and dgm extension
    FilePath : string
    /// Info on WaveSim settings
    WaveInfo: SavedWaveInfo option
    /// F# equivalent of Diagram components and connections including layout
    CanvasState : CanvasState
    /// Input port names, and port numbers in any created custom component
    InputLabels : (string * int) list
    /// Output port names, and port numbers in any created custom component
    OutputLabels : (string * int) list
    LCParameterSlots: ParameterTypes.ParameterDefs option
    Form : CCForm option
    /// If component needs saving to disk
    LoadedComponentIsOutOfDate: bool
    Description: string option
    /// True on the sheet chosen as the current top of the design for display purposes.
    /// View state persisted in the sheet's file; never affects elaboration.
    IsTopSheet: bool
    /// The array settings, on a sheet that is an array design sheet. See ArrayInfo: the hardware
    /// of such a sheet is EndValue+1 copies of what is drawn on it, and its ports are derived from
    /// its contents and that count rather than being its Input1 and Output components.
    ArrayInfo: ArrayInfo option
    /// The oldest Issie version that handles this sheet correctly, or None if any will do.
    /// Persisted in the sheet's file, so every path that saves a sheet has to carry it.
    MinIssieVersion: string option
}

open Optics.Operators

let formOpt_ = Lens.create (fun a -> a.Form) (fun s a -> match s with | None -> a | Some s -> {a with Form = Some s})
let canvasState_ = Lens.create (fun a -> a.CanvasState) (fun s a -> {a with CanvasState = s})
let loadedComponentIsOutOfDate_ = Lens.create (fun a -> a.LoadedComponentIsOutOfDate) (fun s a -> {a with LoadedComponentIsOutOfDate = s})
let componentsState_ = canvasState_ >-> Optics.fst_
let lcParameterSlots_ = Prism.create (fun a -> a.LCParameterSlots) (fun s a -> {a with LCParameterSlots = Some s})

/// A sheet's parameter data as though it were always there: a sheet that declares none reads as
/// empty declarations and no slots, and writing to it creates the record.
///
/// A LENS, where lcParameterSlots_ above is a prism, and that is the whole point. Composing a
/// prism onto a prism gives an optic whose SETTER does nothing when the outer get returns None
/// (Optics.fs), so `Optic.set` through lcParameterSlots_ silently dropped every write to a sheet
/// that had no parameter data yet - which is exactly the sheet a first declaration is being
/// written to. That hole is why ParameterView grew a second, hand-written path for the None case.
let lcParameterDefs_ =
    Lens.create
        (fun a ->
            a.LCParameterSlots
            |> Option.defaultValue {ParameterTypes.DefaultBindings = Map.empty; ParameterTypes.ParamSlots = Map.empty})
        (fun s a -> {a with LCParameterSlots = Some s})

let isTopSheet_ = Lens.create (fun a -> a.IsTopSheet) (fun s a -> {a with IsTopSheet = s})

/// A sheet's array settings, where it has any.
let arrayInfo_ = Lens.create (fun a -> a.ArrayInfo) (fun s a -> {a with ArrayInfo = s})

/// Whether a sheet is an array design sheet.
let isArraySheet (ldc: LoadedComponent) = ldc.ArrayInfo.IsSome

/// Whether a component is clocked in itself - without looking inside a custom component, which is
/// a question about the sheet it names rather than about the component.
///
/// The same set as `SynchronousUtils.couldBeSynchronousComponent` minus `Custom`, which that one
/// has to assume is clocked and this one answers properly. They are two lists because this is in
/// CommonTypes, which the simulator is compiled after; `Properties.fs` holds them to agreeing.
///
/// AsyncROM1 is absent deliberately: an asynchronous ROM presents its data in the same cycle as
/// its address, so it is combinational. The three legacy memory types are absent because they
/// never occur - every loaded design has the `1` forms, and the evaluators raise on the others -
/// which is what this used to match, so a sheet whose only clocked component was a memory was
/// reported combinational and drawn as if it were.
let isClockedPrimitive (compType: ComponentType) =
    match compType with
    | DFF | DFFE | Register _ | RegisterE _ | ROM1 _ | RAM1 _ | AsyncRAM1 _
    | Counter _ | CounterNoEnable _ | CounterNoLoad _ | CounterNoEnableLoad _ -> true
    | _ -> false

/// Which SHEETS of a design hold something clocked, at any depth.
///
/// A fact about a sheet and not about any instance of it: a sheet's components are the same
/// wherever it is placed, and parameters change widths rather than kinds. So it is worked out once
/// for a design, and every symbol drawn on it is then a set lookup.
///
/// Settled in one pass over sheets ordered so that each comes after everything inside it. Working
/// it out per component instead re-walked the whole subtree for every custom component drawn -
/// twice, since a symbol asks once for its colour and once for its own record - and that walk
/// follows every ROUTE through the design rather than every sheet, so a design whose sheets
/// instantiate one another costs paths rather than sheets.
let clockedSheets (ldcs: LoadedComponent list) : Set<string> =
    let byName = ldcs |> List.map (fun ldc -> ldc.Name, ldc) |> Map.ofList

    let subSheetsOf name =
        match Map.tryFind name byName with
        | None -> []
        | Some ldc ->
            fst ldc.CanvasState
            |> List.choose (fun comp ->
                match comp.Type with
                | Custom ct -> Some ct.Name
                | _ -> None)
            |> List.distinct

    /// Every sheet, ordered so that a sheet comes after all the sheets it instantiates. The
    /// reverse of a parents-first walk; a sheet reached several ways is placed once, and the
    /// visited set is also what stops a design that wrongly contains a cycle from hanging.
    let sorted =
        let rec walk (seen: Set<string>, acc) name =
            if Set.contains name seen then
                seen, acc
            else
                let seen, acc = ((Set.add name seen, acc), subSheetsOf name) ||> List.fold walk
                seen, name :: acc

        ((Set.empty, []), ldcs |> List.map (fun ldc -> ldc.Name))
        ||> List.fold walk
        |> snd
        |> List.rev

    (Set.empty, sorted)
    ||> List.fold (fun clocked name ->
        let holdsSomethingClocked =
            match Map.tryFind name byName with
            | None -> false
            | Some ldc ->
                fst ldc.CanvasState
                |> List.exists (fun comp ->
                    match comp.Type with
                    | Custom ct -> Set.contains ct.Name clocked
                    | compType -> isClockedPrimitive compType)

        if holdsSomethingClocked then Set.add name clocked else clocked)

/// Whether a component is clocked, given which sheets of the design are.
let isClockedGiven (clocked: Set<string>) (comp: Component) =
    match comp.Type with
    | Custom ct -> Set.contains ct.Name clocked
    | compType -> isClockedPrimitive compType

/// Returns true if a component is clocked.
///
/// For ONE component. Anything asking about many should work out `clockedSheets` once and use
/// `isClockedGiven` - which is what the draw block does, since it asks about every symbol on a
/// sheet twice over.
let isClocked (_visitedSheets: string list) (ldcs: LoadedComponent list) (comp: Component) =
    match comp.Type with
    | Custom _ -> isClockedGiven (clockedSheets ldcs) comp
    | compType -> isClockedPrimitive compType

/// Type for an open project which represents a complete design.
/// ProjectPath is directory containing project files.
/// OpenFileName is name of file from which current schematic sheet is loaded/saved, without extension or path
/// LoadedComponents contains the list of schematic sheets, each as a component, one per sheet.
type Project = {
    /// directory which contains the project files
    ProjectPath : string
    /// name of viewed sheet (Form: User) (without extension)
    OpenFileName : string
    /// name of sheet performing operation on (e.g.: when Verilog Editor is open)
    WorkingFileName : string option
    /// componnets have one-one correspondence with files
    LoadedComponents : LoadedComponent list
    }

        

let loadedComponents_ = Lens.create (fun a -> a.LoadedComponents) (fun s a -> {a with LoadedComponents = s})

let openLoadedComponent_ = 
    Lens.create 
        (fun a -> List.find (fun lc -> lc.Name = a.OpenFileName) a.LoadedComponents) 
        (fun lc' a -> {a with LoadedComponents = List.map (fun lc -> if lc.Name = a.OpenFileName then lc' else lc) a.LoadedComponents})

let openFileName_ = Lens.create (fun a -> a.OpenFileName) (fun s a -> {a with OpenFileName = s})
let workingFileName_ = Lens.create (fun a -> a.WorkingFileName) (fun s a -> {a with WorkingFileName = s})

let loadedComponentOf_ (name:string) = 
    Lens.create 
        (fun a -> List.find (fun lc -> lc.Name = name) a.LoadedComponents) 
        (fun lc' a -> {a with LoadedComponents = List.map (fun lc -> if lc.Name = name then lc' else lc) a.LoadedComponents})


/// Value set to None if the connection width could not be inferred.
type ConnectionsWidth = Map<ConnectionId, int option>

/// Documents user circuit error found during connection width inference
type WidthInferError = {
    Msg : string
    ConnectionsAffected : ConnectionId list // A list of connection Ids.
}


/// Messages sent from draw block
type JSDiagramMsg =
    | InitCanvas of CanvasState // Has to be dispatched only once.
    | SelectComponent of Component
    | UnselectComponent of unit
    | InferWidths of unit
    | SetHasUnsavedChanges of bool

/// Keeps track of what cursor to show
type CursorType =
    | Default
    | ClickablePort
    | NoCursor
    | Spinner
    | GrabWire
    | GrabLabel
    | GrabSymbol
    | Grabbing
    | ResizeNESW
    | ResizeNWSE
with
    member this.Text() = 
        match this with
        | Default -> "default"
        | ClickablePort -> "move"
        | NoCursor -> "none"
        | Spinner -> "wait"
        | GrabWire -> "crosshair"
        | GrabSymbol -> "cell"
        | GrabLabel -> "grab"
        | Grabbing -> "grabbing"
        | ResizeNESW -> "nesw-resize"   
        | ResizeNWSE -> "nwse-resize"

/// Type capturing global key press information
/// TODO: use this consistently, with global key listener,
/// throughout Issie.
type KeyPressInfo = {
    /// true if shift key is down
    ShiftKey: bool
    /// true if control key is down
    ControlKey: bool
    /// true if alt key is down
    AltKey: bool
    /// true if meta key is down
    MetaKey: bool
    /// the string representing the key itself
    KeyString: string
}
