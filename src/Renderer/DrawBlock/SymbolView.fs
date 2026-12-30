module SymbolView

open Fable.React
open Fable.React.Props
open Elmish


open CommonTypes
open DrawHelpers
open DrawModelType
open DrawModelType.SymbolT
open SymbolHelpers
open Symbol
open Browser.Types
open Optics
open Optics.Operators

// // HLP23 AUTHOR: BRYAN TAN
// open SmartHelpers

(*
    HLP23: This module will normally be used exclusively by team member doing the "smart rendering" part of the 
    individual coding. During group phase work how it is used is up to the
    group. Normally chnages will be to drawSymbol and the code used by this. OTHER changes to the rendering code
    are possible but you should check before doing anything. renderSymbol is not all well written, but it uses
    React cacheing (the Props of FunctionComponent.Of are used as a key so that the whole render function (which
    calls drawSymbol) is only re-executed when renderSymbolProps change. This means that normally drawSymbol is not
    called whenever the view function is evaluated - crucial to keeping view function time down!
    
    
    HLP23: There is a lot of code here. For assessment, changes to existing code, or new functions,
    MUST be documented by HLP23:AUTHOR even if from the smart rendering assigned student, so that new code
    can easily distinguished from old. (Git can also help with this, but it is not totally reliable)
    Functions from other members MUST be documented by "HLP23: AUTHOR" XML 
    comment as in SmartHelpers.

    HLP23: the existing drawSymbol code is imperfect. Many issues, note for example repeated pipelined
    use of append to join different elements together which is inefficient and less readable.
    HLP23: the code here does not use helpers consistently or in all suitable places.
*)


//-----------------------------------------DRAWING HELPERS ---------------------------------------------------

/// Text adding function with many parameters (such as bold, position and text)
let addText (pos: XYPos) name alignment weight size =
    let text =
            {defaultText with TextAnchor = alignment; FontWeight = weight; FontSize = size}
    [makeText pos.X pos.Y name text]

/// Text adding function using text record
let addStyledText (pos: XYPos) text name =
    makeText pos.X pos.Y name text


/// Add one or two lines of text, two lines are marked by a . delimiter
let addLegendText (pos: XYPos) (name:string) alignment weight size =
    let textStyle =
            {defaultText with TextAnchor = alignment; FontWeight = weight; FontSize = size}
    let bottomTextStyle = textStyle
    match name.Split([|'.'|]) with
    | [|oneLine|] -> 
        [makeText pos.X pos.Y name textStyle]
    | [|topLine;bottomLine|] ->
        [makeText pos.X pos.Y topLine textStyle;
         makeText pos.X (pos.Y+Constants.legendLineSpacingInPixels) bottomLine bottomTextStyle]
    | _ ->
        failwithf "addLegendText does not work with more than two lines demarcated by ."

/// Generate circles on ports
let inline private portCircles (pos: XYPos) (show:ShowPorts)= 
    let circle =
        match show with
        // DodgerBlue rather than the old SkyBlue: the symbol is selected while its ports are
        // draggable, and so drawn lightgreen, against which a pale blue barely registers. Blue and
        // not orange because red already means "this port is not on an edge" during the drag, and
        // orange next to red is the one pair that would be hard to tell apart at this size.
        |ShowBothForPortMovement |ShowOneTouching _ -> {portCircle with Fill="DodgerBlue";}
        |ShowOneNotTouching _ -> {portCircle with Fill="Red"}
        |ShowTarget -> portCircleTarget
        |_ -> portCircle
    
    [makeCircle pos.X pos.Y circle]

/// Puts name on ports
let private portText (pos: XYPos) name edge =
    let pos' = 
            match edge with 
            | Left -> pos + {X = 5.; Y = -6.}
            | Top -> pos + {X = 0.; Y = 5.}
            | Right -> pos + {X = -5.; Y = -6.}
            | Bottom -> pos + {X = 0.; Y = -15.}

    let align = 
            match edge with
            | Right -> "end"
            | Left -> "start"
            | _ -> "middle"
    (addText pos' name align Constants.componentLabelStyle.FontWeight Constants.componentPortStyle.FontSize)


/// Print the name of each port 
let drawPortsText (portList: list<Port>) (listOfNames: list<string>) (symb: Symbol) = 
    let getPortName name x = portText (getPortPosToRender symb portList[x]) name (symb.PortMaps.Orientation[portList.[x].Id])
    if listOfNames.Length < 1
    then []
    else 
        [0..(portList.Length-1)]
        |> List.map2 getPortName listOfNames 
        |> List.collect id

/// Function to draw ports using getPortPos. The ports are equidistant     
let drawPorts (portType: PortType) (portList: Port List) (showPorts:ShowPorts) (symb: Symbol)= 
    if not (portList.Length < 1) then       
        match (showPorts,portType) with
        | (ShowBoth,_)
        | (ShowInput,PortType.Input)
        | (ShowOutput,PortType.Output)
        | (ShowBothForPortMovement,_) ->
            [0..(portList.Length-1)] |> List.collect (fun x -> (portCircles (getPortPosToRender symb portList[x]) showPorts ))  
        | (ShowOneTouching p, _)
        | (ShowOneNotTouching p, _) ->
            [0..(portList.Length-1)] |> List.collect (fun x -> if portList[x] = p then (portCircles (getPortPosToRender symb portList[x]) (showPorts) ) else (portCircles (getPortPosToRender symb portList[x]) ShowBothForPortMovement ))
        |(_,_) -> []
    else []

/// Function to draw the Target of a Moving Port (if there is one)
let drawMovingPortTarget (pos: (XYPos*XYPos) option) symbol outlinePoints = 
    match pos with
    |None -> []
    |Some (targetPos,mousePos) -> 
        (portCircles targetPos ShowTarget) 
        |> List.append ([makeLine targetPos.X targetPos.Y (mousePos.X-symbol.Pos.X) (mousePos.Y-symbol.Pos.Y) {Stroke="DodgerBlue"; StrokeWidth="2.0px" ;StrokeDashArray="4,4"}])
        |> List.append [makePolygon outlinePoints {Fill = "No"; FillOpacity = 0.0; Stroke = "DodgerBlue"; StrokeWidth="2px"}] 


/// HLP23 AUTHOR: BRYAN TAN
/// Draw circles on the corners of custom components when manually resizing them
let drawCorners (showCorners: ShowCorners) (symb: Symbol) =    
    match showCorners with
    | DontShow -> []
    | ShowAll ->
        getCustomSymCorners symb
        |> Array.map (fun p -> makeCircle p.X p.Y cornerCircle)
        |> Array.toList  

//------------------------------------------------------------------------------------------------//
//------------------------------HELPER FUNCTIONS FOR DRAWING SYMBOLS------------------------------//
//------------------------------------------------------------------------------------------------//

let createPolygon points colour opacity = 
    [makePolygon points {defaultPolygon with Fill = colour; FillOpacity = opacity}]

//Function to create any path, combining multiple attributes of different paths.
//HLP23 Author: Ismagilov
let createAnyPath (startingPoint: XYPos) (pathAttr: string) colour strokeWidth outlineColour = 
    [makeAnyPath startingPoint pathAttr {defaultPath with Fill = colour; StrokeWidth = strokeWidth; Stroke = outlineColour}]

let createPath (startingPoint: XYPos) (startingControlPoint: XYPos) (endingControlPoint: XYPos) (endingPoint: XYPos) =
    [makePath startingPoint startingControlPoint endingControlPoint endingPoint {defaultPath with StrokeWidth = "5px"; Stroke = "black"}]

let createBiColorPolygon points colour strokeColor opacity strokeWidth (comp:Component)= 
    if strokeColor <> "black" then 
        [makePolygon points {Fill = colour; Stroke = strokeColor; FillOpacity = opacity; StrokeWidth=strokeWidth}]
    else   
        [makePolygon points {defaultPolygon with Fill = colour; FillOpacity = opacity; StrokeWidth = strokeWidth}]

let addClock (pos: XYPos) colour opacity =
    let points = sprintf $"{pos.X},{pos.Y-1.},{pos.X+8.},{pos.Y-7.},{pos.X},{pos.Y-13.}"
    createPolygon points colour opacity
    |> List.append (addText (pos + {X = 10.; Y = -13.} ) " clk" "start" "normal" "12px")

let addHorizontalLine posX1 posX2 posY opacity = // TODO: Line instead of polygon?
    let points = sprintf $"{posX1},{posY},{posX2},{posY}"
    createPolygon points "lightgray" opacity

let outlineColor (color:string) =
    match color.ToLower() with
    | "lightgray" |"lightblue" | "#E8D0A9" | "rgba(255,255,0,0.15)"  -> "black"
    | c -> c

let addHorizontalColorLine posX1 posX2 posY opacity (color:string) = // TODO: Line instead of polygon?
    let points = sprintf $"{posX1},{posY} {posX2},{posY}"
    let outlineColor = outlineColor color
    [makePolygon points {Fill = "olcolor"; Stroke=outlineColor; StrokeWidth = "2.0"; FillOpacity = opacity}]

/// Takes points, height and width of original shape and returns the points for it given a rotation / flipped status.
/// Degree0 rotation has TopLeft = top left coordinate of the outline, which is a box of dimensions W X H.
/// Rotation rotates the box about its centre point, keeping TopLeft fixed.
let rotatePoints (points) (centre:XYPos) (transform:STransform) = 
    let offset = 
            match transform.Rotation with
            | Degree0 | Degree180 -> centre
            | Degree90 | Degree270 -> {X = centre.Y; Y = centre.X}

    let relativeToCentre = Array.map (fun x -> x - centre)
    let rotateAboutCentre pointsIn = 
        match transform.Rotation with
        | Degree0   -> pointsIn
        | Degree270 -> Array.map (fun (pos:XYPos) -> {X = -pos.Y ; Y = pos.X}) pointsIn
        | Degree180 -> Array.map (fun (pos:XYPos) -> {X = -pos.X ; Y = -pos.Y}) pointsIn
        | Degree90  -> Array.map (fun (pos:XYPos) -> {X = pos.Y ; Y = -pos.X}) pointsIn

    let relativeToTopLeft = Array.map (fun x -> x + offset ) 
    /// Flips the points, needed some hacks to avoid saving transforms somewhere / saving current points
    /// Also can't guarantee it will work if there are changes to rotation / flip with funkier shapes
    let flipIfNecessary pts =
        if not transform.flipped then pts
        else
            match transform.Rotation with
            | _ -> Array.map (fun (point:XYPos) -> {X = -point.X; Y = point.Y}) pts

    points
    |> relativeToCentre
    |> rotateAboutCentre
    |> flipIfNecessary
    |> relativeToTopLeft


//--------------------------------------------------------------------------------------------//
//--------------------------------------- SYMBOL DRAWING -------------------------------------//
//--------------------------------------------------------------------------------------------//

/// Draw symbol (and its label) using theme for colors, returning a list of React components 
/// implementing all of the text and shapes needed.
/// `arrayPort` is what a port on an array component's sheet looks like in the copy being shown, and
/// None for everything else: see DrawModelType.ArrayPortDisplay.
let drawComponent (symbol:Symbol) (theme:ThemeType) (arrayPort: ArrayPortDisplay option) =
    let appear = symbol.Appearance
    // A join that is an input or an output of the array component has the colour of one - unless it
    // is drawn in some other colour than its own, because it is selected or in error, say.
    let colour =
        match arrayPort with
        | Some {IsLooseJoin = true} when appear.Colour = getSymbolColour symbol.Component.Type false theme ->
            getSymbolColour (Output 1) false theme
        | _ -> appear.Colour
    let showPorts = appear.ShowPorts
    // let showOutputPorts = appear.ShowOutputPorts
    let showCorners = appear.ShowCorners /// HLP23 AUTHOR: BRYAN TAN
    let opacity = appear.Opacity
    let comp = symbol.Component
    let h,w = getRotatedHAndW symbol
    let H = float comp.H*(Option.defaultValue 1.0 symbol.VScale)
    let W = float comp.W*(Option.defaultValue 1.0 symbol.HScale)
    let transform = symbol.STransform

    let mergeSplitLine pos msb lsb  =
        let text = 
            match msb = lsb, msb >= lsb with
            | _, false -> ""
            | true, _ -> sprintf $"({msb})"
            | false, _ -> sprintf $"({msb}:{lsb})"
        
        addText pos text "middle" "bold" Constants.mergeSplitTextSize

    let mergeSplitNLine (compType: ComponentType)(portType: PortType) pos msb lsb =
        let text = 
            match msb = lsb, msb >= lsb with
            | _, false -> ""
            | true, _ -> sprintf $"({msb})"
            | false, _ -> sprintf $"({msb}:{lsb})"
        // DrawHelpers.getTextWidthInPixels measures against one canvas kept for the purpose;
        // this used to build a fresh one on every call, and so on every render of every
        // MergeN/SplitN legend
        let textMeasureWidth = DrawHelpers.getTextWidthInPixels

        let textStyle =
            {defaultText with TextAnchor = "middle"; FontWeight = "bold"; FontSize = Constants.mergeSplitTextSize}
        let posNew = 
            match compType with
            | MergeN _ -> 
                match portType with 
                | PortType.Input -> pos - {X = (textMeasureWidth textStyle text)/2.; Y = -4.}
                | PortType.Output -> pos + {X = (textMeasureWidth textStyle text)/2.; Y = 4.}
            | SplitN _ -> 
                match portType with 
                | PortType.Input -> pos - {X = (textMeasureWidth textStyle text)/2.; Y = -4.}
                | PortType.Output -> pos - {X = (textMeasureWidth textStyle text)/2.; Y = 5.}
            | _ -> pos
        
        addText posNew text "middle" "bold" Constants.mergeSplitTextSize

    /// The bit range a bus select passes, drawn outside its body. The body is small on purpose -
    /// it sits in the middle of wiring laid out around it - and rotated it is thinner than any
    /// range, so the range goes beside it rather than in it, and stays the right way up.
    let busSelectLine nBits lsb =
        let pos, align =
            let rotate' =
                if not transform.flipped then
                    transform.Rotation
                else
                    match transform.Rotation with
                    | Degree90 -> Degree270 | Degree270 -> Degree90 | r -> r
            // clear of whichever edge of the body it is put beside, by a couple of pixels
            match rotate' with
            | Degree0 -> {X=w/2.; Y= h + 2.}, "middle"
            | Degree180 -> {X=w/2.; Y= -14.}, "middle"
            | Degree270 -> {X= -2.; Y=h/2. - 7.}, "end"
            | Degree90 -> {X= w + 2.; Y=h/2. - 7.}, "start"
        addText pos (busSelectTitle nBits lsb) align "bold" Constants.busSelectTextSize


    let clockTxtPos =
        match transform.Rotation, transform.flipped with
        | Degree0, false -> {X = 17.; Y = H - 13.}
        | Degree180, true -> {X = 17.; Y = 2.}
        | Degree90, false -> {X = float w - 8.; Y = float h - 20.}
        | Degree270, true ->  {X = float w - 10.; Y = 11.}
        | Degree180, false -> {X = W - 19.; Y = 2.}
        | Degree0, true -> {X = W - 17.; Y = H - 13.}
        | Degree270, false -> {X = 10.; Y = 11.}
        | Degree90, true -> {X = 8.; Y = float h - 20.}


    /// Points that define the edges of the symbol
    let points =
        let toString = Array.fold (fun x (pos:XYPos) -> x + (sprintf $" {pos.X},{pos.Y}")) "" 
        let originalPoints =
            match comp.Type with
            // legacy component: to be deleted
            | Input _
            | Input1 _ |Output _
            // The IO of an array design sheet takes the ordinary IO outline: whatever the copies
            // do with the value, each of these is one port of the sheet and reads best as one.
            | BusOut _ | MuxOut _ | JoinOut _ | JoinIn _ ->
                [|{X=0;Y=0};{X=0;Y=H};{X=W*4./5.;Y=H};{X=W;Y=H/2.};{X=W*0.8;Y=0}|]
            //| Output _ -> 
            //    [|{X=W/5.;Y=0};{X=0;Y=H/2.};{X=W/5.;Y=H};{X=W;Y=H};{X=W;Y=0}|]
            | Constant1 _ -> 
                [|{X=W;Y=H/2.};{X=W/2.;Y=H/2.};{X=0;Y=H};{X=0;Y=0};{X=W/2.;Y=H/2.}|]
            | Viewer _ ->
                [|{X=W/5.;Y=0};{X=0;Y=H/2.};{X=W/5.;Y=H};{X=W;Y=H};{X=W;Y=0}|]
            | NotConnected ->
                [|{X=0.;Y=H/2.};{X=W/3.;Y=H/2.};{X=W/3.;Y=H-H/4.};{X=W/3.;Y=H/4.};{X=W/3.;Y=H/2.}|]
            | MergeWires -> 
                [|{X=0;Y=H/6.};{X=W/2.;Y=H/6.};{X=W/2.;Y=H/2.};{X=W;Y=H/2.};{X=W/2.;Y=H/2.};{X=W/2.;Y=5.*H/6.};{X=0;Y=5.*H/6.};{X=W/2.;Y=5.*H/6.};{X=W/2.;Y=H/6.}|]
            | SplitWire _ -> 
                [|{X=W;Y=H/6.};{X=W/2.;Y=H/6.};{X=W/2.;Y=H/2.};{X=0;Y=H/2.};{X=W/2.;Y=H/2.};{X=W/2.;Y=5.*H/6.};{X=W;Y=5.*H/6.};{X=W/2.;Y=5.*H/6.};{X=W/2.;Y=H/6.}|]
            // EXTENSION: |Mux4|Mux8 ->(sprintf "%i,%i %i,%f  %i,%f %i,%i" 0 0 w (float(h)*0.2) w (float(h)*0.8) 0 h )
            // EXTENSION: | Demux4 |Demux8 -> (sprintf "%i,%f %i,%f %i,%i %i,%i" 0 (float(h)*0.2) 0 (float(h)*0.8) w h w 0)
            | Demux2 | Demux4 | Demux8 ->
                [|{X=0;Y=0.3*W};{X=0;Y=H-0.3*W};{X=W;Y=H};{X=W;Y=0}|]
            | Mux2 | Mux4 | Mux8 -> 
                [|{X=0;Y=0};{X=0;Y=H};{X=W;Y=H-0.3*W};{X=W;Y=0.3*W}|]
            | BusCompare _ |BusCompare1 _-> 
                [|{X=0;Y=0};{X=0;Y=H};{X=W*0.6;Y=H};{X=W*0.8;Y=H*0.7};{X=W;Y=H*0.7};{X=W;Y =H*0.3};{X=W*0.8;Y=H*0.3};{X=W*0.6;Y=0}|]
            | Not ->
                [|{X=0;Y=0};{X=0;Y=H};{X=W;Y=H};{X=W;Y=H/2.};{X=W+9.;Y=H/2.};{X=W;Y=H/2.-8.};{X=W;Y=H/2.};{X=W;Y=0}|]
            | GateN (gType, _) when (isNegated gType) ->
                [|{X=0;Y=0};{X=0;Y=H};{X=W;Y=H};{X=W;Y=H/2.};{X=W+9.;Y=H/2.};{X=W;Y=H/2.-8.};{X=W;Y=H/2.};{X=W;Y=0}|]
            | DFF | DFFE | Register _ | RegisterE _ | ROM1 _ |RAM1 _ | AsyncRAM1 _ 
            | Counter _ | CounterNoEnable _ 
            | CounterNoLoad _ | CounterNoEnableLoad _ -> 
                [|{X=0;Y=H-13.};{X=8.;Y=H-7.};{X=0;Y=H-1.};{X=0;Y=0};{X=W;Y=0};{X=W;Y=H};{X=0;Y=H}|]
            | Custom x when symbol.IsClocked = true -> 
                [|{X=0;Y=H-13.};{X=8.;Y=H-7.};{X=0;Y=H-1.};{X=0;Y=0};{X=W;Y=0};{X=W;Y=H};{X=0;Y=H}|]
            | _ ->
                [|{X=0;Y=0};{X=0;Y=H};{X=W;Y=H};{X=W;Y=0}|]
        rotatePoints originalPoints {X=W/2.;Y=H/2.} transform
        |> toString 


    let additions =       // Helper function to add certain characteristics on specific symbols (inverter, enables, clocks)
        let mergeWiresTextPos =
            let textPoints = rotatePoints [|{X=W/5.;Y=H/6.+2.};{X=W/5.;Y=H*5./6.+2.};{X=W*0.75;Y=H/2.+2.}|] {X=W/2.;Y=H/2.} transform
            match transform.Rotation with
            | Degree90 | Degree270 -> Array.map (fun pos -> pos + {X=12.;Y=0}) textPoints
            | Degree180 -> Array.map (fun pos -> pos + {X=0;Y= +5.}) textPoints
            | _ -> textPoints
        let splitWiresTextPos =
            let textPoints = rotatePoints [|{X=W*0.75;Y=H/6.+2.};{X=W*0.75;Y=H*5./6.+2.};{X=W/4.;Y=H/2.+2.}|] {X=W/2.;Y=H/2.} transform
            match transform.Rotation with
            | Degree90 | Degree270 -> Array.map (fun pos -> pos + {X=12.;Y=0}) textPoints
            | Degree180 -> Array.map (fun pos -> pos + {X=0;Y= +5.}) textPoints
            | _ -> textPoints
        let rotate1 pos =
            match rotatePoints [|pos|] {X=W/2.;Y=H/2.} transform with 
            | [|pos'|]-> pos' 
            | _ -> failwithf "What? Can't happen"
        
        let inputTextPoints = Array.map (getPortPos symbol) (List.toArray comp.InputPorts)
        let outputTextPoints = Array.map (getPortPos symbol) (List.toArray comp.OutputPorts)

        match comp.Type with
        | MergeWires -> 
            let lo, hi = 
                match symbol.InWidth0, symbol.InWidth1  with 
                | Some n, Some m  -> n, m
                | _ -> -1,-1
            let msb = hi + lo - 1
            let midb = lo
            let midt = lo - 1
            let values = [(midt,0);(msb,midb);(msb,0)]
            List.fold (fun og i ->
                og @ mergeSplitLine 
                        mergeWiresTextPos[i] 
                        (fst values[i]) 
                        (snd values[i])) [] [0..2]
        | MergeN n -> 
            match symbol.InWidths with
            | Some widths -> 
                match List.exists (fun el -> el = None) widths with
                | false -> 
                    let valuesInput = 
                        let _, ranges =
                            widths
                            |> List.map (fun x -> 
                                match x with
                                | Some m -> m
                                | None -> -1)
                            |> List.fold (fun (lsb, acc) width ->
                                let msb = lsb + width - 1
                                (msb + 1, (msb, lsb) :: acc)
                                ) (0, [])
                        List.rev ranges
                    let valuesOutput = [(fst (List.last valuesInput),0)]
                    let inputEls = List.fold2 (fun og pos value -> 
                        og @ mergeSplitNLine comp.Type PortType.Input pos (fst value) (snd value)) [] (Array.toList inputTextPoints) valuesInput
                    let outputEls = List.fold2 (fun og pos value -> 
                        og @ mergeSplitNLine comp.Type PortType.Output pos (fst value) (snd value)) [] (Array.toList outputTextPoints) valuesOutput
                    inputEls @ outputEls
                | true -> []
            | None -> []
            
        | SplitWire mid ->
            let msb, mid' = match symbol.InWidth0 with | Some n -> n - 1, mid | _ -> -100, -50
            let midb = mid'
            let midt = mid'-1
            let values = [(midt,0);(msb,midb);(msb,0)]
            List.fold (fun og i -> 
                og @ mergeSplitLine 
                        splitWiresTextPos[i] 
                        (fst values[i]) 
                        (snd values[i])) [] [0..2]
        | SplitN (n, widths, lsbs) -> 
            let msbs = 
                List.map2 (fun width lsb -> 
                    lsb + width - 1) widths lsbs
            let inputValue =     
                match symbol.InWidth0 with
                | Some width when width > (List.max msbs) ->  (width-1, 0)
                | _ -> (-2, -1)
            let outputValues = 
                List.fold2 (fun acc lsb msb -> 
                    List.append acc [(msb, lsb)]) [] lsbs msbs
            let inputEls = List.fold2 (fun og pos value -> 
                        og @ mergeSplitNLine comp.Type PortType.Input pos (fst value) (snd value)) [] (Array.toList inputTextPoints) [inputValue]
            let outputEls = List.fold2 (fun og pos value -> 
                        og @ mergeSplitNLine comp.Type PortType.Output pos (fst value) (snd value)) [] (Array.toList outputTextPoints)outputValues
            outputEls @ inputEls
            
        | DFF | DFFE | Register _ |RegisterE _ | ROM1 _ |RAM1 _ | AsyncRAM1 _ | Counter _ | CounterNoEnable _ | CounterNoLoad _ | CounterNoEnableLoad _  ->
            (addText clockTxtPos " clk" "middle" "normal" "12px")
        | BusSelection (nBits, lsb) ->
            busSelectLine nBits lsb
        | Constant1 (_, _, dialogVal) -> 
            let align, yOffset, xOffset= 
                match transform.flipped, transform.Rotation with
                | false, Degree180
                | true, Degree0 -> "end",0.,5.
                | _, Degree90 -> "end",-15.,-5.
                | _, Degree270 -> "end",0.,-5.
                | _ -> "start",0.,-5.
            let fontSize = if dialogVal.Length < 2 then "14px" else "12px"
            addText {X = w/2. + xOffset; Y = h/1.5 + yOffset}  dialogVal align "normal" fontSize
        | BusCompare (width,y) ->
            (addText {X = w/2.-2.; Y = h/2.7-1.} ("=" + NumberHelpers.fillHexBignum width y) "middle" "bold" "10px")
        | BusCompare1 (_,_,t) -> 
            (addText {X = w/2.-2.; Y = h/2.7-1.} ("= " + t) "middle" "bold" "10px")
        // legacy component type: to be deleted
        | Input x
        | Input1 (x, _) | Output x ->
            (addText {X = w/2.; Y = h/2.7} (busTitleAndBits "" x) "middle" "normal" "12px")
        // The IO of an array component draws no width: see getComponentLegend.
        | BusOut _ | MuxOut _ | JoinOut _ | JoinIn _ -> []
        | Viewer (x) -> 
            (addText {X = w/2.; Y = h/2.7 - 1.25} (busTitleAndBits "" x) "middle" "normal" "9px")
        | _ when symbol.IsClocked -> 
            (addText (Array.head (rotatePoints [|{X = 15.; Y = float H - 11.}|] {X=W/2.;Y=H/2.} transform )) " clk" "middle" "normal" "12px")
        | _ -> []


    let outlineColour, strokeWidth =
        match comp.Type with
        | SplitWire _ | MergeWires -> outlineColor colour, "4.0"
        | NotConnected -> outlineColor colour, "4.0"
        | _ -> "black", "1.0"


    /// to deal with the label
    let addComponentLabel (comp: Component) transform colour = 
        let style = Constants.componentLabelStyle 
        let shownLabel = arrayPort |> Option.map (fun port -> port.ShownLabel) |> Option.defaultValue comp.Label
        // the box places the text, so a name longer than the component's own needs its own box
        let box =
            if shownLabel = comp.Label then symbol.LabelBoundingBox
            else (calcLabelBoundingBox {symbol with Component = {comp with Label = shownLabel}}).LabelBoundingBox
        let margin = 
            match comp.Type with
            | BusSelection _ | IOLabel -> Constants.thinComponentLabelOffsetDistance
            | _ -> Constants.componentLabelOffsetDistance

        let pos = box.TopLeft - symbol.Pos + {X=margin;Y=margin} + Constants.labelCorrection
        let text = addStyledText pos {style with DominantBaseline="hanging"}  shownLabel
        match Constants.testShowLabelBoundingBoxes, colour with
        | false, "lightgreen" when comp.Label <> "" ->
            let x,y = pos.X - margin*0.8, pos.Y - margin*0.8
            let w,h = box.W - margin*0.4, box.H - margin * 0.4
            let polyStyle = {defaultPolygon with Fill = "lightgreen"; StrokeWidth = "0"}
            let poly = makePolygon $"{x},{y} {x+w},{y} {x+w},{y+h} {x},{y+h}" polyStyle 
            [ poly ; text ]
        | false, _ ->           
            [text]
        | true, _ ->
            // Display label bounding box corners for testing new fonts etc.
            let dimW = {X=box.W;Y=0.}
            let dimH = {X=0.;Y=box.H}
            let corners = 
                [box.TopLeft; box.TopLeft+dimW; box.TopLeft+dimH; box.TopLeft+dimW+dimH]
                |> List.map (fun c -> 
                    let c' = c - symbol.Pos
                    makeCircle (c'.X) (c'.Y) {defaultCircle with R=3.})
            text :: corners
            
    let labelcolour = outlineColor symbol.Appearance.Colour

    // The style getComponentProperties SIZED this symbol against - see Symbol.arrayLegendStyle,
    // which is where the two are kept the same.
    let isArrayIO (ct:ComponentType) =
        match ct with
        | BusOut _ | MuxOut _ | JoinOut _ | JoinIn _ -> true
        | _ -> false

    let legendFontSize (ct:ComponentType) =
        match ct with
        | Custom _ -> Constants.customLegendFontSizeInPixels
        | ct when isArrayIO ct -> Constants.arrayLegendFontSizeInPixels
        | _ -> Constants.otherLegendFontSizeInPixels

    let legendFontWeight (ct:ComponentType) =
        if isArrayIO ct then "normal" else "bold"

    let legendOffset (compWidth: float) (compHeight:float) (symbol: Symbol) : XYPos=
        let pMap = symbol.PortMaps.Order
        let vertFlip = symbol.STransform.Rotation = Degree180
        let getNum  (edge: Edge) = 
            Map.tryFind edge pMap
            |> Option.map (fun lst -> lst.Length)
            |> Option.defaultValue 0
        let lhsPortNum = getNum Edge.Left
        let rhsPortNum = getNum Edge.Right
        let offset:XYPos =
            match lhsPortNum % 2, rhsPortNum % 2, symbol.Component.Type with
            // The IO of an array component, before the port-parity rules below. Those nudge the
            // legend ten pixels away from a lone port to leave room for the port's NAME, and these
            // have none - so the nudge only pushed the legend off centre, one way for the three
            // that have their single port on the left and the other way for the join that has its
            // on the right. What they do need is the chevron shift added below.
            | _, _, (BusOut _ | MuxOut _ | JoinOut _ | JoinIn _) -> {X = 0.; Y = 0.}
            | 1, 0, Custom _ -> {X = 10.; Y = 0}
            | 0, 1, Custom _ -> {X = -10.; Y = 0}
            | _, _, Custom _ -> {X = 0; Y = 0}
            | _, _, MergeN _ | _, 1, SplitN _ -> {X = 0.; Y = Constants.legendVertOffset * 1.1 * -3.}
            // legend one line up, clear of the SHIFT input port legend
            | _, _, Shift _ -> {X = 0.; Y = Constants.legendVertOffset * (if vertFlip then 0.5 else -3.)}
            | _, _, Not -> {X=0;Y=0}
            | _, _, IsBinaryGate -> {X=0;Y=0}
            | 1, 1, _ -> {X = 0.; Y = Constants.legendVertOffset * (if vertFlip then 0.5 else -3.)}
            | 0, 0, _ -> {X = 0.; Y = 0.}
            | 1, 0, _ -> {X = 10.; Y = 0.}
            | 0, 1, _ -> {X = -10.; Y = 0.}
            | _ -> failwithf "What? Can't happen"

        /// The IO shapes are a rectangle with a chevron on one end, and the chevron is the last
        /// fifth of the width. Centring the legend on the whole width therefore puts it a tenth of
        /// the way into the point, which reads as pushed to the right - most visibly on the array
        /// components, whose legends are words rather than a bit count. Centred on the body
        /// instead. Applies to every component drawn with that outline, which is why it is here
        /// rather than beside the array types.
        let chevronShift =
            match symbol.Component.Type with
            | Input _ | Input1 _ | Output _ | BusOut _ | MuxOut _ | JoinOut _ | JoinIn _ ->
                {X = -compWidth * 0.1; Y = 0.}
            | _ -> {X = 0.; Y = 0.}

        // The legend is drawn with a HANGING baseline, so Y is its top and centring it means
        // lifting it by half its height. A flat 7 is half of the 14px nearly every legend is set
        // in, so it centres those exactly - and it is left alone for them, since a legend that has
        // looked right for years should not move because something else needed a smaller font.
        // Array IO is that something else, and takes half of the size it is actually drawn in.
        let halfTextHeight =
            if isArrayIO symbol.Component.Type then legendFontSize symbol.Component.Type / 2. else 7.

        {X=compWidth / 2.; Y=compHeight / 2. - halfTextHeight}
        + offset + chevronShift

    // Put everything together 
    (drawPorts PortType.Output comp.OutputPorts showPorts symbol)
    |> List.append (drawPorts PortType.Input comp.InputPorts showPorts symbol)
    |> List.append (drawPortsText (comp.InputPorts @ comp.OutputPorts) (CanvasStateAnalyser.portNames comp.Type ||> List.append) symbol)
    |> List.append (drawCorners showCorners symbol) // HLP23 AUTHOR: BRYAN TAN
    |> List.append (addLegendText 
                        (legendOffset w h symbol) 
                        (arrayPort
                         |> Option.bind (fun port -> port.Legend)
                         |> Option.defaultValue (getComponentLegend comp.Type transform.Rotation))
                        "middle" 
                        (legendFontWeight comp.Type) 
                        ($"{legendFontSize comp.Type}px"))
    |> List.append (addComponentLabel comp transform labelcolour)
    |> List.append (additions)
    |> List.append (drawMovingPortTarget symbol.MovingPortTarget symbol points)
    |> List.append (createBiColorPolygon points colour outlineColour opacity strokeWidth comp)

//----------------------------------------------------------------------------------------//
//---------------------------------View Function for Symbols------------------------------//
//----------------------------------------------------------------------------------------//

type private RenderSymbolProps =
    {
        Symbol : Symbol 
        ArrayPort : ArrayPortDisplay option
        /// the component's type in the copy of an array component being shown, where it is not Symbol's
        TypeInCopy : ComponentType option
        Dispatch : Dispatch<Msg>
        key: string
        Theme: ThemeType
    }

/// View for one symbol. Using FunctionComponent.Of to improve efficiency 
/// (not printing all symbols but only those that are changing).
let private renderSymbol =
    
    FunctionComponent.Of(
        fun (props : RenderSymbolProps) ->
            let symbol =
                match props.TypeInCopy with
                | Some compType -> Optic.set (component_ >-> type_) compType props.Symbol
                | None -> props.Symbol
            let ({X=fX; Y=fY}:XYPos) = symbol.Pos
            let appear = symbol.Appearance
            g ([ Style [ Transform(sprintf $"translate({fX}px, {fY}px)") ] ]) 
                [
                    // an SVG title is what the browser shows when the pointer rests on the group
                    match props.ArrayPort with
                    | Some port -> Fable.React.Standard.title [] [ str port.Hover ]
                    | None -> ()
                    yield! drawComponent symbol props.Theme props.ArrayPort
                ]
            
        , "Symbol"
        , equalsButFunctions
        )


/// `highlighted` are the symbols to show picked out for a reason outside the draw block - see
/// DrawModelType.Highlighted. The colour is applied to the symbol VALUE the renderer is given, not
/// to the model: the props are what React memoises on, so a symbol whose highlight changes redraws
/// and one whose does not is left alone, exactly as for any other change to it.
///
/// `arrayPorts` is a prop for the same reason, and is empty except on an array component's sheet.
let view
        (model : Model)
        (highlighted: Set<ComponentId>)
        (arrayPorts: Map<ComponentId, ArrayPortDisplay>)
        (dispatch : Msg -> unit) =
    /// View function for symbol layer of SVG
    let toListOfNotMovingAndMoving map =
        let listNotMoving = 
            Map.filter (fun _ sym -> not sym.Moving && sym.Annotation = None) map
            |> Map.toList
            |> List.map snd
        let listMoving =
            Map.filter (fun _ sym -> sym.Moving && sym.Annotation = None) map
            |> Map.toList
            |> List.map snd
        listNotMoving @ listMoving

    model.Symbols
    |> toListOfNotMovingAndMoving
    |> List.map (fun ({Id = ComponentId id} as symbol) ->
        renderSymbol
            {
                Symbol =
                    if Set.contains symbol.Id highlighted then
                        Optic.set (appearance_ >-> colour_) Highlighted.compColour symbol
                    else symbol
                ArrayPort = Map.tryFind symbol.Id arrayPorts
                TypeInCopy = Map.tryFind symbol.Id model.TypesInCopy
                Dispatch = dispatch
                key = string id
                Theme = model.Theme
            }
    )
    |> ofList
    //|> TimeHelpers.instrumentInterval "SymbolView" start

/// init function for initial Symbol Model
let init () = 
    { 
        Symbols = Map.empty; CopiedSymbols = Map.empty
        Ports = Map.empty ; InputPortsConnected= Set.empty
        OutputPortsConnected = Map.empty; Theme = Colourful
        TypesInCopy = Map.empty
        HintPane = None
    }, Cmd.none
