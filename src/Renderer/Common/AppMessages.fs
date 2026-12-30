/// The words Issie says to the user, where they are long enough to be worth reading as prose.
///
/// WHAT IS HERE. The Info window's four written tabs, the waveform simulator's five help panels,
/// the memory help, the twenty field explanations in the Properties pane, and the confirmation
/// popups whose body is several sentences rather than one - thirty-five messages, about 25,000
/// characters. They were spread through the view functions that show them, written as React
/// element trees with the words threaded between `str` and `bSpan` and `li` - fine to render and
/// very hard to read, which is a problem for text whose only job is to read well. Written as
/// markdown here, the whole of Issie's long-form help can be read end to end and reviewed as
/// writing.
///
/// WHAT IS NOT HERE, and should not be moved in.
///
/// - Short labels, button captions and headings. A caption is easier to judge beside the button it
///   sits on than in a list of thirty other strings.
/// - The Catalogue's component tooltips. They are short, they are one per component, and each sits
///   beside the component type it describes, which is what makes them easy to keep true.
/// - One-line confirmation bodies - "The current sheet has unsaved changes." A sentence that short
///   belongs with the buttons it is explaining.
/// - `failwithf` and `Log` messages. They are addressed to whoever is maintaining Issie, not to
///   the user, and belong at the point that fails.
/// - Anything assembled from a design: the components in a combinational loop, the ports of a
///   mismatched instance. The sentence around such a list can live here; the list cannot.
/// - The Keyboard Shortcuts tab, which is generated from the shortcut table so that it cannot
///   drift from the keys that actually fire.
///
/// THE RISK THIS RUNS. Text kept away from the code that shows it goes stale - Issie has had that
/// exact bug, a help menu item whose name had drifted from the panel it opened, so that choosing
/// it said "Feature not explained". What limits it is that only the words moved: which message to
/// show, and when, stays at the point that shows it, so a message cannot be reached by a route
/// this module knows nothing about. Every entry also carries a comment saying what it is and where
/// it appears, which is what makes an entry that no longer matches its use site noticeable while
/// reading.
///
/// That is weaker than a check. `MarkdownTests` reads every message here and fails on one that
/// will not render, but nothing yet fails on an entry that has quietly stopped being used, or on a
/// comment that has stopped being true. Both would be worth adding - the first is a source scan
/// for each entry's name, of the kind `SourceHygiene` already does for printf.
///
/// Markdown is rendered by `Markdown.render` - see that module for the subset supported. Tooltips
/// are the exception: they are drawn by CSS from a `data-tooltip` attribute, which can hold text
/// and nothing else, so tooltip entries are plain sentences with no markup.
module AppMessages

//---------------------------------------------------------------------------------------------//
//------------------------------------------INFO WINDOW-----------------------------------------//
//---------------------------------------------------------------------------------------------//

/// The tabs of the Info window, which opens from the Info button and from "New to Issie? Start
/// here" on the startup menu. Its Keyboard Shortcuts tab is not here: it is generated.
module Info =

    /// Tab 1, and what the window opens on. The first five minutes in order, then what happens
    /// when something is wrong, then the two facts about Issie that cannot be worked out by
    /// looking at the screen. It says what to DO before it says what Issie is: somebody who has
    /// just launched an application wants to get somewhere.
    let gettingStarted = """
# The first few minutes

1. Press **Open demo project** and pick one. The demos reset every time you open them, so nothing you do to
   them can harm things. Or press **New project** and start your own.
2. Place components from the **Catalogue** on the right: drag one onto the sheet, or click it and
   click where you want it. Hover on any of them to read what it does, or type in the search box to
   find something.
3. Wire them up by dragging from one port to another. Issie routes and tidies the wires itself; When you move
   a component the wires follow. You can drag a wire segment if you want to manually change the autorouting.
4. Select a component and open **Properties** to set its width, its label and its options.
   Hover for explanations.
5. Press **Simulations** → **Step Simulation** to set inputs, read outputs, and step through clock cycles, or **Wave
   Simulation** to watch a clocked design over time.
6. Check out the **Tips and Features** tab here for things people often miss.

# Issie will tell you if something is wrong

You do not have to find mistakes yourself. Every error says what is wrong and how to correct it,
highlighting the components and wires responsible on the schematic.

# Two things worth knowing early

- **Designs are hierarchical**. Any sheet can be used inside another as a 'custom component', any
  number of times - they are in the 'This project' section of the Catalogue. Use them as you would
  use any other component. The Sheet menu draws the whole hierarchy as a tree.
- **Every clocked component (drawn with a blue fill) uses the same clock, Clk**. You never wire a
  clock up: all Clk ports are connected together automatically. In the waveform viewer the
  vertical lines are the active clock edges, one per cycle.

# Where to read more

Issie, after 7 years of development, is now very feature-rich. It will try to show you features only when you need them without
cluttering the screen. Some features are not obvious, and some are advanced. So you may want
more structured information about Issie

- [User Tutorial](userGuide.html) — beginner's tutorial: one page to follow, building a simple design
  from an AND gate up to a clocked circuit with a waveform simulation
- [Features](features.html) — what Issie can do
- [Schematic Editor Features](coolFeatures.html) — the many ways the schematic editor lets you change a schematic.
- [Custom Properties](parameterSystem.html) — Advanced. building one sheet that works at any bus width
- [Verilog Components](verilogComp.html) — writing a component's logic in Verilog instead of
  drawing it
"""

    /// Tab 2. The things people most often do not find. A table so that the name of each is
    /// scannable down the left without reading the explanations.
    let tips = """
| | |
|---|---|
| Right-Click Menus | Explore the Right-Click Menus to find context-dependent operations |
| Search the Catalogue | The Catalogue's search box matches what a component is for as well as its name, so 'subtract' finds the N bits XOR and 'invert' finds Not |
| Hover a Properties field | Every field in the Properties tab explains what it sets, and common mistakes, when you hover on the field name |
| Drag from the Catalogue | Drag a component out of the Catalogue and drop it where you want it, rather than clicking twice |
| Probe a wire | With either simulator running, rest the mouse on any wire of the schematic to read the value it carries - at the waveform cursor's cycle, or at the step simulator's current clock tick |
| Waveforms and the schematic | Hover a waveform's name to light up its component and wires on the schematic; the button beside the name opens the sheet it lives on. Right-click a component or wire on the schematic to add waveforms to the viewer |
| Zoom keys | [[Ctrl +]] and [[Ctrl -]] zoom whatever you are looking at - the schematic, or the waveforms. [[Ctrl 0]] fits the whole sheet on the screen, which is the one to reach for most. Add [[Alt]] to any of the three to zoom the application itself instead |
| Sheet descriptions | Add short descriptions to your design sheets |
| Copy, Paste | Use copy and one or more Pastes (keys or on-screen buttons) to make duplicate components with the same name and increasing numbers. Copy multiple items onto the same sheet or a new sheet |
| Undo, Redo | From onscreen buttons or keys - use them, they work well! |
| 2-MUX properties | Swap 0/1 inputs in properties if this makes a neater diagram |
| Counters, Adders | Hide inputs/outputs you do not need from properties |
| Set Default input values | Set the input values you want in the step simulator and 'click set default inputs', or set individually in input properties. This will remember the values for both step simulator and waveform viewer |
| Use properties | Use properties to change labels, bus widths, etc of all components. |
| Use radix for constant values | Enter constant values for constants and bus comparators in the radix which makes most sense - they will display as you have entered it. |
| Position labels, rotate and flip components | Drag or rotate (key) labels, reposition, rotate or flip components, drag wires, as needed to get a neat schematic. You can select and reposition multiple components |
"""

    /// Tab 3. What to send when reporting a bug, in the order it is useful to collect it.
    /// What a bug report has to tell us that Issie cannot work out for itself.
    ///
    /// **Data rather than prose, because they are needed in two places**: read here, and again as a
    /// form to fill in inside the report the Copy button produces. Written once so the two cannot
    /// come apart - the same reason the keyboard shortcut table is generated from the dispatch
    /// table rather than written out.
    ///
    /// Everything a machine can answer - version, platform, what Issie complained about - is
    /// collected automatically and is deliberately not asked for here.
    let bugReportQuestions =
        [ "What did you do that led to the unexpected behaviour?"
          "What did you expect to happen?"
          "What happened instead?"
          "Please attach the project as a zip file, deleting the (possibly large) backup "
          + "directory first - most bugs cannot be found without the design that caused them."
          "If you know them, what exact steps reproduce it from a freshly opened project?" ]

    let bugReport =
        let questions =
            bugReportQuestions
            |> List.mapi (fun i q -> $"{i + 1}. {q}")
            |> String.concat "\n"

        $"""
If you think Issie is not working it is very helpful if you can give us details: we usually answer
and fix bugs, if they exist, very quickly.

Press **Copy error report** below, then paste what you get into an email to us or into a new issue
at [github.com/tomcl/ISSIE/issues](https://github.com/tomcl/ISSIE/issues). It already contains your
Issie version, your machine, and everything Issie has complained about this session - so all that
is left is to answer these, which are included in what you paste:

{questions}
"""

    /// Tab 4. Version, who wrote Issie, and what it is written in. Fourth because nobody opened
    /// this window for it. Takes the version because that is a fact about the build, not text.
    let about (version: string) = $"""
# Version

{version}

# Acknowledgments

ISSIE was created in 2020 by Marco Selvatici (EIE 3rd year) as his BEng final year project. The
original waveform viewer was created by Edoardo Santi (EEE 3rd year) during Summer UROP work. The
new F# schematic editor was written as 2021 coursework by HLP students in EEE, and particularly
Team 4. The new editor was integrated by Jo Merrick (EIE 3rd year) for her BEng final year project.
In Spring 2022 the HLP class implemented a draw block with component rotation and much better
routing. In Summer 2022 Jason Zheng rewrote the waveform simulator, Aditya Despande wrote the truth
table generator, and Archontis Pantelopoulos spent all Summer on a UROP writing the Verilog entry
block and making many improvements. In 2023 HLP students implemented intelligent routing, Yujie
Wang made the simulator faster, and Petra Ratkai implemented a much better Verilog compiler. in
2025 the HLP class innovated the first parameter system. In 2026 Samuel Wang updated the build
system with autogenerated binaries. Beth Cham improved the Verilog compiler.

# Technology

ISSIE is written in [F#](https://fsharp.org/) compiled to Javascript by
[FABLE](https://fable.io/) and running under the [Electron](https://www.electronjs.org/) framework
"""

//---------------------------------------------------------------------------------------------//
//---------------------------------WAVEFORM SIMULATOR HELP--------------------------------------//
//---------------------------------------------------------------------------------------------//

//---------------------------------------------------------------------------------------------//
//------------------------------------CONFIRMATION POPUPS---------------------------------------//
//---------------------------------------------------------------------------------------------//

/// The bodies of popups that stop and explain before doing something. Only the ones that are
/// several sentences of explanation are here. A one-line body - "The current sheet has unsaved
/// changes." - stays beside the buttons it belongs to, where it is easier to judge than in a list.
///
/// The buttons, and what they do, stay in the code: what moves is the paragraph that has to
/// persuade the user which button to press.
module Confirm =

    /// Before adding a parameter to a sheet for the first time. The first parameter is the moment
    /// to explain what the feature is for, because until then nothing in the pane hints at it -
    /// and it is a feature a design can perfectly well never use.
    let usingParameters = """
A named property of a sheet has a value - a width, a count - so that one sheet can
serve a family of designs. Defining one needs a name, a description, and a default value.

Properties have integer values set separately in each instance (component on schematic) of this sheet, and take the default
value when there are no instances. So the same sheet can appear at several sizes in one design.

This is an advanced feature: you can ignore it in designs that do not need it.
"""

    /// Before making the first array component in a project. As with the first property, this is
    /// the moment to say what the feature is for: until one exists nothing in the editor hints that
    /// array sheets are there, and it is a feature a design can perfectly well never use.
    /// What the New array component sheet dialog says before anything else: what it is about to make,
    /// and the far simpler thing most people wanting "an array" actually want.
    ///
    /// Said FIRST and on its own, because somebody who wanted the simple thing should be able to
    /// leave before reading a page about the advanced one. Pasting an array copies components and
    /// wires as they are; an array component is a sheet whose hardware is n copies of itself, which
    /// is more to learn and is only worth it when the copies have to join up.
    let arrayComponentIsAdvanced = """
This dialog makes an **array component sheet**: a design sheet on which you draw one copy of some logic.
The **array component** it defines is an array of copies of that logic.

It is an advanced feature. The simpler way to make an array is to copy a group of components and
wires and paste an array of them onto a sheet - **Edit > Paste array...**
"""

    let usingArraySheets = """
An **array component sheet** defines an **array component** with the same name. You draw one copy on the
sheet, and the component's hardware is several copies of what is drawn - one per value of a loop variable. Draw one bit of an adder and get an adder of any width;
draw one register and get an array of registers making a register file.

The sheet's Properties pane says how many copies there are, and the loop variable counts from 0 to one less than that.
You can use the loop variable in the properties of components on the sheet to make copies differ.

While an array component sheet is open, four more components appear under **Array components** in the
Catalogue. They say how each copy joins with other copies, or with the array component's own
ports:

- **Join out** and **Join in** pass a value from one copy to another. Each *Join* has a label, and a channel number. Both must match to connect.
For example,
to make an adder carry chain, where *i* is the loop variable, a *Join out* of the i-th copy is labelled "Carry" and numbered i+1,
and a *Join in* of the i-th copy is labelled "Carry" and numbered i.
- **BusOut** makes an output port from each copy's value joined into a single bus in loop variable order.
- **MuxOut** takes one value from each copy as inputs to a MUX which selects one. A *MuxOut* will expose the MUX select input and output
so that the design can choose which copy's value to read. 
- **Input** port goes to every copy.
- **Output** generates one port per copy, numbered by the loop variable.
- To make a **DEMUX** (inverse of MuxOut) use a bus comparator with comparison constant the loop variable.
"""

    /// Before opening the array multiplier demo, from Open demo project.
    let arrayDemo = """
This demo uses the experimental and complex **array component** feature, which allows an array of
hardware to be written by defining a single copy.

- Array outputs can be parallel, joined into a single bus, or multiplexed.
- Array copies can be joined to the next copy, as in an adder carry chain.

Report any bugs as an Issie issue at
[github.com/tomcl/ISSIE/issues](https://github.com/tomcl/ISSIE/issues).
"""

    /// Before duplicating a sheet. Duplication is usually the wrong tool: what people want is
    /// several instances of one sheet, which is what a custom component already is.
    let duplicateSheet = """
Duplicating a sheet is only necessary if you intend to implement similar but different versions of
the sheet. If you want copies of sheet hardware you can add the sheet multiple times as a component
from **This Project** in the Catalogue.
"""

    /// After a project written before ids were integers has been converted on the way in. Said
    /// once, when it happens, and never again for that project - the files are in the new form
    /// from then on. It is worth saying because every file of the project has just changed, which
    /// anyone keeping their work under version control is about to see.
    let idsConverted (sheets: string list) = $"""
Issie has updated the internal component identifiers in this project to its current format.

{List.length sheets} sheet file(s) were rewritten: {String.concat ", " sheets}.

Your design is unchanged - this only affects how components are named inside the saved files, and
it happens once. If you keep this project under version control you will see every sheet as
modified.
"""

    /// After opening a design with sheets that ask for a later Issie than this one: each sheet and
    /// the version it asks for (SheetInfo.MinIssieVersion). `version` is the Issie running.
    let needsLaterIssie (version: string) (sheets: (string * string) list) =
        let requirements =
            sheets
            |> List.map (fun (sheet, required) -> $"- **{sheet}** requires Issie v{required} or later")
            |> String.concat "\n"

        $"""
{requirements}

These loaded sheets have been marked as requiring a version of Issie later than the one you are
using ({version}).

You can exit Issie now, download the latest Issie version from
[github.com/tomcl/issie/releases/latest](https://github.com/tomcl/issie/releases/latest), and reload.

If you continue with this design it is possible that parts of it will not work correctly.
"""

    /// Opening a folder that holds sheets but no `.dprj` marker. Issie can open it either way, so
    /// this offers to put the marker back rather than refusing the folder or writing to it
    /// uninvited.
    let missingProjectFile (folder: string) = $"""
'{folder}' holds Issie sheets but no .dprj project file, which is what marks a folder as an Issie
project.

Issie can open it either way. Adding {folder}.dprj (which is usually an empty file) lets it be recognised as a project in future.
"""

//---------------------------------------------------------------------------------------------//
//---------------------------------PROPERTIES PANE FIELDS---------------------------------------//
//---------------------------------------------------------------------------------------------//

/// What each field in the Properties pane means, shown when its label is hovered.
///
/// PLAIN TEXT, not markdown. These are drawn by CSS from a `data-tooltip` attribute, which holds
/// characters and nothing else - there is nowhere for a `<b>` to go. Keep each to what the field
/// does and, where there is one, the thing people get wrong.
///
/// Keyed by the label the field displays, which is what makes a field acquire its explanation by
/// being labelled: no call site passes anything, the same label reads the same way wherever it
/// appears, and a label with no entry here renders with no tooltip rather than the wrong one.
/// A label that is reworded loses its explanation, which is the safe direction to fail in.
module Fields =

    /// Explanations, keyed by the exact label text the field shows.
    ///
    /// Labels are written once, in the module that builds the field, and matched here verbatim: a
    /// label that is reworded loses its tooltip rather than showing the wrong one, which is the safe
    /// direction for a mismatch to fail in.
    let tips: Map<string, string> =
        Map [
            // ---- identity ----
            "Name",
                "The label drawn by the symbol. It identifies the component in error messages, the \
                 waveform viewer, and generated Verilog, and must be unique on this sheet."
            "Instance name",
                "The label of this custom component instance. Changing the label does not rename the \
                 sheet or any other instance."

            // ---- widths ----
            "Width (bits)",
                "The width of this component's bus. Widths must agree at both ends of every wire, so \
                 changing this usually fixes a 'wrong wire width' error. Enter a number greater than 0, \
                 or an expression using the sheet's properties, such as WIDTH or WIDTH+1."
            "Output width (bits)",
                "The width of the output bus. The single input bit is copied onto every output bit."
            "Top (LSB) output width (bits)",
                "The number of input bits that go to the top output. The rest go to the bottom output. \
                 Flip the component vertically if you want the least significant bits at the \
                 bottom instead."
            "Address width (bits)",
                "The number of address bits: n bits gives 2^n locations. This can be an expression in \
                 the sheet's properties. Changing the width keeps existing contents; any that no longer \
                 fit are reported when the design is simulated."
            "Data width (bits)",
                "The number of bits in each memory location. This can be an expression in the sheet's \
                 properties. Changing the width keeps existing contents; any values that no longer fit \
                 are reported when the design is simulated."
            "Width",
                "The number of bits this output takes from the input bus."
            "LSB",
                "The number of the lowest input bit in this output. Bit 0 is the least significant."
            "Least Significant Bit number selected: lsb",
                "The number of the lowest input bit selected. Bit 0 is the least significant. With \
                 a width of 4 and an LSB of 8 the output is bits 11 down to 8 of the input."
            "Compare with",
                "The output is 1 when the input bus equals this value and 0 otherwise. Enter a decimal \
                 value, or use an 0x or 0b prefix for hex or binary."
            "Default value if input is undriven",
                "The value of this input in simulation when undriven. Top sheet inputs in the waveform \
                 viewer are always undriven, so set their values here. Both simulators use this value."

            // ---- array design sheets ----
            "Channel number",
                "The channel this join uses. A Join out and a Join in with the same name and channel \
                 number are connected, wiring one copy to another. Usually an expression in the \
                 sheet's loop variable, so a carry chain is a Join out numbered i+1 against a Join in numbered i. The only name allowed is the loop \
                 variable, and the number must not be negative in any copy."

            // ---- shape ----
            "Number of inputs",
                "The number of input ports. Reducing this deletes wires connected to the removed ports."
            "Number of outputs",
                "The number of output ports. Reducing this deletes wires connected to the removed ports."
            "Optional Ports",
                "Ports you do not need can be removed. An unticked Cin behaves as \
                 0; an unticked Cout is removed and needs no connection."
            "Optional Inputs",
                "Ports you do not need can be removed. Without Load the counter \
                 only counts; without Enable it counts every clock cycle."
            "Ports",
                "The inputs and outputs of this instance, with widths. Right-click the symbol to move \
                 ports."

            // ---- appearance ----
            "Width Scale",
                "Stretches the symbol horizontally. Issie sizes a custom component to fit the port \
                 labels; use this to change the size."
            "Height Scale",
                "Stretches the symbol vertically. Issie sizes a custom component to fit the port \
                labels; use this to change the size."

            // ---- values ----
            "Constant value (decimal, 0x hex or 0b binary)",
                "The value this component drives, in decimal, hex or binary: 42, 0x2a or 0b101010, or an \
                 expression using the sheet's properties. The schematic shows a number as you typed it."
            "Compare with (decimal, 0x hex or 0b binary)",
                "The output is 1 when the input bus equals this value and 0 otherwise. Enter decimal, \
                 hex or binary: 42, 0x2a or 0b101010, or an expression using the sheet's properties."

            // ---- the sheet itself ----
            "Sheet Description",
                "A sentence about what this sheet does. Shown in the Sheet menu, and in the properties \
                 of custom components made from this sheet."
        ]

/// Why the Truth Table tab will not make a table, shown by its "Why is there no table?" button.
///
/// Plain sentences with no markup, like the field explanations above: these go to
/// `Notifications.errorPropsNotification`, which draws its text into a Bulma notification and
/// holds characters and nothing else.
///
/// Neither message names the components at fault, which is the rule this module states: a list
/// assembled from a design cannot live here. They are highlighted on the schematic instead, which
/// says the same thing better - the reader looks at the circuit rather than matching labels - and
/// it is what lets these two stay one sentence each. The two conditions are tested in order, so
/// each message may assume the one before it has already been ruled out.
module TruthTable =

    /// First: a table of a circuit with state has no meaning, whatever its widths.
    let notCombinational =
        "A truth table lists an output for every combination of the inputs, so it can only be made \
         for combinational logic. The clocked components are highlighted on the schematic. To \
         tabulate the combinational part, select the components you want and use 'Truth Table for \
         selected logic'; to see the whole sheet working over time, use the Wave Simulation tab."

    /// Second, once the logic is combinational: it must also be narrow enough to read. The limit
    /// is passed in rather than written here, so that it cannot drift from the one the simulator
    /// enforces - TruthTableTypes.Constants.maxTruthTableBusWidth.
    let busTooWide (maxWidth: int) =
        sprintf
            "A truth table lists an output for every combination of the inputs, so it is made only \
             for logic up to %d bits wide. The components carrying wider buses are highlighted on \
             the schematic. To tabulate a narrower part, select the components you want and use \
             'Truth Table for selected logic'"
            maxWidth

/// The collapsible "Expression syntax" note under the Properties pane, shown only on a sheet that
/// declares properties. Every numeric box in the pane accepts an expression, but until a sheet has
/// a property there is nothing to write in one except the number the box already holds, so the
/// note would be advertising a feature with no use. See ParameterView.expressionSyntaxHelp.
module Expressions =

    let title = "Expression syntax"

    /// Kept to what can be typed. Why one would - a sheet at several sizes in one design - is
    /// explained where properties are declared, and repeating it here would bury the grammar,
    /// which is the one thing that cannot be guessed.
    let syntax = """
Any numeric box in this pane takes a *property expression* as well as a number. It is worked out whenever a
property changes, so a width written as `w*2` follows `w`.

Property expressions can contain:

**Values**: whole numbers of any size, and the name of any property this sheet declares. A name
starts with a letter and continues with letters and digits. Capitals matter: `W` and `w` are different
properties. In an array component the loop variable can be used too, and the simulation checks a value in every copy.

**Bases**: a number may be written in hex as `0x1F` or in binary as `0b11111`, as well as in
decimal. Useful in the boxes that take a value rather than a width - a constant's, and what a bus
comparator compares against. A constant or comparison value written as a number is shown as
you typed it. A number inside an expression that uses a property is shown back in decimal.

**Operators**: `+`, `-`, `*`, `/`, `%`, `<<`, `>>`, and brackets. Division and remainder are
whole-number: `7/2` is `3`. `*`, `/` and `%` bind tighter than `+` and `-`, which bind tighter than
the shifts `<<` and `>>` - so `w+1<<2` shifts the sum, as it would in Verilog.

**Shifts**: `a<<b` doubles `a` `b` times, and `a>>b` halves it `b` times, so `1<<w` is the number of
values a `w`-bit bus can take. Halving rounds down, and keeps the sign: `-5>>1` is `-3`, `5>>1` is `2`. The number
of places may not be negative.

**Functions**: `clog2(n)` is the number of bits needed to count `n` things - the address width of
an `n`-word memory. `min(a,b)` and `max(a,b)` take the smaller and the larger. Their names may be
written in any case, and none of them can be used as a property name.
"""

/// The Memories info button, beside a RAM or ROM's properties. How initial data works, which is
/// the thing people get wrong about memories.
module Memories =

    let title = "Issie Memories: how RAM and ROM data works"

    let help = """
- RAMs and ROMs need to have initial data contents defined. For RAMs the fixed initial data is
  reset for clock cycle 0 whenever a simulation is started, the RAM data can change during
  simulation.
- The default initial data is all 0s. Initial data is stored with the design sheet and may be
  viewed or modified with the memory editor from properties. The editor can change locations
  numbered higher than 15 by entering a number in the 'first location displayed' box.
- During the Step or Waveform Viewer simulation RAM data can be viewed, but not manually changed.
  RAM data may change as the result of writes. These changes don't affect the initial data.
- When using external tools like an assembler it is useful to enter RAM or ROM initial data from a
  text file. Memory data can be written to a file with extension '.ram'. If a '.ram' file is placed
  in the project directory a RAM or ROM component can be linked to the file, or unlinked, by
  selecting it from the properties page.
- Linked memories will have initial data updated to latest file contents, if they change. Update is
  automatic when a new simulation is started and otherwise will happen if needed when the Issie
  screen refreshes.
- A memory's address and data widths can be written as expressions in the sheet's properties, so
  one memory can be several sizes in one design - one per set of values the sheet is used at. There
  is still only one set of initial data for all of them, so the editor refuses a value that would
  not fit the smallest of those sizes, as does linking a '.ram' file. Changing a width never throws
  data away: data that no longer fits is reported when the design is simulated.
"""

/// The waveform simulator's help panels. Three of these names come from the "WaveSimHelp"
/// right-click menu in ContextMenus.fs and must stay spelled the same as the items there; the
/// other two come from the viewer's own Info button. The names are matched in
/// UIPopups.viewWaveInfoPopup, which is where that correspondence is enforced.
module WaveHelp =

    /// "Getting Started" - the viewer's Info button opens on this.
    let gettingStarted = """
- The waveform viewer can show waveforms selected from **any sheet** in the design being simulated.
- Choose the top sheet you want to simulate and press **Start**. The top sheet's own inputs and
  outputs are shown straight away. Press the **Select Waves** button to change which waveforms are
  viewed - any signal on any sheet can be shown. See the selection popup info button for more info.
- Use [[Ctrl +]] and [[Ctrl -]] to show fewer or more clock cycles. The same two keys zoom the
  schematic when the schematic has the keyboard: they zoom whatever you are looking at. Add [[Alt]]
  to zoom the whole application instead. The **Info** button lists every key for your platform
  under **Keyboard Shortcuts**.
- Drag the **grey horizontal divider bar** to make the waveform viewer wider.
"""

    /// "Viewing Waveforms" - from the viewer's right-click help menu.
    let viewingWaveforms = """
- Hover on a waveform name to see component and connections highlighted in editor.
- Drag waveform names to reorder waveforms; Click the x button to delete a waveform.
- Click on waveforms to change the highlighted clock cycle: see values of signals for this cycle on
  the righthand side.
- Use the right-hand input box to move to a new highlighted cycle number, or the arrows to change
  current cycle.
- Drag the scrollbar to scroll. When the thumb is at the righthand side drag it more to extend the
  simulated cycles.
- Use the lefthand zoom buttons to zoom out or in. Use the radix buttons to change display radix.
"""

    /// "Waveform and RAM selection" - from the viewer's right-click help menu.
    let selection = """
- The waveform viewer can view signals on **any sheet** in the design being simulated.
- Use 'select waves' window to select which waveforms are viewed. The search box allows them to be
  selected by part of name. Alternatively, expand groups to explore design and find components and
  ports.
- The waveforms you view can be changed whenever the simulation is running. It is good practice to
  delete waveforms you are not using, and order waveforms logically.
- Use 'select RAM' to view RAMs showing contents, read and write location, in the current (cursor)
  cycle.
- Selected waveforms are preserved from one simulation to the next.
"""

    /// "Instructions" - the long one, from the viewer's own Info button.
    ///
    /// The scroll bullet used to draw the zoom-out and zoom-in icons inline, from DiagramStyle.
    /// Markdown holds text, so it names the controls instead - which also survives the icons being
    /// redrawn.
    let instructions = """
- Hover mouse over a waveform name in the viewer to see it highlighted on the current schematic
  sheet.
- Change schematic sheet to view or alter components on subsheets.
- Drag names to reorder waveforms, use delete icon to delete, use **Select Waves** to add or delete.
- Scroll or use **Scrollbar arrows** and the **zoom out and zoom in** controls to show which cycles
  to display.
- Move the coloured **cursor clock cycle** using **a click on the waveforms,** the **cursor box
  number,** **box controls,** or the [[Left]] and [[Right]] arrow keys once you have clicked anywhere in
  this pane. They step the cursor until you click the schematic or type in a box.
- The column to the right of the waveforms shows signal values in the cursor cycle
- Drag the **grey vertical divider** to alter the screen space used by waveforms
- Waveforms will scroll vertically if you select more than will fit on the screen.
- Use **Select RAM** to view RAM contents for the current cycle.
- Use **Bin Hex uDec sDec** buttons to change the display radix.
- [[Ctrl +]] and [[Ctrl -]] show fewer or more clock cycles. Add [[Alt]] to zoom the whole
  application instead.
"""

    /// "Miscellaneous" - from the viewer's right-click help menu.
    let miscellaneous = """
- During a simulation you can move to any sheet and view or edit the design. When any part of the
  design, or linked memory contents files, changes the green update button will be enabled allowing
  update to the newer design.
- You can change default values for sheet inputs in Input component property boxes. The top sheet
  inputs of the simulation are given these values throughout the simulation. Adjustable values
  anywhere else in the design can be implemented using constants.
- The waveform radix can be changed. When waveforms are too small to fit binary this will be
  changed to hex. Numeric values not displayed on the waveform can be viewed using the cursor and
  the righthand panel.
"""

    /// Shown when a help panel is asked for by a name nothing here answers to - which can only
    /// happen if the menu in ContextMenus.fs and the names matched in UIPopups have drifted apart.
    /// Says what to do next rather than leaving the user in the help system with nothing.
    let noHelpFor (feature: string) = $"""
There is no help written for '{feature}' - this is a fault in Issie, and we would like to know about
it (Info -> Bug Reports).

The Info button at the top of the waveform viewer has instructions covering everything it can do.
"""
