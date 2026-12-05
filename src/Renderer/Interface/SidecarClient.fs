/// The renderer's half of the sidecar transport: connect, then correlated request -> response.
///
/// Wire protocol, shared with src/Sidecar/Protocol.fs - the two files change together:
///
///     byte 0        command; a response carries the request's command with bit 7 set, and bit 6
///                   as well when its payload is an error message rather than the answer
///     bytes 1..4    correlation id, uint32 little-endian, echoed back by the sidecar
///     bytes 5..7    padding, always zero: an 8-byte header means a binary response payload
///                   starts 8-aligned, so Uint32Array/Float64Array views need no copy
///     bytes 8..     payload
///
/// The socket is the browser WebSocket global: the renderer is sandboxed and a browser API is
/// what it has - which is also why no npm package is involved. Where the socket points comes
/// from Bridge.sidecarStatus, polled at the moment of connecting.
///
/// Frames are Uint8Array over ArrayBuffer, reached only through the Emit helpers below: sizes
/// and correlation ids stay as plain floats (JS numbers), and nothing indexes a typed array
/// through an F# array type.
module SidecarClient

open Fable.Core
open Fable.Core.JsInterop

module Constants =
    [<Literal>]
    let echoCmd = 1

    [<Literal>]
    let uploadCmd = 2

    [<Literal>]
    let downloadCmd = 3

    /// payload: UTF-8 JSON of a CommonTypes.SimpleDesign; response payload: a small JSON report
    [<Literal>]
    let sendDesignCmd = 4

    // the simulation session - argument layouts in src/Sidecar/Protocol.fs
    [<Literal>]
    let simBuildCmd = 5

    [<Literal>]
    let simRunCmd = 6

    [<Literal>]
    let simDigestCmd = 7

    [<Literal>]
    let simEndCmd = 8

    [<Literal>]
    let simLogCmd = 9

    [<Literal>]
    let simSetInputsCmd = 10

    [<Literal>]
    let simReadCmd = 11

    [<Literal>]
    let simReadRamCmd = 12

    [<Literal>]
    let simPortsCmd = 13

    [<Literal>]
    let simReadDriversCmd = 14

    /// Command byte, uint32 correlation id, three bytes of padding - 8, so binary response
    /// payloads start 8-aligned for zero-copy typed-array views.
    [<Literal>]
    let headerSize = 8

// ---- the WebSocket API, by Emit: this project has no Fable.Browser.WebSocket binding ----

[<Emit("new WebSocket($0)")>]
let private newWebSocket (url: string) : obj = jsNative

[<Emit("$0.binaryType = 'arraybuffer'")>]
let private setBinaryTypeArrayBuffer (ws: obj) : unit = jsNative

[<Emit("$1.onopen = ($0)")>]
let private setOnOpen (callback: obj -> unit) (ws: obj) : unit = jsNative

[<Emit("$1.onmessage = ($0)")>]
let private setOnMessage (callback: obj -> unit) (ws: obj) : unit = jsNative

[<Emit("$1.onerror = ($0)")>]
let private setOnError (callback: obj -> unit) (ws: obj) : unit = jsNative

[<Emit("$1.onclose = ($0)")>]
let private setOnClose (callback: obj -> unit) (ws: obj) : unit = jsNative

[<Emit("$0.send($1)")>]
let private wsSend (ws: obj) (frame: obj) : unit = jsNative

[<Emit("$0.close()")>]
let private wsClose (ws: obj) : unit = jsNative

// ---- frames as Uint8Array ----

[<Emit("new Uint8Array($0)")>]
let makeBytes (size: int) : obj = jsNative

[<Emit("$0.length")>]
let byteLength (bytes: obj) : float = jsNative

/// Write a uint32 little-endian, as the wire wants it, at a byte offset.
[<Emit("new DataView($0.buffer, $0.byteOffset).setUint32($1, $2, true)")>]
let writeUint32At (bytes: obj) (offset: int) (value: float) : unit = jsNative

[<Emit("new Uint8Array($0.data)")>]
let private eventBytes (messageEvent: obj) : obj = jsNative

[<Emit("$0[0] = $1")>]
let private setCommand (frame: obj) (cmd: int) : unit = jsNative

[<Emit("$0[0]")>]
let private commandOf (frame: obj) : int = jsNative

/// Whether a response carries an error message instead of the answer that was asked for -
/// Protocol.ErrorFlag, in the command byte.
///
/// Told from the header and never from the payload. A binary reply BEGINS with a count, and a
/// count whose low byte is 0x7B - 123 signals, 379 of them, a sheet of 123 components - decodes
/// as text starting with '{', which is what "does the payload look like JSON?" used to ask. One
/// reply in every 256 was taken for an error carrying binary rubbish, and which ones depended on
/// the size of the design being simulated.
[<Emit("($0[0] & 0x40) !== 0")>]
let private isErrorFrame (frame: obj) : bool = jsNative

[<Emit("$0.set($1, 8)")>]
let private blitPayload (frame: obj) (payload: obj) : unit = jsNative

[<Emit("new DataView($0.buffer, $0.byteOffset).getUint32(1, true)")>]
let private readCorrId (frame: obj) : float = jsNative

// Connection state and in-flight requests. Live socket handles, not model state
// (docs/mutableState.md) - the Elmish model never sees the socket, only promises.
let mutable private socket: obj option = None

/// A request that has been sent and not yet answered.
///
/// It carries how to fail it as well as how to resolve it, because a request that can never be
/// answered has to be FAILED rather than forgotten - see the close handler below. And it carries
/// when it was sent, because a reply that never comes is the one failure nothing else reports:
/// every other kind arrives as an error.
type private Pending =
    { Cmd: int
      SentAtMs: float
      /// said once, not once per event afterwards
      Warned: bool
      Resolve: obj -> unit
      Fail: exn -> unit }

let private pending = System.Collections.Generic.Dictionary<float, Pending>()

let mutable private nextCorrId = 0.0

/// How long a command may take before something is wrong, or None for one declared long.
///
/// Not a latency budget - a round trip is under a millisecond and a run chunk is a tenth of a
/// second. This is the line past which a command is not slow but stuck, so one generous number
/// serves every bounded command and the interesting part is the exemptions.
///
/// `SimBuild` and `SimDigest` are the two declared-long commands (with `SendDesign`, the build's
/// upload, for the same reason): a build has no cycle loop to
/// bound it, and a digest builds and runs a simulation of its own for the two runtimes to be
/// compared byte for byte. The three measurement commands can be asked for 64MB. See
/// docs/dev/sidecarInvariants.md, section E.
let private budgetMs (cmd: int) : float option =
    match cmd with
    | c when c = Constants.simBuildCmd -> None
    // a build's upload is part of the build, and costs what the build does: a sheet's decode
    // scales with the sheet, and the first upload of a session pays the JIT - on a machine busy
    // with something else, enough to cross a bound and fail a build that was merely slow
    | c when c = Constants.sendDesignCmd -> None
    | c when c = Constants.simDigestCmd -> None
    | c when c = Constants.echoCmd || c = Constants.uploadCmd || c = Constants.downloadCmd -> None
    | _ -> Some 2000.0

/// What to call a command in a diagnostic. The numbers are in Protocol.fs and nobody reading a
/// warning has them by heart.
let private nameOf (cmd: int) =
    match cmd with
    | c when c = Constants.echoCmd -> "Echo"
    | c when c = Constants.uploadCmd -> "Upload"
    | c when c = Constants.downloadCmd -> "Download"
    | c when c = Constants.sendDesignCmd -> "SendDesign"
    | c when c = Constants.simBuildCmd -> "SimBuild"
    | c when c = Constants.simRunCmd -> "SimRun"
    | c when c = Constants.simDigestCmd -> "SimDigest"
    | c when c = Constants.simEndCmd -> "SimEnd"
    | c when c = Constants.simLogCmd -> "SimLog"
    | c when c = Constants.simSetInputsCmd -> "SimSetInputs"
    | c when c = Constants.simReadCmd -> "SimRead"
    | c when c = Constants.simReadRamCmd -> "SimReadRam"
    | c when c = Constants.simPortsCmd -> "SimPorts"
    | c when c = Constants.simReadDriversCmd -> "SimReadDrivers"
    | c -> $"command {c}"

/// Say so about any request that has outstripped its command's budget.
///
/// Timestamps against the clock, checked when something happens - a request going out, a reply
/// coming in - rather than on a timer. Nothing is scheduled and nothing is counted: the table
/// already holds when each request was sent, so this is a comparison over at most a handful of
/// entries. An app with nothing happening reports nothing, which costs nothing, because there is
/// also nobody being misled by it.
let private reportOverdue () =
    let now = TimeHelpers.getTimeMs ()

    let late =
        pending
        |> Seq.filter (fun kv ->
            not kv.Value.Warned
            && (match budgetMs kv.Value.Cmd with
                | Some budget -> now - kv.Value.SentAtMs > budget
                | None -> false))
        |> Seq.map (fun kv -> kv.Key, kv.Value)
        |> List.ofSeq

    late
    |> List.iter (fun (corrId, entry) ->
        Log.warn
            $"sidecar {nameOf entry.Cmd} has not answered in %.0f{now - entry.SentAtMs}ms (invariant A6)"

        pending[corrId] <- { entry with Warned = true })

/// Drop the socket, whoever asked. The next `request` makes a fresh one.
let private dropSocket () =
    socket |> Option.iter wsClose
    socket <- None

/// How far past its budget a request is allowed to go before it is FAILED rather than reported.
///
/// Ten times, because the two numbers answer different questions. The budget of `budgetMs` is the
/// line past which a command is not slow but suspect, and it is drawn tight so that the warning is
/// worth reading; this is the line past which it is not coming, and it has to be loose enough that
/// no legitimate reply is ever killed by it - a run chunk asks for a second and may overshoot, and
/// a chunk cut off would be a wrong answer rather than a slow one.
let private stuckMultiple = 10.0

/// Fail a request that has passed the point of being merely slow, and drop the socket under it.
///
/// **A6 says so; this is what makes saying so recoverable.** `reportOverdue` warns, and a warning
/// is all there was: a reply that never arrives leaves its entry in `pending` for ever, which
/// leaves the operation in `Model.SidecarInFlight` for ever, and one operation at a time is the
/// rule the whole protocol is sequenced by - so nothing is ever issued on this wire again, with a
/// console line as the only sign. That is the exact hang invariant A4 exists to forbid, arriving
/// by the one route `onclose` does not cover: a socket that goes quiet without closing.
///
/// A timer per bounded request, armed when it goes out - not an application tick, which section F
/// rejects for good reasons. It is not cancelled when the reply lands because it does not need to
/// be: the entry it looks for is gone by then, so it finds nothing and does nothing. The two
/// declared-long commands have no budget and so arm nothing.
///
/// The socket goes with the request. One that swallowed a message is not one to send the next on,
/// and `request` reconnects, so the failure is a fault reported to this caller rather than the end
/// of simulation for the session.
let private failIfStuck (corrId: float) (budget: float) =
    JS.setTimeout
        (fun () ->
            match pending.TryGetValue corrId with
            | true, entry ->
                pending.Remove corrId |> ignore

                Log.error
                    $"sidecar {nameOf entry.Cmd} never answered in %.0f{TimeHelpers.getTimeMs () - entry.SentAtMs}ms; failing it and dropping the connection (invariant A4)"

                // before the socket goes, so the close handler does not report this one twice
                entry.Fail (System.Exception $"the sidecar did not answer {nameOf entry.Cmd}")
                dropSocket ()
            | false, _ -> ())
        (int (budget * stuckMultiple))
    |> ignore

/// How long a wait for the sidecar to start goes before it is mentioned in the log. Mentioned, and
/// nothing more: see `endpoint` for why no length of wait is ever a failure.
let private slowStartReportMs = 30000.

/// The .NET simulator cannot be reached at all: main has given up starting it, or it is running and
/// will not accept a connection. A type of its own, rather than a message, because it is the one
/// failure with a remedy the user can choose - the built-in simulator - and the views must be able
/// to tell it from every other failure without reading text. See `failureOfExn`.
type SidecarUnavailableException(message: string) =
    inherit System.Exception(message)

/// The user-facing sentence for a sidecar that is not there, with main's reason for it.
///
/// Said for the student and their demonstrator, because this is the text the waveform viewer and
/// the step simulator show: what is broken, that it is a fact about this machine rather than their
/// design, and where the detail is.
let private unavailable (problem: string) =
    let why = if problem = "" then "" else $" Reason: {problem}."

    "Issie's simulator (the separate program issie-sidecar) is not running, so nothing can be "
    + $"simulated. This is a problem with this computer, not with your design.{why} "
    + "Info > Bug Reports has the details; restarting Issie tries again."

/// The sidecar's endpoint, waiting for it to appear if it has not yet.
///
/// Polled, because nothing pushes it: the main process learns the port from the sidecar's own
/// output and answers with it when asked. A hundred milliseconds is far below the time any of this
/// takes and far above the cost of asking.
///
/// **Fails at once when main has given up**, with main's reason. Asking only "is there a port yet"
/// could not tell a sidecar still starting from one that would never start, so every failure to
/// start cost the user the whole budget and then reported nothing but a timeout.
///
/// **And fails for no other reason: no length of wait is a failure.** How long a start takes is a
/// fact about how busy the machine is - a lab PC logging in, updating and scanning a freshly
/// installed program, all at once, can hold a .NET process for tens of seconds - so a deadline here
/// would report a working computer as a broken one, which is the worst thing this message can say.
/// Every way a start actually fails ends in an event main sees (an exit, a spawn error, a missing
/// binary) and answers with SidecarFailed, so a wait with no event behind it is one to keep
/// waiting on. This is invariant 0 of sidecarInvariants.md: wall time may decide what is shown and
/// what is logged, never what the answer is. The user sees that it is waiting (the views say so
/// while a build is in flight), and a long wait is logged once for the bug report.
let rec private endpoint (startedMs: float) (reported: bool) : JS.Promise<int * string> =
    match Bridge.sidecarStatus () with
    | Bridge.SidecarListening(port, token) -> Promise.lift (port, token)
    | Bridge.SidecarFailed problem ->
        Promise.create (fun _ reject -> reject (SidecarUnavailableException(unavailable problem)))
    | Bridge.SidecarStarting problem ->
        let waitedMs = TimeHelpers.getTimeMs () - startedMs
        let report = not reported && waitedMs > slowStartReportMs

        if report then
            let last = if problem = "" then "" else $"; the last attempt {problem}"
            Log.warn $"still waiting for the .NET simulator to start after %.0f{waitedMs / 1000.}s{last}"

        Promise.create (fun resolve _ -> JS.setTimeout (fun () -> resolve ()) 100 |> ignore)
        |> Promise.bind (fun () -> endpoint startedMs (reported || report))

/// The connect that is under way, when one is - so that a second caller joins it rather than
/// starting another.
///
/// `socket` is only written when a socket is OPEN, which is the whole of the connect's duration
/// later, so two callers arriving before the first one opened both found None and both made a
/// WebSocket. The second is not merely wasted: **this sidecar serves one connection at a time**.
/// Its accept loop does not come back round to `GetContext` until the serve loop for the current
/// connection has returned, so a second handshake is not refused - it sits in the listener's queue,
/// unanswered, until the first socket closes. The caller waiting on it waits for ever, which is
/// invariant A4's failure one layer further down, where there is no pending table to fail.
///
/// Cleared when the attempt settles, either way: a connect that failed must be retryable, and a
/// rejected promise remembered here would be handed to every caller for the rest of the session.
let mutable private connecting: JS.Promise<unit> option = None

/// How long a WebSocket handshake with a sidecar that is listening may take before the user is
/// told it is taking a while. On loopback it is well under a millisecond, so this is generous; and
/// it decides only what is SHOWN, so being early on a starved machine costs a line of text.
let private slowHandshakeMs = 5000

/// Told `true` when a handshake has outlasted slowHandshakeMs, and `false` when that handshake
/// settles, either way. Installed once at startup by Renderer.fs, as `Log.onErrorLogged` is: the
/// transport knows nothing of the model, so it offers the fact and the renderer puts it there.
///
/// **Display only, deliberately.** A handshake that does not complete is what security software
/// that holds local connections open looks like - but it is also what a machine too busy to
/// schedule the sidecar looks like, and nothing here can tell the two apart. So a slow handshake
/// is never failed: the user is told what is happening and what may cause it, and the wait goes
/// on. A handshake that is REFUSED arrives as an error event and is reported as a failure at once.
let mutable onSlowHandshake: (bool -> unit) option = None

let private tellSlowHandshake (slow: bool) = onSlowHandshake |> Option.iter (fun f -> f slow)

/// Resolves once the socket is open, WAITING for the sidecar to be listening if it is still
/// starting. One socket per renderer: a second connect while one is open resolves immediately, and
/// one made while another is still connecting waits on that one.
///
/// Rejects only when the sidecar is genuinely not there - it never started, or it has died - which
/// is a fault and is reported as one. That distinction is the point of the wait above: everything
/// over this is written as though the sidecar is simply there, because by the time it is called it
/// is.
let connect () : JS.Promise<unit> =
    match socket, connecting with
    | Some _, _ -> Promise.lift ()
    | None, Some inFlight -> inFlight
    | None, None ->

        let attempt =
            Promise.create (fun resolve reject ->
                endpoint (TimeHelpers.getTimeMs ()) false
                |> Promise.map (fun (port, token) ->
                    let ws = newWebSocket $"ws://127.0.0.1:{port}/?token={token}"
                    setBinaryTypeArrayBuffer ws

                    // This handshake's own state, so a timer left over from an earlier attempt
                    // can only ever speak about the attempt that armed it.
                    let mutable handshakeSettled = false
                    let mutable saidSlow = false

                    let handshakeEnded () =
                        handshakeSettled <- true
                        if saidSlow then tellSlowHandshake false

                    JS.setTimeout
                        (fun () ->
                            if not handshakeSettled then
                                saidSlow <- true
                                Log.warn
                                    $"the .NET simulator is listening (port {port}) but has not completed a connection in %.0f{float slowHandshakeMs / 1000.}s; still waiting"
                                tellSlowHandshake true)
                        slowHandshakeMs
                    |> ignore

                    setOnOpen
                        (fun _ ->
                            handshakeEnded ()
                            socket <- Some ws
                            connecting <- None
                            resolve ())
                        ws

                    // Running, by main's account, and yet not reachable: the one failure left after
                    // the sidecar has started, and on a student's machine it is most likely
                    // security software that inspects local connections - so the message says so.
                    // The browser gives no reason of its own: an error event carries none.
                    setOnError
                        (fun _ ->
                            handshakeEnded ()
                            socket <- None
                            connecting <- None

                            let problem =
                                $"it is running (port {port}) but Issie could not connect to it - security "
                                + "software that inspects local network connections can cause this"

                            reject (SidecarUnavailableException(unavailable problem)))
                        ws

                    // Every in-flight request now has no possible answer, so every caller waiting on one
                    // is FAILED. Clearing the table instead dropped the resolvers without calling them,
                    // and a promise that neither resolves nor rejects makes "still working" and "gone"
                    // the same thing to everything above it - which is the shape of hang that is hardest
                    // to find, because nothing anywhere reports it.
                    setOnClose
                        (fun _ ->
                            socket <- None
                            let dropped = List.ofSeq pending.Values
                            pending.Clear()

                            if not (List.isEmpty dropped) then
                                Log.warn $"sidecar connection closed with {dropped.Length} requests unanswered"

                            dropped
                            |> List.iter (fun entry -> entry.Fail (System.Exception "the sidecar connection closed")))
                        ws

                    setOnMessage
                        (fun ev ->
                            let frame = eventBytes ev
                            let corrId = readCorrId frame

                            match pending.TryGetValue corrId with
                            | true, entry ->
                                pending.Remove corrId |> ignore

                                // a reply that came, but too slowly to be one of the bounded commands the
                                // protocol says this is - reported as well as the ones that never come,
                                // because it is the same invariant and this is the half that is testable
                                let took = TimeHelpers.getTimeMs () - entry.SentAtMs

                                match budgetMs entry.Cmd with
                                | Some budget when took > budget && not entry.Warned ->
                                    Log.warn
                                        $"sidecar {nameOf entry.Cmd} answered after %.0f{took}ms, past its %.0f{budget}ms budget (invariant A6)"
                                | _ -> ()

                                reportOverdue ()
                                entry.Resolve frame
                            | false, _ -> Log.error $"sidecar: unmatched response, command {commandOf frame}")
                        ws)
                |> Promise.catch (fun e ->
                    // the endpoint never appeared, or the socket could not be made: the attempt is
                    // over, so the next caller starts a fresh one rather than joining this
                    connecting <- None
                    reject e)
                |> ignore)

        connecting <- Some attempt
        attempt

/// One request, resolved with the whole response frame - header included, so a caller can size
/// what came back. The payload is a Uint8Array from makeBytes.
///
/// **Connects if there is no socket**, rather than refusing. A closed connection is a normal
/// event - the sidecar drops one when a handler faults, and the process behind it goes on holding
/// the session - so "connect first" as a permanent answer was wrong in the way that matters: only
/// a BUILD ever called `connect`, so after a drop every run and every read failed, the viewer
/// retried on its backoff for ever, and the simulation stayed dead until the user happened to
/// press Refresh. Reconnecting here costs nothing when a socket is open (one match) and is the
/// whole of the recovery when there is not.
///
/// It cannot storm: `connect` is single-flight, so concurrent callers join one attempt, and it
/// rejects rather than looping when the sidecar is genuinely gone.
let request (cmd: int) (payload: obj) : JS.Promise<obj> =
    /// Send on a socket known to be open, and resolve when the reply carrying this id arrives.
    let sendOn (ws: obj) =
        Promise.create (fun resolve reject ->
            nextCorrId <- nextCorrId + 1.0
            let corrId = nextCorrId

            if pending.ContainsKey corrId then
                // ids only ever increase, and are floats, so this cannot happen in any real
                // session - but reusing one in flight would deliver a reply to the wrong caller,
                // which is the kind of wrong that looks like a simulation bug
                Log.error $"sidecar: correlation id {corrId} is already in flight"

            let frame = makeBytes (Constants.headerSize + int (byteLength payload))
            setCommand frame cmd
            writeUint32At frame 1 corrId
            blitPayload frame payload

            pending[corrId] <-
                { Cmd = cmd
                  SentAtMs = TimeHelpers.getTimeMs ()
                  Warned = false
                  Resolve = resolve
                  Fail = reject }

            // the deadline is armed with the request, so that a reply that never comes fails this
            // caller instead of holding the wire for the rest of the session
            budgetMs cmd |> Option.iter (failIfStuck corrId)

            reportOverdue ()
            wsSend ws frame)

    match socket with
    | Some ws -> sendOn ws
    | None ->
        connect ()
        |> Promise.bind (fun () ->
            match socket with
            | Some ws -> sendOn ws
            | None ->
                // connect resolved without a socket, which it cannot do - said rather than left to
                // become a promise that neither resolves nor rejects
                Promise.create (fun _ reject ->
                    reject (System.Exception "the sidecar connected without leaving a socket")))

/// Whether a socket is open, and how many requests are waiting on the sidecar.
///
/// For the development harness, which is the only thing that asks: "is the sidecar there yet" is
/// otherwise unanswerable from outside, and the honest answer is what tells a test that has just
/// started the app to wait rather than to conclude the simulator is broken.
let connectionState () = Option.isSome socket, pending.Count

// ---- text payloads: UTF-8 strings over the same binary frames ----

[<Emit("new TextEncoder().encode($0)")>]
let private encodeText (text: string) : obj = jsNative

// the subarray skips the 8-byte header (Constants.headerSize, which an Emit cannot name)
[<Emit("new TextDecoder().decode($0.subarray(8))")>]
let private decodeTextPayload (frame: obj) : string = jsNative

/// The error message a response carries, or None when it carries the answer that was asked for.
///
/// THE test every reader of a binary reply makes, and the only one: the sender said which it was
/// sending. Reading the payload to find out cannot work, because a payload of numbers is allowed
/// to start with any byte at all - see isErrorFrame.
[<Emit("JSON.parse($0)")>]
let private parseJson (text: string) : obj = jsNative

[<Emit("(function(o){ return o && typeof o.error === 'string' ? o.error : null })($0)")>]
let private errorField (parsed: obj) : string = jsNative

[<Emit("(function(o){ return o && typeof o.kind === 'string' ? o.kind : null })($0)")>]
let private kindField (parsed: obj) : string = jsNative

/// Why a sidecar command did not answer with what was asked for.
///
/// **Two kinds, because only two things can be done about one.** A `Fault` is the sidecar
/// breaking - an exception escaped a handler, so an invariant the simulator maintains no longer
/// holds. That is a bug in Issie: it is logged as an error, which in a debug build puts it and its
/// stack on the screen. A `Refusal` is the sidecar declining something it anticipated and wrote a
/// message for - a stale epoch, a cycle it has not run to, a sheet that did not decode - which the
/// caller is expected to handle, and which is a warning unless the caller cannot.
///
/// **Anything unclassified is a Fault.** A failure nobody has said is expected is a bug until
/// somebody says otherwise; the alternative default quietly downgrades whatever is forgotten.
/// The strings are Protocol.FaultKind and Protocol.RefusalKind, mirrored here because the renderer
/// cannot see that file - the sidecar references the renderer, not the other way round.
///
/// **And a third, from this side of the wire: `Unavailable`.** The sidecar could not be reached at
/// all - not started, or not accepting connections, typically because security software is in
/// the way. Not a bug in Issie and not something a caller anticipated: it is a fact about this
/// machine, and the one failure with a remedy the user can choose, the built-in simulator. The
/// views offer that remedy on this kind and on no other.
type SidecarFailureKind =
    | Fault
    | Refusal
    | Unavailable

type SidecarFailure =
    { Kind: SidecarFailureKind
      Message: string }

    /// so that an existing `$"...{failure}"` says exactly what it always said
    override this.ToString() = this.Message

/// The message inside an error payload, which is a JSON object whose only key is "error".
///
/// **Unwrapped here, so that no reader ever sees the envelope.** Readers used to take the payload
/// as it arrived, so a sidecar failure was logged as the literal `{"error":"..."}`. That was
/// merely untidy while the payload was one line; now that a stack trace travels in it, the
/// difference is between a readable trace and a run of escaped `\n`s.
///
/// A payload that is not the expected shape is returned as it came: this is the error path, and
/// something unreadable is better than nothing.
let failureOfPayload (payload: string) : SidecarFailure =
    if payload.StartsWith "{\"error\"" then
        try
            let parsed = parseJson payload

            let kind =
                match kindField parsed with
                | "refusal" -> Refusal
                | _ -> Fault

            match errorField parsed with
            | null -> { Kind = Fault; Message = payload }
            | text -> { Kind = kind; Message = text }
        with _ ->
            { Kind = Fault; Message = payload }
    else
        { Kind = Fault; Message = payload }

/// Just the message, for a caller that has already decided what the failure means.
let unwrapError (payload: string) = (failureOfPayload payload).Message

/// Several failures as one, for an operation that made several requests and lost more than one of
/// them. **A fault among them makes the whole a fault**: the worst news decides what anyone has to
/// do about it, and a real bug must not be hidden by the refusals it arrived with. Unavailable is
/// worse still - with no simulator there, every other failure in the batch is a consequence of it.
let combineFailures (failures: SidecarFailure list) : SidecarFailure =
    let has kind = failures |> List.exists (fun f -> f.Kind = kind)

    { Kind =
        (if has Unavailable then Unavailable
         elif has Fault then Fault
         else Refusal)
      Message = failures |> List.map (fun f -> f.Message) |> String.concat "; " }

/// The same failure, said with the context the caller can add. **Keeps the kind**: putting
/// "reading the step panel: " in front of a fault does not make it a refusal, and the commonest
/// way to lose a classification is to rebuild the value as a string on the way past.
let prefixFailure (context: string) (failure: SidecarFailure) : SidecarFailure =
    { failure with Message = $"{context}: {failure.Message}" }

/// Report a failure at the severity its kind calls for, which is the whole reason the kind
/// exists. A fault is Issie broken and is an error - so in a debug build it is on the screen with
/// its stack a moment later. A refusal is the sidecar declining something a caller was supposed to
/// be ready for, so it is a warning: it belongs in the bug report and interrupts nobody.
///
/// The one call every reader of a sidecar failure should make, rather than choosing `Log.error`
/// for itself: choosing by hand is how the two came to mean the same thing.
let logFailure (context: string) (failure: SidecarFailure) =
    let text = $"{context}: {failure.Message}"

    match failure.Kind with
    | Fault -> Log.error text
    // a warning by Log's own rule: the user is given the reason and a remedy, the built-in
    // simulator, which is a real answer rather than a button that does nothing
    | Refusal
    | Unavailable -> Log.warn text

/// A failure nothing declined: the socket went, a request was never answered, or a reply broke the
/// contract it was supposed to keep. Not something any handler foresaw, so it is a fault - which
/// is also the default for anything unclassified, for the same reason.
let fault (message: string) : SidecarFailure = { Kind = Fault; Message = message }

/// A transport failure: the socket went, or the request was never answered.
let transportFailure (message: string) : SidecarFailure = fault message

/// The failure a rejected sidecar promise stands for. Unavailable when the connection itself could
/// not be made - see SidecarUnavailableException - and a transport fault for anything else.
/// Every `Promise.catch` around a sidecar call goes through this, so that the one failure the user
/// can do something about is never flattened into text on its way to the view.
let failureOfExn (e: exn) : SidecarFailure =
    match e with
    | :? SidecarUnavailableException -> { Kind = Unavailable; Message = e.Message }
    | _ -> transportFailure e.Message

let errorOfFrame (frame: obj) : SidecarFailure option =
    if isErrorFrame frame then Some(failureOfPayload (decodeTextPayload frame)) else None

[<Emit("$0.set($1, $2)")>]
let private blitAt (target: obj) (source: obj) (offset: int) : unit = jsNative

/// Strings packed as SendDesign wants them: for each, a uint32 LE byte length then its UTF-8
/// bytes. The sidecar's parsing half is DesignCache.parsePayload; the two change together.
/// Local mutation only - the offset cursor never escapes.
let private packStrings (strings: string list) : obj =
    let encoded = strings |> List.map encodeText
    let total = encoded |> List.sumBy (fun bytes -> 4 + int (byteLength bytes))
    let payload = makeBytes total
    let mutable offset = 0

    for bytes in encoded do
        writeUint32At payload offset (byteLength bytes)
        blitAt payload bytes (offset + 4)
        offset <- offset + 4 + int (byteLength bytes)

    payload

/// Send a design as ONE MESSAGE PER SHEET: which sheet of how many, then the top sheet's name
/// and that sheet's JSON.
///
/// Per sheet because decoding is the cost and it happens on the sidecar's serve loop, which
/// serves one message at a time - so a whole design in one message is one handler holding that
/// loop for ~300ms on 3cpu, against ~25ms for its largest single sheet. Per-sheet framing also
/// lets the sidecar reuse sheets it has already decoded, since an unchanged sheet serialises to
/// the identical string.
///
/// Sent in order, awaited one at a time. The sheets are a design only once the last has landed,
/// which is what the reply's `complete` says; sending them at once would arrive in any order and
/// give the sidecar no way to know when it had them all.
///
/// A design is only ever sent with every simulation closed - Start and Refresh both do it on a
/// closed one - so an upload never races a session. The sidecar drops whatever session it holds
/// when the first sheet arrives, so a command left over from before the design changed names an
/// epoch that no longer exists.
///
/// Resolves with the last reply, or stops at the first error and resolves with that.
let sendDesign (topSheet: string) (sheetJsons: string list) : JS.Promise<string> =
    let count = List.length sheetJsons

    let sendOne (index: int) (json: string) : JS.Promise<string> =
        let strings = packStrings [ topSheet; json ]
        let payload = makeBytes (8 + int (byteLength strings))
        writeUint32At payload 0 (float index)
        writeUint32At payload 4 (float count)
        blitAt payload strings 8
        request Constants.sendDesignCmd payload |> Promise.map decodeTextPayload

    let rec sendFrom (index: int) (remaining: string list) : JS.Promise<string> =
        match remaining with
        | [] -> Promise.lift (sprintf "{\"error\":\"a design with no sheets\"}")
        | [ last ] -> sendOne index last
        | json :: rest ->
            sendOne index json
            |> Promise.bind (fun reply ->
                if reply.StartsWith "{\"error" then
                    Promise.lift reply
                else
                    sendFrom (index + 1) rest)

    sendFrom 0 sheetJsons

/// A request whose payload is uint32 LE arguments and whose reply is text.
let private requestArgs (cmd: int) (args: int list) : JS.Promise<string> =
    let payload = makeBytes (4 * List.length args)
    args |> List.iteri (fun i value -> writeUint32At payload (4 * i) (float value))
    request cmd payload |> Promise.map decodeTextPayload

/// Build a simulation of the last-sent design's top sheet on the sidecar.
let simBuild (maxArraySize: int) = requestArgs Constants.simBuildCmd [ maxArraySize ]

/// The session epoch a build reply issued, or 0 if it issued none.
///
/// Zero for an error reply and for anything unparseable, which is the safe direction: a command
/// naming epoch 0 is refused by the sidecar unless there genuinely is no session, so a caller that
/// failed to build cannot go on to name one.
[<Emit("(function (t) { try { return JSON.parse(t).epoch || 0 } catch (e) { return 0 } })($0)")>]
let epochOf (buildReply: string) : int = jsNative

/// Advance the sidecar's simulation towards a cycle within a millisecond budget (0 = none);
/// the reply says where the clock got to. Chunk by repeating; cancel by stopping.
///
/// Every command that depends on a session names the session it means, and the sidecar refuses one
/// that names any other - see SimSession.checkEpoch. That is what stops a reply from a superseded
/// simulation being taken for a reply from this one.
let simRun (epoch: int) (targetCycle: int) (timeoutMs: int) =
    requestArgs Constants.simRunCmd [ epoch; targetCycle; timeoutMs ]

/// The sidecar's deterministic-stimulus digest text for the last-sent design (an error reply
/// starts with '{').
let simDigest (ticks: int) = requestArgs Constants.simDigestCmd [ ticks ]

let simEnd (epoch: int) = requestArgs Constants.simEndCmd [ epoch ]

/// The sidecar's SimLog ring as JSON - the .NET half of a cross-runtime cost comparison.
let simLog () = requestArgs Constants.simLogCmd []

// ---- binary step data: the point of the 8-byte header ----

/// Read a uint32 little-endian at a byte offset of a frame.
[<Emit("new DataView($0.buffer, $0.byteOffset).getUint32($1, true)")>]
let readUint32At (bytes: obj) (offset: int) : float = jsNative

/// How many uint32 words each sample of a SimRead reply occupies - ceil(widest signal / 32), so
/// one for a reply of ordinary buses. At byte 16 of the frame: 8 of frame header, then the signal
/// and sample counts.
[<Emit("new DataView($0.buffer, $0.byteOffset).getUint32(16, true)")>]
let simReadWordsPerSample (frame: obj) : int = jsNative

/// A zero-copy Uint32Array view over `count` words starting at byte 24 of a SimRead response
/// frame - 8 of frame header, three uint32 counts and four bytes of padding, which is what keeps
/// the values 8-aligned.
[<Emit("new Uint32Array($0.buffer, $0.byteOffset + 24, $1)")>]
let viewSimReadData (frame: obj) (count: int) : obj = jsNative

/// Read an element of a Uint32Array view.
[<Emit("$0[$1]")>]
let uint32At (view: obj) (index: int) : float = jsNative

/// Set top-level input values at a cycle: (component id, value) pairs, values up to 2^53
/// (split into low and high words on the wire). Reply is JSON.
let simSetInputs (epoch: int) (cycle: int) (values: (int * float) list) : JS.Promise<string> =
    let args =
        [ epoch; cycle; List.length values ]
        @ (values
           |> List.collect (fun (compId, value) ->
               let hi = System.Math.Floor(value / 4294967296.0)
               let lo = value - hi * 4294967296.0
               [ compId; int lo; int hi ]))

    requestArgs Constants.simSetInputsCmd args

/// THE waveform-data interface: for each signal - (component id, output port number, access
/// path root-first) - read `samples` values taken every `rep` cycles from `startCycle`. These
/// are the same (StartCycle, SamplingZoom, ShownCycles) parameters the waveform viewer's own
/// generation runs on, so a view at any zoom is one request. Resolves with the raw response
/// frame: on success the values are
/// `viewSimReadData frame (signals * samples * simReadWordsPerSample frame)`, signal-major and
/// zero-copy; an error response is one `errorOfFrame` answers for.
///
/// The word count is part of it and not a detail. A sample is as many uint32s as the widest signal
/// asked for needs, so a request carrying one wide bus widens every sample in that reply - and a
/// caller sizing the view as `signals * samples` reads a fraction of what was sent, silently.
let simRead
    (epoch: int)
    (startCycle: int)
    (rep: int)
    (samples: int)
    (signals: (int * int * int list) list)
    : JS.Promise<obj> =
    let args =
        [ epoch; startCycle; rep; samples; List.length signals ]
        @ (signals
           |> List.collect (fun (compId, outPort, path) -> [ compId; outPort; List.length path ] @ path))

    let payload = makeBytes (4 * List.length args)
    args |> List.iteri (fun i value -> writeUint32At payload (4 * i) (float value))
    request Constants.simReadCmd payload

/// SimRead by driver handle: the indices the port slice handed out, valid for this build.
/// Resolves with the raw response frame, exactly as `simRead` does - same reply layout, same
/// zero-copy view - so the two are interchangeable to everything downstream.
let simReadDrivers
    (epoch: int)
    (startCycle: int)
    (rep: int)
    (samples: int)
    (drivers: DriverIndex list)
    : JS.Promise<obj> =
    let args =
        [ epoch; startCycle; rep; samples; List.length drivers ] @ List.map dToInt drivers
    let payload = makeBytes (4 * List.length args)
    args |> List.iteri (fun i value -> writeUint32At payload (4 * i) (float value))
    request Constants.simReadDriversCmd payload

/// One memory's contents at one clock, as a RAM table shows them.
///
/// `sparseUpTo` is the most non-zero locations worth listing; past that a window of `rows` from
/// `start` comes back instead, and zero asks for a window whatever the memory holds. Which of the
/// two arrives is the sidecar's decision - only it knows how much the memory holds - so the reply
/// says which it is and the caller draws accordingly.
let simReadRam
    (epoch: int)
    (cycle: int)
    (compId: int)
    (path: int list)
    (sparseUpTo: int)
    (start: bigint)
    (rows: int)
    : JS.Promise<Result<RamView.RamView, SidecarFailure>> =
    let lowWord (v: bigint) = int (v &&& 4294967295I)
    let highWord (v: bigint) = int ((v >>> 32) &&& 4294967295I)

    let args =
        [ epoch; cycle; compId; List.length path ]
        @ path
        @ [ sparseUpTo; lowWord start; highWord start; rows ]

    let payload = makeBytes (4 * List.length args)
    args |> List.iteri (fun i value -> writeUint32At payload (4 * i) (float value))

    request Constants.simReadRamCmd payload
    |> Promise.map (fun frame ->
        match errorOfFrame frame with
        | Some e -> Error e
        | None ->
            let isSparse = readUint32At frame 8 = 1.0
            let rowCount = int (readUint32At frame 12)
            let wordsPerValue = int (readUint32At frame 16)
            // 8 bytes of frame header, then the reply's own 16
            let rowBase i = 24 + (12 + 4 * wordsPerValue) * i

            let row i =
                let at = rowBase i
                let addr = bigint (readUint32At frame at) + (bigint (readUint32At frame (at + 4)) <<< 32)

                let value =
                    (0I, [ wordsPerValue - 1 .. -1 .. 0 ])
                    ||> List.fold (fun acc w -> (acc <<< 32) + bigint (readUint32At frame (at + 12 + 4 * w)))

                { RamView.Addr = addr
                  RamView.Value = value
                  RamView.Row =
                    match int (readUint32At frame (at + 8)) with
                    | 1 -> RamView.RAMRead
                    | 2 -> RamView.RAMWritten
                    | _ -> RamView.RAMNormal }

            let allRows = [ for i in 0 .. rowCount - 1 -> row i ]
            Ok(if isSparse then RamView.RamSparse allRows else RamView.RamWindow(start, allRows)))

/// Width and driver index of every port of every component on one instance's sheet - the wave
/// selector's read, made when its combo boxes pick an instance. Decoded into the SAME type the
/// renderer's own simulator answers with (PortView.sheetSliceOf), so everything downstream is
/// one code path and only the source of the bytes differs.
let simPorts (epoch: int) (path: int list) : JS.Promise<Result<PortView.ComponentSlots list, SidecarFailure>> =
    let args = [ epoch; List.length path ] @ path
    let payload = makeBytes (4 * List.length args)
    args |> List.iteri (fun i value -> writeUint32At payload (4 * i) (float value))

    request Constants.simPortsCmd payload
    |> Promise.map (fun frame ->
        match errorOfFrame frame with
        | Some e -> Error e
        | None ->
            // 8 bytes of frame header, then the layout Protocol.SimPorts states
            let compCount = int (readUint32At frame 8)
            let mutable at = 12

            let readU32 () =
                let v = int (readUint32At frame at)
                at <- at + 4
                v

            let readSlots n : PortView.PortSlot array =
                Array.init n (fun _ ->
                    let width = readU32 ()
                    let driver = readU32 ()
                    { PortView.SlotWidth = width; PortView.SlotDriver = DriverIndex driver })

            Ok
                [ for _ in 1 .. compCount ->
                      let cid = readU32 ()
                      let nIns = readU32 ()
                      let nOuts = readU32 ()

                      { PortView.SlotsComp = ComponentId cid
                        PortView.SlotsIns = readSlots nIns
                        PortView.SlotsOuts = readSlots nOuts } ])
