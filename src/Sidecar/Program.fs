/// A dotnet process Issie's main process runs beside the app, serving a WebSocket on loopback.
///
/// The server lives here rather than in Electron because the renderer is sandboxed: it can open
/// a browser WebSocket to 127.0.0.1 but cannot host anything, and putting the server in main
/// would need an npm dependency this way needs nothing beyond the base class library.
///
/// Startup contract with src/Main/Bridge.fs, which spawns this process:
///   - the one line ever written to stdout is "SIDECAR_LISTENING <port>", once the socket is up;
///   - the auth token, if any, arrives in the ISSIE_SIDECAR_TOKEN environment variable, and a
///     client must present it as ?token=<value> on the connection URL;
///   - stdin is held open by main for the process's whole life. EOF there means main is gone -
///     however it went - and is the signal to exit rather than outlive the app.
///
/// This skeleton is deliberately single-client and synchronous at the accept loop: it exists to
/// measure the channel, not to multiplex it.
module Issie.Sidecar.Program

open System
open System.Net
open System.Net.Sockets
open System.Net.WebSockets
open System.Threading
open System.Threading.Tasks
open Issie.Sidecar

/// A plain TCP socket on loopback, port chosen by the kernel - bound once, with nothing to race.
///
/// **Not HttpListener**, which this used to be. On Windows HttpListener is a client of http.sys,
/// the kernel's HTTP service, and so inherits everything that can be wrong with it on one
/// particular machine: the service disabled by policy, a URL reservation the account may not
/// make, a port in a range http.sys will not take. None of those touch an ordinary socket, and
/// each of them left the simulator unable to start on a machine where everything else worked -
/// with nothing for a student to see. HttpListener also cannot bind port 0, which is why there
/// used to be a probe-then-bind race here as well.
///
/// What HttpListener did for us is one request: the WebSocket upgrade, which `Handshake` does in
/// a few lines, after which `WebSocket.CreateFromStream` is the same managed WebSocket that
/// `AcceptWebSocketAsync` handed back.
let private startListener () =
    let listener = new TcpListener(IPAddress.Loopback, 0)
    listener.Start()
    listener, (listener.LocalEndpoint :?> IPEndPoint).Port

/// The server half of the RFC 6455 opening handshake: read one HTTP request, check it is a
/// WebSocket upgrade carrying the token, and answer 101 or refuse.
module private Handshake =
    open System.Security.Cryptography
    open System.Text

    /// A browser's upgrade request is a few hundred bytes; anything this long is not one.
    let private maxRequestBytes = 16384

    /// RFC 6455 section 1.3: the accept key is SHA-1 over the client's key and this GUID.
    let private acceptGuid = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"

    /// The request head, up to and including the blank line - read a byte at a time, so that not
    /// one byte past it is taken from the stream. A browser sends nothing more until it has the
    /// 101, but a read that over-ran would swallow the start of the first frame if one did.
    let private readHead (stream: IO.Stream) =
        let bytes = ResizeArray<byte>()
        let one = Array.zeroCreate<byte> 1
        let mutable finished = false

        while not finished do
            if stream.Read(one, 0, 1) = 0 then
                failwith "connection closed during the handshake"

            bytes.Add one[0]
            let n = bytes.Count

            if n >= 4 && bytes[n - 4] = 13uy && bytes[n - 3] = 10uy && bytes[n - 2] = 13uy && bytes[n - 1] = 10uy then
                finished <- true
            elif n > maxRequestBytes then
                failwith "handshake request too long"

        Encoding.ASCII.GetString(bytes.ToArray())

    let private respond (stream: IO.Stream) (status: string) (headers: string list) =
        let text = String.concat "" [ $"HTTP/1.1 {status}\r\n"; yield! headers |> List.map (fun h -> h + "\r\n"); "\r\n" ]
        let bytes = Encoding.ASCII.GetBytes text
        stream.Write(bytes, 0, bytes.Length)
        stream.Flush()

    /// The value of `token` in the request target's query string, "" when there is none.
    let private tokenOf (target: string) =
        match target.IndexOf '?' with
        | -1 -> ""
        | q ->
            target.Substring(q + 1).Split('&')
            |> Array.tryPick (fun pair ->
                match pair.Split([| '=' |], 2) with
                | [| "token"; value |] -> Some(Uri.UnescapeDataString value)
                | _ -> None)
            |> Option.defaultValue ""

    /// Ok once the 101 has been written and the stream is a WebSocket; Error with the reason
    /// after a refusal has been written, for the caller to log and close.
    let accept (stream: IO.Stream) (token: string) : Result<unit, string> =
        let lines = (readHead stream).Split([| "\r\n" |], StringSplitOptions.None)
        let requestLine = lines[0].Split(' ')

        let headers =
            lines[1..]
            |> Array.choose (fun line ->
                match line.IndexOf ':' with
                | -1 -> None
                | colon -> Some(line.Substring(0, colon).Trim().ToLowerInvariant(), line.Substring(colon + 1).Trim()))
            |> Map.ofArray

        let header name = Map.tryFind name headers |> Option.defaultValue ""
        let target = if requestLine.Length >= 2 then requestLine[1] else ""
        let key = header "sec-websocket-key"

        let isUpgrade =
            requestLine[0] = "GET"
            && (header "upgrade").ToLowerInvariant() = "websocket"
            && (header "connection").ToLowerInvariant().Contains "upgrade"
            && key <> ""

        if not isUpgrade then
            respond stream "400 Bad Request" [ "Connection: close" ]
            Error "not a WebSocket upgrade"
        elif not (isNull token) && tokenOf target <> token then
            respond stream "401 Unauthorized" [ "Connection: close" ]
            Error "wrong or missing token"
        else
            let accept = Convert.ToBase64String(SHA1.HashData(Encoding.ASCII.GetBytes(key + acceptGuid)))

            respond
                stream
                "101 Switching Protocols"
                [ "Upgrade: websocket"; "Connection: Upgrade"; $"Sec-WebSocket-Accept: {accept}" ]

            Ok()

/// One whole message, read chunk by chunk through `buffer` - a small buffer reused for every
/// read, so that receiving costs nothing proportional to the message. The 5-byte header is
/// always kept; what happens to the payload depends on the command as soon as it is known:
/// Echo and Download need theirs back (collected), an Upload payload is DISCARDED as it
/// arrives. Upload exists to measure transport, and collecting 16MB on this side would time
/// the collection too - this is the measurement the numbers claim to be.
/// Returns None on a Close frame, otherwise (header bytes filled, header, payload).
let private receiveMessage (ws: WebSocket) (buffer: byte array) (ct: CancellationToken) =
    task {
        let header = Array.zeroCreate Protocol.HeaderSize
        let mutable headerGot = 0
        let mutable body: IO.MemoryStream = null
        let mutable discarded = 0L
        let mutable finished = false
        let mutable closed = false

        while not finished do
            let! r = ws.ReceiveAsync(ArraySegment buffer, ct)

            if r.MessageType = WebSocketMessageType.Close then
                finished <- true
                closed <- true
            else
                // the header first, from however the chunks happen to fall
                let toHeader = min r.Count (Protocol.HeaderSize - headerGot)
                Array.blit buffer 0 header headerGot toHeader
                headerGot <- headerGot + toHeader

                let rest = r.Count - toHeader

                if headerGot = Protocol.HeaderSize then
                    if isNull body && header[0] <> Protocol.Upload then
                        body <- new IO.MemoryStream()

                    if rest > 0 then
                        if isNull body then
                            discarded <- discarded + int64 rest
                        else
                            body.Write(buffer, toHeader, rest)

                let sofar = discarded + (if isNull body then 0L else body.Length)

                if sofar > int64 Protocol.MaxMessage then
                    failwith "sidecar: message over the size cap"

                finished <- r.EndOfMessage

        if closed then
            return None
        else
            return Some(headerGot, header, (if isNull body then Array.empty else body.ToArray()))
    }

let private send (ws: WebSocket) (frame: byte array) (ct: CancellationToken) =
    ws.SendAsync(ArraySegment frame, WebSocketMessageType.Binary, true, ct)

/// The response header for a request header: same correlation id, response bit set.
let private responseHeader (header: byte array) =
    let response = Array.copy header
    response[0] <- response[0] ||| Protocol.ResponseFlag
    response

/// Decoded sheets of the last design received, keyed by the exact JSON each came from - see
/// DesignCache. Process state rather than anything modelled, replaced wholesale per request, so
/// it never holds more than one design's worth.
let mutable private sheetCache: Map<string, CommonTypes.SimpleSheet> = Map.empty

/// The last design assembled from a SendDesign, which is what the Sim* commands operate on.
let mutable private lastDesign: CommonTypes.SimpleDesign option = None

/// An upload in progress: the top sheet it names, and the (json, sheet) pairs received so far.
///
/// Sheets arrive one per message so that no handler occupies the serve loop for a whole design's
/// decode, which means a design exists in pieces for as long as the upload lasts. It is assembled
/// here rather than into `lastDesign`, so that what the Sim* commands see is only ever a design
/// that arrived completely. The first sheet of an upload discards whatever was staged before it,
/// so an abandoned upload costs nothing and needs no timeout.
let mutable private staged: (string * (string * CommonTypes.SimpleSheet) list) option = None

/// A response frame carrying a binary payload.
let private bytesResponse (header: byte array) (payload: byte array) =
    let frame = Array.zeroCreate (Protocol.HeaderSize + payload.Length)
    Array.blit (responseHeader header) 0 frame 0 Protocol.HeaderSize
    Array.blit payload 0 frame Protocol.HeaderSize payload.Length
    frame

/// A response frame whose payload is UTF-8 text.
let private textResponse (header: byte array) (text: string) =
    bytesResponse header (Text.Encoding.UTF8.GetBytes(text: string))

/// A response frame carrying an error message instead of the answer a BINARY command asked for.
///
/// The error is announced in the command byte rather than left for the receiver to notice in the
/// payload. A binary payload begins with a count, and a count whose low byte is 0x7B - 123
/// signals, 379 of them, a sheet of 123 components - decodes as text beginning with '{', which is
/// how a JSON error used to be told apart from an answer. See Protocol.ErrorFlag.
let private errorResponse (header: byte array) (kind: string) (message: string) =
    let frame =
        // "error" FIRST and the kind after it: four places identify an error reply by the prefix
        // `{"error"` rather than by parsing, so a key in front of it would make every failure look
        // like an ordinary reply. Additive is the only safe way to extend this object.
        textResponse header (sprintf """{"error":"%s","kind":"%s"}""" (Protocol.jsonSafe message) kind)

    frame[0] <- frame[0] ||| Protocol.ErrorFlag
    frame

/// A handler that returned Error declined something it anticipated: see Protocol.RefusalKind.
let private refusedResponse (header: byte array) (message: string) =
    errorResponse header Protocol.RefusalKind message

/// The uint32 at a byte offset of a command payload, 0 when the payload is too short.
let private argAt (body: byte array) (offset: int) =
    if body.Length >= offset + 4 then int (BitConverter.ToUInt32(body, offset)) else 0

/// Serve one connection until it closes or misbehaves.
let private serve (ws: WebSocket) (ct: CancellationToken) =
    task {
        // every chunk of every message lands here; nothing else is allocated per chunk
        let buffer = Array.zeroCreate 1024
        let mutable running = true

        while running do
            match! receiveMessage ws buffer ct with
            | None ->
                do! ws.CloseAsync(WebSocketCloseStatus.NormalClosure, "closing", ct)
                running <- false
            | Some(headerGot, _, _) when headerGot < Protocol.HeaderSize ->
                do! ws.CloseAsync(WebSocketCloseStatus.ProtocolError, "short frame", ct)
                running <- false
            | Some(_, header, body) ->
                // **A handler that throws must not take the connection with it.**
                //
                // The simulator below is full of `failwithf`s about states that are not supposed to
                // arise - a memory component that is not a memory, a step outside an array, a state
                // of the wrong shape - and every one of them is reachable from a request, because a
                // request names a component and a cycle and this side did not choose either. Reaching
                // one used to unwind out of this loop: the socket was dropped, every request in
                // flight failed with it (invariant A4), and the renderer had no way back to a session
                // this process was still holding perfectly well.
                //
                // So the fault is answered as what it is - an error reply to the one command that
                // caused it - and the next command is served. The reply goes out here rather than in
                // each handler because the point is to catch what no handler expected.
                let mutable fault: string option = None

                try
                    match header[0] with
                    | Protocol.Echo ->
                        // header and payload as two frames of one message, rather than copied
                        // into a single contiguous response
                        let response = responseHeader header

                        if body.Length = 0 then
                            do! send ws response ct
                        else
                            do! ws.SendAsync(ArraySegment response, WebSocketMessageType.Binary, false, ct)
                            do! ws.SendAsync(ArraySegment body, WebSocketMessageType.Binary, true, ct)
                    | Protocol.Upload ->
                        do! send ws (responseHeader header) ct
                    | Protocol.Download ->
                        let requested = if body.Length >= 4 then BitConverter.ToInt32(body, 0) else 0
                        let n = max 0 (min requested (Protocol.MaxMessage - Protocol.HeaderSize))
                        let frame = Array.zeroCreate (Protocol.HeaderSize + n)
                        Array.blit (responseHeader header) 0 frame 0 Protocol.HeaderSize
                        Random.Shared.NextBytes(Span(frame, Protocol.HeaderSize, n))
                        do! send ws frame ct
                    | Protocol.SendDesign ->
                        // One sheet per message: the whole 18-sheet 3cpu design decodes in ~300ms and
                        // its largest sheet in ~25ms, and a handler holds the serve loop for as long as
                        // it runs - so the design is uploaded in pieces and assembled when the last one
                        // lands. Per-sheet framing also means an unchanged sheet costs a string
                        // comparison rather than a decode (DesignCache).
                        let stopwatch = Diagnostics.Stopwatch.StartNew()
                        let sheetIndex = argAt body 0
                        let sheetCount = argAt body 4

                        let outcome =
                            DesignCache.parsePayload body[8..]
                            |> Result.bind (fun (topSheet, sheetJsons) ->
                                match sheetJsons with
                                | [ json ] -> Ok(topSheet, json)
                                | other -> Error $"expected one sheet in a SendDesign message, got {other.Length}")
                            |> Result.bind (fun (topSheet, json) ->
                                DesignCache.decodeSheet sheetCache json
                                |> Result.map (fun (sheet, wasDecoded, newCache) ->
                                    sheetCache <- newCache

                                    // The first sheet starts an upload, discarding any abandoned one -
                                    // and the session with it. A design only ever arrives with every
                                    // simulation closed, so nothing is taken away from a caller that is
                                    // using it; saying so here is what makes a command left over from
                                    // before the design changed name an epoch that no longer exists.
                                    let soFar =
                                        match sheetIndex, staged with
                                        | 0, _ ->
                                            SimSession.discardForNewDesign ()
                                            []
                                        | _, Some(_, pairs) -> pairs
                                        | _, None -> []

                                    let pairs = soFar @ [ json, sheet ]
                                    staged <- Some(topSheet, pairs)
                                    topSheet, pairs, wasDecoded))

                        stopwatch.Stop()

                        let reply =
                            match outcome with
                            | Ok(topSheet, pairs, wasDecoded) ->
                                let complete = List.length pairs = sheetCount

                                if complete then
                                    let sheets = pairs |> List.map snd

                                    lastDesign <- Some { TopSheet = topSheet; Sheets = sheets }
                                    // the cache grew across the upload; keep exactly this design
                                    sheetCache <- DesignCache.keepOnly (pairs |> List.map fst) sheetCache
                                    staged <- None

                                sprintf
                                    """{"sheet":%d,"of":%d,"decoded":%b,"complete":%b,"deserialiseMs":%.2f}"""
                                    sheetIndex
                                    sheetCount
                                    wasDecoded
                                    complete
                                    stopwatch.Elapsed.TotalMilliseconds
                            | Error e ->
                                staged <- None
                                sprintf
                                    """{"error":"%s","kind":"%s"}"""
                                    (Protocol.jsonSafe e)
                                    Protocol.RefusalKind

                        do! send ws (textResponse header reply) ct
                    | Protocol.SimBuild ->
                        let reply =
                            match lastDesign with
                            | None -> """{"error":"no design received - send SendDesign first"}"""
                            | Some design -> SimSession.build design (max 2 (argAt body 0))

                        do! send ws (textResponse header reply) ct
                    | Protocol.SimRun ->
                        // epoch first, then target cycle and time budget - see Protocol.fs
                        do! send ws (textResponse header (SimSession.run (argAt body 0) (argAt body 4) (argAt body 8))) ct
                    | Protocol.SimDigest ->
                        let reply =
                            match lastDesign with
                            | None -> """{"error":"no design received - send SendDesign first"}"""
                            | Some design -> SimSession.digest design (max 1 (argAt body 0))

                        do! send ws (textResponse header reply) ct
                    | Protocol.SimEnd ->
                        do! send ws (textResponse header (SimSession.endSession (argAt body 0))) ct
                    | Protocol.SimLog ->
                        do! send ws (textResponse header (SimLog.recentJson ())) ct
                    | Protocol.SimSetInputs ->
                        do! send ws (textResponse header (SimSession.setInputs (argAt body 0) (body[4..]))) ct
                    | Protocol.SimRead ->
                        let frame =
                            match SimSession.read (argAt body 0) (body[4..]) with
                            | Ok payload -> bytesResponse header payload
                            | Error e -> refusedResponse header e

                        do! send ws frame ct
                    | Protocol.SimReadDrivers ->
                        let frame =
                            match SimSession.readDrivers (argAt body 0) (body[4..]) with
                            | Ok payload -> bytesResponse header payload
                            | Error e -> refusedResponse header e

                        do! send ws frame ct
                    | Protocol.SimPorts ->
                        let frame =
                            match SimSession.ports (argAt body 0) (body[4..]) with
                            | Ok payload -> bytesResponse header payload
                            | Error e -> refusedResponse header e

                        do! send ws frame ct
                    | Protocol.SimReadRam ->
                        let frame =
                            match SimSession.readRam (argAt body 0) (body[4..]) with
                            | Ok payload -> bytesResponse header payload
                            | Error e -> refusedResponse header e

                        do! send ws frame ct
                    | other ->
                        do! ws.CloseAsync(WebSocketCloseStatus.ProtocolError, $"unknown command {other}", ct)
                        running <- false
                with e ->
                    // The whole exception to stderr, which main logs, because this is a fault in
                    // the simulator and the stack is the only thing that says where.
                    Console.Error.WriteLine $"sidecar: command 0x%02x{header[0]} threw: {e}"

                    // **And the stack goes to the renderer too.** This process is the only place in
                    // Issie where a real stack trace exists - Fable's `Exception` is not a JS Error
                    // and carries none, so a renderer fault records what it said and nothing about
                    // where. Sending only `e.Message` left the best diagnostic Issie has in a log
                    // belonging to a different process, where no bug report can reach it. It ends
                    // up in the renderer's exception buffer and on Info > Bug Reports.
                    let stack = if isNull e.StackTrace then "(no stack)" else e.StackTrace
                    fault <- Some $"{e.GetType().Name}: {e.Message}\n{stack}"

                match fault with
                | None -> ()
                | Some message ->
                    // A send that fails here means the socket really has gone, and letting that one
                    // out is right: there is nothing left to answer on.
                    do! send
                            ws
                            (errorResponse
                                header
                                Protocol.FaultKind
                                $"the sidecar could not answer command {header[0]}: {message}")
                            ct
    }

/// Windows schedules a process it considers background onto efficiency cores, and applies EcoQoS
/// power throttling on top. A console process with no window is background by that reckoning
/// however hard it is working - which for this one, measured on an i7-1265U (2 P cores, 8 E
/// cores), meant simulation running anywhere between 57% and 80% of its clock cycles on a P core
/// with the rate tracking that residency almost exactly, 154 to 293 cycles/ms. That was the whole
/// of the run-to-run variance the sidecar's numbers used to show; GC turned out to account for
/// none of it (SimLog records 0 collections over a 1.1M-cycle run).
///
/// So this process asks not to be power-throttled, by default, at startup: a polite request that
/// takes no core away from anyone and only says this is not background work. It is the right
/// default for what this process is - it sits blocked on a socket using nothing at all until the
/// app asks it to simulate, so there is no idle battery cost to trade away. With it, the same
/// four runs go to 97-99.7% P-core residency and 390-474 cycles/ms.
///
/// ISSIE_SIDECAR_CPU overrides, read once at startup:
///   unset            ask not to be power-throttled - the default described above
///   "eco"            leave the process alone, so whatever Windows decides stands. Here to
///                    measure the difference, and as the escape hatch if the default ever
///                    misbehaves on a machine
///   "pin"            confine the process to performance cores (affinity mask). Blunt, and it
///                    hurts a machine whose P cores are wanted elsewhere - for measuring the
///                    ceiling, not for shipping
module private CpuQos =
    open System.Runtime.InteropServices

    [<DllImport("kernel32.dll", SetLastError = true)>]
    extern bool private SetProcessInformation(nativeint proc, int informationClass, nativeint information, uint32 size)

    [<DllImport("kernel32.dll", SetLastError = true)>]
    extern bool private GetSystemCpuSetInformation(nativeint information, uint32 bufferLength, uint32& returnedLength, nativeint proc, uint32 flags)

    /// ProcessPowerThrottling = 4; the struct is version, ControlMask, StateMask - setting the
    /// EXECUTION_SPEED bit (1) in the mask and clearing it in the state turns EcoQoS OFF.
    let private processPowerThrottling = 4
    let private currentVersion = 1u
    let private executionSpeed = 1u

    let private disableThrottling () =
        let size = 12
        let block = Marshal.AllocHGlobal size

        try
            Marshal.WriteInt32(block, 0, int currentVersion)
            Marshal.WriteInt32(block, 4, int executionSpeed) // ControlMask: we are setting this
            Marshal.WriteInt32(block, 8, 0) // StateMask: ... to off
            SetProcessInformation(Diagnostics.Process.GetCurrentProcess().Handle, processPowerThrottling, block, uint32 size)
        finally
            Marshal.FreeHGlobal block

    /// Affinity mask over every logical processor of the top efficiency class, 0 when the CPU is
    /// not hybrid or will not say.
    let private performanceMask () =
        try
            let self = Diagnostics.Process.GetCurrentProcess().Handle
            let mutable needed = 0u
            GetSystemCpuSetInformation(0n, 0u, &needed, self, 0u) |> ignore
            let buffer = Marshal.AllocHGlobal(int needed)

            try
                let mutable got = 0u

                if not (GetSystemCpuSetInformation(buffer, needed, &got, self, 0u)) then
                    0L
                else
                    let found = ResizeArray<int * int>()
                    let mutable offset = 0
                    let mutable running = true

                    while running && offset + 8 <= int got do
                        let size = Marshal.ReadInt32(buffer, offset)

                        if size <= 0 then
                            running <- false
                        else
                            if Marshal.ReadInt32(buffer, offset + 4) = 0 then
                                found.Add(int (Marshal.ReadByte(buffer, offset + 14)), int (Marshal.ReadByte(buffer, offset + 18)))

                            offset <- offset + size

                    let classes = found |> Seq.map snd |> Seq.toList

                    match classes with
                    | [] -> 0L
                    | _ when List.min classes = List.max classes -> 0L
                    | _ ->
                        let top = List.max classes

                        found
                        |> Seq.filter (fun (_, cls) -> cls = top)
                        |> Seq.fold (fun mask (index, _) -> mask ||| (1L <<< index)) 0L
            finally
                Marshal.FreeHGlobal buffer
        with _ ->
            0L

    /// Apply what ISSIE_SIDECAR_CPU asks for, on stderr so stdout stays the port handshake - and
    /// in the default case only if it failed.
    let apply () =
        if not (OperatingSystem.IsWindows()) then
            ()
        else
            match (Environment.GetEnvironmentVariable "ISSIE_SIDECAR_CPU" |> Option.ofObj |> Option.defaultValue "").ToLower() with
            | "eco" -> Console.Error.WriteLine "sidecar: leaving power throttling as Windows set it"
            | "pin" ->
                match performanceMask () with
                | 0L -> Console.Error.WriteLine "sidecar: no performance-core mask available"
                | mask ->
                    Diagnostics.Process.GetCurrentProcess().ProcessorAffinity <- nativeint mask
                    Console.Error.WriteLine $"sidecar: pinned to performance cores (mask 0x%x{mask})"
            | _ ->
                // Said only when it did not work. Main reports everything written here as a
                // warning in the bug report, so a line on every successful start would put a
                // warning into every report from every machine.
                if not (disableThrottling ()) then
                    Console.Error.WriteLine "sidecar: could not turn EcoQoS off; simulation may be slower on efficiency cores"

[<EntryPoint>]
let main _ =
    // absent when run by hand from a shell, and then any client is accepted
    let token = Environment.GetEnvironmentVariable "ISSIE_SIDECAR_TOKEN"

    CpuQos.apply ()

    // The simulation memory budgets ship with fallbacks for a process that cannot ask its
    // machine (the test suite); this process can ask. Both budgets scale with physical memory
    // here: .NET has no V8-style 4GB heap cage, so the wide-bus step arrays are bounded by the
    // machine exactly as the narrow ones are.
    let physicalBytes = float (GC.GetGCMemoryInfo().TotalAvailableMemoryBytes)
    SimTypes.SimulationBudget.setBudgetsFromMachine physicalBytes physicalBytes

    let listener, port = startListener ()

    // The handshake main is waiting for; the only line this process ever prints to stdout.
    Console.Out.WriteLine $"SIDECAR_LISTENING {port}"
    Console.Out.Flush()

    // Main holds our stdin pipe for as long as it lives, so EOF here means the app is gone -
    // including every way it can die without running its quit handlers. Exit rather than orphan.
    Task.Run(fun () ->
        (try
            Console.In.ReadToEnd() |> ignore
         with _ ->
            ())

        exit 0)
    |> ignore

    while true do
        // One connection at a time, served to completion here. Nothing needs a second: the
        // renderer asks everything of this simulator over its one socket, in operations it issues
        // one at a time. A second connection was accepted for a while, so that a BLOCKING read
        // could be made over plain HTTP - the only way to answer a question inside a render - and
        // it was removed with that: the answer arriving one render later costs nothing a user can
        // see, and it saved a second transport at both ends.
        use client = listener.AcceptTcpClient()

        // Small request/reply frames are the whole of the traffic, and Nagle's algorithm would
        // hold each one back waiting for an ACK - tens of milliseconds a round trip, against the
        // fraction of one the channel measures at. http.sys disabled it for us; here it is ours.
        client.NoDelay <- true

        try
            let stream = client.GetStream()

            match Handshake.accept stream token with
            | Error reason -> Console.Error.WriteLine $"sidecar: refused a connection: {reason}"
            | Ok() ->
                use ws =
                    WebSocket.CreateFromStream(
                        stream,
                        isServer = true,
                        subProtocol = null,
                        keepAliveInterval = WebSocket.DefaultKeepAliveInterval
                    )

                serve ws CancellationToken.None |> fun t -> t.GetAwaiter().GetResult()
        with e ->
            // a dropped connection lands here; log it and go back to accepting
            Console.Error.WriteLine $"sidecar: connection ended: {e.Message}"

    0
