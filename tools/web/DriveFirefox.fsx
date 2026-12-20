open System
open System.Diagnostics
open System.IO
open System.Net.Http
open System.Net.WebSockets
open System.Text
open System.Text.Json
open System.Threading

/// <summary>
/// What a run of the page asks of the browser.
/// </summary>
type Run =
    {
        /// The address of the page.
        Address: string
        /// The id of the button to press once the page prints the waiting marker, or empty for none.
        Button: string
        /// The marker the page prints when it waits for the press.
        Waiting: string
        /// The marker the page prints when it is done.
        Done: string
        /// The seconds to wait for the done marker.
        Seconds: int
        /// The port of the browser's debugging interface on 127.0.0.1.
        DebugPort: int
        /// Further flags for the browser.
        Flags: string list
    }

/// <summary>
/// The text of a console entry or of a script error that a browser event carries.
/// </summary>
/// <param name="text">The event as JSON text.</param>
/// <returns>The text, if the event is a log entry.</returns>
let consoleText text =
    use message = JsonDocument.Parse(string text)
    let root = message.RootElement

    match root.TryGetProperty "method" with
    | true, name when name.GetString() = "log.entryAdded" ->
        let entry = root.GetProperty "params"
        Some(entry.GetProperty("level").GetString() + " " + entry.GetProperty("text").GetString())
    | _ -> None

/// <summary>
/// Starts a headless browser, opens the page, presses its button when it says it waits, and prints its console until it says it is done.
/// </summary>
/// <param name="run">What to run.</param>
/// <returns>The exit code: zero when the done marker arrived.</returns>
let drive run =
    let profile = Path.Combine(Path.GetTempPath(), $"fonia-drive-{Guid.NewGuid():N}")
    Directory.CreateDirectory profile |> ignore

    let flags =
        [ "--headless"; "--no-remote"; "--profile"; profile; "--remote-debugging-port"; string run.DebugPort ]
        @ run.Flags
        @ [ "about:blank" ]

    use browser =
        Process.Start(
            ProcessStartInfo(
                FileName = "/Applications/Firefox.app/Contents/MacOS/firefox",
                Arguments = String.concat " " flags,
                RedirectStandardError = true,
                RedirectStandardOutput = true
            )
        )

    printfn "BROWSER pid=%d" browser.Id

    try
        try
            use limit = new CancellationTokenSource(TimeSpan.FromSeconds(float run.Seconds))

            let rec connect attempts =
                let candidate = new ClientWebSocket()

                try
                    candidate.ConnectAsync((Uri $"ws://127.0.0.1:{run.DebugPort}/session"), limit.Token).GetAwaiter().GetResult()
                    candidate
                with :? WebSocketException when attempts > 0 ->
                    candidate.Dispose()
                    Thread.Sleep 500
                    connect (attempts - 1)

            use socket = connect 60

            let send identifier name parameters =
                let text = $"{{\"id\":{identifier},\"method\":\"{name}\",\"params\":{parameters}}}"

                socket.SendAsync(ArraySegment(Encoding.UTF8.GetBytes text), WebSocketMessageType.Text, true, limit.Token).GetAwaiter().GetResult()

            let buffer = Array.zeroCreate<byte> 65536

            let rec gather collected =
                let result = socket.ReceiveAsync(ArraySegment buffer, limit.Token).GetAwaiter().GetResult()
                let all = Array.append collected buffer[0 .. result.Count - 1]

                match result.EndOfMessage with
                | true -> all
                | false -> gather all

            let receive () = Encoding.UTF8.GetString(gather [||])

            let rec readUntil accept =
                let message = receive ()

                match consoleText message with
                | Some text ->
                    printfn "%s" text

                    match accept message with
                    | Some found -> found
                    | None -> readUntil accept
                | None ->
                    match accept message with
                    | Some found -> found
                    | None -> readUntil accept

            let console marker message =
                match consoleText message with
                | Some text when text.Contains(string marker) -> Some()
                | _ -> None

            let reply identifier message =
                use parsed = JsonDocument.Parse(string message)

                match parsed.RootElement.TryGetProperty "id" with
                | true, found when found.GetInt32() = identifier -> Some(JsonDocument.Parse(parsed.RootElement.GetProperty("result").GetRawText()))
                | _ -> None

            let readUntilNoDirect accept = readUntil accept
            send 1 "session.new" "{\"capabilities\":{}}"
            readUntilNoDirect (reply 1) |> ignore
            send 2 "session.subscribe" "{\"events\":[\"log.entryAdded\"]}"
            readUntilNoDirect (reply 2) |> ignore
            send 3 "browsingContext.getTree" "{}"
            let tree = readUntilNoDirect (reply 3)
            let contexts = tree.RootElement.GetProperty "contexts"
            let context = contexts[0].GetProperty("context").GetString()
            send 4 "browsingContext.navigate" $"{{\"context\":\"{context}\",\"url\":\"{run.Address}\",\"wait\":\"none\"}}"

            match run.Button with
            | "-" -> ()
            | button ->
                readUntil (console run.Waiting)

                let expression =
                    $"(() => {{ const r = document.getElementById('{button}').getBoundingClientRect(); return JSON.stringify([r.x + r.width / 2, r.y + r.height / 2]); }})()"

                send 5 "script.evaluate" $"{{\"expression\":{JsonSerializer.Serialize expression},\"target\":{{\"context\":\"{context}\"}},\"awaitPromise\":false}}"
                let evaluated = readUntil (reply 5)
                let point = JsonDocument.Parse(evaluated.RootElement.GetProperty("result").GetProperty("value").GetString())
                let x = int (point.RootElement[0].GetDouble())
                let y = int (point.RootElement[1].GetDouble())

                send 6 "input.performActions" $"{{\"context\":\"{context}\",\"actions\":[{{\"type\":\"pointer\",\"id\":\"mouse\",\"parameters\":{{\"pointerType\":\"mouse\"}},\"actions\":[{{\"type\":\"pointerMove\",\"x\":{x},\"y\":{y}}},{{\"type\":\"pointerDown\",\"button\":0}},{{\"type\":\"pointerUp\",\"button\":0}}]}}]}}"
                readUntil (reply 6) |> ignore

            readUntil (console run.Done)
            0
        with :? OperationCanceledException ->
            eprintfn "TIMEOUT: the done marker did not arrive"
            1
    finally
        browser.Kill(true)
        browser.WaitForExit()

match fsi.CommandLineArgs |> Array.toList |> List.tail with
| address :: button :: waiting :: finished :: seconds :: port :: flags ->
    let code =
        drive
            { Address = address
              Button = button
              Waiting = waiting
              Done = finished
              Seconds = int seconds
              DebugPort = int port
              Flags = flags }

    exit code
| _ -> eprintfn "usage: dotnet fsi Drive.fsx <address> <button id or -> <waiting marker> <done marker> <seconds> <debug port> [browser flags]"
