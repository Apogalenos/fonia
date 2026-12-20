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
/// The text of a console message or an exception that a browser event carries.
/// </summary>
/// <param name="text">The event as JSON text.</param>
/// <returns>The text, if the event is a console message or an exception.</returns>
let consoleText text =
    use message = JsonDocument.Parse(string text)
    let root = message.RootElement

    match root.TryGetProperty "method" with
    | true, name when name.GetString() = "Runtime.consoleAPICalled" ->
        root.GetProperty("params").GetProperty("args").EnumerateArray()
        |> Seq.map (fun argument ->
            match argument.TryGetProperty "value" with
            | true, value -> value.ToString()
            | false, _ -> argument.GetProperty("type").GetString())
        |> String.concat " "
        |> Some
    | true, name when name.GetString() = "Runtime.exceptionThrown" ->
        Some("EXCEPTION " + root.GetProperty("params").GetProperty("exceptionDetails").ToString())
    | _ -> None

/// <summary>
/// Starts a headless browser, opens the page, presses its button when it says it waits, and prints its console until it says it is done.
/// </summary>
/// <param name="run">What to run.</param>
/// <returns>The exit code: zero when the done marker arrived.</returns>
let drive run =
    let profile = Path.Combine(Path.GetTempPath(), $"fonia-drive-{Guid.NewGuid():N}")

    let flags =
        [ "--headless=new"; "--no-first-run"; "--no-default-browser-check"; $"--remote-debugging-port={run.DebugPort}"
          "--remote-debugging-address=127.0.0.1"; $"--user-data-dir={profile}"; "--disable-gpu" ]
        @ run.Flags
        @ [ "about:blank" ]

    use browser =
        Process.Start(
            ProcessStartInfo(
                FileName = "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
                Arguments = String.concat " " flags,
                RedirectStandardError = true,
                RedirectStandardOutput = true
            )
        )

    printfn "BROWSER pid=%d" browser.Id

    try
        try
            use client = new HttpClient()
            use socket = new ClientWebSocket()
            use limit = new CancellationTokenSource(TimeSpan.FromSeconds(float run.Seconds))

            let rec targets attempts =
                try
                    JsonDocument.Parse(client.GetStringAsync($"http://127.0.0.1:{run.DebugPort}/json/list").GetAwaiter().GetResult())
                with :? HttpRequestException when attempts > 0 ->
                    Thread.Sleep 250
                    targets (attempts - 1)

            let page = targets 40
            socket.ConnectAsync(Uri(page.RootElement[0].GetProperty("webSocketDebuggerUrl").GetString()), limit.Token).GetAwaiter().GetResult()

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

            send 1 "Runtime.enable" "{}"
            send 2 "Page.enable" "{}"
            send 3 "Page.navigate" $"{{\"url\":\"{run.Address}\"}}"

            match run.Button with
            | "-" -> ()
            | button ->
                readUntil (console run.Waiting)

                let expression =
                    $"(() => {{ const r = document.getElementById('{button}').getBoundingClientRect(); return JSON.stringify([r.x + r.width / 2, r.y + r.height / 2]); }})()"

                send 4 "Runtime.evaluate" $"{{\"expression\":{JsonSerializer.Serialize expression},\"returnByValue\":true}}"

                let answer message =
                    use parsed = JsonDocument.Parse(string message)

                    match parsed.RootElement.TryGetProperty "id" with
                    | true, identifier when identifier.GetInt32() = 4 ->
                        Some(JsonDocument.Parse(parsed.RootElement.GetProperty("result").GetProperty("result").GetProperty("value").GetString()))
                    | _ -> None

                let point = readUntil answer
                let x = point.RootElement[0].GetDouble()
                let y = point.RootElement[1].GetDouble()
                send 5 "Input.dispatchMouseEvent" $"{{\"type\":\"mousePressed\",\"x\":{x},\"y\":{y},\"button\":\"left\",\"clickCount\":1}}"
                send 6 "Input.dispatchMouseEvent" $"{{\"type\":\"mouseReleased\",\"x\":{x},\"y\":{y},\"button\":\"left\",\"clickCount\":1}}"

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
