open System
open System.IO
open System.Net
open System.Threading.Tasks

/// <summary>
/// The content type a file is served with.
/// </summary>
/// <param name="path">The file's path.</param>
/// <returns>The content type.</returns>
let contentType path =
    match Path.GetExtension(string path).ToLowerInvariant() with
    | ".html" -> "text/html; charset=utf-8"
    | ".js" | ".mjs" -> "text/javascript; charset=utf-8"
    | ".json" -> "application/json"
    | ".wasm" -> "application/wasm"
    | ".css" -> "text/css"
    | ".wav" -> "audio/wav"
    | _ -> "application/octet-stream"

/// <summary>
/// The file a request path names inside a root.
/// </summary>
/// <param name="root">The folder served.</param>
/// <param name="relative">The request's path without its leading slash.</param>
/// <returns>The full path if it names an existing file inside the root.</returns>
let fileOf root relative =
    let candidate = Path.GetFullPath(Path.Combine(string root, (match relative with | "" -> "index.html" | _ -> string relative)))

    match candidate.StartsWith(string root + string Path.DirectorySeparatorChar) && File.Exists candidate with
    | true -> Some candidate
    | false -> None

/// <summary>
/// Serves a folder on 127.0.0.1 until the process is stopped.
/// </summary>
/// <param name="root">The folder.</param>
/// <param name="port">The port.</param>
/// <param name="isolated">Whether the two cross-origin isolation headers are sent.</param>
/// <returns>Never.</returns>
let serve root port isolated =
    let listener = new HttpListener()
    listener.Prefixes.Add $"http://127.0.0.1:{port}/"
    listener.Start()
    printfn "SERVING %s on http://127.0.0.1:%d/ isolated=%b pid=%d" root port isolated Environment.ProcessId

    let rec loop () =
        let context = listener.GetContext()
        let response = context.Response

        Task.Run(fun () ->
            match fileOf root (context.Request.Url.AbsolutePath.TrimStart('/')) with
            | None ->
                response.StatusCode <- 404
                response.Close()
            | Some file ->
                let bytes = File.ReadAllBytes file
                response.StatusCode <- 200
                response.ContentType <- contentType file
                response.Headers["Cache-Control"] <- "no-store"
                response.Headers["Cross-Origin-Resource-Policy"] <- "same-origin"

                match isolated with
                | true ->
                    response.Headers["Cross-Origin-Opener-Policy"] <- "same-origin"
                    response.Headers["Cross-Origin-Embedder-Policy"] <- "require-corp"
                | false -> ()

                response.ContentLength64 <- int64 bytes.Length
                response.OutputStream.Write(bytes, 0, bytes.Length)
                response.Close())
        |> ignore

        loop ()

    loop ()

match fsi.CommandLineArgs |> Array.toList with
| [ _; root; port; "isolated" ] -> serve (Path.GetFullPath root) (int port) true
| [ _; root; port ] -> serve (Path.GetFullPath root) (int port) false
| _ -> eprintfn "usage: dotnet fsi Serve.fsx <folder> <port> [isolated]"
