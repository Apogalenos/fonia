namespace Fonia.AndroidPlay

open System.Threading
open Android.App
open Android.OS
open Android.Util

/// <summary>
/// The one screen of the tool: it plays the reference score by the route named in the launch's extra, on a thread of its own, and prints the report to the system log.
/// </summary>
[<Activity(Label = "FoniaPlay", MainLauncher = true)>]
type MainActivity() =
    inherit Activity()

    /// <summary>
    /// Starts the playing thread when the screen is made.
    /// </summary>
    /// <param name="state">The saved state, unused.</param>
    override this.OnCreate state =
        base.OnCreate state
        let route = this.Intent.GetStringExtra "route" |> Option.ofObj |> Option.defaultValue "auto"
        let say line = Log.Info("FoniaPlay", line) |> ignore

        Thread(
            ThreadStart(fun () ->
                say $"play: route={route}"

                match Play.play route with
                | Ok lines -> lines |> List.iter say
                | Error text -> say text

                say "play: done")
        )
            .Start()
