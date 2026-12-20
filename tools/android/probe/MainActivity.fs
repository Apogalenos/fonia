namespace Fonia.AndroidProbe

open System.Threading
open Android.App
open Android.Content
open Android.Media
open Android.Runtime
open Android.OS

/// <summary>
/// The one screen of the probe: it runs the mode named by the launch's extra on a thread of its own and shows nothing.
/// </summary>
[<Activity(Label = "FoniaProbe", MainLauncher = true)>]
type MainActivity() =
    inherit Activity()

    /// <summary>
    /// Starts the probe's thread when the screen is made.
    /// </summary>
    /// <param name="state">The saved state, unused.</param>
    override this.OnCreate state =
        base.OnCreate state
        let mode = this.Intent.GetStringExtra "mode" |> Option.ofObj |> Option.defaultValue "all"
        let manager = this.GetSystemService(Context.AudioService).JavaCast<AudioManager>()
        let property name = manager.GetProperty name
        let feature name = this.PackageManager.HasSystemFeature name
        Thread(ThreadStart(fun () -> Probe.run property feature mode)).Start()
