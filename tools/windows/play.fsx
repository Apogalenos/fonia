#r "../../src/Fonia.Kernels/bin/Release/net10.0/Fonia.Kernels.dll"
#r "../../src/Fonia.Primitives/bin/Release/net10.0/Fonia.Primitives.dll"
#r "../../src/Fonia.Patch/bin/Release/net10.0/Fonia.Patch.dll"
#r "../../src/Fonia.Render/bin/Release/net10.0/Fonia.Render.dll"
#r "../../src/Fonia.Flow/bin/Release/net10.0/Fonia.Flow.dll"
#r "../../src/Fonia.Place/bin/Release/net10.0/Fonia.Place.dll"
#r "../../src/Fonia.Wav/bin/Release/net10.0/Fonia.Wav.dll"
#r "../../src/Fonia.Effects/bin/Release/net10.0/Fonia.Effects.dll"
#r "../../src/Fonia.Synth/bin/Release/net10.0/Fonia.Synth.dll"
#r "../../src/Fonia.Engine/bin/Release/net10.0/Fonia.Engine.dll"
#r "../../src/Fonia.Output/bin/Release/net10.0/Fonia.Output.dll"
#r "../../src/Fonia.Device/bin/Release/net10.0/Fonia.Device.dll"
#r "../../src/Fonia.Device.Windows/bin/Release/net10.0/Fonia.Device.Windows.dll"
#r "kit/bin/Release/net10.0/Fonia.WindowsKit.dll"

open System
open Fonia.WindowsKit

match Array.tryFind ((=) "--play") (Environment.GetCommandLineArgs()) with
| None -> printfn "Nothing is played. Run `dotnet fsi tools/windows/play.fsx -- --play` on Windows to play the reference score for about three quarters of a second, at a peak of 0.09 of full scale, on the default render endpoint. The kit's program does the same without the SDK: see docs/spikes/windows-first-run.md."
| Some _ ->
    let ending = Kit.perform Kit.PlayAndCapture
    printfn "%s" (Ending.plainLine "this output" ending)
