module Fonia.Device.Tests.SimulatedSubject

open Fonia.Output
open Fonia.Device
open Fonia.Device.Contract

let subject =
    {
        Name = "the simulated device"
        Period = 512
        Encodings = Streams.encodings
        Shapes = []
        Open =
            fun plan request ->
                SimulatedDevice.create
                    {
                        Offer = plan.Offer
                        Blocks = plan.Blocks
                        Driving = OnCallersThread
                        Presence = plan.Presence
                        Acceptance = plan.Acceptance
                    }
                    request
                |> Result.map (fun simulation ->
                    {
                        Device = simulation.Device
                        Heard = fun () -> (simulation.Heard()).HeardBytes
                        Callback = None
                        Late = ignore
                        Happen = ignore
                    })
    }
