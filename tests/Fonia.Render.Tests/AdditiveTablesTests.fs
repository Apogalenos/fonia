module Fonia.Render.Tests.AdditiveTablesTests

open System
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Render

let private rate =
    match SampleRate.create 48000 with
    | Ok created -> created
    | Error fault -> failwith $"%A{fault}"

/// <summary>
/// The tables agree with the sum of the note within the cubic read's bound, at phases between the table points.
/// </summary>
[<Fact>]
let ``the tables agree with the sum at phases between the table points`` () =
    let bank = AdditiveTables.create rate
    let shapes = [ AdditiveShape.AdditiveSaw; AdditiveShape.AdditiveTriangle; AdditiveShape.AdditivePulse 0x40000000u ]
    let notes = [ 12; 36; 60; 84; 108 ]

    for shape in shapes do
        for midi in notes do
            let frequency = 440.0 * 2.0 ** (float (midi - 69) / 12.0)
            let partials = AdditiveWave.partialsOf shape rate frequency
            for step in 0 .. 31 do
                let steps = uint32 ((float step + 0.37) * 4294967296.0 / 32.0)
                let exact = float (AdditiveWave.sumOfPartials shape partials steps)
                let tabled = float (AdditiveTables.valueAt bank shape frequency steps)
                Assert.True(abs (exact - tabled) <= 2.0e-3, $"shape {shape} midi {midi} phase {step}: exact {exact} tabled {tabled}")

/// <summary>
/// A held render from the tables equals the value function at each sample.
/// </summary>
[<Fact>]
let ``a held table render equals the value function at each sample`` () =
    let bank = AdditiveTables.create rate
    let frequency = 440.0
    let rendered = AdditiveTables.renderHeld bank AdditiveShape.AdditiveSaw rate frequency Phase.zero 64
    let (Phase.Phase startSteps) = Phase.zero
    let (Phase.Phase increment) = PhaseIncrement.ofFrequency rate (frequency * 1.0<hertz>)
    for index in 0 .. 63 do
        let steps = startSteps + uint32 index * increment
        Assert.Equal(AdditiveTables.valueAt bank AdditiveShape.AdditiveSaw frequency steps, rendered[index])
