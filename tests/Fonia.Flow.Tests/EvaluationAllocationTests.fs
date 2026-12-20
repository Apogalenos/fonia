[<Xunit.Collection("allocation")>]
module Fonia.Flow.Tests.EvaluationAllocationTests

open System
open Xunit
open Fonia.Tests.Allocation
open Fonia.Flow
open Fonia.Flow.Tests.EaseSupport
open Fonia.Flow.Tests.Meaning

/// <summary>
/// The bytes an action allocates: the least of three readings of the action less the least of three readings of nothing.
/// </summary>
/// <param name="action">The action.</param>
/// <returns>The bytes the action allocates.</returns>
let private netBytesOf action = bytesOf action - bytesOfNothing ()

let private everything =
    let ramp = move 250.0 5000.0 0.05 Ease.smooth
    let wave = Sine(level 440.0, n 1.0)

    Sequence(
        [ legOf (Morph(Scaled(wave, n 0.5), ramp, Add(ramp, level 3.0))) 0.02
          legOf (Clamp(n -1.0, n 1.0, Modulated(wave, Sine(Add(level 100.0, Scaled(Sine(level 5.0, n 1.0), n 20.0)), n 1.0)))) 0.03 ],
        Add(ramp, level 1.0)
    )

/// <summary>
/// An evaluation allocates nothing, in either form, whatever the number of samples: the figure counted from the source
/// is zero, since every node writes into a buffer the scratch holds and every function is a loop over arrays that makes
/// no object. The test counts at one sample, at 4 096 and at a stretch cut into several of the scratch's own size.
/// </summary>
/// <remarks>
/// A figure of zero needs no setting of the tiering (no tier reads less than zero); the project sets TieredCompilation
/// to false all the same (PITFALLS T-022) and the test is in the collection that runs alone.
/// </remarks>
[<Fact>]
let ``an evaluation allocates no byte, at any length and in either form`` () =
    let readings =
        [ for rate in [ 44100; 48000 ] do
              let plan = planOf rate everything
              let scratch = Evaluation.scratch plan 1024
              let target = Array.zeroCreate<float32> 5000

              for length in [ 0; 1; 7; 1024; 4096 ] do
                  yield rate, length, "vector", netBytesOf (fun () -> Evaluation.fill plan scratch 0L 0L 0 length target)
                  yield rate, length, "scalar", netBytesOf (fun () -> Evaluation.fillScalar plan scratch 0L 1L 0 length target)
                  yield rate, length, "late", netBytesOf (fun () -> Evaluation.fill plan scratch 5L 1700L 3 (length - 3 |> max 0) target) ]

    same 30 readings.Length
    same [] (readings |> List.filter (fun (_, _, _, bytes) -> bytes <> 0L))

/// <summary>
/// The value at one sample allocates no byte over a scratch the caller lends, at samples before the start, at it and past
/// it, for a flow of every kind of node: the figure counted from the source is zero, since the one sample is read from the
/// root's slot and no array is made.
/// </summary>
[<Fact>]
let ``the value at one sample allocates no byte`` () =
    let readings =
        [ for rate in [ 44100; 48000 ] do
              let plan = planOf rate everything
              let scratch = Evaluation.scratch plan 1

              for sample in [ -5L; 0L; 1L; 700L; 100000L ] do
                  yield rate, sample, netBytesOf (fun () -> Evaluation.valueAt plan scratch 0L sample |> ignore)
                  yield rate, sample, netBytesOf (fun () -> Evaluation.valueAt plan scratch 40L sample |> ignore) ]

    same 20 readings.Length
    same [] (readings |> List.filter (fun (_, _, bytes) -> bytes <> 0L))

/// <summary>
/// A flow with a power in it allocates no byte, in either form and at the value of one sample: the vibrato of 50 cents on a glide, whose power node is the kernel written into a slot of the scratch.
/// </summary>
[<Fact>]
let ``a power of a flow allocates no byte`` () =
    let bend = Modulated(move 220.0 440.0 0.05 Ease.smooth, TwoToThe(Scaled(Sine(level 5.0, n 1.0), n 50.0), n 1200.0))
    let plan = planOf 48000 bend
    let scratch = Evaluation.scratch plan 1024
    let one = Evaluation.scratch plan 1
    let target = Array.zeroCreate<float32> 5000

    let readings =
        [ for length in [ 0; 1; 7; 1024; 4096 ] do
              yield netBytesOf (fun () -> Evaluation.fill plan scratch 0L 0L 0 length target)
              yield netBytesOf (fun () -> Evaluation.fillScalar plan scratch 0L 1L 0 length target) ]
        @ [ for sample in [ -5L; 0L; 700L; 100000L ] -> netBytesOf (fun () -> Evaluation.valueAt plan one 0L sample |> ignore) ]

    same 14 readings.Length
    same [] (readings |> List.filter (fun bytes -> bytes <> 0L))
