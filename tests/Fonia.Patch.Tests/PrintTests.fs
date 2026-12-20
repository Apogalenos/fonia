module Fonia.Patch.Tests.PrintTests

open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The text written by hand.</param>
/// <param name="actual">The text the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// Joins lines with a line feed and none after the last.
/// </summary>
/// <param name="lines">The lines.</param>
/// <returns>The text.</returns>
let private text lines = String.concat "\n" lines

/// <summary>
/// The empty patch prints its header alone.
/// </summary>
[<Fact>]
let ``the empty patch prints its header alone`` () =
    same "patch inputs 0 outputs []" (Print.patch Patch.empty)

/// <summary>
/// A bundle of wires prints an input node for each.
/// </summary>
[<Fact>]
let ``a bundle of wires prints its inputs and its outputs in order`` () =
    same (text [ "patch inputs 2 outputs [0 1]"; "0: input 0"; "1: input 1" ]) (Print.patch (Patch.wires 2))

/// <summary>
/// Each leaf without a key prints as its primitive, its numbers and its sources.
/// </summary>
[<Fact>]
let ``leaves that own no memory print their numbers and their sources`` () =
    same (text [ "patch inputs 0 outputs [0]"; "0: constant 0.5" ]) (Print.patch (Patch.constant 0.5f))
    same (text [ "patch inputs 0 outputs [0]"; "0: constant -0" ]) (Print.patch (Patch.constant -0.0f))
    same (text [ "patch inputs 0 outputs [0]"; "0: constant NaN" ]) (Print.patch (Patch.constant nanf))
    same (text [ "patch inputs 0 outputs [0]"; "0: ramp 0s:0..0.0020833333333333333s:1.5" ]) (Print.patch (Patch.ramp (lineOf 0.0 1.5)))

    same
        (text [ "patch inputs 0 outputs [0]"; "0: noise 7/18446744073709551615" ])
        (Print.patch (Patch.noise (NoiseKey.ofSeed 7UL System.UInt64.MaxValue)))

    same (text [ "patch inputs 0 outputs [0]"; "0: envelope []" ]) (Print.patch (Patch.envelope []))

    same
        (text [ "patch inputs 1 outputs [1]"; "0: input 0"; "1: gain 2 <- 0" ])
        (Print.patch (Patch.gain 2.0f))

    same
        (text [ "patch inputs 1 outputs [1]"; "0: input 0"; "1: ramped-gain 0s:0..0.0020833333333333333s:1 <- 0" ])
        (Print.patch (Patch.rampedGain (lineOf 0.0 1.0)))

    same
        (text [ "patch inputs 2 outputs [2]"; "0: input 0"; "1: input 1"; "2: multiply <- 0, 1" ])
        (Print.patch Patch.multiply)

    same
        (text [ "patch inputs 2 outputs [2]"; "0: input 0"; "1: input 1"; "2: add <- 0, 1" ])
        (Print.patch Patch.add)

    same
        (text [ "patch inputs 2 outputs [2]"; "0: input 0"; "1: input 1"; "2: amplitude-modulate 0.25 <- 0, 1" ])
        (Print.patch (Patch.amplitudeModulate 0.25f))

/// <summary>
/// An envelope prints each segment with its start value and its movement.
/// </summary>
[<Fact>]
let ``an envelope prints its segments`` () =
    let segments =
        [ { TimedSegment.StartTime = real64 0.0
            EndTime = real64 (10.0 / 48000.0)
            Movement = Movement.Straight(real64 0.0, real64 1.0) }
          { TimedSegment.StartTime = real64 (10.0 / 48000.0)
            EndTime = real64 (20.0 / 48000.0)
            Movement = Movement.Exponential(real64 1.0, real64 -3.5) } ]

    same
        (text
            [ "patch inputs 0 outputs [0]"
              "0: envelope [straight 0s..0.00020833333333333335s 0 to 1; exponential 0.00020833333333333335s..0.0004166666666666667s 1 by -3.5 octaves]" ])
        (Print.patch (Patch.envelope segments))

/// <summary>
/// A node that owns memory prints its key in quotes, with the copy number when it is not the first.
/// </summary>
[<Fact>]
let ``keys print in quotes with their copy number and escapes`` () =
    same
        (text [ "patch inputs 0 outputs [0]"; "0: sine \"lead\" 440Hz" ])
        (Print.patch (Patch.sine (key "lead") (steady 440.0)))

    same
        (text [ "patch inputs 0 outputs [0]"; "0: sine \"a\\\"b\\\\c\"#2 440Hz" ])
        (Print.patch (Patch.sine (NodeKey.nextCopy (NodeKey.nextCopy (key "a\"b\\c"))) (steady 440.0)))

/// <summary>
/// The oscillators, the bank and the delay print their parameters.
/// </summary>
[<Fact>]
let ``oscillators the bank and the delay print their parameters`` () =
    same
        (text [ "patch inputs 1 outputs [1]"; "0: input 0"; "1: operator \"m\" 220Hz index 3 <- 0" ])
        (Print.patch (Patch.operator (key "m") (steady 220.0) 3.0f))

    same
        (text [ "patch inputs 0 outputs [0]"; "0: saw \"s\" sweep 0s:100..0.0020833333333333333s:200" ])
        (Print.patch (Patch.saw (key "s") (Tuning.Sweeping(lineOf 100.0 200.0))))

    same
        (text [ "patch inputs 0 outputs [0]"; "0: pulse \"p\" duty 2147483648 110Hz" ])
        (Print.patch (Patch.pulse (key "p") 0.5 (steady 110.0)))

    same
        (text [ "patch inputs 0 outputs [0]"; "0: triangle \"t\" 55.5Hz" ])
        (Print.patch (Patch.triangle (key "t") (steady 55.5)))

    same
        (text [ "patch inputs 1 outputs [1]"; "0: input 0"; "1: delay \"d\" 8.333333333333333E-05 seconds <- 0" ])
        (Print.patch (Patch.delay (key "d") (4.0 / 48000.0)))

    let partials =
        [ { PartialSpec.Tuning = steady 440.0
            Loudness = Loudness.Constant(real32 1.0f)
            StartSteps = 0u }
          { PartialSpec.Tuning = Tuning.Sweeping(lineOf 100.0 200.0)
            Loudness = Loudness.Moving(lineOf 0.0 1.0)
            StartSteps = 1073741824u } ]

    same
        (text
            [ "patch inputs 0 outputs [0]"
              "0: bank \"b\" [partial 440Hz level 1 phase 0; partial sweep 0s:100..0.0020833333333333333s:200 level moving 0s:0..0.0020833333333333333s:1 phase 1073741824]" ])
        (Print.patch (Patch.bank (key "b") partials))

/// <summary>
/// A feedback prints the delay's source as a later index.
/// </summary>
[<Fact>]
let ``a feedback prints the source of its delay as a later index`` () =
    let draft =
        { Draft.Inputs = 1
          Outputs = [ 2 ]
          Nodes =
            [ node (Prim.Delay(key "loop", real64 (1.0 / 48000.0))) [ 2 ]
              node (Prim.Input 0) []
              node Prim.Add [ 0; 1 ] ] }

    same
        (text
            [ "patch inputs 1 outputs [2]"
              "0: input 0"
              "1: delay \"loop\" 2.0833333333333333E-05 seconds <- 2"
              "2: add <- 1, 0" ])
        (Print.patch (settled draft))
