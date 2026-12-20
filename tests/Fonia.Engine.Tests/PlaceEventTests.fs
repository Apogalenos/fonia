module Fonia.Engine.Tests.PlaceEventTests

open System
open System.IO
open System.Text.RegularExpressions
open Xunit
open Fonia.Engine
open Fonia.Patch
open Fonia.Place
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.VoiceSupport
open Fonia.Engine.Tests.EngineSupport

/// <summary>
/// A point made from three coordinates, which must be in range.
/// </summary>
/// <param name="x">The first coordinate.</param>
/// <param name="y">The second coordinate.</param>
/// <param name="z">The third coordinate.</param>
/// <returns>The point.</returns>
let private pointAt x y z =
    match Point.create x y z with
    | Ok made -> made
    | Error fault -> failwith $"the point was refused: %A{fault}"

let private arguments = Map.ofList [ ParameterName "pitch", 300.0f ]

/// <summary>
/// An engine of the specification's definitions that delivers what it is told to, of the capacity given.
/// </summary>
/// <param name="delivery">What it delivers.</param>
/// <param name="voices">The capacity.</param>
/// <returns>The engine.</returns>
let private engineDelivering delivery voices =
    match Engine.createDelivering delivery 48000 voices (ScoreSupport.secondsAt48000 480) (definitions ()) with
    | Ok made -> made
    | Error refused -> failwith $"the engine of the test was refused: %A{refused}"

/// <summary>
/// An engine that delivers voices after it has taken the events and rendered a number of samples.
/// </summary>
/// <param name="events">The events, in the order of their sequence numbers.</param>
/// <param name="length">The samples to render.</param>
/// <returns>What the play gave.</returns>
let private playedWithVoices events length =
    let engine = engineDelivering WithVoices 4
    play (lentFor length engine) engine (deliveredFirst events [ length ])

/// <summary>
/// The ramp of an instance's place, which must be there.
/// </summary>
/// <param name="played">What a play gave.</param>
/// <param name="instance">The instance's number.</param>
/// <returns>The ramp.</returns>
let private placeOf played instance =
    match VoiceTable.find (InstanceId instance) (Engine.table played.Ended) with
    | Some one ->
        match Sounding.place one.State with
        | Some ramp -> ramp
        | None -> failwith $"the instance {instance} has no place"
    | None -> failwith $"the instance {instance} is not in the table"

/// <summary>
/// The position of a source at a sample, as the bits of its three doubles.
/// </summary>
/// <param name="ramp">The ramp.</param>
/// <param name="at">The sample.</param>
/// <returns>The bits of x, y and z.</returns>
let private bitsAt ramp at =
    let struct (x, y, z) = SourceRamp.positionAt ramp at
    BitConverter.DoubleToInt64Bits x, BitConverter.DoubleToInt64Bits y, BitConverter.DoubleToInt64Bits z

/// <summary>
/// The bits of three doubles.
/// </summary>
/// <param name="x">The first.</param>
/// <param name="y">The second.</param>
/// <param name="z">The third.</param>
/// <returns>The bits.</returns>
let private bitsOf x y z =
    BitConverter.DoubleToInt64Bits x, BitConverter.DoubleToInt64Bits y, BitConverter.DoubleToInt64Bits z

/// <summary>
/// A start with a point holds the point at every sample, in double and never narrowed.
/// </summary>
[<Fact>]
let ``a start with a point holds the point at every sample`` () =
    let played = playedWithVoices [ ev 0L 1L (StartPlaced(DefinitionId 1L, InstanceId 1L, arguments, pointAt 0.1 -1.0 2.25)) ] 100
    let ramp = placeOf played 1L

    for at in [ -5L; 0L; 1L; 50L; 100L; 1000000L ] do
        same (bitsOf 0.1 -1.0 2.25) (bitsAt ramp at)

/// <summary>
/// A set holds the new point from the event on, and an instance with no place has none to set.
/// </summary>
[<Fact>]
let ``a set puts the point at the event's sample and an instance without a place refuses it`` () =
    let played =
        playedWithVoices
            [ ev 0L 1L (StartPlaced(DefinitionId 1L, InstanceId 1L, arguments, pointAt 1.0 2.0 3.0))
              ev 30L 2L (SetPlace(InstanceId 1L, pointAt -4.5 0.0 1e-3)) ]
            100

    same (bitsOf -4.5 0.0 1e-3) (bitsAt (placeOf played 1L) 99L)

    let bare =
        playedWithVoices
            [ ev 0L 1L (StartInstance(DefinitionId 1L, InstanceId 1L, arguments))
              ev 30L 2L (SetPlace(InstanceId 1L, pointAt 1.0 1.0 1.0)) ]
            100

    same [ "applied start 1 0 0 1 1 pitch 0x43960000"; "refused unplaceable place 2 30 30 1 0x3ff0000000000000 0x3ff0000000000000 0x3ff0000000000000" ] (bare.Recorded |> List.map (lineOf true))

/// <summary>
/// A glide leaves the position the source has at the event's sample and reaches the target after the duration, every point by hand: the fractions of eight are exact in double.
/// </summary>
[<Fact>]
let ``a glide goes from where the source is at the event's sample to the target in double`` () =
    let played =
        playedWithVoices
            [ ev 0L 1L (StartPlaced(DefinitionId 1L, InstanceId 1L, arguments, pointAt 0.0 0.0 0.0))
              ev 100L 2L (RampPlace(InstanceId 1L, pointAt 8.0 16.0 -8.0, 8L<sample>)) ]
            200

    let ramp = placeOf played 1L
    same (bitsOf 0.0 0.0 0.0) (bitsAt ramp 99L)
    same (bitsOf 0.0 0.0 0.0) (bitsAt ramp 100L)
    same (bitsOf 1.0 2.0 -1.0) (bitsAt ramp 101L)
    same (bitsOf 4.0 8.0 -4.0) (bitsAt ramp 104L)
    same (bitsOf 7.0 14.0 -7.0) (bitsAt ramp 107L)
    same (bitsOf 8.0 16.0 -8.0) (bitsAt ramp 108L)
    same (bitsOf 8.0 16.0 -8.0) (bitsAt ramp 5000L)

/// <summary>
/// A glide made while another is under way leaves the position the first has reached at the second's sample, so that the path has no jump at any event.
/// </summary>
[<Fact>]
let ``a glide made under way is continuous at its own sample`` () =
    let played =
        playedWithVoices
            [ ev 0L 1L (StartPlaced(DefinitionId 1L, InstanceId 1L, arguments, pointAt 0.0 0.0 0.0))
              ev 10L 2L (RampPlace(InstanceId 1L, pointAt 8.0 16.0 -8.0, 8L<sample>))
              ev 14L 3L (RampPlace(InstanceId 1L, pointAt 0.0 0.0 0.0, 4L<sample>)) ]
            100

    let ramp = placeOf played 1L
    same (bitsOf 4.0 8.0 -4.0) (bitsAt ramp 14L)
    same (bitsOf 3.0 6.0 -3.0) (bitsAt ramp 15L)
    same (bitsOf 0.0 0.0 0.0) (bitsAt ramp 18L)
    same (bitsOf 0.0 0.0 0.0) (bitsAt ramp 40L)

/// <summary>
/// A glide of no duration is a jump at the sample, and one of a negative duration is refused as out of range and changes nothing.
/// </summary>
[<Fact>]
let ``a glide of no duration jumps and a negative one is refused`` () =
    let played =
        playedWithVoices
            [ ev 0L 1L (StartPlaced(DefinitionId 1L, InstanceId 1L, arguments, pointAt 1.0 1.0 1.0))
              ev 10L 2L (RampPlace(InstanceId 1L, pointAt 2.0 2.0 2.0, 0L<sample>))
              ev 20L 3L (RampPlace(InstanceId 1L, pointAt 9.0 9.0 9.0, -5L<sample>)) ]
            50

    same (bitsOf 2.0 2.0 2.0) (bitsAt (placeOf played 1L) 49L)

    same
        "refused out-of-range glide 3 20 20 1 0x4022000000000000 0x4022000000000000 0x4022000000000000 -5"
        (played.Recorded |> List.map (lineOf true) |> List.item 2)

/// <summary>
/// The journal writes the three events with the sixteen hexadecimal digits of the bits of each coordinate.
/// </summary>
[<Fact>]
let ``the journal writes a point as the bits of its three doubles`` () =
    let played =
        playedWithVoices
            [ ev 0L 1L (StartPlaced(DefinitionId 1L, InstanceId 1L, arguments, pointAt 0.5 -1.0 2.25))
              ev 100L 2L (SetPlace(InstanceId 1L, pointAt 0.5 -1.0 2.25))
              ev 200L 3L (RampPlace(InstanceId 1L, pointAt -0.0 0.0 2.25, 500L<sample>)) ]
            300

    same
        [ "applied placed-start 1 0 0 1 1 0x3fe0000000000000 0xbff0000000000000 0x4002000000000000 pitch 0x43960000"
          "applied place 2 100 100 1 0x3fe0000000000000 0xbff0000000000000 0x4002000000000000"
          "applied glide 3 200 200 1 0x0000000000000000 0x0000000000000000 0x4002000000000000 500" ]
        (played.Recorded |> List.map (lineOf true))

/// <summary>
/// An engine that does not deliver voices refuses a placed start as unplaceable and starts nothing.
/// </summary>
[<Fact>]
let ``a mixed-only engine refuses a placed start as unplaceable`` () =
    let engine = engineDelivering MixedOnly 4

    let played =
        play (lentFor 50 engine) engine (deliveredFirst [ ev 0L 1L (StartPlaced(DefinitionId 1L, InstanceId 1L, arguments, pointAt 1.0 0.0 0.0)) ] [ 50 ])

    same
        [ "refused unplaceable placed-start 1 0 0 1 1 0x3ff0000000000000 0x0000000000000000 0x0000000000000000 pitch 0x43960000" ]
        (played.Recorded |> List.map (lineOf true))

    same 0 (VoiceTable.count (Engine.table played.Ended))
    same MixedOnly (Engine.delivery (engineDelivering MixedOnly 1))
    same WithVoices (Engine.delivery (engineDelivering WithVoices 1))

    match Engine.create 48000 1 (ScoreSupport.secondsAt48000 480) (definitions ()) with
    | Ok created -> same MixedOnly (Engine.delivery created)
    | Error refused -> failwith $"%A{refused}"

/// <summary>
/// A set or a glide for an instance that is not there is refused as unknown, and a negative-time glide is the only refusal a valid point can bring.
/// </summary>
[<Fact>]
let ``a place event for an unknown instance is refused as unknown`` () =
    let played =
        playedWithVoices
            [ ev 0L 1L (SetPlace(InstanceId 9L, pointAt 1.0 1.0 1.0))
              ev 0L 2L (RampPlace(InstanceId 9L, pointAt 1.0 1.0 1.0, 5L<sample>)) ]
            10

    same
        [ "refused unknown-instance place 1 0 0 9 0x3ff0000000000000 0x3ff0000000000000 0x3ff0000000000000"
          "refused unknown-instance glide 2 0 0 9 0x3ff0000000000000 0x3ff0000000000000 0x3ff0000000000000 5" ]
        (played.Recorded |> List.map (lineOf true))

/// <summary>
/// An instance with a place is rendered but is not in the bed: the bed of an engine whose only instance is placed is positive zero, and the same instance unplaced sounds.
/// </summary>
[<Fact>]
let ``a placed instance is left out of the bed and an unplaced one is in it`` () =
    let placed = playedWithVoices [ ev 0L 1L (StartPlaced(DefinitionId 1L, InstanceId 1L, arguments, pointAt 1.0 0.0 0.0)) ] 480
    let bare = playedWithVoices [ ev 0L 1L (StartInstance(DefinitionId 1L, InstanceId 1L, arguments)) ] 480
    same true (placed.Heard |> Array.forall (fun sample -> BitConverter.SingleToUInt32Bits sample = 0u))
    same true (bare.Heard |> Array.exists (fun sample -> sample <> 0.0f))

/// <summary>
/// The generation of an instance is the count of starts before it in its table: refused starts do not count, a steal does, and the counter is kept in the table's value.
/// </summary>
[<Fact>]
let ``the generation of an instance is the count of starts before it`` () =
    let played =
        playedWithVoices
            [ ev 0L 1L (StartInstance(DefinitionId 1L, InstanceId 1L, arguments))
              ev 0L 2L (StartInstance(DefinitionId 1L, InstanceId 1L, arguments))
              ev 0L 3L (StartPlaced(DefinitionId 1L, InstanceId 2L, arguments, pointAt 0.0 0.0 0.0))
              ev 0L 4L (StartInstance(DefinitionId 77L, InstanceId 3L, arguments))
              ev 0L 5L (StartInstance(DefinitionId 1L, InstanceId 4L, arguments)) ]
            10

    let generationOf instance =
        match VoiceTable.find (InstanceId instance) (Engine.table played.Ended) with
        | Some one -> one.Generation
        | None -> failwith $"the instance {instance} is not in the table"

    same [ 0; 1; 2 ] [ generationOf 1L; generationOf 2L; generationOf 4L ]
    same 3 (VoiceTable.starts (Engine.table played.Ended))

/// <summary>
/// The counter wraps from the largest 32-bit integer to zero, never negative, and a table restored with a counter continues from it.
/// </summary>
[<Fact>]
let ``the counter of starts wraps to zero after the largest integer`` () =
    let table = VoiceTable.startedBefore Int32.MaxValue (emptyTable 4 10)
    same Int32.MaxValue (VoiceTable.starts table)

    match VoiceTable.start (instance 1L 0L) table with
    | Ok(first, _) ->
        same Int32.MaxValue (VoiceTable.find (InstanceId 1L) first |> Option.map _.Generation |> Option.defaultValue -1)
        same 0 (VoiceTable.starts first)

        match VoiceTable.start (instance 2L 0L) first with
        | Ok(second, _) -> same 0 (VoiceTable.find (InstanceId 2L) second |> Option.map _.Generation |> Option.defaultValue -1)
        | Error refusal -> failwith $"%A{refusal}"
    | Error refusal -> failwith $"%A{refusal}"

    same Int32.MaxValue (VoiceTable.starts (VoiceTable.startedBefore -1 (emptyTable 4 10)))

/// <summary>
/// The text of the engine's sources holds none of the names of the stereo path: they are not identifiers of the engine.
/// </summary>
[<Fact>]
let ``nothing named for stereo remains in the engine`` () =
    let root = Path.GetFullPath(Path.Combine(AppContext.BaseDirectory, "..", "..", "..", "..", ".."))
    Assert.True(File.Exists(Path.Combine(root, "Fonia.slnx")), $"the repository's root was not found at {root}")

    let folder = Path.Combine(root, "src", "Fonia.Engine")
    let files = Directory.GetFiles(folder, "*.fs")
    Assert.True(files.Length >= 12, $"only {files.Length} engine sources were found")

    let found =
        files
        |> Array.collect (fun path ->
            File.ReadAllLines path
            |> Array.mapi (fun index line -> Regex.Matches(line, "Stereo|Placing|Channelling|TwoChannels|Pan") |> Seq.map (fun found -> $"{Path.GetFileName path}:{index + 1}: {found.Value}") |> Array.ofSeq)
            |> Array.concat)

    same [||] found
