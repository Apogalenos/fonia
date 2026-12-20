module Fonia.Phrase.Tests.StoredTimeTests

open System
open Xunit
open Fonia
open Fonia.Music
open Fonia.Phrase.Tests.Support

/// <summary>
/// One stored phrase note: its group, its place in the phrase and its start and end samples.
/// </summary>
type private StoredNote =
    {
        /// The name of the case.
        Case: string
        /// The tempo's bits.
        TempoBits: string
        /// The rate in hertz.
        Rate: int
        /// The note's zero-based place.
        Index: int
        /// The shift before the note's bits.
        ShiftBits: string
        /// The note's length's bits.
        LengthBits: string
        /// The sample of the note's start.
        StartSample: int64
        /// The sample of the note's end.
        EndSample: int64
    }

/// <summary>
/// A start or a release of an instance on the clock.
/// </summary>
[<RequireQualifiedAccess>]
type private Clocked =
    | Started of instance: int64 * sample: int64<Fonia.Primitives.sample>
    | Released of instance: int64 * sample: int64<Fonia.Primitives.sample>

/// <summary>
/// The lines of a stored reference under the vectors folder.
/// </summary>
/// <param name="name">The file name.</param>
/// <returns>The lines.</returns>
let private storedLines name =
    IO.File.ReadAllLines(IO.Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name))

/// <summary>
/// A float64 from sixteen hexadecimal digits of its bit pattern.
/// </summary>
/// <param name="text">The digits.</param>
/// <returns>The float64.</returns>
let private floatOfBits text =
    BitConverter.UInt64BitsToDouble(Convert.ToUInt64(text, 16))

/// <summary>
/// The stored notes of the phrase time file, in its order.
/// </summary>
/// <returns>The stored notes.</returns>
let private storedNotes () =
    storedLines "phrase-time.txt"
    |> Array.map (fun line ->
        let fields = line.Split ' '
        { Case = fields[0]
          TempoBits = fields[1]
          Rate = int fields[2]
          Index = int fields[3]
          ShiftBits = fields[4]
          LengthBits = fields[5]
          StartSample = int64 fields[6]
          EndSample = int64 fields[7] })
    |> Array.toList

/// <summary>
/// A phrase compiled at a rate, known to be valid.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <param name="phrase">The phrase, with its tempo.</param>
/// <returns>The compiled score.</returns>
let private compiledAt rate phrase =
    match Score.compile (rate * 1<Hz>) phrase with
    | Ok compiled -> compiled
    | Error faults -> failwithf "a valid phrase was refused: %A" faults

/// <summary>
/// The phrase of a group of stored notes at its tempo, in document order.
/// </summary>
/// <param name="notes">The stored notes.</param>
/// <param name="bpm">The tempo in beats per minute.</param>
/// <returns>The phrase.</returns>
let private phraseOf notes bpm =
    notes
    |> List.map (fun note ->
        let shift = floatOfBits note.ShiftBits * 1.0<beat>
        let length = floatOfBits note.LengthBits * 1.0<beat>
        Phrase.shift shift (Phrase.note bell A4 length))
    |> Phrase.after
    |> Phrase.tempo bpm

/// <summary>
/// A timestamped event when it is a start or a release of an instance on the clock.
/// </summary>
/// <param name="timed">The timestamped event.</param>
/// <returns>Its start or release, or none for any other event.</returns>
let private clockedOf { Fonia.Engine.Timed.When = moment; Fonia.Engine.Timed.What = what } =
    match moment, what with
    | Fonia.Engine.OnClock sample, Fonia.Engine.Direct(Fonia.Engine.StartInstance(_, Fonia.Engine.InstanceId instance, _)) -> Some(Clocked.Started(instance, sample))
    | Fonia.Engine.OnClock sample, Fonia.Engine.Direct(Fonia.Engine.ReleaseInstance(Fonia.Engine.InstanceId instance)) -> Some(Clocked.Released(instance, sample))
    | Fonia.Engine.OnClock _, Fonia.Engine.Direct(Fonia.Engine.SetParameter(_, _, _))
    | Fonia.Engine.OnClock _, Fonia.Engine.Direct(Fonia.Engine.RampParameter(_, _, _, _))
    | Fonia.Engine.OnClock _, Fonia.Engine.Direct(Fonia.Engine.ReplaceDefinition(_, _))
    | Fonia.Engine.OnClock _, Fonia.Engine.Direct(Fonia.Engine.StartPlaced(_, _, _, _))
    | Fonia.Engine.OnClock _, Fonia.Engine.Direct(Fonia.Engine.SetPlace(_, _))
    | Fonia.Engine.OnClock _, Fonia.Engine.Direct(Fonia.Engine.RampPlace(_, _, _))
    | Fonia.Engine.OnClock _, Fonia.Engine.Direct(Fonia.Engine.SendFlow(_, _, _, _, _, _))
    | Fonia.Engine.OnClock _, Fonia.Engine.Direct(Fonia.Engine.DeclareBus(_, _, _))
    | Fonia.Engine.OnClock _, Fonia.Engine.Direct(Fonia.Engine.RouteInstance(_, _))
    | Fonia.Engine.OnClock _, Fonia.Engine.Direct(Fonia.Engine.RemoveBus _)
    | Fonia.Engine.OnClock _, Fonia.Engine.Direct(Fonia.Engine.RemoveModulation(_, _, _))
    | Fonia.Engine.OnClock _, Fonia.Engine.Direct(Fonia.Engine.WithdrawPending _)
    | Fonia.Engine.OnClock _, Fonia.Engine.Direct(Fonia.Engine.SetLevel(_, _))
    | Fonia.Engine.OnClock _, Fonia.Engine.Direct(Fonia.Engine.RampLevel(_, _, _))
    | Fonia.Engine.OnClock _, Fonia.Engine.RampOver(_, _, _, _)
    | Fonia.Engine.OnClock _, Fonia.Engine.PlacedStart(_, _, _, _)
    | Fonia.Engine.OnClock _, Fonia.Engine.PlaceMove(_, _)
    | Fonia.Engine.OnClock _, Fonia.Engine.PlaceGlide(_, _, _)
    | Fonia.Engine.InSeconds _, Fonia.Engine.Direct(Fonia.Engine.StartInstance(_, _, _))
    | Fonia.Engine.InSeconds _, Fonia.Engine.Direct(Fonia.Engine.ReleaseInstance _)
    | Fonia.Engine.InSeconds _, Fonia.Engine.Direct(Fonia.Engine.SetParameter(_, _, _))
    | Fonia.Engine.InSeconds _, Fonia.Engine.Direct(Fonia.Engine.RampParameter(_, _, _, _))
    | Fonia.Engine.InSeconds _, Fonia.Engine.Direct(Fonia.Engine.ReplaceDefinition(_, _))
    | Fonia.Engine.InSeconds _, Fonia.Engine.Direct(Fonia.Engine.StartPlaced(_, _, _, _))
    | Fonia.Engine.InSeconds _, Fonia.Engine.Direct(Fonia.Engine.SetPlace(_, _))
    | Fonia.Engine.InSeconds _, Fonia.Engine.Direct(Fonia.Engine.RampPlace(_, _, _))
    | Fonia.Engine.InSeconds _, Fonia.Engine.Direct(Fonia.Engine.SendFlow(_, _, _, _, _, _))
    | Fonia.Engine.InSeconds _, Fonia.Engine.Direct(Fonia.Engine.DeclareBus(_, _, _))
    | Fonia.Engine.InSeconds _, Fonia.Engine.Direct(Fonia.Engine.RouteInstance(_, _))
    | Fonia.Engine.InSeconds _, Fonia.Engine.Direct(Fonia.Engine.RemoveBus _)
    | Fonia.Engine.InSeconds _, Fonia.Engine.Direct(Fonia.Engine.RemoveModulation(_, _, _))
    | Fonia.Engine.InSeconds _, Fonia.Engine.Direct(Fonia.Engine.WithdrawPending _)
    | Fonia.Engine.InSeconds _, Fonia.Engine.Direct(Fonia.Engine.SetLevel(_, _))
    | Fonia.Engine.InSeconds _, Fonia.Engine.Direct(Fonia.Engine.RampLevel(_, _, _))
    | Fonia.Engine.InSeconds _, Fonia.Engine.RampOver(_, _, _, _)
    | Fonia.Engine.InSeconds _, Fonia.Engine.PlacedStart(_, _, _, _)
    | Fonia.Engine.InSeconds _, Fonia.Engine.PlaceMove(_, _)
    | Fonia.Engine.InSeconds _, Fonia.Engine.PlaceGlide(_, _, _) -> None

/// <summary>
/// The instance and sample of a start event, or none for any other event.
/// </summary>
/// <param name="timed">The timestamped event.</param>
/// <returns>The instance and sample, when the event starts an instance on the clock.</returns>
let private startedOf timed =
    match clockedOf timed with
    | Some(Clocked.Started(instance, sample)) -> Some(instance, sample)
    | Some(Clocked.Released(_, _)) -> None
    | None -> None

/// <summary>
/// The instance and sample of a release event, or none for any other event.
/// </summary>
/// <param name="timed">The timestamped event.</param>
/// <returns>The instance and sample, when the event releases an instance on the clock.</returns>
let private releasedOf timed =
    match clockedOf timed with
    | Some(Clocked.Released(instance, sample)) -> Some(instance, sample)
    | Some(Clocked.Started(_, _)) -> None
    | None -> None

/// <summary>
/// Checks one stored boundary against an event sample, naming its case, tempo, rate and note on failure.
/// </summary>
/// <param name="name">The name of the case.</param>
/// <param name="tempoBits">The tempo's bits.</param>
/// <param name="rate">The rate in hertz.</param>
/// <param name="index">The note's zero-based place.</param>
/// <param name="which">The boundary's name.</param>
/// <param name="expected">The stored sample.</param>
/// <param name="actual">The sample of the event.</param>
let private sameBoundary name tempoBits rate index which expected actual =
    if expected <> actual then
        Assert.Fail $"case {name}, tempo {tempoBits}, rate {rate}, index {index} ({which}): expected %A{expected} but got %A{actual}"

/// <summary>
/// Every stored phrase note is 180 lines: 96 sixteenths, 64 riff and 20 awkward, in 14 non-empty groups whose indices are
/// contiguous from zero.
/// </summary>
[<Fact>]
let ``the stored phrase time file has every case group and its expected lines`` () =
    let notes = storedNotes ()
    same 180 (List.length notes)
    same 96 (notes |> List.filter (fun note -> note.Case = "sixteenths") |> List.length)
    same 64 (notes |> List.filter (fun note -> note.Case = "riff") |> List.length)
    same 20 (notes |> List.filter (fun note -> note.Case = "awkward") |> List.length)

    let groups = notes |> List.groupBy (fun note -> note.Case, note.TempoBits, note.Rate)
    same 14 (List.length groups)

    groups
    |> List.iter (fun ((name, tempoBits, rate), group) ->
        if List.isEmpty group then
            Assert.Fail $"case {name}, tempo {tempoBits}, rate {rate}: the group has no lines"

        let expectedCount =
            match name with
            | "sixteenths" -> 16
            | "riff" -> 16
            | "awkward" -> 5
            | other -> failwithf "an unknown case was stored: %s" other

        same (name, tempoBits, rate, expectedCount) (name, tempoBits, rate, List.length group)
        same (name, tempoBits, rate, [ 0 .. expectedCount - 1 ]) (name, tempoBits, rate, group |> List.map (fun note -> note.Index)))

/// <summary>
/// Every stored phrase group compiled at its tempo and rate starts each instance and releases it at the stored samples.
/// </summary>
[<Fact>]
let ``every stored phrase starts and releases at the samples of the oracle`` () =
    let notes = storedNotes ()

    notes
    |> List.groupBy (fun note -> note.Case, note.TempoBits, note.Rate)
    |> List.iter (fun ((name, tempoBits, rate), group) ->
        let ordered = group |> List.sortBy (fun note -> note.Index)
        let events = (compiledAt rate (phraseOf ordered (floatOfBits tempoBits * 1.0<bpm>))).Events
        let starts = events |> List.choose startedOf
        let releases = events |> List.choose releasedOf

        ordered
        |> List.iter (fun note ->
            let instance = int64 note.Index + 1L
            let expectedStart = note.StartSample * 1L<Fonia.Primitives.sample>
            let expectedEnd = note.EndSample * 1L<Fonia.Primitives.sample>

            match starts |> List.tryFind (fun (found, _) -> found = instance) with
            | Some(_, sample) -> sameBoundary name tempoBits rate note.Index "start" expectedStart sample
            | None -> Assert.Fail $"case {name}, tempo {tempoBits}, rate {rate}, index {note.Index} (start): no start event for instance {instance}"

            match releases |> List.tryFind (fun (found, _) -> found = instance) with
            | Some(_, sample) -> sameBoundary name tempoBits rate note.Index "end" expectedEnd sample
            | None -> Assert.Fail $"case {name}, tempo {tempoBits}, rate {rate}, index {note.Index} (end): no release event for instance {instance}")

        same (name, tempoBits, rate, List.length ordered) (name, tempoBits, rate, List.length starts)
        same (name, tempoBits, rate, List.length ordered) (name, tempoBits, rate, List.length releases))

/// <summary>
/// Worked by hand: at 48 000 hertz and 120 beats a minute one beat is exactly 24 000 samples, so a note of one and a half
/// beats shifted by a half beat starts at 12 000 samples and releases at 48 000.
/// </summary>
[<Fact>]
let ``a note of one and a half beats shifted by a half beat starts and releases by hand`` () =
    let phrase = Phrase.note bell A4 1.5<beat> |> Phrase.shift 0.5<beat> |> Phrase.tempo 120.0<bpm>
    let events = (compiledAt 48000 phrase).Events
    same [ 1L, 12000L * 1L<Fonia.Primitives.sample> ] (events |> List.choose startedOf)
    same [ 1L, 48000L * 1L<Fonia.Primitives.sample> ] (events |> List.choose releasedOf)
