module Fonia.Phrase.Tests.LawTests

open Xunit
open FsCheck.FSharp
open FsCheck.Xunit
open Fonia
open Fonia.Music
open Fonia.Phrase.Tests.Support

/// <summary>
/// Which of the three sounds of the tests a generated note or hit is on.
/// </summary>
type private Timbre =
    | Bell
    | Organ
    | Plain

/// <summary>
/// A generated phrase before it becomes a Phrase value, so that its shape and features can be counted.
/// </summary>
type private Piece =
    | Blank
    | Rest of float<beat>
    | Note of Timbre * int * float<beat>
    | Hit of Timbre * int
    | Setting of float<Hz> * Piece
    | After of Piece list
    | Together of Piece list
    | Shift of float<beat> * Piece
    | Repeat of int * Piece

/// <summary>
/// A note from a number the generator keeps from 24 to 100, where its frequency is below half of 48 000 hertz.
/// </summary>
/// <param name="number">The MIDI note number.</param>
/// <returns>The note.</returns>
let private noteOfNumber number =
    match Note.ofNumber number with
    | Ok note -> note
    | Error fault -> failwithf "a valid note number was refused: %A" fault

/// <summary>
/// The sound of a generated timbre.
/// </summary>
/// <param name="timbre">The timbre.</param>
/// <returns>The sound.</returns>
let private soundOf timbre =
    match timbre with
    | Bell -> bell
    | Organ -> organ
    | Plain -> plain

/// <summary>
/// The beats of a valid length written as a float64.
/// </summary>
/// <param name="beats">The length in beats.</param>
/// <returns>The exact length.</returns>
let private exactLength beats =
    match Beats.length beats with
    | Ok length -> length
    | Error fault -> failwithf "a valid length was refused: %A" fault

/// <summary>
/// The exact length of a phrase the test knows to be valid.
/// </summary>
/// <param name="phrase">The phrase.</param>
/// <returns>The length in beats.</returns>
let private lengthOf phrase =
    match Phrase.length phrase with
    | Ok length -> length
    | Error faults -> failwithf "a valid phrase was refused: %A" faults

/// <summary>
/// A phrase given the tempo of 120 beats a minute used when compiling.
/// </summary>
/// <param name="phrase">The phrase.</param>
/// <returns>The phrase with its tempo.</returns>
let private paced phrase = Phrase.tempo 120.0<bpm> phrase

/// <summary>
/// Turns a generated piece into the phrase value it describes.
/// </summary>
/// <param name="piece">The generated piece.</param>
/// <returns>The phrase.</returns>
let rec private phraseOf piece =
    match piece with
    | Blank -> Phrase.empty
    | Rest beats -> Phrase.rest beats
    | Note(timbre, number, length) -> Phrase.note (soundOf timbre) (noteOfNumber number) length
    | Hit(timbre, number) -> Phrase.hit (soundOf timbre) (noteOfNumber number)
    | Setting(cutoff, part) -> Phrase.setting Port.cutoff cutoff (phraseOf part)
    | After parts -> Phrase.after (List.map phraseOf parts)
    | Together parts -> Phrase.together (List.map phraseOf parts)
    | Shift(beats, part) -> Phrase.shift beats (phraseOf part)
    | Repeat(times, part) -> Phrase.repeat times (phraseOf part)

let private eighthGen = Gen.choose (1, 32) |> Gen.map (fun eighths -> float eighths / 8.0 * 1.0<beat>)

let private numberGen = Gen.choose (24, 100)

let private cutoffGen = Gen.choose (1, 64) |> Gen.map (fun step -> float step * 100.0<Hz>)

let private levelGen = Gen.choose (0, 100) |> Gen.map (fun step -> float step / 100.0)

let private timbreGen = Gen.elements [ Bell; Organ; Plain ]

let private struckGen = Gen.elements [ Bell; Organ ]

/// <summary>
/// A list of zero to four parts drawn from a generator.
/// </summary>
/// <param name="partGen">The generator of one part.</param>
/// <returns>The generator of the list.</returns>
let private partsOf partGen = Gen.choose (0, 4) |> Gen.bind (fun count -> Gen.listOfLength count partGen)

let private organLeafGen =
    Gen.oneof
        [ Gen.constant Blank
          eighthGen |> Gen.map Rest
          gen {
              let! number = numberGen
              let! length = eighthGen
              return Note(Organ, number, length)
          }
          gen {
              let! number = numberGen
              return Hit(Organ, number)
          } ]

let private leafGen =
    Gen.oneof
        [ Gen.constant Blank
          eighthGen |> Gen.map Rest
          gen {
              let! timbre = timbreGen
              let! number = numberGen
              let! length = eighthGen
              return Note(timbre, number, length)
          }
          gen {
              let! timbre = struckGen
              let! number = numberGen
              return Hit(timbre, number)
          } ]

/// <summary>
/// A generated phrase of organ notes and hits only, with nesting bounded by the depth.
/// </summary>
/// <param name="depth">The greatest number of nesting levels remaining.</param>
/// <returns>The generator of the piece.</returns>
let rec private organPieceAt depth =
    match depth with
    | 0 -> organLeafGen
    | _ ->
        Gen.oneof
            [ organLeafGen
              gen {
                  let! cutoff = cutoffGen
                  let! part = organPieceAt (depth - 1)
                  return Setting(cutoff, part)
              }
              gen {
                  let! parts = partsOf (organPieceAt (depth - 1))
                  return After parts
              }
              gen {
                  let! parts = partsOf (organPieceAt (depth - 1))
                  return Together parts
              }
              gen {
                  let! beats = eighthGen
                  let! part = organPieceAt (depth - 1)
                  return Shift(beats, part)
              }
              gen {
                  let! times = Gen.choose (0, 4)
                  let! part = organPieceAt (depth - 1)
                  return Repeat(times, part)
              } ]

/// <summary>
/// A generated phrase with nesting bounded by the depth, settings only on organ-only phrases.
/// </summary>
/// <param name="depth">The greatest number of nesting levels remaining.</param>
/// <returns>The generator of the piece.</returns>
let rec private pieceAt depth =
    match depth with
    | 0 -> leafGen
    | _ ->
        Gen.oneof
            [ leafGen
              gen {
                  let! cutoff = cutoffGen
                  let! part = organPieceAt (depth - 1)
                  return Setting(cutoff, part)
              }
              gen {
                  let! parts = partsOf (pieceAt (depth - 1))
                  return After parts
              }
              gen {
                  let! parts = partsOf (pieceAt (depth - 1))
                  return Together parts
              }
              gen {
                  let! beats = eighthGen
                  let! part = pieceAt (depth - 1)
                  return Shift(beats, part)
              }
              gen {
                  let! times = Gen.choose (0, 4)
                  let! part = pieceAt (depth - 1)
                  return Repeat(times, part)
              } ]

let private pieceGen = pieceAt 3

let private phraseGen = pieceGen |> Gen.map phraseOf

let private organPhraseGen = organPieceAt 3 |> Gen.map phraseOf

/// <summary>
/// A compiled value for a phrase the test knows to be valid.
/// </summary>
/// <param name="phrase">The phrase, with its tempo.</param>
/// <returns>The compiled score.</returns>
let private compiledPhrase phrase = compiledOf phrase

/// <summary>
/// The sample of a compiled event's moment, when it is on the clock.
/// </summary>
/// <param name="moment">The moment as written.</param>
/// <returns>The sample, or none when the moment is in seconds.</returns>
let private sampleOfMoment moment =
    match moment with
    | Fonia.Engine.OnClock at -> Some(at / 1L<Fonia.Primitives.sample>)
    | Fonia.Engine.InSeconds _ -> None

/// <summary>
/// The definition and instance of a written direct start event.
/// </summary>
/// <param name="event">The engine's event.</param>
/// <returns>The instance, definition and arguments, or none for an event that does not start an instance.</returns>
let private startOfEvent event =
    match event with
    | Fonia.Engine.StartInstance(Fonia.Engine.DefinitionId definition, Fonia.Engine.InstanceId instance, arguments) ->
        Some(instance, definition, arguments)
    | Fonia.Engine.SetParameter _
    | Fonia.Engine.RampParameter _
    | Fonia.Engine.ReleaseInstance _
    | Fonia.Engine.ReplaceDefinition _
    | Fonia.Engine.StartPlaced _
    | Fonia.Engine.SetPlace _
    | Fonia.Engine.RampPlace _
    | Fonia.Engine.SendFlow _
    | Fonia.Engine.DeclareBus _
    | Fonia.Engine.RouteInstance _
    | Fonia.Engine.RemoveBus _
    | Fonia.Engine.RemoveModulation _
    | Fonia.Engine.WithdrawPending _
    | Fonia.Engine.SetLevel _
    | Fonia.Engine.RampLevel _ -> None

/// <summary>
/// The instance of a written direct release event.
/// </summary>
/// <param name="event">The engine's event.</param>
/// <returns>The instance, or none for an event that does not release an instance.</returns>
let private releaseOfEvent event =
    match event with
    | Fonia.Engine.ReleaseInstance(Fonia.Engine.InstanceId instance) -> Some instance
    | Fonia.Engine.StartInstance _
    | Fonia.Engine.SetParameter _
    | Fonia.Engine.RampParameter _
    | Fonia.Engine.ReplaceDefinition _
    | Fonia.Engine.StartPlaced _
    | Fonia.Engine.SetPlace _
    | Fonia.Engine.RampPlace _
    | Fonia.Engine.SendFlow _
    | Fonia.Engine.DeclareBus _
    | Fonia.Engine.RouteInstance _
    | Fonia.Engine.RemoveBus _
    | Fonia.Engine.RemoveModulation _
    | Fonia.Engine.WithdrawPending _
    | Fonia.Engine.SetLevel _
    | Fonia.Engine.RampLevel _ -> None

/// <summary>
/// The instance, definition and arguments of a written event that starts an instance.
/// </summary>
/// <param name="what">The written event.</param>
/// <returns>The three values, or none for another written event.</returns>
let private startOfWritten what =
    match what with
    | Fonia.Engine.Direct event -> startOfEvent event
    | Fonia.Engine.RampOver _
    | Fonia.Engine.PlacedStart _
    | Fonia.Engine.PlaceMove _
    | Fonia.Engine.PlaceGlide _ -> None

/// <summary>
/// The instance of a written event that releases an instance.
/// </summary>
/// <param name="what">The written event.</param>
/// <returns>The instance, or none for another written event.</returns>
let private releaseOfWritten what =
    match what with
    | Fonia.Engine.Direct event -> releaseOfEvent event
    | Fonia.Engine.RampOver _
    | Fonia.Engine.PlacedStart _
    | Fonia.Engine.PlaceMove _
    | Fonia.Engine.PlaceGlide _ -> None

/// <summary>
/// The arguments of a start as a list ordered by parameter name.
/// </summary>
/// <param name="arguments">The arguments as a map.</param>
/// <returns>The names with their values, ordered by name.</returns>
let private argumentsOf arguments =
    arguments
    |> Map.toList
    |> List.map (fun (Fonia.Engine.ParameterName name, value) -> name, value)
    |> List.sortBy fst

/// <summary>
/// The canonical encoding, as hexadecimal text, of the written patch of a definition of a compiled score.
/// </summary>
/// <param name="compiled">The compiled score.</param>
/// <param name="definition">The identity number of the definition.</param>
/// <returns>The canonical encoding of its written patch.</returns>
let private patchEncodingOf compiled definition =
    let matching =
        compiled.Sounds
        |> List.tryFind (fun written ->
            match written.WrittenKey.Id with
            | Fonia.Engine.DefinitionId id -> id = definition)

    match matching with
    | Some written -> System.Convert.ToHexString(Fonia.Patch.PatchHash.encode written.WrittenPatch)
    | None -> failwithf "the definition %d was not declared" definition

/// <summary>
/// Every start event of a compiled score with its instance, sample, definition and arguments.
/// </summary>
/// <param name="compiled">The compiled score.</param>
/// <returns>The starts in event order.</returns>
let private startsIn compiled =
    compiled.Events
    |> List.choose (fun { Fonia.Engine.Timed.When = moment; What = what } ->
        sampleOfMoment moment
        |> Option.bind (fun sample ->
            startOfWritten what
            |> Option.map (fun (instance, definition, arguments) -> instance, (sample, definition, arguments))))

/// <summary>
/// Every release event of a compiled score with its instance and sample.
/// </summary>
/// <param name="compiled">The compiled score.</param>
/// <returns>The releases in event order.</returns>
let private releasesIn compiled =
    compiled.Events
    |> List.choose (fun { Fonia.Engine.Timed.When = moment; What = what } ->
        sampleOfMoment moment
        |> Option.bind (fun sample ->
            releaseOfWritten what
            |> Option.map (fun instance -> instance, sample)))

/// <summary>
/// The projection of a compiled score to one sorted tuple for each instance: its start sample, release sample, the
/// canonical encoding of its definition's written patch and its start arguments ordered by name.
/// </summary>
/// <param name="compiled">The compiled score.</param>
/// <returns>The sorted list of instance tuples.</returns>
let private projection compiled =
    let releases = releasesIn compiled |> Map.ofList

    startsIn compiled
    |> List.choose (fun (instance, (startSample, definition, arguments)) ->
        match Map.tryFind instance releases with
        | Some releaseSample -> Some(startSample, releaseSample, patchEncodingOf compiled definition, argumentsOf arguments)
        | None -> None)
    |> List.sort

/// <summary>
/// The numbers of a compiled score, ignoring the samples: its starts in event order as (instance, definition), and the
/// instances released in the order of their numbers; a hit is released after a time in seconds, so the interleaving of
/// releases with starts is not part of the numbering.
/// </summary>
/// <param name="compiled">The compiled score.</param>
/// <returns>The starts and the sorted released instances.</returns>
let private numberingOf compiled =
    let starts =
        compiled.Events
        |> List.choose (fun { Fonia.Engine.Timed.When = _moment; What = what } ->
            startOfWritten what |> Option.map (fun (instance, definition, _arguments) -> instance, definition))

    let released =
        compiled.Events
        |> List.choose (fun { Fonia.Engine.Timed.When = _moment; What = what } -> releaseOfWritten what)
        |> List.sort

    starts, released

/// <summary>
/// The sample of every event of a compiled score that is on the clock.
/// </summary>
/// <param name="compiled">The compiled score.</param>
/// <returns>The samples in event order.</returns>
let private momentsOf compiled =
    compiled.Events
    |> List.choose (fun { Fonia.Engine.Timed.When = moment; What = _what } -> sampleOfMoment moment)

/// <summary>
/// The exact length a generated piece should have, built with Beats.length, Beats.add and Beats.compare.
/// </summary>
/// <param name="piece">The generated piece.</param>
/// <returns>The expected length in beats.</returns>
let rec private expectedLength piece =
    match piece with
    | Blank -> Beats.zero
    | Rest beats -> exactLength beats
    | Note(_, _, length) -> exactLength length
    | Hit _ -> Beats.zero
    | Setting(_, part) -> expectedLength part
    | After parts -> parts |> List.map expectedLength |> List.fold Beats.add Beats.zero
    | Together parts ->
        parts
        |> List.map expectedLength
        |> List.fold (fun best length -> match Beats.compare length best > 0 with | true -> length | false -> best) Beats.zero
    | Shift(beats, part) -> Beats.add (exactLength beats) (expectedLength part)
    | Repeat(times, part) ->
        let once = expectedLength part
        List.replicate times once |> List.fold Beats.add Beats.zero

/// <summary>
/// Whether a generated piece contains a note.
/// </summary>
/// <param name="piece">The generated piece.</param>
/// <returns>True when a note is present.</returns>
let rec private hasNote piece =
    match piece with
    | Blank
    | Rest _
    | Hit _ -> false
    | Note _ -> true
    | Setting(_, part)
    | Shift(_, part)
    | Repeat(_, part) -> hasNote part
    | After parts
    | Together parts -> parts |> List.exists hasNote

/// <summary>
/// Whether a generated piece contains a hit.
/// </summary>
/// <param name="piece">The generated piece.</param>
/// <returns>True when a hit is present.</returns>
let rec private hasHit piece =
    match piece with
    | Blank
    | Rest _
    | Note _ -> false
    | Hit _ -> true
    | Setting(_, part)
    | Shift(_, part)
    | Repeat(_, part) -> hasHit part
    | After parts
    | Together parts -> parts |> List.exists hasHit

/// <summary>
/// Whether a generated piece contains the empty phrase.
/// </summary>
/// <param name="piece">The generated piece.</param>
/// <returns>True when an empty phrase is present.</returns>
let rec private hasBlank piece =
    match piece with
    | Blank -> true
    | Rest _
    | Note _
    | Hit _ -> false
    | Setting(_, part)
    | Shift(_, part)
    | Repeat(_, part) -> hasBlank part
    | After parts
    | Together parts -> parts |> List.exists hasBlank

/// <summary>
/// Whether a generated piece has an after directly inside an after.
/// </summary>
/// <param name="piece">The generated piece.</param>
/// <returns>True when an after is nested in another after.</returns>
let rec private hasNestedAfter piece =
    match piece with
    | Blank
    | Rest _
    | Note _
    | Hit _ -> false
    | Setting(_, part)
    | Shift(_, part)
    | Repeat(_, part) -> hasNestedAfter part
    | After parts ->
        parts
        |> List.exists (fun part ->
            match part with
            | After _ -> true
            | Blank
            | Rest _
            | Note _
            | Hit _
            | Setting _
            | Together _
            | Shift _
            | Repeat _ -> hasNestedAfter part)
    | Together parts -> parts |> List.exists hasNestedAfter

/// <summary>
/// Whether a generated piece has a together directly inside a together.
/// </summary>
/// <param name="piece">The generated piece.</param>
/// <returns>True when a together is nested in another together.</returns>
let rec private hasNestedTogether piece =
    match piece with
    | Blank
    | Rest _
    | Note _
    | Hit _ -> false
    | Setting(_, part)
    | Shift(_, part)
    | Repeat(_, part) -> hasNestedTogether part
    | Together parts ->
        parts
        |> List.exists (fun part ->
            match part with
            | Together _ -> true
            | Blank
            | Rest _
            | Note _
            | Hit _
            | Setting _
            | After _
            | Shift _
            | Repeat _ -> hasNestedTogether part)
    | After parts -> parts |> List.exists hasNestedTogether

/// <summary>
/// Whether a generated piece contains a repeat of zero.
/// </summary>
/// <param name="piece">The generated piece.</param>
/// <returns>True when a repeat of zero is present.</returns>
let rec private hasRepeatZero piece =
    match piece with
    | Blank
    | Rest _
    | Note _
    | Hit _ -> false
    | Repeat(times, part) -> times = 0 || hasRepeatZero part
    | Setting(_, part)
    | Shift(_, part) -> hasRepeatZero part
    | After parts
    | Together parts -> parts |> List.exists hasRepeatZero

/// <summary>
/// Whether a generated piece contains a repeat of one.
/// </summary>
/// <param name="piece">The generated piece.</param>
/// <returns>True when a repeat of one is present.</returns>
let rec private hasRepeatOne piece =
    match piece with
    | Blank
    | Rest _
    | Note _
    | Hit _ -> false
    | Repeat(times, part) -> times = 1 || hasRepeatOne part
    | Setting(_, part)
    | Shift(_, part) -> hasRepeatOne part
    | After parts
    | Together parts -> parts |> List.exists hasRepeatOne

/// <summary>
/// The generator reaches notes, hits, empty phrases, nested after and together, and repeats of zero and one, and every
/// sampled phrase compiles at the tempo of 120 beats a minute.
/// </summary>
[<Fact>]
let ``the generator reaches notes, hits, empty phrases, nested after and together, and repeats of zero and one`` () =
    let drawn = Gen.sample 400 pieceGen
    let count feature = drawn |> Array.filter feature |> Array.length
    same 400 (Array.length drawn)
    same true (count hasNote > 0)
    same true (count hasHit > 0)
    same true (count hasBlank > 0)
    same true (count hasNestedAfter > 0)
    same true (count hasNestedTogether > 0)
    same true (count hasRepeatZero > 0)
    same true (count hasRepeatOne > 0)

    drawn
    |> Array.iter (fun piece ->
        match Score.compile rate (paced (phraseOf piece)) with
        | Ok _ -> ()
        | Error faults -> Assert.Fail $"the generated phrase was refused: %A{faults}")

/// <summary>
/// After is associative with the empty phrase as its identity, both structurally and in the events of its compilation.
/// </summary>
[<Property(MaxTest = 150)>]
let ``after is associative with empty as identity, structurally and compiled`` () =
    Prop.forAll (Arb.fromGen (Gen.zip3 phraseGen phraseGen phraseGen)) (fun (p, q, r) ->
        let left = Phrase.after [ p; Phrase.after [ q; r ] ]
        let right = Phrase.after [ Phrase.after [ p; q ]; r ]
        let flat = Phrase.after [ p; q; r ]
        left = right
        && right = flat
        && Phrase.after [ Phrase.empty; p ] = p
        && Phrase.after [ p; Phrase.empty ] = p
        && Phrase.after [] = Phrase.empty
        && eventsOf (paced left) = eventsOf (paced right)
        && eventsOf (paced right) = eventsOf (paced flat))

/// <summary>
/// After's laws hold on the empty phrase, one note, a repeat of zero and of one, and a phrase of only a hit.
/// </summary>
[<Fact>]
let ``after's laws hold on the empty, one-note, repeat-zero, repeat-one and hit-only phrases`` () =
    let oneNote = Phrase.note bell A4 1.0<beat>
    let edges = [ Phrase.empty; oneNote; Phrase.repeat 0 oneNote; Phrase.repeat 1 oneNote; Phrase.hit bell C1 ]
    same Phrase.empty (Phrase.after [])

    edges
    |> List.iter (fun p ->
        same p (Phrase.after [ Phrase.empty; p ])
        same p (Phrase.after [ p; Phrase.empty ])
        same p (Phrase.after [ p ]))

    edges
    |> List.allPairs edges
    |> List.collect (fun (p, q) -> edges |> List.map (fun r -> p, q, r))
    |> List.iter (fun (p, q, r) ->
        let left = Phrase.after [ p; Phrase.after [ q; r ] ]
        let right = Phrase.after [ Phrase.after [ p; q ]; r ]
        let flat = Phrase.after [ p; q; r ]
        same left right
        same right flat
        let leftEvents = eventsOf (paced left)
        let rightEvents = eventsOf (paced right)
        let flatEvents = eventsOf (paced flat)
        same leftEvents rightEvents
        same rightEvents flatEvents)

/// <summary>
/// Together is associative with the empty phrase as its identity, both structurally and in the events of its compilation.
/// </summary>
[<Property(MaxTest = 150)>]
let ``together is associative with empty as identity, structurally and compiled`` () =
    Prop.forAll (Arb.fromGen (Gen.zip3 phraseGen phraseGen phraseGen)) (fun (p, q, r) ->
        let left = Phrase.together [ p; Phrase.together [ q; r ] ]
        let right = Phrase.together [ Phrase.together [ p; q ]; r ]
        let flat = Phrase.together [ p; q; r ]
        left = right
        && right = flat
        && Phrase.together [ Phrase.empty; p ] = p
        && Phrase.together [ p; Phrase.empty ] = p
        && Phrase.together [] = Phrase.empty
        && eventsOf (paced left) = eventsOf (paced right)
        && eventsOf (paced right) = eventsOf (paced flat))

/// <summary>
/// Together's laws hold on the empty phrase, one note, a repeat of zero and of one, and a phrase of only a hit.
/// </summary>
[<Fact>]
let ``together's laws hold on the empty, one-note, repeat-zero, repeat-one and hit-only phrases`` () =
    let oneNote = Phrase.note bell A4 1.0<beat>
    let edges = [ Phrase.empty; oneNote; Phrase.repeat 0 oneNote; Phrase.repeat 1 oneNote; Phrase.hit bell C1 ]
    same Phrase.empty (Phrase.together [])

    edges
    |> List.iter (fun p ->
        same p (Phrase.together [ Phrase.empty; p ])
        same p (Phrase.together [ p; Phrase.empty ])
        same p (Phrase.together [ p ]))

    edges
    |> List.allPairs edges
    |> List.collect (fun (p, q) -> edges |> List.map (fun r -> p, q, r))
    |> List.iter (fun (p, q, r) ->
        let left = Phrase.together [ p; Phrase.together [ q; r ] ]
        let right = Phrase.together [ Phrase.together [ p; q ]; r ]
        let flat = Phrase.together [ p; q; r ]
        same left right
        same right flat
        let leftEvents = eventsOf (paced left)
        let rightEvents = eventsOf (paced right)
        let flatEvents = eventsOf (paced flat)
        same leftEvents rightEvents
        same rightEvents flatEvents)

/// <summary>
/// Together is commutative up to the order of simultaneous events: the sorted instance projections agree and the
/// compiled event lists have the same length.
/// </summary>
[<Property(MaxTest = 150)>]
let ``together is commutative up to the order of simultaneous events`` () =
    Prop.forAll (Arb.fromGen (Gen.zip phraseGen phraseGen)) (fun (p, q) ->
        let first = compiledPhrase (paced (Phrase.together [ p; q ]))
        let second = compiledPhrase (paced (Phrase.together [ q; p ]))
        projection first = projection second
        && List.length (projection first) = List.length (projection second)
        && List.length first.Events = List.length second.Events)

/// <summary>
/// Together's commutation holds on the empty phrase, one note, a repeat of zero and of one, and a phrase of only a hit.
/// </summary>
[<Fact>]
let ``together's commutation holds on the empty, one-note, repeat-zero, repeat-one and hit-only phrases`` () =
    let oneNote = Phrase.note bell A4 1.0<beat>
    let edges = [ Phrase.empty; oneNote; Phrase.repeat 0 oneNote; Phrase.repeat 1 oneNote; Phrase.hit bell C1 ]

    edges
    |> List.allPairs edges
    |> List.iter (fun (p, q) ->
        let first = compiledPhrase (paced (Phrase.together [ p; q ]))
        let second = compiledPhrase (paced (Phrase.together [ q; p ]))
        same (projection first) (projection second)
        same (List.length (projection first)) (List.length (projection second))
        same (List.length first.Events) (List.length second.Events))

/// <summary>
/// Two notes that start together swap their instance numbers in the compiled event list, where the projection ignores
/// the order, showing that together's commutativity is up to the stated order of simultaneous events and not equality of
/// the event lists.
/// </summary>
[<Fact>]
let ``together's compiled event lists differ when two notes start together although the projection is equal`` () =
    let firstNote = Phrase.note bell A4 1.0<beat>
    let secondNote = Phrase.note bell C5 1.0<beat>
    let first = compiledPhrase (paced (Phrase.together [ firstNote; secondNote ]))
    let second = compiledPhrase (paced (Phrase.together [ secondNote; firstNote ]))
    same (projection first) (projection second)
    same false (first.Events = second.Events)
    let starts compiled =
        compiled.Events
        |> List.choose (fun { Fonia.Engine.Timed.When = moment; What = what } ->
            sampleOfMoment moment
            |> Option.bind (fun _ ->
                startOfWritten what
                |> Option.map (fun (instance, _definition, arguments) -> instance, argumentsOf arguments)))
    same [ 1L; 2L ] (List.map fst (starts first))
    same [ 1L; 2L ] (List.map fst (starts second))
    same false (starts first = starts second)

/// <summary>
/// A repeat of n copies compiles to the events of n copies put after one another, for every n from zero to five.
/// </summary>
[<Property(MaxTest = 150)>]
let ``repeat n p compiles to the same events as after of n copies of p for n from zero to five`` () =
    Prop.forAll (Arb.fromGen (Gen.zip phraseGen (Gen.choose (0, 5)))) (fun (p, times) ->
        eventsOf (paced (Phrase.repeat times p)) = eventsOf (paced (Phrase.after (List.replicate times p))))

/// <summary>
/// A repeat of zero compiles to the same score as the empty phrase at the same tempo.
/// </summary>
[<Fact>]
let ``repeat zero compiles to the same as the empty phrase at the same tempo`` () =
    let phrase = Phrase.after [ Phrase.note bell A4 1.0<beat>; Phrase.hit organ C5 ]
    same (compiledPhrase (paced Phrase.empty)) (compiledPhrase (paced (Phrase.repeat 0 phrase)))
    same (eventsOf (paced Phrase.empty)) (eventsOf (paced (Phrase.repeat 0 phrase)))

/// <summary>
/// A repeat of one compiles to the same score as the phrase itself.
/// </summary>
[<Fact>]
let ``repeat one compiles to the same as the phrase itself`` () =
    let phrase = Phrase.after [ Phrase.note bell A4 1.0<beat>; Phrase.note organ C5 0.5<beat> |> Phrase.setting Port.cutoff 800.0<Hz> ]
    same (compiledPhrase (paced phrase)) (compiledPhrase (paced (Phrase.repeat 1 phrase)))
    same (eventsOf (paced phrase)) (eventsOf (paced (Phrase.repeat 1 phrase)))

/// <summary>
/// A repeat of n for every n from zero to five agrees with n copies after one another on the same phrase.
/// </summary>
[<Fact>]
let ``repeat n agrees with n copies for every n from zero to five`` () =
    let oneNote = Phrase.note bell A4 1.0<beat>
    let edges = [ Phrase.empty; oneNote; Phrase.repeat 0 oneNote; Phrase.repeat 1 oneNote; Phrase.hit bell C1 ]
    [ 0 .. 5 ]
    |> List.iter (fun times ->
        edges
        |> List.iter (fun phrase ->
            same (eventsOf (paced (Phrase.after (List.replicate times phrase)))) (eventsOf (paced (Phrase.repeat times phrase)))))

/// <summary>
/// Shifts by exact eighths of a beat compose by addition, in either grouping, as compiled scores.
/// </summary>
[<Property(MaxTest = 150)>]
let ``shifts by exact eighths of a beat compose by addition`` () =
    Prop.forAll (Arb.fromGen (Gen.zip3 eighthGen eighthGen phraseGen)) (fun (a, b, p) ->
        let nested = compiledPhrase (paced (Phrase.shift a (Phrase.shift b p)))
        let summed = compiledPhrase (paced (Phrase.shift (a + b) p))
        let swapped = compiledPhrase (paced (Phrase.shift b (Phrase.shift a p)))
        nested = summed && summed = swapped)

/// <summary>
/// Shifts by exact eighths compose on the empty phrase, one note, a repeat of zero and of one, and a phrase of only a hit.
/// </summary>
[<Fact>]
let ``shifts compose by addition on the empty, one-note, repeat-zero, repeat-one and hit-only phrases`` () =
    let oneNote = Phrase.note bell A4 1.0<beat>
    let edges = [ Phrase.empty; oneNote; Phrase.repeat 0 oneNote; Phrase.repeat 1 oneNote; Phrase.hit bell C1 ]

    edges
    |> List.iter (fun p ->
        same (compiledPhrase (paced (Phrase.shift 0.125<beat> (Phrase.shift 0.25<beat> p)))) (compiledPhrase (paced (Phrase.shift 0.375<beat> p)))
        same (compiledPhrase (paced (Phrase.shift 0.25<beat> (Phrase.shift 0.125<beat> p)))) (compiledPhrase (paced (Phrase.shift 0.375<beat> p))))

/// <summary>
/// The length of nested shifts is the exact rational sum, which is not the float sum of 0.1 and 0.2.
/// </summary>
[<Fact>]
let ``the length of a shift by a tenth and a fifth is the exact sum and not the float sum`` () =
    let tenth = exactLength 0.1<beat>
    let fifth = exactLength 0.2<beat>
    let expected = Beats.add tenth fifth
    let actual = Phrase.length (Phrase.shift 0.1<beat> (Phrase.shift 0.2<beat> Phrase.empty))
    same (Ok expected) actual
    same false (actual = Ok (exactLength 0.30000000000000004<beat>))
    same false (expected = exactLength 0.30000000000000004<beat>)

/// <summary>
/// Every length law holds over generated phrases: note and rest lengths, zero for a hit, sums for after, the longest
/// for together, addition for shift, times for repeat, and no change for setting or tempo.
/// </summary>
[<Property(MaxTest = 150)>]
let ``length follows the structure of the phrase exactly`` () =
    Prop.forAll (Arb.fromGen pieceGen) (fun piece ->
        let phrase = phraseOf piece
        let expected = expectedLength piece
        same (Ok expected) (Phrase.length phrase)
        same (Ok expected) (Phrase.length (Phrase.setting Port.cutoff 800.0<Hz> phrase))
        same (Ok expected) (Phrase.length (Phrase.tempo 120.0<bpm> phrase))
        Ok expected = Phrase.length phrase)

/// <summary>
/// The individual length laws hold by hand, with the empty phrase, one note, a repeat of zero and of one, and a hit.
/// </summary>
[<Fact>]
let ``the length of the empty, one-note, repeat-zero, repeat-one and hit-only phrases is exact`` () =
    same (Ok Beats.zero) (Phrase.length Phrase.empty)
    same (Ok (exactLength 1.5<beat>)) (Phrase.length (Phrase.note bell A4 1.5<beat>))
    same (Ok Beats.zero) (Phrase.length (Phrase.hit bell C1))
    same (Ok (exactLength 0.5<beat>)) (Phrase.length (Phrase.rest 0.5<beat>))
    same (Ok Beats.zero) (Phrase.length (Phrase.repeat 0 (Phrase.note bell A4 1.0<beat>)))
    same (Ok (exactLength 1.0<beat>)) (Phrase.length (Phrase.repeat 1 (Phrase.note bell A4 1.0<beat>)))

    let first = Phrase.note bell A4 1.0<beat>
    let second = Phrase.note organ C5 2.0<beat>
    let third = Phrase.hit bell C1
    same (Ok (exactLength 3.0<beat>)) (Phrase.length (Phrase.after [ first; second; third ]))
    same (Ok (exactLength 2.0<beat>)) (Phrase.length (Phrase.together [ first; second; third ]))
    same (Ok (exactLength 4.5<beat>)) (Phrase.length (Phrase.shift 2.5<beat> second))
    same (Ok (exactLength 6.0<beat>)) (Phrase.length (Phrase.repeat 3 second))
    same (Ok (exactLength 2.0<beat>)) (Phrase.length (Phrase.setting Port.cutoff 800.0<Hz> second))
    same (Ok (exactLength 2.0<beat>)) (Phrase.length (Phrase.tempo 120.0<bpm> second))

/// <summary>
/// A note of length one after a phrase of length three releases at four beats, three beats later than the same note alone.
/// </summary>
[<Fact>]
let ``a note of length one after a phrase of length three releases four beats later, three beats after it alone`` () =
    let prefix = Phrase.after [ Phrase.note bell A4 1.0<beat>; Phrase.note organ C5 2.0<beat> ]
    let lastNote = Phrase.note bell E5 1.0<beat>
    let alone = eventsOf (paced lastNote) |> releasesOf |> List.last |> fst
    let preceded = eventsOf (paced (Phrase.after [ prefix; lastNote ])) |> releasesOf |> List.last |> fst
    same 24000L alone
    same 96000L preceded
    same 72000L (preceded - alone)

/// <summary>
/// Compiling the same phrase twice gives equal compiled scores, and changing the tempo from 120 to 90.5 keeps the
/// event, instance and definition numbers while changing the samples of a note after the first beat.
/// </summary>
[<Property(MaxTest = 150)>]
let ``compilation is deterministic and the tempo changes samples but not numbering`` () =
    Prop.forAll (Arb.fromGen phraseGen) (fun phrase ->
        let at120 = compiledPhrase (Phrase.tempo 120.0<bpm> phrase)
        let again = compiledPhrase (Phrase.tempo 120.0<bpm> phrase)
        let at905 = compiledPhrase (Phrase.tempo 90.5<bpm> phrase)
        let hasLateNote = startsIn at120 |> List.exists (fun (_, (sample, _, _)) -> sample > 0L)
        at120 = again
        && numberingOf at120 = numberingOf at905
        && (match hasLateNote with
            | true -> momentsOf at120 <> momentsOf at905
            | false -> true))

/// <summary>
/// Determinism and tempo-independent numbering hold on the empty phrase, one note, a repeat of zero and of one, and a hit,
/// and a note after the first beat has different samples at 120 and 90.5.
/// </summary>
[<Fact>]
let ``compilation is deterministic on the edges and the tempo moves a note after the first beat in the samples`` () =
    let oneNote = Phrase.note bell A4 1.0<beat>
    let edges = [ Phrase.empty; oneNote; Phrase.repeat 0 oneNote; Phrase.repeat 1 oneNote; Phrase.hit bell C1 ]

    edges
    |> List.iter (fun phrase ->
        let first = compiledPhrase (Phrase.tempo 120.0<bpm> phrase)
        let second = compiledPhrase (Phrase.tempo 120.0<bpm> phrase)
        let slower = compiledPhrase (Phrase.tempo 90.5<bpm> phrase)
        same first second
        same (numberingOf first) (numberingOf slower))

    let late = Phrase.after [ Phrase.note bell A4 2.0<beat>; Phrase.note bell C5 1.0<beat> ]
    let at120 = compiledPhrase (Phrase.tempo 120.0<bpm> late)
    let at905 = compiledPhrase (Phrase.tempo 90.5<bpm> late)
    same (numberingOf at120) (numberingOf at905)
    same false (momentsOf at120 = momentsOf at905)

/// <summary>
/// A later setting of the same port replaces the earlier, settings of two different ports commute structurally, and
/// setting does not change the length.
/// </summary>
[<Property(MaxTest = 150)>]
let ``a setting replaces the same port, settings of different ports commute, and length is unchanged`` () =
    Prop.forAll (Arb.fromGen (Gen.zip3 organPhraseGen cutoffGen levelGen)) (fun (phrase, cutoff, level) ->
        let overridden = Phrase.setting Port.cutoff cutoff (Phrase.setting Port.cutoff (cutoff + 100.0<Hz>) phrase)
        let replaced = Phrase.setting Port.cutoff cutoff phrase
        let cutoffThenLevel = Phrase.setting Port.cutoff cutoff (Phrase.setting Port.level level phrase)
        let levelThenCutoff = Phrase.setting Port.level level (Phrase.setting Port.cutoff cutoff phrase)
        overridden = replaced
        && cutoffThenLevel = levelThenCutoff
        && Phrase.length overridden = Phrase.length phrase
        && Phrase.length cutoffThenLevel = Phrase.length phrase)

/// <summary>
/// The setting laws hold structurally on the empty phrase, one organ note, a repeat of zero and of one, and an organ hit.
/// </summary>
[<Fact>]
let ``the setting laws hold on the empty, one-note, repeat-zero, repeat-one and hit-only phrases`` () =
    let oneNote = Phrase.note organ A4 1.0<beat>
    let edges = [ Phrase.empty; oneNote; Phrase.repeat 0 oneNote; Phrase.repeat 1 oneNote; Phrase.hit organ C1 ]

    edges
    |> List.iter (fun phrase ->
        let first = Phrase.setting Port.cutoff 800.0<Hz> (Phrase.setting Port.cutoff 1200.0<Hz> phrase)
        let second = Phrase.setting Port.cutoff 800.0<Hz> phrase
        let cutoffThenLevel = Phrase.setting Port.cutoff 800.0<Hz> (Phrase.setting Port.level 0.5 phrase)
        let levelThenCutoff = Phrase.setting Port.level 0.5 (Phrase.setting Port.cutoff 800.0<Hz> phrase)
        same second first
        same levelThenCutoff cutoffThenLevel
        same (Phrase.length phrase) (Phrase.length first)
        same (Phrase.length phrase) (Phrase.length cutoffThenLevel))

/// <summary>
/// Notes of a list equal the notes put after one another.
/// </summary>
[<Property(MaxTest = 150)>]
let ``notes equals after of the notes written for its pairs`` () =
    Prop.forAll
        (Arb.fromGen (Gen.zip timbreGen (Gen.choose (0, 4) |> Gen.bind (fun count -> Gen.listOfLength count (Gen.zip numberGen eighthGen)))))
        (fun (timbre, pairs) ->
            let sound = soundOf timbre
            let notes = pairs |> List.map (fun (number, length) -> noteOfNumber number, length)
            Phrase.notes sound notes = Phrase.after [ for note, length in notes -> Phrase.note sound note length ])

/// <summary>
/// At of a list of positions and phrases equals the shifted phrases put together, and rest is a shift of the empty phrase.
/// </summary>
[<Property(MaxTest = 150)>]
let ``at equals together of the shifted phrases and rest is a shift of empty`` () =
    Prop.forAll
        (Arb.fromGen (Gen.zip eighthGen (Gen.choose (0, 4) |> Gen.bind (fun count -> Gen.listOfLength count (Gen.zip eighthGen phraseGen)))))
        (fun (beats, pairs) ->
            Phrase.at pairs = Phrase.together [ for position, phrase in pairs -> Phrase.shift position phrase ]
            && Phrase.rest beats = Phrase.shift beats Phrase.empty)

/// <summary>
/// A non-empty chord equals the notes put together and then after one another, and an empty chord equals a rest of its length.
/// </summary>
[<Property(MaxTest = 150)>]
let ``chords equals together of its notes, and an empty chord equals a rest`` () =
    Prop.forAll
        (Arb.fromGen (Gen.zip timbreGen (Gen.zip eighthGen (Gen.choose (0, 4) |> Gen.bind (fun count -> Gen.listOfLength count numberGen)))))
        (fun (timbre, (length, numbers)) ->
            let sound = soundOf timbre
            let notes = numbers |> List.map noteOfNumber
            let expected =
                match notes with
                | [] -> Phrase.rest length
                | remaining -> Phrase.after [ Phrase.together [ for note in remaining -> Phrase.note sound note length ] ]
            Phrase.chords sound [ (notes, length) ] = expected)

/// <summary>
/// Notes, at, chords and rest hold on the empty list, one note, a repeat of zero and of one, and a hit-only phrase.
/// </summary>
[<Fact>]
let ``notes, at, chords and rest hold on the empty, one-note, repeat-zero, repeat-one and hit-only phrases`` () =
    same Phrase.empty (Phrase.notes bell [])
    same (Phrase.note bell A4 1.0<beat>) (Phrase.notes bell [ (A4, 1.0<beat>) ])
    same Phrase.empty (Phrase.at [])
    same (Phrase.rest 1.0<beat>) (Phrase.chords bell [ ([], 1.0<beat>) ])
    same
        (Phrase.after [ Phrase.together [ Phrase.note bell A4 1.0<beat> ] ])
        (Phrase.chords bell [ ([ A4 ], 1.0<beat>) ])
    same (Phrase.shift 0.5<beat> Phrase.empty) (Phrase.rest 0.5<beat>)
    same (Phrase.shift 0.5<beat> (Phrase.hit bell C1)) (Phrase.at [ (0.5<beat>, Phrase.hit bell C1) ])

    let oneNote = Phrase.note bell A4 1.0<beat>
    let edges = [ Phrase.empty; oneNote; Phrase.repeat 0 oneNote; Phrase.repeat 1 oneNote; Phrase.hit bell C1 ]
    edges
    |> List.iter (fun phrase ->
        same (Phrase.together [ Phrase.shift 0.25<beat> phrase ]) (Phrase.at [ (0.25<beat>, phrase) ]))

/// <summary>
/// Whole-beat steps from zero to fifteen are exact and give sixteen beats ending at fifteen.
/// </summary>
[<Fact>]
let ``whole-beat steps from zero to fifteen give sixteen beats ending at fifteen`` () =
    let beats = [ for beat in 0.0<beat> .. 1.0<beat> .. 15.0<beat> -> beat ]
    same 16 (List.length beats)
    same 15.0<beat> (List.last beats)

/// <summary>
/// A float step of a tenth from zero to one gives eleven beats, and a float step is not trusted.
/// </summary>
[<Fact>]
let ``a float step of a tenth from zero to one gives eleven beats and a float step is not trusted`` () =
    same 11 (List.length [ for _ in 0.0<beat> .. 0.1<beat> .. 1.0<beat> -> () ])
