module Fonia.Place.Tests.DistanceBlockTests

open System
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport

/// <summary>
/// The two forms of writing a block.
/// </summary>
type private Form =
    | ByNumbers
    | ByLanes

/// <summary>
/// A number of metres, as a float32 with its unit.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The number in metres.</returns>
let private metresOf value = LanguagePrimitives.Float32WithMeasure<metre> value

/// <summary>
/// The distance of a number of metres, which the test knows is a distance.
/// </summary>
/// <param name="metres">The number.</param>
/// <returns>The distance.</returns>
let private separationOf metres =
    match Separation.create (metresOf metres) with
    | Ok separation -> separation
    | Error fault -> failwith $"{metres} was refused: %A{fault}"

/// <summary>
/// The linear model of parameters the test knows are accepted.
/// </summary>
/// <param name="reference">The reference distance.</param>
/// <param name="greatest">The greatest distance.</param>
/// <param name="rolloff">The rolloff factor.</param>
/// <returns>The model.</returns>
let private linearOf reference greatest rolloff =
    match LinearAttenuation.create (metresOf reference) (metresOf greatest) rolloff with
    | Ok model -> LinearModel model
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The inverse model of parameters the test knows are accepted.
/// </summary>
/// <param name="reference">The reference distance.</param>
/// <param name="rolloff">The rolloff factor.</param>
/// <returns>The model.</returns>
let private inverseOf reference rolloff =
    match InverseAttenuation.create (metresOf reference) rolloff with
    | Ok model -> InverseModel model
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The exponential model of parameters the test knows are accepted.
/// </summary>
/// <param name="reference">The reference distance.</param>
/// <param name="rolloff">The rolloff factor.</param>
/// <returns>The model.</returns>
let private exponentialOf reference rolloff =
    match ExponentialAttenuation.create (metresOf reference) rolloff with
    | Ok model -> ExponentialModel model
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The bit patterns of a block, so that the comparison is bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

let private lengths = [ 0; 1; 2; 3; 4; 5; 7; 8; 9; 15; 16; 17; 64; 67 ]

/// <summary>
/// A seeded sweep of distances of a length, pinned with zero, the reference and greatest distances and their surroundings.
/// </summary>
/// <param name="length">The number of distances.</param>
/// <param name="reference">The reference distance of the model.</param>
/// <param name="greatest">The greatest distance of the model, or a large distance for a model with none.</param>
/// <param name="seed">The seed of the sweep.</param>
/// <returns>The distances.</returns>
let private distancesOf length reference greatest seed =
    let random = Random seed

    let pins =
        [| 0.0f
           -0.0f
           reference / 2.0f
           reference
           reference * 2.0f
           greatest / 2.0f
           greatest
           greatest * 2.0f
           1.0e6f |]

    Array.init length (fun index ->
        match index < Array.length pins with
        | true -> pins[index]
        | false -> float32 (random.NextDouble() * 40.0))

/// <summary>
/// Writes the gains of a model over a block with one of the two forms.
/// </summary>
/// <param name="form">The form that writes the block.</param>
/// <param name="model">The model.</param>
/// <param name="distances">The distances.</param>
/// <param name="target">The block written; it may be the distances themselves.</param>
let private write form model distances target =
    let source = ReadOnlySpan<float32>(distances, 0, Array.length distances)
    let written = Span<float32>(target, 0, Array.length target)

    match form with
    | ByNumbers -> DistanceBlock.gainNumbers model source written
    | ByLanes -> DistanceBlock.gainLanes model source written

/// <summary>
/// Checks a distance model over every pinned length in both forms and in place.
/// </summary>
/// <param name="model">The model.</param>
/// <param name="reference">The reference distance of the model.</param>
/// <param name="greatest">The greatest distance of the model, or a large distance for a model with none.</param>
let private checkModel model reference greatest =
    for length in lengths do
        let distances = distancesOf length reference greatest 20261220
        let expected = distances |> Array.map (fun distance -> Distance.gain model (separationOf distance)) |> patternsOf

        for form in [ ByNumbers; ByLanes ] do
            let fresh = Array.create length -99.0f
            write form model distances fresh
            same expected (patternsOf fresh)

            let inPlace = Array.copy distances
            write form model inPlace inPlace
            same expected (patternsOf inPlace)

/// <summary>
/// The linear model gains of a block are bit for bit the scalar gains at every distance.
/// </summary>
[<Fact>]
let ``the linear model gains of a block match the scalar gains bit for bit`` () =
    checkModel (linearOf 2.0f 10.0f 0.75f) 2.0f 10.0f

/// <summary>
/// The linear model with equal bounds gains of a block are bit for bit the scalar gains at every distance.
/// </summary>
[<Fact>]
let ``the linear model with equal bounds gains of a block match the scalar gains bit for bit`` () =
    checkModel (linearOf 3.0f 3.0f 0.25f) 3.0f 3.0f

/// <summary>
/// The linear model with swapped bounds gains of a block are bit for bit the scalar gains at every distance.
/// </summary>
[<Fact>]
let ``the linear model with swapped bounds gains of a block match the scalar gains bit for bit`` () =
    checkModel (linearOf 8.0f 2.0f 0.75f) 8.0f 2.0f

/// <summary>
/// The linear model with a zero rolloff gains of a block are bit for bit the scalar gains at every distance.
/// </summary>
[<Fact>]
let ``the linear model with a zero rolloff gains of a block match the scalar gains bit for bit`` () =
    checkModel (linearOf 2.0f 10.0f 0.0f) 2.0f 10.0f

/// <summary>
/// The inverse model gains of a block are bit for bit the scalar gains at every distance.
/// </summary>
[<Fact>]
let ``the inverse model gains of a block match the scalar gains bit for bit`` () =
    checkModel (inverseOf 1.5f 4.0f) 1.5f 1.0e6f

/// <summary>
/// The inverse model with a zero reference gains of a block are bit for bit the scalar gains at every distance.
/// </summary>
[<Fact>]
let ``the inverse model with a zero reference gains of a block match the scalar gains bit for bit`` () =
    checkModel (inverseOf 0.0f 1.0f) 0.0f 1.0e6f

/// <summary>
/// The inverse model with a zero rolloff gains of a block are bit for bit the scalar gains at every distance.
/// </summary>
[<Fact>]
let ``the inverse model with a zero rolloff gains of a block match the scalar gains bit for bit`` () =
    checkModel (inverseOf 2.0f 0.0f) 2.0f 1.0e6f

/// <summary>
/// The exponential model gains of a block are bit for bit the scalar gains at every distance.
/// </summary>
[<Fact>]
let ``the exponential model gains of a block match the scalar gains bit for bit`` () =
    checkModel (exponentialOf 2.0f 0.5f) 2.0f 1.0e6f

/// <summary>
/// The exponential model with a zero reference gains of a block are bit for bit the scalar gains at every distance.
/// </summary>
[<Fact>]
let ``the exponential model with a zero reference gains of a block match the scalar gains bit for bit`` () =
    checkModel (exponentialOf 0.0f 2.0f) 0.0f 1.0e6f

/// <summary>
/// The exponential model with a zero rolloff gains of a block are bit for bit the scalar gains at every distance.
/// </summary>
[<Fact>]
let ``the exponential model with a zero rolloff gains of a block match the scalar gains bit for bit`` () =
    checkModel (exponentialOf 2.0f 0.0f) 2.0f 1.0e6f

/// <summary>
/// The exponential model with a zero reference and a zero rolloff gains of a block are bit for bit the scalar gains at
/// every distance.
/// </summary>
[<Fact>]
let ``the exponential model with a zero reference and rolloff gains of a block match the scalar gains bit for bit`` () =
    checkModel (exponentialOf 0.0f 0.0f) 0.0f 1.0e6f
