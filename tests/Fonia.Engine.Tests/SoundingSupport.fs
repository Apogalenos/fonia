module Fonia.Engine.Tests.SoundingSupport

open System
open System.IO
open System.Security.Cryptography
open Fonia.Primitives
open Fonia.Patch
open Fonia.Render
open Fonia.Engine
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render.Tests.RenderSupport
open Fonia.Render.Tests.ReferencePatches

let sharedFlows = ParameterSource.flowStore ()

/// <summary>
/// The patterns of a block of numbers, so that a comparison is bit for bit.
/// </summary>
/// <param name="samples">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let patternsOf samples = Array.map BitConverter.SingleToUInt32Bits samples

/// <summary>
/// The text of a stored file of the hashes folder, trimmed.
/// </summary>
/// <param name="name">The name of the file with its extension.</param>
/// <returns>The text.</returns>
let storedText name =
    File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name)).Trim()

/// <summary>
/// The samples of a stored render.
/// </summary>
/// <param name="name">The name of the render.</param>
/// <returns>The samples, read from their four little-endian bytes each.</returns>
let storedSamples name =
    let bytes = File.ReadAllBytes(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", $"render-{name}.samples"))
    Array.init (Array.length bytes / 4) (fun index -> BitConverter.ToSingle(bytes, 4 * index))

/// <summary>
/// The SHA-256 of a block, four bytes of the pattern of each sample, little-endian.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The 64 lower-case hexadecimal digits.</returns>
let hashOf samples =
    samples
    |> Array.collect (fun sample -> BitConverter.GetBytes(BitConverter.SingleToUInt32Bits sample))
    |> SHA256.HashData
    |> Convert.ToHexStringLower

/// <summary>
/// The plan of a reference render.
/// </summary>
/// <param name="reference">The reference.</param>
/// <returns>The plan, which must be made.</returns>
let planOfReference reference = planOf (Compile.compile (specificationFor reference))

/// <summary>
/// The arguments of a start, by name.
/// </summary>
/// <param name="pairs">The names and values.</param>
/// <returns>The map.</returns>
let argumentsOf pairs =
    pairs |> List.map (fun (name, value) -> ParameterName name, value) |> Map.ofList

/// <summary>
/// A start that must be accepted.
/// </summary>
/// <param name="plan">The plan.</param>
/// <param name="pairs">The names and values of the arguments.</param>
/// <returns>The sounding part.</returns>
let startedOf plan pairs =
    match Sounding.start plan (argumentsOf pairs) with
    | Ok sounding -> sounding
    | Error refusals -> failwith $"a start of the test is refused: %A{refusals}"

/// <summary>
/// A change that must be accepted.
/// </summary>
/// <param name="outcome">The outcome of the change.</param>
/// <returns>The new sounding part.</returns>
let accepted outcome =
    match outcome with
    | Ok sounding -> sounding
    | Error refusal -> failwith $"a change of the test is refused: %A{refusal}"

/// <summary>
/// A change of a port to a value that must be accepted.
/// </summary>
/// <param name="name">The port.</param>
/// <param name="value">The value.</param>
/// <param name="clock">The instance's clock.</param>
/// <param name="sounding">The sounding part.</param>
/// <returns>The new sounding part.</returns>
let setAt name value clock sounding =
    accepted (Sounding.set (ParameterName name) value (clock * 1L<sample>) sounding)

/// <summary>
/// A ramp of a port that must be accepted.
/// </summary>
/// <param name="name">The port.</param>
/// <param name="target">The target.</param>
/// <param name="clock">The instance's clock.</param>
/// <param name="duration">The samples.</param>
/// <param name="sounding">The sounding part.</param>
/// <returns>The new sounding part.</returns>
let rampAt name target clock duration sounding =
    accepted (Sounding.ramp (ParameterName name) target (clock * 1L<sample>) (duration * 1L<sample>) sounding)

/// <summary>
/// A fade that must be accepted.
/// </summary>
/// <param name="clock">The instance's clock.</param>
/// <param name="duration">The samples.</param>
/// <param name="sounding">The sounding part.</param>
/// <returns>The new sounding part.</returns>
let fadeAt clock duration sounding =
    accepted (Sounding.fade (clock * 1L<sample>) (duration * 1L<sample>) sounding)

/// <summary>
/// The clocks at which a stretch begins: zero, the end, every cut and every change, inside the range, in order.
/// </summary>
/// <param name="length">The samples to render.</param>
/// <param name="cuts">The clocks of the cuts.</param>
/// <param name="changes">The clocks of the changes.</param>
/// <returns>The distinct clocks in ascending order.</returns>
let private boundaries length cuts changes =
    0 :: length :: cuts @ changes
    |> List.filter (fun clock -> clock >= 0 && clock <= length)
    |> List.distinct
    |> List.sort

/// <summary>
/// What a played instance gave: the first output, the second output, and the sounding part after the last stretch.
/// </summary>
type Played =
    {
        /// The samples of the first output.
        First: float32[]
        /// The samples of the second output, empty for a plan of one output.
        Second: float32[]
        /// The sounding part after the last stretch.
        Final: Sounding
    }

/// <summary>
/// Renders an instance started at an engine sample, in stretches cut at the given clocks and at every change, the changes applied at the clock of each.
/// </summary>
/// <param name="startedAt">The engine's sample at which the instance starts.</param>
/// <param name="changes">The changes, each at a clock of the instance, applied before the stretch that begins there.</param>
/// <param name="cuts">The clocks of the cuts.</param>
/// <param name="length">The samples to render.</param>
/// <param name="sounding">The sounding part at its clock zero.</param>
/// <returns>The outputs and the final sounding part; a refused stretch fails the test.</returns>
let play startedAt changes cuts length sounding =
    let plan = Sounding.plan sounding
    let first = Array.zeroCreate length
    let twoOutputs = List.length (Plan.outputs plan) > 1
    let second = Array.zeroCreate (if twoOutputs then length else 0)
    let workspace = workspaceOf plan
    let ports = PortBlocks.defaults (max 1 length) plan
    let levels = Array.zeroCreate (max 1 length)
    let edges = boundaries length cuts (List.map (fst >> int) changes)

    let final =
        List.pairwise edges
        |> List.fold
            (fun before (from, upTo) ->
                let changed =
                    changes
                    |> List.filter (fun (clock, _) -> clock = int64 from)
                    |> List.fold (fun current (_, change) -> change current) before

                let engineSample = startedAt + int64 from
                let clock = (engineSample - startedAt) * 1L<sample>
                let count = upTo - from

                let secondBlock =
                    if twoOutputs then
                        Span<float32>(second, from, count)
                    else
                        Span<float32>()

                match Sounding.render workspace ports sharedFlows (Span<float32>(levels, 0, count)) clock (Span<float32>(first, from, count)) secondBlock changed with
                | Ok next -> next
                | Error fault -> failwith $"a stretch of the test is refused: %A{fault}")
            sounding

    { First = first
      Second = second
      Final = final }
