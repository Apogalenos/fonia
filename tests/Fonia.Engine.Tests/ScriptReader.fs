module Fonia.Engine.Tests.ScriptReader

open System
open System.IO
open Fonia.Engine
open Fonia.Flow
open Fonia.Place
open Fonia.Primitives

/// <summary>
/// One line of a script after its header: an event handed to the engine, or a call.
/// </summary>
type Command<'definition> =
    | Deliver of delivered: Scheduled<'definition>
    | Advance of length: int64<sample>

/// <summary>
/// A stored script read: the engine's constants and the commands in the order they run.
/// </summary>
type Script<'definition> =
    {
        /// <summary>The sample rate in hertz.</summary>
        ScriptRate: int
        /// <summary>The capacity of the table.</summary>
        ScriptCapacity: int
        /// <summary>The length of a steal's fade in samples.</summary>
        ScriptFade: int64<sample>
        /// <summary>What the engine delivers: the header says voices for dry voices, and nothing for the mix only.</summary>
        ScriptDelivery: Delivery
        /// <summary>The most buses the engine may have; zero when the header says none.</summary>
        ScriptBuses: int
        /// <summary>The commands in order.</summary>
        ScriptCommands: Command<'definition> list
    }

/// <summary>
/// Reads the float32 a script writes as 0x and eight hexadecimal digits.
/// </summary>
/// <param name="text">The field.</param>
/// <returns>The single-precision number with exactly those bits.</returns>
let private valueOf text = BitConverter.UInt32BitsToSingle(Convert.ToUInt32(text, 16))

/// <summary>
/// Reads a whole number field.
/// </summary>
/// <param name="text">The field.</param>
/// <returns>The number.</returns>
let private wholeOf text = Int64.Parse text

/// <summary>
/// Reads the pairs of a start's arguments.
/// </summary>
/// <param name="fields">The remaining fields, name then value, repeated.</param>
/// <returns>The arguments by name.</returns>
let rec private argumentsOf fields =
    match fields with
    | name :: value :: rest -> (ParameterName name, valueOf value) :: argumentsOf rest
    | [] -> []
    | [ lone ] -> failwith $"an argument without a value in the script: {lone}"

/// <summary>
/// Reads the float64 a script writes as 0x and sixteen hexadecimal digits.
/// </summary>
/// <param name="text">The field.</param>
/// <returns>The double-precision number with exactly those bits.</returns>
let private doubleOf text = BitConverter.UInt64BitsToDouble(Convert.ToUInt64(text, 16))

/// <summary>
/// A point from the three coordinates a script gives, each as the text of the bits of its double.
/// </summary>
/// <param name="x">The first coordinate.</param>
/// <param name="y">The second coordinate.</param>
/// <param name="z">The third coordinate.</param>
/// <returns>The point.</returns>
let private pointOf x y z =
    match Point.create (doubleOf x) (doubleOf y) (doubleOf z) with
    | Ok point -> point
    | Error fault -> failwith $"a point the script gives is outside the range: %A{fault}"

/// <summary>
/// Reads the layer a script names: base, all, or mod: and a name.
/// </summary>
/// <param name="text">The field.</param>
/// <returns>The layer.</returns>
let private layerOf text =
    match System.Text.RegularExpressions.Regex.Split(text, ":") with
    | [| "base" |] -> Base
    | [| "all" |] -> AllLayers
    | [| "mod"; name |] -> Modulation(LayerName name)
    | [| "ratio"; name |] -> Ratio(LayerName name)
    | _ -> failwith $"a layer the script does not know: {text}"

/// <summary>
/// Reads the unit a script names.
/// </summary>
/// <param name="text">The field.</param>
/// <returns>The unit.</returns>
let private unitOf text =
    match text with
    | "hertz" -> InHertz
    | "seconds" -> InSeconds
    | "none" -> NoUnit
    | other -> failwith $"a unit the script does not know: {other}"

/// <summary>
/// Reads the stamp a script gives: none, or a definition and a revision joined by a colon.
/// </summary>
/// <param name="text">The field.</param>
/// <returns>The stamp.</returns>
let private stampOf text =
    match System.Text.RegularExpressions.Regex.Split(text, ":") with
    | [| "none" |] -> Unstamped
    | [| definition; revision |] -> Stamped(DefinitionId(wholeOf definition), int (wholeOf revision))
    | _ -> failwith $"a stamp the script does not understand: {text}"

/// <summary>
/// Reads the expression a script gives as the hexadecimal digits of its canonical encoding.
/// </summary>
/// <param name="text">The field.</param>
/// <returns>The expression.</returns>
let private expressionOf text =
    match FlowEncoding.decode (Convert.FromHexString(String.concat "" [ text ])) with
    | Ok expression -> expression
    | Error fault -> failwith $"an expression the script gives is not one: %A{fault}"

/// <summary>
/// Reads the destination a script names: main, or bus: and a name.
/// </summary>
/// <param name="text">The field.</param>
/// <returns>The destination.</returns>
let private destinationOf text =
    match text with
    | "main" -> Main
    | named when named.StartsWith "bus:" -> Bus(BusName(named.Substring 4))
    | other -> failwith $"a destination the script does not know: {other}"

/// <summary>
/// Reads the event of a deliver line.
/// </summary>
/// <param name="definitionOf">What a replace's definition number and label stand for.</param>
/// <param name="kind">The kind.</param>
/// <param name="fields">The fields after the sample.</param>
/// <returns>The event.</returns>
let private eventOf definitionOf kind fields =
    match kind, fields with
    | "start", instance :: definition :: arguments ->
        StartInstance(DefinitionId(wholeOf definition), InstanceId(wholeOf instance), Map.ofList (argumentsOf arguments))
    | "set", [ instance; name; value ] -> SetParameter(InstanceId(wholeOf instance), ParameterName name, valueOf value)
    | "ramp", [ instance; name; value; length ] ->
        RampParameter(InstanceId(wholeOf instance), ParameterName name, valueOf value, wholeOf length * 1L<sample>)
    | "placed-start", instance :: definition :: x :: y :: z :: arguments ->
        StartPlaced(DefinitionId(wholeOf definition), InstanceId(wholeOf instance), Map.ofList (argumentsOf arguments), pointOf x y z)
    | "place", [ instance; x; y; z ] -> SetPlace(InstanceId(wholeOf instance), pointOf x y z)
    | "glide", [ instance; x; y; z; length ] -> RampPlace(InstanceId(wholeOf instance), pointOf x y z, wholeOf length * 1L<sample>)
    | "flow", [ instance; name; layer; unit; stamp; expression ] ->
        SendFlow(InstanceId(wholeOf instance), ParameterName name, layerOf layer, expressionOf expression, unitOf unit, stampOf stamp)
    | "declare-bus", [ name; definition; output ] ->
        DeclareBus(BusName name, DefinitionId(wholeOf definition), destinationOf output)
    | "route", [ instance; destination ] -> RouteInstance(InstanceId(wholeOf instance), destinationOf destination)
    | "remove-bus", [ name ] -> RemoveBus(BusName name)
    | "remove-layer", [ instance; port; name ] -> RemoveModulation(InstanceId(wholeOf instance), ParameterName port, LayerName name)
    | "release", [ instance ] -> ReleaseInstance(InstanceId(wholeOf instance))
    | "replace", [ definition; label ] -> ReplaceDefinition(DefinitionId(wholeOf definition), definitionOf (wholeOf definition) label)
    | _ -> failwith $"a line of the script is not understood: {kind} {fields}"

/// <summary>
/// Reads a script from its lines, each already split at its spaces.
/// </summary>
/// <param name="definitionOf">What a replace's definition number and label stand for, as the test's own definition value.</param>
/// <param name="lines">The fields of each line.</param>
/// <returns>The script.</returns>
let parse definitionOf lines =
    let commandOf fields =
        match fields with
        | "deliver" :: kind :: sequence :: at :: rest ->
            Deliver
                { At = wholeOf at * 1L<sample>
                  Sequence = wholeOf sequence
                  Event = eventOf definitionOf kind rest }
        | [ "advance"; length ] -> Advance(wholeOf length * 1L<sample>)
        | other -> failwith $"a line of the script is not understood: {other}"

    let scriptOf rate capacity fade delivery buses commands =
        { ScriptBuses = buses
          ScriptRate = int rate
          ScriptCapacity = int capacity
          ScriptFade = wholeOf fade * 1L<sample>
          ScriptDelivery = delivery
          ScriptCommands = commands |> List.map commandOf }

    match lines with
    | [ "engine"; rate; capacity; fade ] :: commands -> scriptOf rate capacity fade MixedOnly 0 commands
    | [ "engine"; rate; capacity; fade; "voices" ] :: commands -> scriptOf rate capacity fade WithVoices 0 commands
    | [ "engine"; rate; capacity; fade; "buses"; buses ] :: commands -> scriptOf rate capacity fade MixedOnly (int buses) commands
    | [ "engine"; rate; capacity; fade; "voices"; "buses"; buses ] :: commands ->
        scriptOf rate capacity fade WithVoices (int buses) commands
    | _ -> failwith "the script has no engine line first"

/// <summary>
/// Reads a stored script file.
/// </summary>
/// <param name="definitionOf">What a replace's definition number and label stand for, as the test's own definition value.</param>
/// <param name="stem">The name of the file without its extension, such as score-chord.</param>
/// <returns>The script.</returns>
let readStem definitionOf stem =
    let path = Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", $"{stem}.script")

    File.ReadAllLines path
    |> List.ofArray
    |> List.map (fun line -> line.Split ' ' |> List.ofArray)
    |> parse definitionOf

/// <summary>
/// Reads a stored script.
/// </summary>
/// <param name="definitionOf">What a replace's definition number and label stand for, as the test's own definition value.</param>
/// <param name="name">The name of the score, as in tests/vectors/hashes/score-NAME.script.</param>
/// <returns>The script.</returns>
let read definitionOf name = readStem definitionOf $"score-{name}"

/// <summary>
/// The events a script delivers, in the order it delivers them.
/// </summary>
/// <param name="script">The script.</param>
/// <returns>The scheduled events, each with the sample and sequence number the script gave.</returns>
let delivered script =
    script.ScriptCommands
    |> List.choose (function
        | Deliver scheduled -> Some scheduled
        | Advance _ -> None)

/// <summary>
/// Writes a float32 as the script does.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>0x and the eight hexadecimal digits of its bits.</returns>
let private hexOf value = $"0x{BitConverter.SingleToUInt32Bits value:x8}"

/// <summary>
/// Writes a point as the script does: its three coordinates, each as the sixteen hexadecimal digits of the bits of its double.
/// </summary>
/// <param name="point">The point.</param>
/// <returns>Three words, each 0x and the sixteen digits.</returns>
let private pointWords point =
    let (Point.Coordinates(x, y, z)) = point

    [ x; y; z ]
    |> List.map (fun coordinate -> $"0x{BitConverter.DoubleToUInt64Bits coordinate:x16}")
    |> String.concat " "

/// <summary>
/// A target as the script writes it.
/// </summary>
/// <param name="target">The target.</param>
/// <returns>The text: the kind, a colon and the number or the name.</returns>
let private targetText target =
    match target with
    | TargetInstance(InstanceId instance) -> $"instance:{instance}"
    | TargetBus(BusName name) -> $"bus:{name}"

/// <summary>
/// Writes a destination as the script does: main, or bus: and the name.
/// </summary>
/// <param name="destination">The destination.</param>
/// <returns>The text.</returns>
let private destinationText destination =
    match destination with
    | Main -> "main"
    | Bus(BusName name) -> $"bus:{name}"

/// <summary>
/// Writes an event as the line the script delivers it with, so that two events compare by their bits (a not-a-number equals itself).
/// </summary>
/// <param name="definitionText">How a replace's definition is written.</param>
/// <param name="scheduled">The event.</param>
/// <returns>The text of the line.</returns>
let describe definitionText scheduled =
    let kind, fields =
        match scheduled.Event with
        | StartInstance(DefinitionId definition, InstanceId instance, arguments) ->
            let pairs = arguments |> Map.toList |> List.collect (fun (ParameterName name, value) -> [ name; hexOf value ])
            "start", String.Join(' ', string instance :: string definition :: pairs)
        | SetParameter(InstanceId instance, ParameterName name, value) -> "set", $"{instance} {name} {hexOf value}"
        | RampParameter(InstanceId instance, ParameterName name, target, duration) ->
            "ramp", $"{instance} {name} {hexOf target} {duration / 1L<sample>}"
        | StartPlaced(DefinitionId definition, InstanceId instance, arguments, place) ->
            let pairs = arguments |> Map.toList |> List.collect (fun (ParameterName name, value) -> [ name; hexOf value ])

            "placed-start", String.Join(' ', string instance :: string definition :: pointWords place :: pairs)
        | SetPlace(InstanceId instance, place) -> "place", $"{instance} {pointWords place}"
        | RampPlace(InstanceId instance, place, duration) -> "glide", $"{instance} {pointWords place} {duration / 1L<sample>}"
        | SendFlow(InstanceId instance, ParameterName name, layer, expression, unit, stamp) ->
            let layerText =
                match layer with
                | Base -> "base"
                | AllLayers -> "all"
                | Modulation(LayerName modulation) -> $"mod:{modulation}"
                | Ratio(LayerName ratio) -> $"ratio:{ratio}"

            let unitText =
                match unit with
                | InHertz -> "hertz"
                | InSeconds -> "seconds"
                | NoUnit -> "none"

            let stampText =
                match stamp with
                | Unstamped -> "none"
                | Stamped(DefinitionId definition, revision) -> $"{definition}:{revision}"

            "flow", $"{instance} {name} {layerText} {unitText} {stampText} {Convert.ToHexStringLower(FlowEncoding.encode expression)}"
        | ReleaseInstance(InstanceId instance) -> "release", $"{instance}"
        | DeclareBus(BusName name, DefinitionId definition, output) -> "declare-bus", $"{name} {definition} {destinationText output}"
        | RouteInstance(InstanceId instance, destination) -> "route", $"{instance} {destinationText destination}"
        | RemoveBus(BusName name) -> "remove-bus", name
        | RemoveModulation(InstanceId instance, ParameterName port, LayerName name) -> "remove-layer", $"{instance} {port} {name}"
        | WithdrawPending targets ->
            "withdraw", String.Join(' ', targets |> Set.toList |> List.map targetText)
        | SetLevel(target, level) -> "set-level", $"{targetText target} {hexOf level}"
        | RampLevel(target, level, duration) -> "ramp-level", $"{targetText target} {hexOf level} {duration / 1L<sample>}"
        | ReplaceDefinition(DefinitionId definition, replacement) -> "replace", $"{definition} {definitionText replacement}"

    $"deliver {kind} {scheduled.Sequence} {scheduled.At / 1L<sample>} {fields}"
