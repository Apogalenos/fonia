namespace Fonia.Flow

open System
open System.Security.Cryptography

/// <summary>
/// Why bytes are not an encoded expression.
/// </summary>
type DecodeError =
    | Truncated of at: int
    | UnknownVersion of version: byte
    | UnknownNode of tag: byte * at: int
    | UnknownEase of tag: byte * at: int
    | StepCountRefused of error: StepCountError * at: int
    | NestingTooDeep of at: int
    | TrailingBytes of at: int

module FlowEncoding =

    let version = 1uy

    let depthLimit = 4096

    /// <summary>
    /// What the decoder still has to do with a completed node.
    /// </summary>
    type private Pending =
        | SineAmplitude
        | AddFirst
        | AddSecond of Expression
        | ModulatedFlow
        | ModulatedGain of Expression
        | ScaledAmount
        | PowerOctave
        | ClampFlow of Number * Number
        | MorphWeight
        | MorphFirst of Expression
        | MorphSecond of Expression * Expression
        | SequenceLeg of uint32 * Stretch list
        | SequenceLast of Stretch list

    /// <summary>
    /// One step of the decoder's work list.
    /// </summary>
    type private DecodeStep =
        | ReadNode of int * int * Pending list
        | Deliver of Expression * int * int * Pending list
        | Finished of Expression * int

    /// <summary>
    /// The eight little-endian bytes of the bits of a number.
    /// </summary>
    /// <param name="number">The number.</param>
    /// <returns>The bytes.</returns>
    let private bytesOfNumber number =
        let bits = Number.bits number
        Array.init 8 (fun index -> byte ((bits >>> (8 * index)) &&& 0xFFUL))

    /// <summary>
    /// The four little-endian bytes of an unsigned 32-bit number.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The bytes.</returns>
    let private bytesOfCount value =
        Array.init 4 (fun index -> byte ((value >>> (8 * index)) &&& 0xFFu))

    /// <summary>
    /// The byte of a degree of a power ease.
    /// </summary>
    /// <param name="degree">The degree.</param>
    /// <returns>The byte.</returns>
    let private degreeByte degree =
        match degree with
        | Quadratic -> 0uy
        | Cubic -> 1uy
        | Quintic -> 2uy

    /// <summary>
    /// The byte of a direction of an ease.
    /// </summary>
    /// <param name="direction">The direction.</param>
    /// <returns>The byte.</returns>
    let private directionByte direction =
        match direction with
        | In -> 0uy
        | Out -> 1uy
        | InOut -> 2uy

    /// <summary>
    /// The bytes of an ease.
    /// </summary>
    /// <param name="ease">The ease.</param>
    /// <returns>The tag byte and its payload.</returns>
    let private encodeEase ease =
        match ease with
        | Linear -> [| 0uy |]
        | Steps count ->
            let (StepCount.StepCount steps) = count
            Array.append [| 1uy |] (bytesOfCount (uint32 steps))
        | Power(degree, direction) -> [| 2uy; degreeByte degree; directionByte direction |]
        | Smooth -> [| 3uy |]
        | Exponential direction -> [| 4uy; directionByte direction |]
        | Sinusoidal direction -> [| 5uy; directionByte direction |]

    /// <summary>
    /// The bytes of an expression node.
    /// </summary>
    /// <param name="expression">The expression.</param>
    /// <returns>The tag byte and its payload.</returns>
    let rec private encodeNode expression =
        match expression with
        | Constant number -> Array.append [| 0uy |] (bytesOfNumber number)
        | Move(start, finish, duration, ease) ->
            Array.concat [ [| 1uy |]; bytesOfNumber start; bytesOfNumber finish; bytesOfNumber duration; encodeEase ease ]
        | Sine(frequency, amplitude) -> Array.concat [ [| 2uy |]; encodeNode frequency; bytesOfNumber amplitude ]
        | Add(first, second) -> Array.concat [ [| 3uy |]; encodeNode first; encodeNode second ]
        | Modulated(flow, gain) -> Array.concat [ [| 4uy |]; encodeNode flow; encodeNode gain ]
        | Scaled(shape, amount) -> Array.concat [ [| 5uy |]; encodeNode shape; bytesOfNumber amount ]
        | Clamp(low, high, flow) -> Array.concat [ [| 6uy |]; bytesOfNumber low; bytesOfNumber high; encodeNode flow ]
        | Sequence(legs, last) ->
            let encodedLegs =
                legs
                |> List.map (fun leg -> Array.append (encodeNode leg.StretchFlow) (bytesOfNumber leg.StretchDuration))
                |> Array.concat

            Array.concat [ [| 7uy |]; bytesOfCount (uint32 (List.length legs)); encodedLegs; encodeNode last ]
        | Morph(weight, first, second) -> Array.concat [ [| 8uy |]; encodeNode weight; encodeNode first; encodeNode second ]
        | FromNow(target, duration, ease) ->
            Array.concat [ [| 9uy |]; bytesOfNumber target; bytesOfNumber duration; encodeEase ease ]
        | TwoToThe(exponent, octave) -> Array.concat [ [| 10uy |]; encodeNode exponent; bytesOfNumber octave ]

    /// <summary>
    /// The bytes of an expression.
    /// </summary>
    /// <param name="expression">The expression.</param>
    /// <returns>The version byte, then the node.</returns>
    let encode expression =
        Array.append [| version |] (encodeNode expression)

    /// <summary>
    /// Reads the eight little-endian bytes of a number.
    /// </summary>
    /// <param name="bytes">The bytes.</param>
    /// <param name="offset">The offset of the number.</param>
    /// <returns>The number and the offset after it, or why there are too few bytes.</returns>
    let private readNumber bytes offset =
        match Array.tryItem (offset + 7) bytes with
        | None -> Error(Truncated offset)
        | Some _ ->
            let bits =
                [ 0 .. 7 ]
                |> List.fold (fun value index -> value ||| (uint64 (Array.item (offset + index) bytes) <<< (8 * index))) 0UL

            Ok(Number.ofBits bits, offset + 8)

    /// <summary>
    /// Reads the four little-endian bytes of an unsigned 32-bit number.
    /// </summary>
    /// <param name="bytes">The bytes.</param>
    /// <param name="offset">The offset of the number.</param>
    /// <returns>The number and the offset after it, or why there are too few bytes.</returns>
    let private readCount bytes offset =
        match Array.tryItem (offset + 3) bytes with
        | None -> Error(Truncated offset)
        | Some _ ->
            let count =
                [ 0 .. 3 ]
                |> List.fold (fun value index -> value ||| (uint32 (Array.item (offset + index) bytes) <<< (8 * index))) 0u

            Ok(count, offset + 4)

    /// <summary>
    /// Reads the degree of a power ease.
    /// </summary>
    /// <param name="bytes">The bytes.</param>
    /// <param name="offset">The offset of the degree byte.</param>
    /// <returns>The degree and the offset after it, or why the bytes are not a degree.</returns>
    let private readDegree bytes offset =
        match Array.tryItem offset bytes with
        | None -> Error(Truncated offset)
        | Some 0uy -> Ok(Quadratic, offset + 1)
        | Some 1uy -> Ok(Cubic, offset + 1)
        | Some 2uy -> Ok(Quintic, offset + 1)
        | Some tag -> Error(UnknownEase(tag, offset))

    /// <summary>
    /// Reads the direction of an ease.
    /// </summary>
    /// <param name="bytes">The bytes.</param>
    /// <param name="offset">The offset of the direction byte.</param>
    /// <returns>The direction and the offset after it, or why the bytes are not a direction.</returns>
    let private readDirection bytes offset =
        match Array.tryItem offset bytes with
        | None -> Error(Truncated offset)
        | Some 0uy -> Ok(In, offset + 1)
        | Some 1uy -> Ok(Out, offset + 1)
        | Some 2uy -> Ok(InOut, offset + 1)
        | Some tag -> Error(UnknownEase(tag, offset))

    /// <summary>
    /// Reads an ease.
    /// </summary>
    /// <param name="bytes">The bytes.</param>
    /// <param name="offset">The offset of the ease tag.</param>
    /// <returns>The ease and the offset after it, or why the bytes are not an ease.</returns>
    let private readEase bytes offset =
        match Array.tryItem offset bytes with
        | None -> Error(Truncated offset)
        | Some 0uy -> Ok(Linear, offset + 1)
        | Some 1uy ->
            readCount bytes (offset + 1)
            |> Result.bind (fun (count, afterCount) ->
                StepCount.create (int count)
                |> Result.mapError (fun error -> StepCountRefused(error, offset + 1))
                |> Result.map (fun steps -> Steps steps, afterCount))
        | Some 2uy ->
            readDegree bytes (offset + 1)
            |> Result.bind (fun (degree, afterDegree) ->
                readDirection bytes afterDegree
                |> Result.map (fun (direction, afterDirection) -> Power(degree, direction), afterDirection))
        | Some 3uy -> Ok(Smooth, offset + 1)
        | Some 4uy ->
            readDirection bytes (offset + 1)
            |> Result.map (fun (direction, afterDirection) -> Exponential direction, afterDirection)
        | Some 5uy ->
            readDirection bytes (offset + 1)
            |> Result.map (fun (direction, afterDirection) -> Sinusoidal direction, afterDirection)
        | Some tag -> Error(UnknownEase(tag, offset))

    /// <summary>
    /// Reads a move from its three numbers and its ease.
    /// </summary>
    /// <param name="bytes">The bytes.</param>
    /// <param name="offset">The offset of the first number.</param>
    /// <returns>The move and the offset after it, or why the bytes are not a move.</returns>
    let private readMove bytes offset =
        readNumber bytes offset
        |> Result.bind (fun (start, afterStart) ->
            readNumber bytes afterStart
            |> Result.bind (fun (finish, afterFinish) ->
                readNumber bytes afterFinish
                |> Result.bind (fun (duration, afterDuration) ->
                    readEase bytes afterDuration
                    |> Result.map (fun (ease, afterEase) -> Move(start, finish, duration, ease), afterEase))))

    /// <summary>
    /// Reads a from-now from its two numbers and its ease.
    /// </summary>
    /// <param name="bytes">The bytes.</param>
    /// <param name="offset">The offset of the first number.</param>
    /// <returns>The from-now and the offset after it, or why the bytes are not a from-now.</returns>
    let private readFromNow bytes offset =
        readNumber bytes offset
        |> Result.bind (fun (target, afterTarget) ->
            readNumber bytes afterTarget
            |> Result.bind (fun (duration, afterDuration) ->
                readEase bytes afterDuration
                |> Result.map (fun (ease, afterEase) -> FromNow(target, duration, ease), afterEase)))

    /// <summary>
    /// Reads the two numbers that bound a clamp.
    /// </summary>
    /// <param name="bytes">The bytes.</param>
    /// <param name="offset">The offset of the low number.</param>
    /// <returns>The low and high numbers and the offset after them, or why the bytes are not two numbers.</returns>
    let private readClampBounds bytes offset =
        readNumber bytes offset
        |> Result.bind (fun (low, afterLow) ->
            readNumber bytes afterLow
            |> Result.map (fun (high, afterHigh) -> (low, high), afterHigh))

    /// <summary>
    /// The step after a count of legs has been read: the first leg, or the last flow when there are no legs.
    /// </summary>
    /// <param name="bytes">The bytes.</param>
    /// <param name="depth">The depth of the sequence's own node.</param>
    /// <param name="pending">What is waiting for the sequence.</param>
    /// <param name="counted">The count of legs and the offset after it.</param>
    /// <returns>The next step, or truncated when the bytes cannot hold that many legs.</returns>
    let private beginSequence bytes depth pending counted =
        let count, afterCount = counted
        let fits = uint64 count * 10UL + 1UL <= uint64 (Array.length bytes - afterCount)

        match fits, count with
        | false, _ -> Error(Truncated afterCount)
        | true, 0u -> Ok(ReadNode(afterCount, depth + 1, SequenceLast [] :: pending))
        | true, _ -> Ok(ReadNode(afterCount, depth + 1, SequenceLeg(count, []) :: pending))

    /// <summary>
    /// The step that reads the node whose tag byte is known.
    /// </summary>
    /// <param name="bytes">The bytes.</param>
    /// <param name="tag">The tag byte.</param>
    /// <param name="offset">The offset of the tag byte.</param>
    /// <param name="depth">The depth of the node.</param>
    /// <param name="pending">What is waiting for the node.</param>
    /// <returns>The next step, or why the bytes are not a node.</returns>
    let private readTagged bytes tag offset depth pending =
        let deliver (expression, after) = Deliver(expression, after, depth, pending)
        let descend after frame = ReadNode(after, depth + 1, frame :: pending)

        match tag with
        | 0uy -> readNumber bytes (offset + 1) |> Result.map (fun (number, after) -> deliver (Constant number, after))
        | 1uy -> readMove bytes (offset + 1) |> Result.map deliver
        | 2uy -> Ok(descend (offset + 1) SineAmplitude)
        | 3uy -> Ok(descend (offset + 1) AddFirst)
        | 4uy -> Ok(descend (offset + 1) ModulatedFlow)
        | 5uy -> Ok(descend (offset + 1) ScaledAmount)
        | 6uy ->
            readClampBounds bytes (offset + 1)
            |> Result.map (fun ((low, high), after) -> descend after (ClampFlow(low, high)))
        | 7uy -> readCount bytes (offset + 1) |> Result.bind (beginSequence bytes depth pending)
        | 8uy -> Ok(descend (offset + 1) MorphWeight)
        | 9uy -> readFromNow bytes (offset + 1) |> Result.map deliver
        | 10uy -> Ok(descend (offset + 1) PowerOctave)
        | _ -> Error(UnknownNode(tag, offset))

    /// <summary>
    /// The step that reads the node at an offset, after the depth limit and the end of the bytes are checked.
    /// </summary>
    /// <param name="bytes">The bytes.</param>
    /// <param name="offset">The offset of the node.</param>
    /// <param name="depth">The depth of the node.</param>
    /// <param name="pending">What is waiting for the node.</param>
    /// <returns>The next step, or why the bytes are not a node.</returns>
    let private readNode bytes offset depth pending =
        match depth > depthLimit, Array.tryItem offset bytes with
        | true, _ -> Error(NestingTooDeep offset)
        | false, None -> Error(Truncated offset)
        | false, Some tag -> readTagged bytes tag offset depth pending

    /// <summary>
    /// The step that gives a finished expression to the frame that was waiting for it.
    /// </summary>
    /// <param name="bytes">The bytes.</param>
    /// <param name="expression">The finished expression.</param>
    /// <param name="offset">The offset after it.</param>
    /// <param name="depth">The depth of the frame's own node, one more than the expression's.</param>
    /// <param name="frame">The frame that was waiting.</param>
    /// <param name="rest">The frames below it.</param>
    /// <returns>The next step, or why the bytes after the expression are not what the frame needs.</returns>
    let private deliverTo bytes expression offset depth frame rest =
        let finished node after = Deliver(node, after, depth - 1, rest)
        let reading next = ReadNode(offset, depth, next :: rest)

        match frame with
        | SineAmplitude ->
            readNumber bytes offset |> Result.map (fun (amplitude, after) -> finished (Sine(expression, amplitude)) after)
        | AddFirst -> Ok(reading (AddSecond expression))
        | AddSecond first -> Ok(finished (Add(first, expression)) offset)
        | ModulatedFlow -> Ok(reading (ModulatedGain expression))
        | ModulatedGain flow -> Ok(finished (Modulated(flow, expression)) offset)
        | ScaledAmount ->
            readNumber bytes offset |> Result.map (fun (amount, after) -> finished (Scaled(expression, amount)) after)
        | PowerOctave ->
            readNumber bytes offset |> Result.map (fun (octave, after) -> finished (TwoToThe(expression, octave)) after)
        | ClampFlow(low, high) -> Ok(finished (Clamp(low, high, expression)) offset)
        | MorphWeight -> Ok(reading (MorphFirst expression))
        | MorphFirst weight -> Ok(reading (MorphSecond(weight, expression)))
        | MorphSecond(weight, first) -> Ok(finished (Morph(weight, first, expression)) offset)
        | SequenceLeg(remaining, legs) ->
            readNumber bytes offset
            |> Result.map (fun (duration, afterLeg) ->
                let legsRead = { StretchFlow = expression; StretchDuration = duration } :: legs

                match remaining with
                | 1u -> ReadNode(afterLeg, depth, SequenceLast legsRead :: rest)
                | _ -> ReadNode(afterLeg, depth, SequenceLeg(remaining - 1u, legsRead) :: rest))
        | SequenceLast legs -> Ok(finished (Sequence(List.rev legs, expression)) offset)

    /// <summary>
    /// Does one step of the decoder's work list.
    /// </summary>
    /// <param name="bytes">The bytes.</param>
    /// <param name="step">The step to do.</param>
    /// <returns>The next step, or why the bytes are not an expression.</returns>
    let private advance bytes step =
        match step with
        | ReadNode(offset, depth, pending) -> readNode bytes offset depth pending
        | Deliver(expression, offset, _, []) -> Ok(Finished(expression, offset))
        | Deliver(expression, offset, depth, frame :: rest) -> deliverTo bytes expression offset depth frame rest
        | Finished _ -> Ok step

    /// <summary>
    /// Runs the decoder's work list until the expression is read or an error is found.
    /// </summary>
    /// <param name="bytes">The bytes.</param>
    /// <param name="step">The next step.</param>
    /// <returns>The expression and the offset after it, or why the bytes are not an expression.</returns>
    [<TailCall>]
    let rec private run bytes step =
        match advance bytes step with
        | Error error -> Error error
        | Ok(Finished(expression, offset)) -> Ok(expression, offset)
        | Ok next -> run bytes next

    /// <summary>
    /// The expression of some bytes, or why they are not one.
    /// </summary>
    /// <param name="bytes">The bytes.</param>
    /// <returns>The expression, never an exception.</returns>
    let decode bytes =
        match Array.tryItem 0 bytes with
        | None -> Error(Truncated 0)
        | Some first when first <> version -> Error(UnknownVersion first)
        | Some _ ->
            match run bytes (ReadNode(1, 1, [])) with
            | Error error -> Error error
            | Ok(expression, after) when after = Array.length bytes -> Ok expression
            | Ok(_, after) -> Error(TrailingBytes after)

    /// <summary>
    /// The SHA-256 of the bytes of an expression.
    /// </summary>
    /// <param name="expression">The expression.</param>
    /// <returns>Sixty-four lower-case hexadecimal digits.</returns>
    let hash expression =
        Convert.ToHexStringLower(SHA256.HashData(encode expression))
