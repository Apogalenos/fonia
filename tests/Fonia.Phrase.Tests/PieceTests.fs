module Fonia.Phrase.Tests.PieceTests

open System
open System.IO
open System.Security.Cryptography
open Xunit
open Fonia.Tests
open Fonia.Analysis
open Fonia.Phrase.Tests.Support

let private rateHertz = 48000

/// <summary>
/// The path of a stored file of the piece, copied beside the tests.
/// </summary>
/// <param name="name">The file's name.</param>
/// <returns>The path.</returns>
let private stored name = Path.Combine(AppContext.BaseDirectory, "piece", name)

/// <summary>
/// The folder of the repository, found by walking up from the test's own folder to the solution file.
/// </summary>
/// <returns>The folder that holds Fonia.slnx.</returns>
let private repositoryRoot () =
    AppContext.BaseDirectory
    |> Seq.unfold (fun folder -> Path.GetDirectoryName folder |> Option.ofObj |> Option.map (fun parent -> folder, parent))
    |> Seq.find (fun folder -> File.Exists(Path.Combine(folder, "Fonia.slnx")))

let private harness =
    [ ""
      "let folder = System.IO.Directory.GetCurrentDirectory()"
      ""
      "let renderedOf name phrase ="
      "    let compiled = phrase |> Phrase.tempo 124.0<bpm> |> Score.compile 48000<Hz>"
      ""
      "    match compiled |> Result.mapError (sprintf \"compile: %A\") |> Result.bind (fun found -> Score.render 1.0<s> found |> Result.mapError (sprintf \"render: %A\")) with"
      "    | Ok samples ->"
      "        let bytes = Array.zeroCreate<byte> (samples.Length * 4)"
      "        System.Buffer.BlockCopy(samples, 0, bytes, 0, bytes.Length)"
      "        System.IO.File.WriteAllBytes(System.IO.Path.Combine(folder, name + \".f32\"), bytes)"
      "        printfn \"%s %d\" name samples.Length"
      "    | Error fault -> printfn \"%s failed: %s\" name fault"
      ""
      "renderedOf \"lead\" leadPart"
      "renderedOf \"pad\" padPart"
      "renderedOf \"bass\" bassPart"
      "renderedOf \"kick\" kickPart"
      "renderedOf \"hat\" hatPart"
      "renderedOf \"mix\" piece"
      ""
      "let starts ="
      "    match Score.compile 48000<Hz> piece with"
      "    | Ok compiled ->"
      "        [ for timed in compiled.Events do"
      "              match timed.When, timed.What with"
      "              | Fonia.Engine.OnClock at, Fonia.Engine.Direct(Fonia.Engine.StartInstance(_, _, arguments)) ->"
      "                  let pitch = Map.find (Fonia.Engine.ParameterName \"pitch\") arguments"
      "                  yield sprintf \"%d %d\" (at / 1L<Fonia.Primitives.sample>) (System.BitConverter.SingleToInt32Bits pitch)"
      "              | _ -> () ]"
      "    | Error _ -> []"
      ""
      "System.IO.File.WriteAllLines(System.IO.Path.Combine(folder, \"starts.txt\"), starts)" ]

let private surfaceRun =
    lazy
        (let directory = AppContext.BaseDirectory
         let folder = Path.Combine(directory, "piece-run")

         match Directory.Exists folder with
         | true -> Directory.Delete(folder, true)
         | false -> ()

         Directory.CreateDirectory folder |> ignore
         let text = File.ReadAllText(Path.Combine(repositoryRoot (), "docs", "examples", "surface", "real", "piece.example"))

         let header =
             Directory.GetFiles(directory, "Fonia.*.dll")
             |> Array.map Path.GetFileName
             |> Array.filter (fun name -> not (name.EndsWith "Tests.dll"))
             |> Array.sort
             |> Array.map (fun name -> $"#r \"{name}\"")
             |> String.concat "\n"

         let script = Path.Combine(folder, "piece.fsx")
         File.WriteAllText(script, header + "\n" + text + "\n" + String.concat "\n" harness)

         let code, output =
             ChildRun.run "piece.fsx" "dotnet" $"fsi --quiet --lib:\"{directory}\" \"{script}\"" folder [] 600

         folder, code, output)

/// <summary>
/// The samples the piece of the surface wrote for a part.
/// </summary>
/// <param name="name">The part: lead, pad, bass, kick, hat or mix.</param>
/// <returns>The samples.</returns>
let private surfaceSamples name =
    let folder, code, output = surfaceRun.Value

    match code with
    | 0 ->
        let bytes = File.ReadAllBytes(Path.Combine(folder, name + ".f32"))
        Array.init (bytes.Length / 4) (fun index -> BitConverter.ToSingle(bytes, index * 4))
    | _ -> failwith $"the piece did not run: {output}"

/// <summary>
/// The samples of the older rendering of some parts of the piece, as the contest rendered them.
/// </summary>
/// <param name="parts">The parts to play.</param>
/// <returns>The samples.</returns>
let private olderSamples parts =
    let tune = OlderPiece.readTune (stored "piece.json")
    let gains = OlderPiece.readGains (stored "calibration.json")

    match OlderPiece.render tune gains parts with
    | Ok samples -> samples
    | Error fault -> failwith $"the older piece was refused: %A{fault}"

/// <summary>
/// The first index at which two renderings differ in bits, the shorter one being read as silence beyond its end.
/// </summary>
/// <param name="older">The older rendering.</param>
/// <param name="surface">The rendering of the surface.</param>
/// <returns>The length compared, and the first index of a difference if there is one.</returns>
let private agreement older surface =
    let length = max (Array.length older) (Array.length surface)
    let at samples index = if index < Array.length samples then samples[index] else 0.0f

    let differing =
        Seq.init length id
        |> Seq.filter (fun index -> BitConverter.SingleToInt32Bits(at older index) <> BitConverter.SingleToInt32Bits(at surface index))
        |> Seq.truncate 1
        |> Seq.toList

    length, differing

/// <summary>
/// The stored score has the notes of the piece, counted by hand from its bars: 190 of the lead, 24 of the pad (eight chords of three), 48 of the bass (six chords, eight notes), 48 of the kick (twelve bars of four) and 32 of the hat (eight bars of four).
/// </summary>
[<Fact>]
let ``the stored score has the notes of the piece, counted by hand`` () =
    let tune = OlderPiece.readTune (stored "piece.json")
    let count part = tune.Notes |> List.filter (fun note -> note.Part = part) |> List.length
    same (190, 24, 48, 48, 32) (count "lead", count "pad", count "bass", count "kick", count "hat")
    same (124.0, 16, 2.5) (tune.Bpm, tune.Bars, tune.Tail)

/// <summary>
/// The older rendering of the piece has the samples of its length: sixteen bars of four beats at 124 beats a minute and two and a half seconds of tail, at 48000 hertz.
/// </summary>
[<Fact>]
let ``the older rendering of the piece has the length of sixteen bars and its tail`` () =
    let samples = olderSamples [ "lead"; "pad"; "bass"; "kick"; "hat" ]
    same 1606452 (Array.length samples)
    same true (samples |> Array.exists (fun sample -> abs sample > 0.1f))

/// <summary>
/// Every note of the stored score starts in the piece of the surface at the sample that exact arithmetic gives and with the pitch of its note, as one list: the same notes, the same moments, nothing more.
/// </summary>
/// <remarks>
/// The expected sample of a note is its start in beats times sixty times the rate over the tempo, in decimal arithmetic of 28 digits, rounded half to even: the surface's boundary rounding, built here by hand from the stored file. The pitch is the contest's formula narrowed to single precision, as the engine narrows a start argument.
/// </remarks>
[<Fact>]
let ``every note of the stored score starts in the piece of the surface at the exact sample with its pitch`` () =
    let tune = OlderPiece.readTune (stored "piece.json")

    let expected =
        tune.Notes
        |> List.map (fun note ->
            let sample = Math.Round(decimal note.Start * 60m * decimal rateHertz / decimal tune.Bpm, MidpointRounding.ToEven)
            let pitch = BitConverter.SingleToInt32Bits(float32 (OlderPiece.hertzOfNote note.Pitch))
            $"{sample} {pitch}")
        |> List.sort

    let folder, code, output = surfaceRun.Value

    if code <> 0 then
        Assert.Fail $"the piece did not run: {output}"

    let actual = File.ReadAllLines(Path.Combine(folder, "starts.txt")) |> Array.toList |> List.sort
    same (List.length expected) (List.length actual)
    same expected actual

/// <summary>
/// The kick alone, rendered by the surface from a lifted older patch and noted for a length that outlasts it, equals the older kick alone bit for bit over the length of the older render.
/// </summary>
[<Fact>]
let ``the kick of the surface equals the older kick bit for bit`` () =
    same (1606452, []) (agreement (olderSamples [ "kick" ]) (surfaceSamples "kick"))

/// <summary>
/// The hat alone, rendered by the surface from a lifted older patch with one seed for each hit, equals the older hat alone bit for bit over the length of the older render.
/// </summary>
[<Fact>]
let ``the hat of the surface equals the older hat bit for bit`` () =
    same (1606452, []) (agreement (olderSamples [ "hat" ]) (surfaceSamples "hat"))

/// <summary>
/// The whole piece of the surface renders at least as long as the older one, and the same piece has the same sixteen bars: it is not silent anywhere the older one is sounding, by blocks of a second.
/// </summary>
[<Fact>]
let ``the whole piece of the surface covers the length of the older rendering and sounds where it sounds`` () =
    let older = olderSamples [ "lead"; "pad"; "bass"; "kick"; "hat" ]
    let surface = surfaceSamples "mix"
    same true (Array.length surface >= Array.length older)

    let peakOf samples second =
        samples |> Array.skip (second * rateHertz) |> Array.truncate rateHertz |> Array.map abs |> Array.max

    for second in 0..30 do
        same true (peakOf older second > 0.0f)
        same true (peakOf surface second > 0.0f)

/// <summary>
/// The piece of the surface keeps its own stored hash: the SHA-256 of the 32-bit samples of the mix, and of each part alone, as the engine renders them today.
/// </summary>
[<Fact>]
let ``the piece of the surface keeps its stored hashes`` () =
    let hashOf name =
        let samples = surfaceSamples name
        let bytes = Array.zeroCreate<byte> (samples.Length * 4)
        Buffer.BlockCopy(samples, 0, bytes, 0, bytes.Length)
        $"{name} {samples.Length} {Convert.ToHexString(SHA256.HashData bytes).ToLowerInvariant()}"

    let actual = [ "lead"; "pad"; "bass"; "kick"; "hat"; "mix" ] |> List.map hashOf
    let storedLines = File.ReadAllLines(stored "piece-hashes.txt") |> Array.toList
    same storedLines actual

/// <summary>
/// The root mean square of samples.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The root mean square, in double precision.</returns>
let private rms samples =
    sqrt ((samples |> Array.sumBy (fun sample -> float sample * float sample)) / float (Array.length samples))

/// <summary>
/// The line that says how far two renderings of a part are from each other: their lengths, their levels, the largest difference of a sample, the level of the difference against the level of the older rendering, the correlation and the count of samples equal in bits.
/// </summary>
/// <param name="name">The part.</param>
/// <param name="older">The older rendering.</param>
/// <param name="surface">The rendering of the surface.</param>
/// <returns>The line of text.</returns>
let private measured name older surface =
    let length = max (Array.length older) (Array.length surface)
    let at samples index = if index < Array.length samples then samples[index] else 0.0f
    let first = Array.init length (at older)
    let second = Array.init length (at surface)
    let difference = Array.map2 (-) second first
    let dot = Array.fold2 (fun total a b -> total + float a * float b) 0.0 first second
    let correlation = dot / (rms first * rms second * float length)

    let equal =
        Array.fold2 (fun count a b -> if BitConverter.SingleToInt32Bits a = BitConverter.SingleToInt32Bits b then count + 1 else count) 0 first second

    let peak samples = samples |> Array.map (abs >> float) |> Array.max
    let decibels ratio = 20.0 * log10 ratio

    $"{name}: samples older {Array.length older} surface {Array.length surface}; rms older {rms first:G6} surface {rms second:G6} ({decibels (rms second / rms first):F3} dB); peak older {peak first:F5} surface {peak second:F5}; largest difference {peak difference:G5}; rms of the difference against rms older {rms difference / rms first:F4} ({decibels (rms difference / rms first):F2} dB); correlation {correlation:F4}; samples equal in bits {equal} of {length}"

/// <summary>
/// The level in decibels of the energy of each octave band, from 63 hertz to 16 kilohertz, in each frame of 4096 samples without overlap, for a signal at 48000 hertz.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>For each frame, the levels of the eight bands, in decibels of the sum of squared magnitudes.</returns>
let private bandLevels samples =
    let edges = [ 63; 125; 250; 500; 1000; 2000; 4000; 8000; 16000 ]

    match PointCount.create 4096, Hop.create 4096 with
    | Ok size, Ok hop ->
        Spectrogram.magnitudes size hop (Array.map float samples)
        |> Array.map (fun frame ->
            edges
            |> List.pairwise
            |> List.map (fun (low, high) ->
                let first = int (ceil (float low * 4096.0 / float rateHertz))
                let last = int (ceil (float high * 4096.0 / float rateHertz)) - 1
                let energy = seq { first..last } |> Seq.sumBy (fun bin -> frame[bin] * frame[bin])
                10.0 * log10 (energy + 1e-30)))
    | Error fault, _ -> failwith $"{fault}"
    | _, Error fault -> failwith $"{fault}"

/// <summary>
/// How far the spectral envelopes of two renderings are, in decibels: for each octave band, the mean of the signed difference and the mean of its absolute value over the frames in which the older band is within sixty decibels of its own loudest frame, the surface minus the older.
/// </summary>
/// <param name="older">The older rendering.</param>
/// <param name="surface">The rendering of the surface.</param>
/// <returns>One text for each band, with its frequencies, the count of frames used, the mean signed and the mean absolute difference.</returns>
let private envelopes older surface =
    let first = bandLevels older
    let second = bandLevels surface
    let frames = min (Array.length first) (Array.length second)

    [ for band, name in List.indexed [ "63-125"; "125-250"; "250-500"; "500-1k"; "1k-2k"; "2k-4k"; "4k-8k"; "8k-16k" ] ->
          let loudest = first |> Array.map (List.item band) |> Array.max

          let used =
              [ for frame in 0 .. frames - 1 do
                    let reference = List.item band first[frame]

                    if reference > loudest - 60.0 then
                        yield List.item band second[frame] - reference ]

          match used with
          | [] -> $"{name} Hz: no frame"
          | many ->
              $"{name} Hz: {List.length many} frames, mean {List.average many:F2} dB, mean absolute {many |> List.averageBy abs:F2} dB" ]

/// <summary>
/// The differences between the two renderings of every part and of the whole are measured and written beside the samples.
/// </summary>
[<Fact>]
let ``the differences between the two renderings of each part are measured and written down`` () =
    let folder, _, _ = surfaceRun.Value

    let lines =
        [ for name, parts in
              [ "kick", [ "kick" ]
                "hat", [ "hat" ]
                "lead", [ "lead" ]
                "pad", [ "pad" ]
                "bass", [ "bass" ]
                "mix", [ "lead"; "pad"; "bass"; "kick"; "hat" ] ] ->
              measured name (olderSamples parts) (surfaceSamples name) ]

    let spectral =
        [ for name, parts in
              [ "lead", [ "lead" ]
                "pad", [ "pad" ]
                "bass", [ "bass" ]
                "mix", [ "lead"; "pad"; "bass"; "kick"; "hat" ] ] ->
              $"{name} spectral envelope, surface minus older: " + String.concat "; " (envelopes (olderSamples parts) (surfaceSamples name)) ]

    File.WriteAllLines(Path.Combine(folder, "measures.txt"), lines @ spectral)
    same 6 (List.length lines)
