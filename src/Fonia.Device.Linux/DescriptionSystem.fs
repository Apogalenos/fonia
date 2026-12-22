namespace Fonia.Device.Linux

open System
open System.IO

module DescriptionSystem =

    /// <summary>
    /// Reads a file's text, or nothing when it cannot be read.
    /// </summary>
    /// <param name="path">The file's path.</param>
    /// <returns>The text, or nothing when the read fails with an input-output or access failure.</returns>
    let private readText path =
        try
            Some(File.ReadAllText path)
        with
        | :? IOException -> None
        | :? UnauthorizedAccessException -> None

    /// <summary>
    /// Whether a file name is a codec file of an ALSA card.
    /// </summary>
    /// <param name="name">The file's name.</param>
    /// <returns>True for codec# followed by one or more digits.</returns>
    let private isCodecFile name =
        let text = string name

        match text.StartsWith("codec#", StringComparison.Ordinal) with
        | false -> false
        | true ->
            let suffix = text.Substring(6)
            suffix.Length > 0 && suffix |> Seq.forall (fun letter -> letter >= '0' && letter <= '9')

    /// <summary>
    /// The codec files of an ALSA card, read from its folder under /proc/asound.
    /// </summary>
    /// <param name="card">The card's number.</param>
    /// <returns>The codec file names in order, or none when the folder cannot be listed.</returns>
    let private codecFiles card =
        try
            Directory.EnumerateFiles $"/proc/asound/card{card}"
            |> Seq.map (fun file -> Path.GetFileName file)
            |> Seq.filter isCodecFile
            |> Seq.sort
            |> Seq.toList
        with
        | :? IOException -> []
        | :? UnauthorizedAccessException -> []

    /// <summary>
    /// Reads one codec file of an ALSA card.
    /// </summary>
    /// <param name="card">The card's number.</param>
    /// <param name="file">The codec file's name.</param>
    /// <returns>The text, or nothing when the file cannot be read.</returns>
    let private readCodec card file =
        readText $"/proc/asound/card{card}/{string file}"

    let calls =
        {
            ServerSink = PulseSystem.describeServer
            CardsText = fun () -> readText "/proc/asound/cards"
            CodecFiles = codecFiles
            ReadCodec = readCodec
        }
