namespace Fonia.Device.Android

open Fonia.Output

module Codes =

    /// <summary>
    /// The number of the library's sample format for an encoding, as the NDK's header gives it.
    /// </summary>
    /// <param name="encoding">The encoding.</param>
    /// <returns>The format's number, or nothing for an encoding the library has no format for.</returns>
    let formatOf encoding =
        match encoding with
        | Integer16 -> Some 1
        | FloatingPoint32 -> Some 2
        | Integer24Packed -> Some 3
        | Integer32 -> Some 4
        | Integer24In32 -> None

    /// <summary>
    /// The encoding of a number of the library's sample formats.
    /// </summary>
    /// <param name="format">The format's number.</param>
    /// <returns>The encoding, or nothing for a format the library has no encoding for.</returns>
    let encodingOf format =
        match format with
        | 1 -> Some Integer16
        | 2 -> Some FloatingPoint32
        | 3 -> Some Integer24Packed
        | 4 -> Some Integer32
        | _ -> None

    /// <summary>
    /// The number of a performance mode.
    /// </summary>
    /// <param name="performance">The mode.</param>
    /// <returns>The number.</returns>
    let performanceCode performance =
        match performance with
        | PerformanceNone -> 10
        | PowerSaving -> 11
        | LowLatency -> 12

    /// <summary>
    /// The performance mode of a number the library reports.
    /// </summary>
    /// <param name="code">The number.</param>
    /// <returns>The mode; a number the header does not give is read as none.</returns>
    let performanceOf code =
        match code with
        | 11 -> PowerSaving
        | 12 -> LowLatency
        | _ -> PerformanceNone

    /// <summary>
    /// The sharing mode of a number the library reports.
    /// </summary>
    /// <param name="code">The number.</param>
    /// <returns>The mode; a number the header does not give is read as shared.</returns>
    let sharingOf code =
        match code with
        | 0 -> Exclusive
        | _ -> Shared

    /// <summary>
    /// What the library is asked for the rate, the channels and the format: zero is the system's own choice.
    /// </summary>
    /// <param name="ask">What the backend asks.</param>
    /// <returns>The rate, the channel count, the format number and the performance number; an encoding the library has no format for is asked as the system's own.</returns>
    let asked ask =
        let rate =
            match ask.AskRate with
            | RateAutomatic -> 0
            | RateOf hertz -> hertz

        let channels =
            match ask.AskChannels with
            | ChannelsAutomatic -> 0
            | ChannelsOf count -> count

        let format =
            match ask.AskEncoding with
            | EncodingAutomatic -> 0
            | EncodingOf encoding -> Option.defaultValue 0 (formatOf encoding)

        struct (rate, channels, format, performanceCode ask.AskPerformance)
