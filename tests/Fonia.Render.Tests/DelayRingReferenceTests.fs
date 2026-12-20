module Fonia.Render.Tests.DelayRingReferenceTests

open System
open Xunit
open Fonia.Render.Tests.DelayRingSupport

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by the stored file.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// Fails the test unless a render has the samples and the hash that the reference stored, and names the first sample that differs.
/// </summary>
/// <param name="name">The name of the stored render.</param>
/// <param name="rendered">The samples the engine made.</param>
let private holdsReference name rendered =
    let stored = storedRender name
    same (Array.length stored) (Array.length rendered)

    match Array.tryFindIndex (fun index -> BitConverter.SingleToUInt32Bits stored[index] <> BitConverter.SingleToUInt32Bits rendered[index]) [| 0 .. Array.length stored - 1 |] with
    | Some index -> Assert.Fail $"{name}: the first sample that differs is {index}: expected {BitConverter.SingleToUInt32Bits stored[index]:X8} but got {BitConverter.SingleToUInt32Bits rendered[index]:X8}"
    | None -> same (storedHash name) (hashOf rendered)

/// <summary>
/// The impulse response of a delay of one sample and a gain of one half is the stored one in every ring layout.
/// </summary>
[<Fact>]
let ``The impulse response of a delay of one sample and a gain of one half is the stored one in every ring layout`` () =
    for blockLength in [ 1; 2; 7; 128 ] do
        holdsReference "impulse-1-half" (feedbackLoop blockLength 1 0.5f (impulse 128) [ 1 ])

/// <summary>
/// The impulse response of a delay of three samples and a gain of three quarters is the stored one in every cut of the blocks.
/// </summary>
[<Fact>]
let ``The impulse response of a delay of three samples and a gain of three quarters is the stored one in every cut of the blocks`` () =
    for blockLength in [ 1; 2; 3; 4; 7; 128 ] do
        for cycle in [ [ 1 ]; [ 3 ]; [ 2 ]; [ 1; 2; 3 ]; [ 3; 1; 1; 2 ] ] do
            holdsReference "impulse-3-three-quarters" (feedbackLoop blockLength 3 0.75f (impulse 1000) cycle)

/// <summary>
/// The impulse response of a delay of 9600 samples and a gain of one half is the stored one in every cut of the blocks.
/// </summary>
[<Fact>]
let ``The impulse response of a delay of 9600 samples and a gain of one half is the stored one in every cut of the blocks`` () =
    for blockLength in [ 7; 128; 4096 ] do
        for cycle in [ [ 1 ]; [ 9600 ]; [ 9599 ]; [ 64 ]; [ 4096; 1; 7; 9600; 33 ]; [ 5000; 4600 ] ] do
            holdsReference "impulse-9600-half" (feedbackLoop blockLength 9600 0.5f (impulse 28801) cycle)
