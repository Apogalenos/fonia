module Fonia.Output.Tests.RequestPropertyTests

open FsCheck
open FsCheck.FSharp
open FsCheck.Xunit
open Fonia.Output

let private destinations =
    [
        {
            RatesOffered = RatesUpTo 536870911
            NaturalRate = 48000
            ChannelsOffered = 2
            NaturalChannels = 1
            EncodingsOffered = [ FloatingPoint32; Integer16; Integer24Packed; Integer24In32; Integer32 ]
            NaturalEncoding = FloatingPoint32
        }
        {
            RatesOffered = OnlyRate 44100
            NaturalRate = 44100
            ChannelsOffered = 2
            NaturalChannels = 2
            EncodingsOffered = [ FloatingPoint32; Integer16 ]
            NaturalEncoding = FloatingPoint32
        }
        {
            RatesOffered = OnlyRate 96000
            NaturalRate = 96000
            ChannelsOffered = 1
            NaturalChannels = 1
            EncodingsOffered = [ Integer24Packed; Integer32 ]
            NaturalEncoding = Integer24Packed
        }
    ]

let private rateRequests =
    Gen.oneof
        [
            Gen.constant RateAutomatic
            Gen.elements [ 0; -1; 1; 8000; 44100; 48000; 96000; 192000; 536870911; 536870912; System.Int32.MaxValue ] |> Gen.map RateOf
        ]

let private channelRequests =
    Gen.oneof [ Gen.constant ChannelsAutomatic; Gen.elements [ -1; 0; 1; 2; 3; 8 ] |> Gen.map ChannelsOf ]

let private encodingRequests =
    Gen.oneof
        [
            Gen.constant EncodingAutomatic
            Gen.elements [ FloatingPoint32; Integer16; Integer24Packed; Integer24In32; Integer32 ] |> Gen.map EncodingOf
        ]

let private requests =
    gen {
        let! rate = rateRequests
        let! channels = channelRequests
        let! encoding = encodingRequests
        let! dither = Gen.elements [ DitherAutomatic; DitherNone; DitherTriangular ]
        let! seed = Gen.elements [ 0UL; 7UL; System.UInt64.MaxValue ]

        return
            {
                AskedRate = rate
                AskedChannels = channels
                AskedEncoding = encoding
                AskedDither = dither
                AskedAhead = AheadAutomatic
                SpecificationSeed = seed
            }
    }

/// <summary>
/// The request that asks for exactly what a grant gave.
/// </summary>
/// <param name="seed">The specification's seed.</param>
/// <param name="grant">The grant.</param>
/// <returns>The request.</returns>
let private askingExactly seed grant =
    {
        AskedRate = RateOf grant.GrantedRate
        AskedChannels = ChannelsOf grant.GrantedChannels
        AskedEncoding = EncodingOf grant.GrantedEncoding
        AskedDither =
            match grant.GrantedDither with
            | Undithered -> DitherNone
            | TriangularFrom _ -> DitherTriangular
        AskedAhead = AheadAutomatic
        SpecificationSeed = seed
    }

/// <summary>
/// Whether a grant is something the destination offers.
/// </summary>
/// <param name="destination">The destination.</param>
/// <param name="grant">The grant.</param>
/// <returns>True when its rate, channels and encoding are offered.</returns>
let private offered destination grant =
    let rateOffered =
        match destination.RatesOffered with
        | RatesUpTo maximum -> grant.GrantedRate >= 1 && grant.GrantedRate <= maximum
        | OnlyRate hertz -> grant.GrantedRate = hertz

    rateOffered
    && grant.GrantedChannels <= destination.ChannelsOffered
    && List.contains grant.GrantedEncoding destination.EncodingsOffered

/// <summary>
/// Every grant, for any request at any of three destinations, is something the destination offers, a triangular dither is never granted on float32,
/// and asking for exactly what was granted is granted the same with no reason (rule R5).
/// </summary>
[<Property>]
let ``a grant is always offered and asking for it again changes nothing`` () =
    Prop.forAll (Arb.fromGen requests) (fun request ->
        destinations
        |> List.forall (fun destination ->
            let grant = Request.grant request destination
            let again = Request.grant (askingExactly request.SpecificationSeed grant) destination

            offered destination grant
            && (grant.GrantedEncoding <> FloatingPoint32 || grant.GrantedDither = Undithered)
            && again = { grant with
                            RateDifference = None
                            ChannelDifference = None
                            EncodingDifference = None
                            DitherDifference = None }))
