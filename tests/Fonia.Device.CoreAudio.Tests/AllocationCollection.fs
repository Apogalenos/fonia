namespace Fonia.Device.CoreAudio.Tests

open Xunit

/// <summary>
/// The one collection whose tests run alone: the tests that read a thread's allocated bytes (PITFALLS T-012).
/// </summary>
[<CollectionDefinition("allocation", DisableParallelization = true)>]
type AllocationCollection() =
    class
    end
