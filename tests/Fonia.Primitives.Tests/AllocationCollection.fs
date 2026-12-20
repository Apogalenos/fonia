namespace Fonia.Primitives.Tests

open Xunit

/// <summary>
/// The collection of the tests that measure the bytes a thread allocates, defined so that they run alone, never beside another class.
/// </summary>
[<CollectionDefinition("allocation", DisableParallelization = true)>]
type AllocationCollection() = class end
