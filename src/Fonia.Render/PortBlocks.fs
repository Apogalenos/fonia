namespace Fonia.Render

open System
open Fonia.Patch

/// <summary>
/// The blocks a caller lends to a step for the parameter ports of a plan: one value for each sample, for each port.
/// </summary>
/// <remarks>
/// Lent beside the workspace and never part of it (ADR-0013 rule 1: a workspace never holds a control). The blocks are laid out by the plan: port number p, in the plan's canonical order, owns the stretch of `capacity` samples that starts at `p * capacity`. A step reads the first samples of each stretch from the offset of its inner block, so a call of any length up to the capacity is served; what the caller writes is read as it stands, every bit pattern included. A value of this type is a small struct that holds the array, so cutting a call into inner blocks allocates nothing.
/// </remarks>
[<Struct; NoEquality; NoComparison>]
type PortBlocks =
    private
        {
            /// The values of every port, one stretch after the other.
            Values: float32[]
            /// The number of ports.
            Ports: int
            /// The samples in the stretch of each port.
            Capacity: int
            /// The samples of the call already rendered, where the next inner block reads.
            Offset: int
        }

module PortBlocks =

    let none = { Values = Array.empty; Ports = 0; Capacity = 0; Offset = 0 }

    /// <summary>
    /// Blocks for a plan's ports, each sample the default of its port.
    /// </summary>
    /// <param name="capacity">The most samples a call may render with these blocks.</param>
    /// <param name="plan">The plan.</param>
    /// <returns>The blocks; a plan with no port gets blocks of no values.</returns>
    /// <remarks>
    /// With these blocks a step gives every port its default, whatever the length of the call and the inner block (`Render.run` lends them).
    /// </remarks>
    let defaults capacity plan =
        let held = max 0 capacity
        let ports = Plan.ports plan |> List.map _.PortDefault |> Array.ofList

        { Values = Array.init (Array.length ports * held) (fun position -> Array.item (position / held) ports)
          Ports = Array.length ports
          Capacity = held
          Offset = 0 }

    /// <summary>
    /// The number of ports the blocks are laid out for.
    /// </summary>
    /// <param name="blocks">The blocks.</param>
    /// <returns>The count.</returns>
    let count blocks = blocks.Ports

    /// <summary>
    /// The most samples a call may render with the blocks.
    /// </summary>
    /// <param name="blocks">The blocks.</param>
    /// <returns>The samples in the stretch of each port.</returns>
    let capacity blocks = blocks.Capacity

    /// <summary>
    /// The stretch of one port, to be written by the caller before the step.
    /// </summary>
    /// <param name="port">The port's number in the plan's canonical order.</param>
    /// <param name="blocks">The blocks.</param>
    /// <returns>The whole stretch, as many samples as the capacity; empty for a port the blocks do not have.</returns>
    let written port blocks =
        match port >= 0 && port < blocks.Ports with
        | true -> Span<float32>(blocks.Values, port * blocks.Capacity, blocks.Capacity)
        | false -> Span<float32>()

    /// <summary>
    /// The array that holds the stretch of every port, for a caller that fills a window of it by an evaluation that takes an array.
    /// </summary>
    /// <param name="blocks">The blocks.</param>
    /// <returns>The array, every port's stretch one after the other; the array itself, not a copy.</returns>
    let values blocks = blocks.Values

    /// <summary>
    /// The index in the array of `values` at which a port's stretch starts.
    /// </summary>
    /// <param name="port">The port's number in the plan's canonical order.</param>
    /// <param name="blocks">The blocks.</param>
    /// <returns>The index; the stretch runs for `capacity` elements.</returns>
    let stretchStart port blocks = port * blocks.Capacity

    /// <summary>
    /// Whether the rest of the call lies inside the stretches.
    /// </summary>
    /// <param name="samples">The samples of the call not yet rendered.</param>
    /// <param name="blocks">The blocks, advanced to where the rest starts.</param>
    /// <returns>True when there are no ports, or when the offset and the rest end within the capacity.</returns>
    let internal holds samples blocks =
        blocks.Ports = 0 || blocks.Offset + samples <= blocks.Capacity

    /// <summary>
    /// The blocks after a stretch of the call has been rendered.
    /// </summary>
    /// <param name="samples">The samples of the inner block that was rendered.</param>
    /// <param name="blocks">The blocks.</param>
    /// <returns>The blocks whose next inner block reads that many samples further on.</returns>
    let internal advance samples blocks = { blocks with Offset = blocks.Offset + samples }

    /// <summary>
    /// The values a port gives to an inner block.
    /// </summary>
    /// <param name="port">The port's number.</param>
    /// <param name="length">The samples of the inner block.</param>
    /// <param name="blocks">The blocks, advanced to the inner block.</param>
    /// <returns>The samples, to be read.</returns>
    let internal read port length blocks =
        ReadOnlySpan<float32>(blocks.Values, port * blocks.Capacity + blocks.Offset, length)
