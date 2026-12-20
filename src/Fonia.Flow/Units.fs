namespace Fonia.Flow

open Fonia.Primitives

[<Measure>]
type second

/// <summary>
/// The unit of a flow at run time, when the unit as a type has been erased: what a journal carries.
/// </summary>
type UnitKind =
    | InHertz
    | InSeconds
    | NoUnit

[<AutoOpen>]
module Units =

    /// <summary>
    /// A number of seconds.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The number as a duration.</returns>
    let seconds value = LanguagePrimitives.FloatWithMeasure<second> value

    /// <summary>
    /// A number of hertz.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The number as a frequency.</returns>
    let hertz value = LanguagePrimitives.FloatWithMeasure<hertz> value
