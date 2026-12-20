namespace Fonia

/// <summary>
/// Hertz, the unit of a frequency: the engine's own `hertz`.
/// </summary>
[<Measure>]
type Hz = Fonia.Primitives.hertz

/// <summary>
/// Seconds, the unit of a duration: the flow's own `second`.
/// </summary>
[<Measure>]
type s = Fonia.Flow.second

/// <summary>
/// Metres, the unit of a distance: the place's own `metre`.
/// </summary>
[<Measure>]
type m = Fonia.Place.metre

[<Measure>]
type cent

[<Measure>]
type dB

[<Measure>]
type ms

[<Measure>]
type beat

[<Measure>]
type bar

[<Measure>]
type bpm
