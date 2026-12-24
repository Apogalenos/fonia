module internal Fonia.Instruments.Membrane

open System

/// <summary>A round skin before anything touches it.</summary>
type Skin =
    {
        /// The radius in metres.
        Radius: float
        /// The mass of a square metre in kilograms.
        Density: float
        /// The tension at rest in newtons a metre.
        Tension: float
        /// The stiffness against stretching in newtons a metre: Young's modulus times the thickness, over one less Poisson's ratio squared.
        Stretching: float
        /// The part of the loss that is the same for every mode, in nepers a second.
        Loss: float
        /// The part of the loss that grows with the square of the wave number, in square metres a second.
        LossByWave: float
    }

/// <summary>One mode of a round skin: its nodal diameters, its nodal circles and the zero of its Bessel function.</summary>
type SkinMode =
    {
        /// The number of nodal diameters.
        Diameters: int
        /// The number of nodal circles, the rim included.
        Circles: int
        /// The zero of the Bessel function of that order.
        Zero: float
        /// The Bessel function of the next order at the zero.
        Next: float
    }

/// <summary>What a downward recurrence carries from one order to the one below.</summary>
[<Struct>]
type private Falling =
    {
        /// The value one order above.
        Above: float
        /// The value at this order.
        Here: float
        /// The sum that scales the values, so far.
        Total: float
        /// The value at the order asked for, once it is reached.
        Kept: float
        /// The value at the order after it, once it is reached.
        After: float
    }

let private started =
    { Above = 0.0
      Here = 1.0e-200
      Total = 0.0
      Kept = 0.0
      After = 0.0 }

/// <summary>The values a recurrence carries, made smaller together when they grow too large for a float.</summary>
/// <param name="carried">The values.</param>
/// <returns>The values, in the same proportion.</returns>
let private shrunk carried =
    match abs carried.Here > 1.0e200 with
    | false -> carried
    | true ->
        { Above = carried.Above * 1.0e-200
          Here = carried.Here * 1.0e-200
          Total = carried.Total * 1.0e-200
          Kept = carried.Kept * 1.0e-200
          After = carried.After * 1.0e-200 }

/// <summary>The values a recurrence carries once those of this order are counted.</summary>
/// <param name="counted">How often the value counts in the sum that scales the values.</param>
/// <param name="order">The order asked for.</param>
/// <param name="at">This order.</param>
/// <param name="carried">The values.</param>
/// <returns>The values.</returns>
let private noted counted order at carried =
    { carried with
        Total = carried.Total + counted * carried.Here
        Kept = (match at = order with | true -> carried.Here | false -> carried.Kept)
        After = (match at = order + 1 with | true -> carried.Here | false -> carried.After) }

/// <summary>The Bessel functions of the first kind of an order and of the next one, at one argument.</summary>
/// <param name="order">The order.</param>
/// <param name="x">The argument, not below nought.</param>
/// <returns>The two values.</returns>
/// <remarks>The backward recurrence, made to sum to one by J0 + 2 J2 + 2 J4 and so on = 1 (Abramowitz and Stegun, 9.1.27, 9.1.46 and 9.12).</remarks>
let besselPair order x =
    let rec down at carried =
        let counted = match at, at % 2 with | 0, _ -> 1.0 | _, 0 -> 2.0 | _ -> 0.0
        let seen = noted counted order at carried

        match at with
        | 0 -> struct (seen.Kept / seen.Total, seen.After / seen.Total)
        | _ -> down (at - 1) (shrunk { seen with Above = seen.Here; Here = 2.0 * float at / x * seen.Here - seen.Above })

    match x < 1.0e-9, order with
    | true, 0 -> struct (1.0, 0.0)
    | true, _ -> struct (0.0, 0.0)
    | false, _ -> down (max order (int x) + 40 + int (sqrt (40.0 * max (float order) x))) started

/// <summary>A Bessel function of the first kind.</summary>
/// <param name="order">The order.</param>
/// <param name="x">The argument, not below nought.</param>
/// <returns>The value.</returns>
let bessel order x =
    let struct (value, _) = besselPair order x
    value

/// <summary>The modified Bessel functions of the first kind of an order and of the next one, each over the exponential of the argument.</summary>
/// <param name="order">The order.</param>
/// <param name="x">The argument, not below nought.</param>
/// <returns>The two values.</returns>
/// <remarks>The backward recurrence, made to scale by I0 + 2 I1 + 2 I2 and so on = exp x (Abramowitz and Stegun, 9.6.26 and 9.6.37).</remarks>
let clingingPair order x =
    let rec down at carried =
        let seen = noted (match at with | 0 -> 1.0 | _ -> 2.0) order at carried

        match at with
        | 0 -> struct (seen.Kept / seen.Total, seen.After / seen.Total)
        | _ -> down (at - 1) (shrunk { seen with Above = seen.Here; Here = seen.Above + 2.0 * float at / x * seen.Here })

    match x < 1.0e-9, order with
    | true, 0 -> struct (1.0, 0.0)
    | true, _ -> struct (0.0, 0.0)
    | false, _ -> down (order + 20 + int (1.5 * x)) started

/// <summary>The place where a function that changes sign between two bounds is nought.</summary>
/// <param name="read">The function.</param>
/// <param name="low">The lower bound.</param>
/// <param name="high">The upper bound.</param>
/// <param name="turns">The halvings left.</param>
/// <returns>The place.</returns>
[<TailCall>]
let rec crossing read low high turns =
    let middle = (low + high) / 2.0

    match turns, sign (read middle) = sign (read low) with
    | 0, _ -> middle
    | _, true -> crossing read middle high (turns - 1)
    | _, false -> crossing read low middle (turns - 1)

/// <summary>The modes of a round skin whose Bessel zeros lie under a bound, lowest first.</summary>
/// <param name="most">The bound.</param>
/// <returns>The modes.</returns>
/// <remarks>The first zero of an order lies above the order and two zeros of one order lie more than three apart, so steps of a half miss none.</remarks>
let modesUnder most =
    Array.Parallel.init (int most + 1) (fun order ->
        [| max 0.5 (float order) .. 0.5 .. most + 0.5 |]
        |> Array.map (fun x -> struct (x, bessel order x))
        |> Array.pairwise
        |> Array.filter (fun (struct (_, before), struct (_, after)) -> sign before <> sign after)
        |> Array.mapi (fun index (struct (low, _), struct (high, _)) ->
            let zero = crossing (bessel order) low high 42
            let struct (_, next) = besselPair order zero

            { Diameters = order
              Circles = index + 1
              Zero = zero
              Next = next }))
    |> Array.concat
    |> Array.filter (fun mode -> mode.Zero < most)
    |> Array.sortBy _.Zero

/// <summary>The speed of waves on a skin at rest.</summary>
/// <param name="skin">The skin.</param>
/// <returns>The speed in metres a second.</returns>
let speed skin = sqrt (skin.Tension / skin.Density)

/// <summary>The frequency of a mode in a vacuum: the closed form of the round membrane.</summary>
/// <param name="skin">The skin.</param>
/// <param name="mode">The mode.</param>
/// <returns>The frequency in hertz.</returns>
let skinHertz skin mode = mode.Zero * speed skin / (2.0 * Math.PI * skin.Radius)

/// <summary>A polyester skin with the tension that gives it its lowest frequency in a vacuum.</summary>
/// <param name="thickness">The thickness in metres.</param>
/// <param name="radius">The radius in metres.</param>
/// <param name="lowest">The frequency in hertz.</param>
/// <returns>The skin, without loss.</returns>
let polyester thickness radius lowest =
    let density = 1380.0 * thickness

    { Radius = radius
      Density = density
      Tension = density * (2.0 * Math.PI * lowest * radius / 2.404825557695773) ** 2.0
      Stretching = 3.8e9 * thickness / (1.0 - 0.38 * 0.38)
      Loss = 0.0
      LossByWave = 0.0 }

/// <summary>The mass of a mode: the density times the integral of the square of its shape.</summary>
/// <param name="skin">The skin.</param>
/// <param name="mode">The mode.</param>
/// <returns>The mass in kilograms.</returns>
let skinMass skin mode =
    let whole = skin.Density * Math.PI * skin.Radius * skin.Radius * mode.Next * mode.Next

    match mode.Diameters with
    | 0 -> whole
    | _ -> whole / 2.0

/// <summary>The height of a mode at a place, averaged over a small round contact.</summary>
/// <param name="skin">The skin.</param>
/// <param name="contact">The radius of the contact in metres.</param>
/// <param name="radius">The distance from the centre in metres.</param>
/// <param name="angle">The angle from the mode's own line.</param>
/// <param name="mode">The mode.</param>
/// <returns>The height.</returns>
/// <remarks>The mean of a mode over a disc is its height at the middle times 2 J1(k b) / (k b), k being the wave number and b the radius of the disc: the mean-value theorem of the Helmholtz equation.</remarks>
let skinHeight skin contact radius angle mode =
    let wave = mode.Zero / skin.Radius
    let spread = wave * contact

    let kept =
        match spread < 1.0e-6 with
        | true -> 1.0
        | false -> 2.0 * bessel 1 spread / spread

    kept * bessel mode.Diameters (wave * radius) * cos (float mode.Diameters * angle)

/// <summary>The volume a mode pushes aside when it moves by one metre.</summary>
/// <param name="skin">The skin.</param>
/// <param name="mode">The mode.</param>
/// <returns>The volume in cubic metres a metre; nought for a mode with nodal diameters.</returns>
let skinVolume skin mode =
    match mode.Diameters with
    | 0 -> 2.0 * Math.PI * skin.Radius * skin.Radius * mode.Next / mode.Zero
    | _ -> 0.0

let airDensity = 1.2

let airSpeed = 343.0

/// <summary>How strongly a mode is heard far away in one direction, as the volume that would radiate as much from a point.</summary>
/// <param name="skin">The skin.</param>
/// <param name="tilt">The angle from the axis of the drum.</param>
/// <param name="mode">The mode.</param>
/// <param name="hertz">The frequency at which it moves.</param>
/// <returns>The volume in cubic metres a metre.</returns>
/// <remarks>Rayleigh's integral over the mode in the far field, solved with Lommel's integral of two Bessel functions.</remarks>
let farVolume skin tilt mode hertz =
    let across = 2.0 * Math.PI * hertz / airSpeed * sin tilt * skin.Radius
    let gap = mode.Zero * mode.Zero - across * across

    match abs gap < 1.0e-3 with
    | true -> Math.PI * skin.Radius * skin.Radius * mode.Next * mode.Next
    | false -> 2.0 * Math.PI * skin.Radius * skin.Radius * mode.Zero * mode.Next * bessel mode.Diameters across / gap

/// <summary>The air that moves with a mode on one side of the skin.</summary>
/// <param name="skin">The skin.</param>
/// <param name="mode">The mode.</param>
/// <returns>The mass of a square metre in kilograms: the density of air over the wave number, for a wave slower than sound.</returns>
let airLoad skin mode = airDensity * skin.Radius / mode.Zero
