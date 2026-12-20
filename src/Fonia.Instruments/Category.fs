namespace Fonia.Instruments

/// <summary>
/// The six groups of the library, in the order of the table.
/// </summary>
[<RequireQualifiedAccess>]
type Group =
    | Synthesiser
    | Keyboards
    | Strings
    | Wind
    | Rhythm
    | WiderWorld

/// <summary>
/// The thirty-two categories of the library, in the order of the table.
/// </summary>
[<RequireQualifiedAccess>]
type Category =
    | Bass
    | Lead
    | Pad
    | Pluck
    | Arp
    | Chip
    | Ensemble
    | Texture
    | Piano
    | Key
    | Organ
    | Mallet
    | Bell
    | Guitar
    | ElectricGuitar
    | BassGuitar
    | Harp
    | Bowed
    | Strings
    | Brass
    | Woodwind
    | FreeReed
    | Voice
    | Drum
    | Machine
    | Cymbal
    | Percussion
    | World
    | Early
    | Orchestral
    | Transition
    | Original

module Category =

    /// <summary>
    /// The group a category belongs to.
    /// </summary>
    /// <param name="category">The category.</param>
    /// <returns>The group of the table that holds it.</returns>
    /// <example>
    /// <code>
    /// let group = Category.group Category.Machine
    /// </code>
    /// </example>
    let group category =
        match category with
        | Category.Bass
        | Category.Lead
        | Category.Pad
        | Category.Pluck
        | Category.Arp
        | Category.Chip
        | Category.Ensemble
        | Category.Texture -> Group.Synthesiser
        | Category.Piano
        | Category.Key
        | Category.Organ
        | Category.Mallet
        | Category.Bell -> Group.Keyboards
        | Category.Guitar
        | Category.ElectricGuitar
        | Category.BassGuitar
        | Category.Harp
        | Category.Bowed
        | Category.Strings -> Group.Strings
        | Category.Brass
        | Category.Woodwind
        | Category.FreeReed
        | Category.Voice -> Group.Wind
        | Category.Drum
        | Category.Machine
        | Category.Cymbal
        | Category.Percussion -> Group.Rhythm
        | Category.World
        | Category.Early
        | Category.Orchestral
        | Category.Transition
        | Category.Original -> Group.WiderWorld

    /// <summary>
    /// The name of a category, as its case is written.
    /// </summary>
    /// <param name="category">The category.</param>
    /// <returns>The case's name.</returns>
    let name category =
        match category with
        | Category.Bass -> "Bass"
        | Category.Lead -> "Lead"
        | Category.Pad -> "Pad"
        | Category.Pluck -> "Pluck"
        | Category.Arp -> "Arp"
        | Category.Chip -> "Chip"
        | Category.Ensemble -> "Ensemble"
        | Category.Texture -> "Texture"
        | Category.Piano -> "Piano"
        | Category.Key -> "Key"
        | Category.Organ -> "Organ"
        | Category.Mallet -> "Mallet"
        | Category.Bell -> "Bell"
        | Category.Guitar -> "Guitar"
        | Category.ElectricGuitar -> "ElectricGuitar"
        | Category.BassGuitar -> "BassGuitar"
        | Category.Harp -> "Harp"
        | Category.Bowed -> "Bowed"
        | Category.Strings -> "Strings"
        | Category.Brass -> "Brass"
        | Category.Woodwind -> "Woodwind"
        | Category.FreeReed -> "FreeReed"
        | Category.Voice -> "Voice"
        | Category.Drum -> "Drum"
        | Category.Machine -> "Machine"
        | Category.Cymbal -> "Cymbal"
        | Category.Percussion -> "Percussion"
        | Category.World -> "World"
        | Category.Early -> "Early"
        | Category.Orchestral -> "Orchestral"
        | Category.Transition -> "Transition"
        | Category.Original -> "Original"
