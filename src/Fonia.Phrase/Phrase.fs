namespace Fonia

open Fonia.Music

/// <summary>
/// Why a phrase is not compiled; every fault found is reported together.
/// </summary>
/// <remarks>
/// A hit whose length in seconds cannot be a number of samples is refused as a sample beyond the range.
/// </remarks>
[<RequireQualifiedAccess>]
type PhraseFault =
    | TempoMissing
    | TempoConflict of tempos: float<bpm> list
    | TempoRefused of fault: TimeFault
    | PositionRefused of fault: TimeFault
    | LengthRefused of fault: TimeFault
    | RepeatBelowZero of times: int
    | RateRefused of fault: TimeFault
    | SampleRefused of fault: TimeFault
    | SoundRefused of sound: Sound * faults: SoundFault list
    | DefinitionsRefused of faults: Fonia.Engine.DefinitionFault list
    | PortMissing of sound: Sound * port: string * has: string list
    | PortOfAnotherRole of sound: Sound * port: string * wanted: Fonia.Patch.Role * has: Fonia.Patch.Role
    | ValueRefused of sound: Sound * port: string * value: float * violation: Fonia.Patch.Violation
    | HitWithoutEnvelope of sound: Sound
    | StepRefused of beat: float<beat> * fault: TimeFault
    | StepOutside of beat: float<beat> * length: Beats
    | StepMoveRefused of beat: float<beat> * faults: FlowFault list
    | StepPlanRefused of beat: float<beat> * fault: Fonia.Flow.PlanError
    | UnmodulateOfNothing of beat: float<beat> * port: string * layer: ModulationName
    | LayerKindDiffers of beat: float<beat> * port: string * layer: ModulationName
    | EffectNotABus of effect: Sound
    | EffectNeverDecays of effect: Sound

/// <summary>
/// The value a port is set to for a note: what the value is for, and the number with its unit erased.
/// </summary>
type Setting =
    {
        /// What the value is for, which the port of the sound must agree with.
        SettingRole: Fonia.Patch.Role
        /// The value as written, its unit erased.
        SettingValue: float
    }

/// <summary>
/// Music as data: notes and hits on sounds, put after one another, together, shifted and repeated, with a tempo.
/// </summary>
/// <remarks>
/// The representation is private: the makers of the module `Phrase` keep `after` and `together` flat, without empty parts and without a list of one, so that equal music built the same way is equal by `=`.
/// A phrase holds no function. Lengths and shifts are carried as written and checked once, when the phrase is compiled.
/// </remarks>
type Phrase =
    private
    | Silent
    | Played of sound: Sound * note: Note * length: float<beat> * settings: Map<string, Setting>
    | Struck of sound: Sound * note: Note * settings: Map<string, Setting>
    | After of parts: Phrase list
    | Together of parts: Phrase list
    | Shifted of by: float<beat> * part: Phrase
    | Repeated of times: int * part: Phrase
    | Paced of tempo: float<bpm> * part: Phrase
    | Steered of part: Phrase * steps: (float<beat> * Act) list
    | Routed of effect: Sound * part: Phrase

/// <summary>
/// What a scope of a phrase does to the notes inside it.
/// </summary>
type internal ScopeKind =
    | Routing of effect: Sound
    | Steering of steps: (float<beat> * Beats * Act) list

/// <summary>
/// A part of a phrase that steers or routes the notes inside it, with where it starts and how long it is, in exact beats from the start of the phrase read.
/// </summary>
type internal Scope =
    {
        /// The place of the scope in the phrase as a path of the steps taken down from the root; two scopes are the same one when their paths are.
        ScopePath: int list
        /// The exact start of the part in beats.
        ScopeOrigin: Beats
        /// The exact length of the part in beats.
        ScopeReach: Beats
        /// What the scope does.
        ScopeKind: ScopeKind
    }

/// <summary>
/// A note or a hit as the phrase says it sounds, with its exact start in beats from the start of the phrase read.
/// </summary>
type internal Reading =
    {
        /// The sound that plays it.
        NoteSound: Sound
        /// The note, which gives the pitch.
        NoteName: Note
        /// The exact start in beats.
        NoteStart: Beats
        /// The exact length in beats, none for a hit.
        NoteLength: Beats option
        /// The settings of ports for this note.
        NoteSettings: Map<string, Setting>
        /// The scopes the note is inside, the outermost first.
        NoteScopes: Scope list
    }

/// <summary>
/// What reading a phrase gives: its notes in the order written, its length, its tempos and the faults of what was written.
/// </summary>
type internal Unfolded =
    {
        /// The notes and hits in the order the phrase is read.
        Notes: Reading list
        /// The exact length of the phrase in beats.
        Reach: Beats
        /// The tempos stated, in the order the phrase is read.
        Tempos: float<bpm> list
        /// The faults of lengths, shifts and counts, in the order the phrase is read.
        Faults: PhraseFault list
    }

module internal Layout =

    let private nothing =
        { Notes = []
          Reach = Beats.zero
          Tempos = []
          Faults = [] }

    /// <summary>
    /// A number of beats written, or nothing and the fault.
    /// </summary>
    /// <param name="refuse">Makes the fault of a refused number.</param>
    /// <param name="made">The result of making the beats.</param>
    /// <returns>The beats and no fault, or zero beats and the fault.</returns>
    let private beatsOr refuse made =
        match made with
        | Ok beats -> beats, []
        | Error fault -> Beats.zero, [ refuse fault ]

    /// <summary>
    /// The notes of a reading moved later by a number of beats.
    /// </summary>
    /// <param name="offset">The exact beats.</param>
    /// <param name="unfolded">The reading.</param>
    /// <returns>The reading with every start moved.</returns>
    let private moved offset unfolded =
        { unfolded with
            Notes =
                unfolded.Notes
                |> List.map (fun reading ->
                    { reading with
                        NoteStart = Beats.add offset reading.NoteStart
                        NoteScopes =
                            reading.NoteScopes
                            |> List.map (fun scope -> { scope with ScopeOrigin = Beats.add offset scope.ScopeOrigin }) }) }

    /// <summary>
    /// The notes of a reading with one more step on the path of each scope they are inside.
    /// </summary>
    /// <param name="step">The step taken down from the node above: the place of the part among its siblings.</param>
    /// <param name="unfolded">The reading.</param>
    /// <returns>The reading with the paths of its scopes lengthened at their front.</returns>
    let private tagged step unfolded =
        { unfolded with
            Notes =
                unfolded.Notes
                |> List.map (fun reading ->
                    { reading with
                        NoteScopes =
                            reading.NoteScopes
                            |> List.map (fun scope -> { scope with ScopePath = step :: scope.ScopePath }) }) }

    /// <summary>
    /// The notes of a reading inside a new scope, which is outside every scope they were in.
    /// </summary>
    /// <param name="kind">What the scope does.</param>
    /// <param name="unfolded">The reading of the part.</param>
    /// <returns>The reading whose notes have the scope first, and whose other scopes have a longer path so that none is the new one.</returns>
    let private scoped kind unfolded =
        let scope =
            { ScopePath = []
              ScopeOrigin = Beats.zero
              ScopeReach = unfolded.Reach
              ScopeKind = kind }

        let inner = tagged 0 unfolded

        { inner with Notes = inner.Notes |> List.map (fun reading -> { reading with NoteScopes = scope :: reading.NoteScopes }) }

    /// <summary>
    /// The longer of two lengths.
    /// </summary>
    /// <param name="first">The first length.</param>
    /// <param name="second">The second length.</param>
    /// <returns>The first when it is not shorter than the second, else the second.</returns>
    let private longer first second =
        match Beats.compare first second >= 0 with
        | true -> first
        | false -> second

    /// <summary>
    /// Reads parts one after another: each starts where the ones before it end.
    /// </summary>
    /// <param name="read">Reads one part.</param>
    /// <param name="parts">The parts.</param>
    /// <returns>The readings joined, the length their sum.</returns>
    let private sequenced read parts =
        parts
        |> List.indexed
        |> List.fold
            (fun joined (position, part) ->
                let each = read part |> tagged position
                let placed = moved joined.Reach each

                { Notes = joined.Notes @ placed.Notes
                  Reach = Beats.add joined.Reach each.Reach
                  Tempos = joined.Tempos @ each.Tempos
                  Faults = joined.Faults @ each.Faults })
            nothing

    /// <summary>
    /// The exact beat of a step of a steering and its act, or the fault of the beat.
    /// </summary>
    /// <param name="reach">The exact length of the steered part in beats.</param>
    /// <param name="beat">The beat as written.</param>
    /// <param name="act">The act.</param>
    /// <returns>The beat as written, the exact position and the act, or the fault: a beat that is not a position, or beyond the end of the part.</returns>
    let private placedStep reach (beat, act) =
        match Beats.position beat with
        | Error fault -> Error(PhraseFault.StepRefused(beat, fault))
        | Ok exact ->
            match Beats.compare exact reach > 0 with
            | true -> Error(PhraseFault.StepOutside(beat, reach))
            | false -> Ok(beat, exact, act)

    /// <summary>
    /// Reads a phrase.
    /// </summary>
    /// <param name="phrase">The phrase.</param>
    /// <returns>Its notes with exact starts, its length, its tempos and every fault found.</returns>
    let rec unfold phrase =
        match phrase with
        | Silent -> nothing
        | Played(sound, note, length, settings) ->
            let beats, faults = Beats.length length |> beatsOr PhraseFault.LengthRefused

            { Notes =
                [ { NoteSound = sound
                    NoteName = note
                    NoteStart = Beats.zero
                    NoteLength = Some beats
                    NoteSettings = settings
                    NoteScopes = [] } ]
              Reach = beats
              Tempos = []
              Faults = faults }
        | Struck(sound, note, settings) ->
            { nothing with
                Notes =
                    [ { NoteSound = sound
                        NoteName = note
                        NoteStart = Beats.zero
                        NoteLength = None
                        NoteSettings = settings
                        NoteScopes = [] } ] }
        | After parts -> sequenced unfold parts
        | Together parts ->
            parts
            |> List.mapi (fun position part -> unfold part |> tagged position)
            |> List.fold
                (fun joined each ->
                    { Notes = joined.Notes @ each.Notes
                      Reach = longer joined.Reach each.Reach
                      Tempos = joined.Tempos @ each.Tempos
                      Faults = joined.Faults @ each.Faults })
                nothing
        | Shifted(by, part) ->
            let offset, faults = Beats.position by |> beatsOr PhraseFault.PositionRefused
            let inner = moved offset (unfold part)

            { inner with
                Reach = Beats.add offset inner.Reach
                Faults = faults @ inner.Faults }
        | Repeated(times, part) ->
            let each = unfold part
            let copies = List.replicate (max times 0) part
            let joined = sequenced (fun _ -> each) copies

            { joined with
                Tempos = each.Tempos
                Faults =
                    (match times < 0 with
                     | true -> [ PhraseFault.RepeatBelowZero times ]
                     | false -> [])
                    @ each.Faults }
        | Paced(tempo, part) ->
            let inner = unfold part
            { inner with Tempos = tempo :: inner.Tempos }
        | Steered(part, steps) ->
            let inner = unfold part
            let placed = steps |> List.map (placedStep inner.Reach)

            let kept =
                placed
                |> List.choose (fun result ->
                    match result with
                    | Ok step -> Some step
                    | Error _ -> None)

            let refused =
                placed
                |> List.collect (fun result ->
                    match result with
                    | Ok _ -> []
                    | Error fault -> [ fault ])

            { scoped (Steering kept) inner with Faults = inner.Faults @ refused }
        | Routed(effect, part) -> scoped (Routing effect) (unfold part)

module Phrase =

    let empty = Silent

    /// <summary>
    /// The phrase of the parts left once nested and empty ones are gone.
    /// </summary>
    /// <param name="make">Makes the phrase of two parts or more.</param>
    /// <param name="parts">The parts, already flattened.</param>
    /// <returns>The empty phrase for none, the part itself for one, else the phrase of them all.</returns>
    let private flattened make parts =
        match parts with
        | [] -> Silent
        | [ only ] -> only
        | many -> make many

    /// <summary>
    /// A note on a sound, for a length in beats.
    /// </summary>
    /// <param name="sound">The sound that plays it, which must have the pitch port.</param>
    /// <param name="note">The note.</param>
    /// <param name="length">The length in beats, checked when the phrase is compiled.</param>
    /// <returns>The phrase of the one note; its length is the length given.</returns>
    /// <example>
    /// <code>
    /// let tone = Synth.saw Port.pitch
    /// let phrase = Phrase.note tone A4 1.0&lt;beat&gt;
    /// </code>
    /// </example>
    let note sound note length = Played(sound, note, length, Map.empty)

    /// <summary>
    /// A note struck on a sound and left to ring out: it has no length in beats.
    /// </summary>
    /// <param name="sound">The sound that plays it, which must have the pitch port and an envelope.</param>
    /// <param name="note">The note.</param>
    /// <returns>The phrase of the one hit, which takes no room in beats.</returns>
    /// <remarks>
    /// A hit is released when the envelope's attack and decay are over, and then fades by the envelope's release; so it lasts as long as its sound says, whatever the tempo.
    /// </remarks>
    /// <example>
    /// <code>
    /// let tone = Synth.sine Port.pitch |> Synth.envelope Envelope.pluck
    /// let phrase = Phrase.hit tone C1
    /// </code>
    /// </example>
    let hit sound note = Struck(sound, note, Map.empty)

    /// <summary>
    /// Sets a port for every note and hit of a phrase.
    /// </summary>
    /// <param name="port">The port.</param>
    /// <param name="value">The value, in the port's unit.</param>
    /// <param name="phrase">The phrase.</param>
    /// <returns>The phrase with the port set for each of its notes; a later setting of the same port replaces an earlier one; the length does not change.</returns>
    /// <example>
    /// <code>
    /// let tone = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 0.8)
    /// let phrase = Phrase.note tone A4 1.0&lt;beat&gt; |> Phrase.setting Port.cutoff 800.0&lt;Hz&gt;
    /// </code>
    /// </example>
    let setting port value phrase =
        let { Name = name
              Role = role
              Default = written } =
            { port with Default = value }

        let entry =
            { SettingRole = role
              SettingValue = float written }

        let rec apply part =
            match part with
            | Silent -> Silent
            | Played(sound, note, length, settings) -> Played(sound, note, length, Map.add name entry settings)
            | Struck(sound, note, settings) -> Struck(sound, note, Map.add name entry settings)
            | After parts -> After(List.map apply parts)
            | Together parts -> Together(List.map apply parts)
            | Shifted(by, inner) -> Shifted(by, apply inner)
            | Repeated(times, inner) -> Repeated(times, apply inner)
            | Paced(tempo, inner) -> Paced(tempo, apply inner)
            | Steered(inner, steps) -> Steered(apply inner, steps)
            | Routed(effect, inner) -> Routed(effect, apply inner)

        apply phrase

    /// <summary>
    /// Puts phrases one after another.
    /// </summary>
    /// <param name="phrases">The phrases, the first one first.</param>
    /// <returns>The phrase in which each part starts where the ones before it end; nested ones are flattened and empty ones dropped, so it is associative and the empty phrase is its identity.</returns>
    /// <example>
    /// <code>
    /// let tone = Synth.saw Port.pitch
    /// let phrase = [ Phrase.note tone A4 1.0&lt;beat&gt;; Phrase.note tone C5 1.0&lt;beat&gt; ] |> Phrase.after
    /// </code>
    /// </example>
    let after phrases =
        phrases
        |> List.collect (fun part ->
            match part with
            | Silent -> []
            | After inner -> inner
            | Played _
            | Struck _
            | Together _
            | Shifted _
            | Repeated _
            | Paced _
            | Steered _
            | Routed _ -> [ part ])
        |> flattened After

    /// <summary>
    /// Puts phrases together: all start at the same moment.
    /// </summary>
    /// <param name="phrases">The phrases.</param>
    /// <returns>The phrase of all of them at once, as long as the longest; nested ones are flattened and empty ones dropped.</returns>
    /// <example>
    /// <code>
    /// let tone = Synth.saw Port.pitch
    /// let phrase = [ Phrase.note tone A4 1.0&lt;beat&gt;; Phrase.note tone C5 2.0&lt;beat&gt; ] |> Phrase.together
    /// </code>
    /// </example>
    let together phrases =
        phrases
        |> List.collect (fun part ->
            match part with
            | Silent -> []
            | Together inner -> inner
            | Played _
            | Struck _
            | After _
            | Shifted _
            | Repeated _
            | Paced _
            | Steered _
            | Routed _ -> [ part ])
        |> flattened Together

    /// <summary>
    /// Starts a phrase later.
    /// </summary>
    /// <param name="beats">The beats it is moved later by, checked when the phrase is compiled.</param>
    /// <param name="phrase">The phrase.</param>
    /// <returns>The phrase moved; its length is the beats plus its own, and two shifts add exactly.</returns>
    /// <example>
    /// <code>
    /// let tone = Synth.saw Port.pitch
    /// let phrase = Phrase.note tone A4 1.0&lt;beat&gt; |> Phrase.shift 2.0&lt;beat&gt;
    /// </code>
    /// </example>
    let shift beats phrase = Shifted(beats, phrase)

    /// <summary>
    /// A length of silence.
    /// </summary>
    /// <param name="beats">The beats.</param>
    /// <returns>The phrase of nothing, as long as the beats: an empty phrase shifted.</returns>
    /// <example>
    /// <code>
    /// let tone = Synth.saw Port.pitch
    /// let phrase = [ Phrase.note tone A4 1.0&lt;beat&gt;; Phrase.rest 1.0&lt;beat&gt;; Phrase.note tone C5 1.0&lt;beat&gt; ] |> Phrase.after
    /// </code>
    /// </example>
    let rest beats = Shifted(beats, Silent)

    /// <summary>
    /// Repeats a phrase a stated number of times, one copy after another.
    /// </summary>
    /// <param name="times">How many copies; none is the empty phrase's sound, and a number below none is a fault when the phrase is compiled.</param>
    /// <param name="phrase">The phrase.</param>
    /// <returns>The phrase repeated; its length is the count times its own.</returns>
    /// <example>
    /// <code>
    /// let tone = Synth.saw Port.pitch
    /// let phrase = Phrase.note tone A4 1.0&lt;beat&gt; |> Phrase.repeat 4
    /// </code>
    /// </example>
    let repeat times phrase = Repeated(times, phrase)

    /// <summary>
    /// Gives a phrase its tempo.
    /// </summary>
    /// <param name="bpm">The beats a minute, checked when the phrase is compiled.</param>
    /// <param name="phrase">The phrase.</param>
    /// <returns>The phrase with its tempo; a phrase to be compiled has exactly one tempo, however many times it is stated.</returns>
    /// <example>
    /// <code>
    /// let tone = Synth.saw Port.pitch
    /// let phrase = Phrase.note tone A4 1.0&lt;beat&gt; |> Phrase.tempo 124.0&lt;bpm&gt;
    /// </code>
    /// </example>
    let tempo bpm phrase = Paced(bpm, phrase)

    /// <summary>
    /// Steers a phrase: acts at beats of the phrase, each reaching every note that sounds at its beat.
    /// </summary>
    /// <param name="steps">Each act with the beat it happens at, counted from the start of the phrase, with the beat first.</param>
    /// <param name="phrase">The phrase.</param>
    /// <returns>The phrase steered; its length does not change, and with no acts it is the phrase itself.</returns>
    /// <remarks>
    /// An act reaches every instance of the phrase that sounds at the sample its beat falls on under the tempo, from the sample it begins to the one it is released at; at a sample where a note begins the act follows its start. An act then stands: a note of the part that begins later inherits the last act of its port, and of its layer for a named layer, at the note's own start, before the acts of that sample, until a removal; a note that begins exactly on an act's beat receives it once. A layer starts at each note's own start: one voice, one modulator, so two notes of the part that overlap do not share the modulator's phase. A move that reaches a later note is a move from where that note's parameter is, or for a move with a start of its own from the original curve's value at the note's start (read by the flow library's own evaluation), to the same aim, arriving at the same end beat exactly in musical time, with the ease applied over what remains: for a straight ease this is the original curve's tail, for any other ease it is not (a note that starts midway through a smooth swell from 1000 to 4000 hertz over two seconds starts at 2500 and is at 3250 half a second later, where the original is at 3531.25 at that moment, and eases in again); a note that begins at or after the move's end gets the aim as a plain set. A removal stops the inheritance: a note that begins after it gets nothing; taking away a name that a sounding note does not hold, by its own act or by inheritance, is a fault. A beat below nothing, not a number, or beyond the end of the phrase is a fault when the phrase is compiled; the end itself is allowed. A move with no length, a port a sound lacks, a bend and a modulation of one name on one port, and a removal of nothing are faults too, each found with the others. Steering a repeated phrase acts once, over the whole; repeating a steered phrase acts in every copy. Shifting a steered phrase moves its acts with it.
    /// </remarks>
    /// <example>
    /// <code>
    /// let tone = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 0.8)
    /// let phrase = Phrase.note tone A4 4.0&lt;beat&gt; |> Phrase.steer [ 1.0&lt;beat&gt;, Steer.set Port.cutoff 800.0&lt;Hz&gt; ]
    /// </code>
    /// </example>
    let steer steps phrase =
        match steps with
        | [] -> phrase
        | _ :: _ -> Steered(phrase, steps)

    /// <summary>
    /// Sends a phrase through an effect: every note of it is routed to one bus that carries the effect, and the effect rings on after the last note.
    /// </summary>
    /// <param name="effect">The effect, a function that is applied at once to the sound a bus carries, such as `Reverb.hall { Reverb.medium with Wet = 0.35 }`; the phrase keeps what it returns, as data.</param>
    /// <param name="phrase">The phrase, the group.</param>
    /// <returns>The phrase through the effect; its length does not change, and the notes sound as before beside the group.</returns>
    /// <remarks>
    /// Each through, as it is written and in every copy of a repeat, is a group with a bus of its own, declared where its first note starts and named by the order the groups start (`through-1`, `through-2`). A through round a repeat is one bus; a through inside a repeat is a bus for each copy. A through inside a through is a bus that delivers to the bus of the outer group, so the effects follow one another; a through inside a together is the bus of that part alone. Two groups through equal effects share the effect's definition but not its state. A group with no note has no bus. The bus is removed when its last note has been removed from the engine (its release and the fade of its sound's release), and any bus inside it has gone, plus the ring of the effect: an echo rings its delay times the repeats it takes its feedback to fall by sixty decibels; a hall rings as its combs and its all-passes do by the same rule, which is 46302 samples for the small hall at 48000 hertz (its longest comb 39862 and its all-passes 6440) and 103408 for the medium (96968 and 6440); the threshold of a thousandth, minus sixty decibels, is the measure the hall's own decay length is stated in; the wet is not counted. A feedback of one or more never dies away and is a fault; so is an effect that is not made of the bus's input. The effect of a group is a definition numbered after the sounds of the notes, so the notes keep their numbers.
    /// </remarks>
    /// <example>
    /// <code>
    /// let tone = Synth.saw Port.pitch
    /// let phrase = Phrase.note tone A4 1.0&lt;beat&gt; |> Phrase.through (Reverb.hall { Reverb.medium with Wet = 0.35 })
    /// </code>
    /// </example>
    let through effect phrase =
        Routed(effect (Sound.ofPatch Fonia.Synth.Synth.busInput), phrase)

    /// <summary>
    /// Notes of one sound one after another.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <param name="pairs">Each note with its length in beats.</param>
    /// <returns>The notes put one after another.</returns>
    /// <example>
    /// <code>
    /// let tone = Synth.saw Port.pitch
    /// let phrase = [ A4, 0.5&lt;beat&gt;; C5, 0.5&lt;beat&gt; ] |> Phrase.notes tone
    /// </code>
    /// </example>
    let notes sound pairs =
        pairs
        |> List.map (fun (name, length) -> note sound name length)
        |> after

    /// <summary>
    /// Chords of one sound one after another.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <param name="pairs">Each chord as its notes with its length in beats.</param>
    /// <returns>The chords one after another; the notes of a chord sound together; a chord of no notes is a rest.</returns>
    /// <example>
    /// <code>
    /// let tone = Synth.saw Port.pitch
    /// let phrase = [ [ A2; C3; E3 ], 8.0&lt;beat&gt; ] |> Phrase.chords tone
    /// </code>
    /// </example>
    let chords sound pairs =
        pairs
        |> List.map (fun (names, length) ->
            match names with
            | [] -> rest length
            | _ -> names |> List.map (fun name -> note sound name length) |> together)
        |> after

    /// <summary>
    /// Phrases placed at stated beats.
    /// </summary>
    /// <param name="pairs">Each phrase with the beat it starts at.</param>
    /// <returns>The phrases together, each shifted to its beat.</returns>
    /// <remarks>
    /// The length is where the last phrase ends; a hit takes no room, so to repeat a line of hits over a whole bar, put a rest of the bar's length beside it with `Phrase.together`.
    /// </remarks>
    /// <example>
    /// <code>
    /// let tone = Synth.sine Port.pitch |> Synth.envelope Envelope.pluck
    /// let phrase = [ for beat in 0 .. 3 -&gt; float beat * 1.0&lt;beat&gt;, Phrase.hit tone C1 ] |> Phrase.at
    /// </code>
    /// </example>
    let at pairs =
        pairs
        |> List.map (fun (beats, phrase) -> shift beats phrase)
        |> together

    /// <summary>
    /// The exact length of a phrase in beats.
    /// </summary>
    /// <param name="phrase">The phrase.</param>
    /// <returns>The length, exactly, or every fault of its lengths, shifts and counts: a note is its length, a hit nothing, one after another add, together is the longest, a shift adds its beats, a repeat multiplies.</returns>
    /// <example>
    /// <code>
    /// let tone = Synth.saw Port.pitch
    /// let length = Phrase.note tone A4 1.5&lt;beat&gt; |> Phrase.repeat 2 |> Phrase.length
    /// </code>
    /// </example>
    let length phrase =
        let found = Layout.unfold phrase

        match List.distinct found.Faults with
        | [] -> Ok found.Reach
        | faults -> Error faults
