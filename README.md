<p align="center"><img src="assets/logo/fonia-logo-name.svg" width="300" alt="Fonia"></p>

<p align="center">
  <b>A fully managed sound engine for .NET.</b><br>
  Make a sound in one line. Give it a place in three dimensions, with height, on loudspeaker layouts up to 7.1.4 and
  on headphones. In F# or C#.
</p>

## Where it plays

<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="assets/readme/where-it-plays-dark.svg">
    <img src="assets/readme/where-it-plays-light.svg" width="880" alt="macOS through Core Audio, Linux through PulseAudio or ALSA, Windows through WASAPI, the browser through Web Audio, Android through AAudio and iOS through AudioToolbox.">
  </picture>
</p>

On macOS, Linux and Windows, `Audio.play` and `Score.play` play straight away. In the browser and on Android and iOS,
a small host program of yours plays through `Fonia.Device.Browser`, `Fonia.Device.Android` or `Fonia.Device.Ios`.

## Introduction

Fonia is a sound engine for .NET that runs wherever .NET runs. Synthesise a tone, shape it with filters and effects, place it in space, write it to a WAV file or play it on your speakers. You work in F# or C#, and a sound is a plain value you can print, compare and reuse. Fonia is also a showcase of what purely functional F# does for real-time signal processing.

If you build with [Avalonia®](https://avaloniaui.net), Fonia gives your interface a voice: one XAML attribute puts a sound on a control, placed where the control sits in its window and pitched by its size. It works the same from C# and from F# with [Avalonia.FuncUI](https://github.com/fsprojects/Avalonia.FuncUI).

### Why Fonia

- **A sound is a value.** Print it, compare it with `=`, pass it around and build on it. The same sound renders to the
  same samples, bit for bit, every time.
- **Sound in three dimensions.** Give a sound a place, up and down included, and let it move. Fonia places it on
  loudspeaker layouts up to 7.1.4, with loudspeakers overhead, and on headphones.
- **Fully managed.** Fonia is .NET code from end to end, and it calls each system's own audio interface from managed
  code, so it runs wherever .NET runs.
- **Units are types.** `1600.0<Hz>`, `0.22<s>`, `8.0<cent>`, `124.0<bpm>`: the compiler catches a movement in beats
  sent to a cut-off in hertz, or a length in seconds where beats were meant.
- **Errors are values.** `Score.compile` checks a phrase once and returns every fault of it together. Device and file
  failures, from a refused device to a damaged WAV file, come back as typed values you can match on.
- **A calm audio thread.** While a sound plays, the audio thread works on memory it already holds.

## How to install

```bash
dotnet add package Fonia --prerelease
dotnet add package Fonia.SystemSounds --prerelease
dotnet add package Fonia.Instruments --prerelease
dotnet add package Fonia.Ui --prerelease
dotnet add package Fonia.Ui.FuncUI --prerelease
```

or, in a project file:

```xml
<PackageReference Include="Fonia" Version="1.0.0-beta.3" />
```

One package, `Fonia`, holds the engine, the surface, the player and the desktop device backends (macOS, Linux and
Windows), each with its XML documentation, and builds on `FSharp.Core`. The browser, Android and iOS backends come as
`Fonia.Device.Browser`, `Fonia.Device.Android` and `Fonia.Device.Ios`, for the host program you write; each builds on
`Fonia`. `Fonia.SystemSounds` adds the built-in system sounds, `Fonia.Instruments` the instruments, and `Fonia.Ui`
brings Fonia to Avalonia applications, with `Fonia.Ui.FuncUI` for FuncUI; each builds on `Fonia`.

## Play a simple sound

One line plays the note A4 on your default output device for two seconds, and returns `Ok ()` when the device closes.

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp play
open Fonia
open Fonia.Music

Synth.sawNote A4 |> Audio.play
```

</details>

<details>
<summary><img src="assets/readme/tab-csharp.svg" height="30" alt="C#"></summary>

In C#, the same line is a program of its own. `Audio.play` returns an F# `Result`, and C# reads it as `played.IsOk`:

```csharp play
using Fonia;
using Fonia.Music;

var played = Audio.play(Synth.sawNote(NoteNames.A4));
```

</details>

## In an Avalonia application

[Avalonia](https://avaloniaui.net) draws the same interface on Windows, macOS, Linux, iOS, Android and in the browser, and Fonia plays on all of them. Give every button its own sound. Your application opens one output for its whole life, and each click fires a short sound onto it. `Audio.openOutput` opens the default device once. `Audio.fire` sends a sound from any thread, the interface thread included, and returns at once, so sounds overlap and mix. `Audio.closeOutput` ends it. A sound is prepared when it is first used, or earlier with `Audio.prepare`, so the first click is as quick as the rest. `Audio.fire` returns a `Result`, so any fault arrives as a value you can match on.

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp app
open Fonia

let output = Audio.openOutput () |> Result.defaultWith (fun fault -> failwith $"%A{fault}")

SystemSound.tap |> Audio.fire output
```

</details>

<details>
<summary><img src="assets/readme/tab-csharp.svg" height="30" alt="C#"></summary>

```csharp app
using Fonia;

var output = Audio.openOutput().ResultValue;

Audio.fire(output, SystemSound.tap);
```

</details>

`Fonia.Ui` puts this behind the controls of a window. It keeps one output for your application and plays a sound when a control is clicked.

In XAML with C#, the sound is an attached property of the control. Its values are the system sounds, and the XAML compiler checks every name. `Sound.Strength` makes a sound softer, and `Sound.OnClickOf` names a sound of your own with `x:Static`. Call `UseFonia` once, where the application is built.

<details open>
<summary><img src="assets/readme/tab-csharp.svg" height="30" alt="C#"></summary>

```xml app
<Window xmlns="https://github.com/avaloniaui"
        xmlns:x="http://schemas.microsoft.com/winfx/2006/xaml"
        xmlns:fonia="clr-namespace:Fonia.Ui;assembly=Fonia.Ui"
        xmlns:local="clr-namespace:Sample"
        x:Class="Sample.MainWindow">
  <StackPanel>
    <Button Content="Save" fonia:Sound.OnClick="Save" />
    <Button Content="Delete" fonia:Sound.OnClick="Remove" fonia:Sound.Strength="Soft" />
    <Button Content="Mine" fonia:Sound.OnClickOf="{x:Static local:Sounds.Mine}" />
  </StackPanel>
</Window>
```

```csharp app
AppBuilder.Configure<App>().UsePlatformDetect().UseFonia();
```

</details>

In FuncUI with F#, the sound is an attribute of the button, like its content.

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp funcui
Button.create [ Button.content "Save"; Button.onClickSound SystemSound.save ]
```

</details>

## Placed where the control is, pitched by its size

Every control gets its own place and its own pitch. A sound takes its place from where its control sits in the window and its pitch from the size of the control: a button on the right sounds on the right, and a small button sounds higher than a large one.

<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="assets/readme/window-places-dark.svg">
    <img src="assets/readme/window-places-light.svg" width="880" alt="A window of 800 by 600 holds six controls: Open at the top left, Help at the top right, Menu in the middle, Save at the right, Play at the lower left and Cancel at the bottom. Each sounds at the same spot on a virtual screen one metre in front of the listener: Open to the left and high, Help to the right and high, Menu straight ahead, Save to the right, Play to the left and low, Cancel low and central.">
  </picture>
</p>

**Place.** Fonia lays the window on a flat virtual screen one metre in front of the listener, 0.5 m either side of straight ahead and 0.3 m up and down. The centre of a control, relative to the centre of its window, gives the place of its sound. The centre of the window is straight ahead, and a control outside the window sounds at the edge of the screen. 0.5 m at one metre is 26.6 degrees, inside a pair of loudspeakers at 30 degrees. Two loudspeakers carry left and right, a layout with loudspeakers above the horizon carries up and down as well, and on headphones the point is rendered for the two ears.

**Pitch.** The size of a control is the mean of its width and height, in the units of the toolkit: twice as wide and as tall is twice the size. The pitch drops by 300 cents for each doubling of the size, from a reference size of 64, in whole cents and within plus or minus 400 cents. A control twice as large in both directions sounds a minor third lower, and the range spans a major third either way. Controls of equal size sound at the same pitch. A sound drawn from several parts, such as `SystemSound.tick`, has no single pitch to move: it keeps its own on a control of any size, and takes its place all the same.

<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="assets/readme/size-pitch-dark.svg">
    <img src="assets/readme/size-pitch-light.svg" width="880" alt="The pitch offset is minus 300 cents for each doubling of the size of a control, from a reference size of 64, held between minus 400 and plus 400 cents. Open is plus 53 cents, Cancel plus 28, Help 0, Save minus 34, Menu minus 145 and Play minus 383.">
  </picture>
</p>

From F#, the place and the pitch of a control are two functions, and `Audio.fireFrom` fires a sound straight from a control.

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp app
let control =
    { Window = Region.ofSize 800.0 600.0
      Bounds = { Region.ofSize 120.0 40.0 with Left = 620.0; Top = 300.0 } }

SystemSound.tap |> Audio.fireFrom control output

let place = control |> Position.across
let cents = control.Bounds |> Sizing.cents
```

</details>

<details>
<summary><img src="assets/readme/tab-csharp.svg" height="30" alt="C#"></summary>

```csharp app
var control = new Control(new Region(0.0, 0.0, 800.0, 600.0), new Region(620.0, 300.0, 120.0, 40.0));

Audio.fireFrom(control, output, SystemSound.tap);
```

</details>


## System sounds

Fonia comes with ready-made sounds for the small moments of an interface: a tap, a success, a failure, a notification, a lock. They are synthesised from Fonia's own oscillators, envelopes and effects, and each is an ordinary sound, so anything you can do to a sound, you can do to them. A short sound plays for its own length.

There are 70 in all, in eight families. Seven are grouped by what has happened in your application; the eighth, Characters, has more colour, for wherever you want it. `SystemSound.all` lists every sound with its name, for a program that offers a choice or keeps one in its settings.

| Family | Sounds |
|---|---|
| Touch | tap, press, release, toggleOn, toggleOff, tick, keyStroke, select |
| Outcome | success, failure, warning, information, question, denied, correct, wrong |
| Editing | add, remove, edit, save, undo, redo, copy, paste |
| Messages | notify, send, receive, mention, reminder, invite, ring, hangUp |
| Time | alarm, timerStart, timerDone, countdown, snooze, hour, urgent, allClear |
| Devices | scan, capture, connect, disconnect, lock, unlock, charging, batteryLow |
| Progress | start, step, complete, pause, resume, cancel, refresh, transfer |
| Characters | bleep, clack, tack, info, error, beep, woo, foop, tuck, woah, fatal, flock, sha, spin |

<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="assets/readme/system-sounds-dark.svg">
    <img src="assets/readme/system-sounds-light.svg" width="880" alt="Waveforms of eight of the system sounds: tap, toggleOn, success, failure, notify, timerDone, connect and complete, each plotted over its own length, from 43 to 602 milliseconds.">
  </picture>
</p>

One line plays one. `Strength.soft` makes a sound quieter and darker, `Strength.strong` louder and brighter, and any effect pipes straight in.

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp system
open Fonia

SystemSound.success |> Audio.play

SystemSound.success |> Strength.soft |> Audio.play

SystemSound.alarm |> Strength.strong |> Reverb.hall Reverb.small |> Audio.play
```

</details>

<details>
<summary><img src="assets/readme/tab-csharp.svg" height="30" alt="C#"></summary>

```csharp system
using Fonia;

var played = Audio.play(SystemSound.success);

var soft = Audio.play(Strength.soft(SystemSound.success));

var hall = Audio.play(Reverb.hall(Reverb.small, Strength.strong(SystemSound.alarm)));
```

</details>

## Instruments

`Fonia.Instruments` brings instruments that are ready to play: twelve acoustic and electric ones, three drums, and
twenty-seven synths. Every note is computed as you ask for it, from strings, wood, air and circuits, so there are no
recordings to ship and each instrument answers to how hard you play it.

An instrument's note is an ordinary sound: play it, or send it through any of Fonia's effects. `Instrument.phrase`
takes several notes, each with its time, and the two grand pianos have a sustaining pedal.

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp instruments
open Fonia
open Fonia.Music

Acoustic.acousticGrandPiano |> Instrument.note C4 2.0<s> |> Audio.play

Synths.warmBass |> Instrument.softly |> Instrument.note E2 1.0<s> |> Audio.play

Synths.snare |> Instrument.hit |> Audio.play

Acoustic.acousticGrandPiano
|> Instrument.pedal 0.0<s> 2.0<s>
|> Instrument.phrase
    [ Played.at 0.0<s> C3 0.2<s>
      Played.at 0.3<s> G3 0.2<s>
      Played.at 0.6<s> E4 0.8<s> ]
|> Reverb.hall Reverb.small
|> Audio.play
```

</details>

<details>
<summary><img src="assets/readme/tab-csharp.svg" height="30" alt="C#"></summary>

In C#, the functions of `Instrument` are in `InstrumentModule`:

```csharp instruments
using Fonia;
using Fonia.Music;

var grand = Audio.play(InstrumentModule.note(NoteNames.C4, 2.0, Acoustic.acousticGrandPiano));

var bass = Audio.play(InstrumentModule.note(NoteNames.E2, 1.0, InstrumentModule.softly(Synths.warmBass)));

var snare = Audio.play(InstrumentModule.hit(Synths.snare));
```

</details>

`Acoustic.all` and `Synths.all` list the instruments, for a program that offers a choice.

<details open>
<summary><b>Acoustic and electric</b></summary>

| Instrument | Name |
|---|---|
| Grand Piano | `Acoustic.acousticGrandPiano` |
| Grand Piano, dark | `Acoustic.acousticGrandPianoDark` |
| Bright Piano | `Acoustic.brightAcousticPiano` |
| Electric Grand | `Acoustic.electricGrandPiano` |
| Electric Piano | `Acoustic.electricPiano1` |
| Marimba | `Acoustic.marimba` |
| Nylon Guitar | `Acoustic.acousticGuitarNylon` |
| Steel Guitar | `Acoustic.acousticGuitarSteel` |
| Electric Bass, fingered | `Acoustic.electricBassFinger` |
| Cello | `Acoustic.cello` |
| Clarinet | `Acoustic.clarinet` |
| Flute | `Acoustic.flute` |

</details>

<details open>
<summary><b>Drums</b></summary>

| Drum | Name |
|---|---|
| Bass Drum | `Drums.bassDrum` |
| Snare | `Drums.snare` |
| Closed Hi-Hat | `Drums.closedHiHat` |

</details>

<details open>
<summary><b>Synths</b></summary>

| Family | Names in `Synths` |
|---|---|
| Basses | warmBass, tightBass, acidBass, growlBass, woodBass, punchBass, pluckedBass |
| Leads | wideLead, stackedLead, hollowLead |
| Pads | lushPad, bloomPad, ensemblePad, darkPad, polyPad |
| Plucks | brightPluck, pluckedString, roundPluck, singingPluck |
| Keys | arpKeys, electricKeys, tineKeys, organ |
| Drums and effects | snare, hat, air, riser |

</details>

## What a sound goes through

<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="assets/readme/chain-dark.svg">
    <img src="assets/readme/chain-light.svg" width="880" alt="A sound is an immutable value. Score.compile checks it once and returns every fault of the phrase together. Score.render is a pure function from a sound, its controls and its state to a block of samples and the next state. Effects happen at the edge, where samples leave for a device or a file.">
  </picture>
</p>

<p align="center"><sub>A sound is a value, rendering is a pure function, and samples leave at one edge, for a device or a file.</sub></p>

## Examples

Short pieces to paste and hear. Each plays on your default output device. The C# versions use the project file shown under "The same song from C#" below.

### A short piece

Four times over a riff at 124 beats a minute.

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp play
open Fonia
open Fonia.Music

let lead =
    Synth.saw Port.pitch
    |> Filter.lowPass Port.cutoff (Q 0.8)
    |> Synth.envelope Envelope.pluck

[ A4, 0.5<beat>; C5, 0.5<beat>; E5, 1.0<beat>; D5, 2.0<beat> ]
|> Phrase.notes lead
|> Phrase.repeat 4
|> Phrase.tempo 124.0<bpm>
|> Score.play
```

</details>

<details>
<summary><img src="assets/readme/tab-csharp.svg" height="30" alt="C#"></summary>

In C#, the pipes become nested calls (the project file is under "The same song from C#" below):

```csharp play
using Fonia;
using Fonia.Music;
using Microsoft.FSharp.Collections;

var lead = Synth.envelope(
    Envelopes.pluck,
    Filter.lowPass(Ports.cutoff, Q.NewQ(0.8), Synth.saw(Ports.pitch)));

var riff = ListModule.OfSeq(new[]
{
    Tuple.Create(NoteNames.A4, 0.5),
    Tuple.Create(NoteNames.C5, 0.5),
    Tuple.Create(NoteNames.E5, 1.0),
    Tuple.Create(NoteNames.D5, 2.0),
});

var song = Phrases.tempo(124.0, Phrases.repeat(4, Phrases.notes(lead, riff)));

var played = Score.play(song);
```

</details>

`Audio.play` and `Score.play` open the default output device of macOS, Linux or Windows. Set the environment variable
`FONIA_DEVICE=simulated:48000` and they play into a simulated device instead, which suits a test run or a server.

### A bass and a lead

Two phrases that sound together, in A minor at 120 beats a minute.

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp song
open Fonia
open Fonia.Music

let bass =
    Synth.saw Port.pitch
    |> Filter.lowPass Port.cutoff (Q 0.7)
    |> Synth.envelope Envelope.pluck

let lead =
    Synth.triangle Port.pitch
    |> Synth.envelope Envelope.pluck

let bassLine =
    [ A2, 1.0<beat>; A2, 1.0<beat>; E2, 1.0<beat>; G2, 1.0<beat>
      F2, 1.0<beat>; F2, 1.0<beat>; C3, 1.0<beat>; E2, 1.0<beat> ]
    |> Phrase.notes bass

let tune =
    [ A4, 1.0<beat>; C5, 0.5<beat>; B4, 0.5<beat>; A4, 1.0<beat>; E4, 1.0<beat>
      F4, 1.0<beat>; A4, 0.5<beat>; G4, 0.5<beat>; F4, 1.0<beat>; E4, 1.0<beat> ]
    |> Phrase.notes lead

Phrase.together [ bassLine; tune ]
|> Phrase.repeat 2
|> Phrase.tempo 120.0<bpm>
|> Score.play
```

</details>

<details>
<summary><img src="assets/readme/tab-csharp.svg" height="30" alt="C#"></summary>

```csharp song
using Fonia;
using Fonia.Music;
using Microsoft.FSharp.Collections;

var bass = Synth.envelope(
    Envelopes.pluck,
    Filter.lowPass(Ports.cutoff, Q.NewQ(0.7), Synth.saw(Ports.pitch)));

var lead = Synth.envelope(Envelopes.pluck, Synth.triangle(Ports.pitch));

var bassLine = Phrases.notes(bass, ListModule.OfSeq(new[]
{
    Tuple.Create(NoteNames.A2, 1.0), Tuple.Create(NoteNames.A2, 1.0),
    Tuple.Create(NoteNames.E2, 1.0), Tuple.Create(NoteNames.G2, 1.0),
    Tuple.Create(NoteNames.F2, 1.0), Tuple.Create(NoteNames.F2, 1.0),
    Tuple.Create(NoteNames.C3, 1.0), Tuple.Create(NoteNames.E2, 1.0),
}));

var tune = Phrases.notes(lead, ListModule.OfSeq(new[]
{
    Tuple.Create(NoteNames.A4, 1.0), Tuple.Create(NoteNames.C5, 0.5),
    Tuple.Create(NoteNames.B4, 0.5), Tuple.Create(NoteNames.A4, 1.0),
    Tuple.Create(NoteNames.E4, 1.0), Tuple.Create(NoteNames.F4, 1.0),
    Tuple.Create(NoteNames.A4, 0.5), Tuple.Create(NoteNames.G4, 0.5),
    Tuple.Create(NoteNames.F4, 1.0), Tuple.Create(NoteNames.E4, 1.0),
}));

var song = Phrases.tempo(120.0, Phrases.repeat(2, Phrases.together(ListModule.OfSeq(new[] { bassLine, tune }))));

var played = Score.play(song);
```

</details>

### An arpeggio over changing chords

One pattern, four chords, a bar each.

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp song
open Fonia
open Fonia.Music

let pluck =
    Synth.saw Port.pitch
    |> Filter.lowPass Port.cutoff (Q 1.0)
    |> Synth.envelope Envelope.pluck

let arpeggio (low, middle, high) =
    [ low; middle; high; middle; low; middle; high; middle ]
    |> List.map (fun tone -> tone, 0.5<beat>)
    |> Phrase.notes pluck

[ A3, C4, E4; F3, A3, C4; C4, E4, G4; G3, B3, D4 ]
|> List.map arpeggio
|> Phrase.after
|> Phrase.repeat 2
|> Phrase.tempo 108.0<bpm>
|> Score.play
```

</details>

### A melody through an echo and a hall

A dotted echo into a medium hall, applied to the whole phrase.

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp song
open Fonia
open Fonia.Music

let voice =
    Synth.triangle Port.pitch
    |> Synth.envelope Envelope.pluck

let melody =
    [ D5, 1.0<beat>; F5, 0.5<beat>; E5, 0.5<beat>; D5, 1.0<beat>; A4, 1.0<beat>
      Bb4, 1.0<beat>; C5, 0.5<beat>; D5, 0.5<beat>; A4, 2.0<beat> ]
    |> Phrase.notes voice

melody
|> Phrase.through (Delay.echo Delay.dotted >> Reverb.hall { Reverb.medium with Wet = 0.3 })
|> Phrase.tempo 96.0<bpm>
|> Score.play
```

</details>

### A filter that opens

The cut-off of a bass riff rises from 300 to 3000 hertz over sixteen beats.

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp song
open Fonia
open Fonia.Music

let acid =
    Synth.saw Port.pitch
    |> Filter.lowPass Port.cutoff (Q 3.0)
    |> Synth.envelope Envelope.pluck

let riff =
    [ E2, 0.5<beat>; E2, 0.5<beat>; E3, 0.5<beat>; E2, 0.5<beat>
      G2, 0.5<beat>; E2, 0.5<beat>; D3, 0.5<beat>; E2, 0.5<beat> ]

let opening =
    [ 0.0<beat>,
      Steer.towards
          Port.cutoff
          (Flow.towards 3000.0<Hz> |> Flow.lastingBeats 16.0<beat> |> Flow.ease Ease.smooth) ]

riff
|> Phrase.notes acid
|> Phrase.repeat 4
|> Phrase.setting Port.cutoff 300.0<Hz>
|> Phrase.steer opening
|> Phrase.tempo 126.0<bpm>
|> Score.play
```

</details>

### A slow pad under a plucked riff

Chords held for eight beats, a riff that follows them.

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp song
open Fonia
open Fonia.Music

let pad =
    Synth.saw Port.pitch
    |> Filter.lowPass Port.cutoff (Q 0.7)
    |> Synth.envelope Envelope.pad

let pluck =
    Synth.triangle Port.pitch
    |> Synth.envelope Envelope.pluck

let chords =
    [ [ D3; F3; A3 ], 8.0<beat>; [ Bb2; D3; F3 ], 8.0<beat> ]
    |> Phrase.chords pad

let riff =
    [ D4; F4; A4; F4; D4; F4; A4; D5; Bb3; D4; F4; D4; Bb3; D4; F4; Bb4 ]
    |> List.map (fun tone -> tone, 0.5<beat>)
    |> Phrase.notes pluck

Phrase.together [ chords; riff |> Phrase.repeat 2 ]
|> Phrase.tempo 90.0<bpm>
|> Score.play
```

</details>

### A round

The same tune entering eight beats later, in a second voice.

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp song
open Fonia
open Fonia.Music

let tune voice =
    [ C4, 1.0<beat>; D4, 1.0<beat>; E4, 1.0<beat>; C4, 1.0<beat>
      C4, 1.0<beat>; D4, 1.0<beat>; E4, 1.0<beat>; C4, 1.0<beat>
      E4, 1.0<beat>; F4, 1.0<beat>; G4, 2.0<beat>
      E4, 1.0<beat>; F4, 1.0<beat>; G4, 2.0<beat> ]
    |> Phrase.notes voice

let first = Synth.triangle Port.pitch |> Synth.envelope Envelope.pluck
let second = Synth.sine Port.pitch |> Synth.envelope Envelope.pluck

Phrase.together [ tune first; tune second |> Phrase.shift 8.0<beat> ]
|> Phrase.tempo 100.0<bpm>
|> Score.play
```

</details>

<details>
<summary><img src="assets/readme/tab-csharp.svg" height="30" alt="C#"></summary>

```csharp song
using Fonia;
using Fonia.Music;
using Microsoft.FSharp.Collections;

var first = Synth.envelope(Envelopes.pluck, Synth.triangle(Ports.pitch));
var second = Synth.envelope(Envelopes.pluck, Synth.sine(Ports.pitch));

var notes = new[]
{
    NoteNames.C4, NoteNames.D4, NoteNames.E4, NoteNames.C4,
    NoteNames.C4, NoteNames.D4, NoteNames.E4, NoteNames.C4,
    NoteNames.E4, NoteNames.F4, NoteNames.G4,
    NoteNames.E4, NoteNames.F4, NoteNames.G4,
};
var lengths = new[] { 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 2.0, 1.0, 1.0, 2.0 };

FSharpList<Tuple<Note, double>> TuneOf() =>
    ListModule.OfSeq(notes.Zip(lengths, (note, length) => Tuple.Create(note, length)));

var together = Phrases.together(ListModule.OfSeq(new[]
{
    Phrases.notes(first, TuneOf()),
    Phrases.shift(8.0, Phrases.notes(second, TuneOf())),
}));

var played = Score.play(Phrases.tempo(100.0, together));
```

</details>

## A song, built step by step

These examples build on each other: each F# block uses what the ones before it defined.

### A song, and a sound as a value

Write a sound as a chain of pipes, from a source through stages. Its standard ports (`Port.pitch`, `Port.cutoff`) are values the library names, a unit is a type, and a setting is a record with named defaults, changed by copy (`{ Reverb.medium with Wet = 0.35 }`). A note is a name and a length in beats, and phrases compose with `Phrase.after`, `Phrase.together`, `Phrase.repeat` and `Phrase.tempo`. `Score.compile` turns a phrase into the engine's events and reports every fault together.

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp
open Fonia
open Fonia.Music

let lead =
    Synth.saw Port.pitch
    |> Filter.lowPass Port.cutoff (Q 0.8)
    |> Synth.envelope Envelope.pluck

let pad =
    Synth.saw Port.pitch
    |> Synth.envelope Envelope.pad

let riff =
    [ A4, 0.5<beat>
      C5, 0.5<beat>
      E5, 1.0<beat>
      D5, 2.0<beat> ]

let melody =
    riff
    |> Phrase.notes lead
    |> Phrase.repeat 4

let chords =
    [ [ A2; C3; E3 ], 8.0<beat>
      [ F2; A2; C3 ], 8.0<beat> ]
    |> Phrase.chords pad

let song =
    Phrase.together [ melody; chords ]
    |> Phrase.tempo 124.0<bpm>

match Score.compile 48000<Hz> song with
| Ok compiled -> printfn "%d events" (List.length compiled.Events)
| Error faults -> printfn "refused: %A" faults
```

</details>

This block compiles the song to its events and prints how many there are. A sound is data, so you can look at it.
This is `lead`, as the interpreter prints it:

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp
printfn "%A" lead
```

</details>

```text
{ Origin = Oscillator (Saw, Driven { Name = "pitch"
                                     Role = Frequency
                                     Default = 440.0 })
  Stages =
   [LowPassed (Driven { Name = "cutoff"
                        Role = Frequency
                        Default = 1000.0 }, Q 0.8); Enveloped { Attack = 0.005
                                                                Decay = 0.15
                                                                Sustain = 0.0
                                                                Release = 0.05 }] }
```

Two sounds written the same way are equal. A stage added to a sound gives a new sound and leaves the first as it was. A sound always has an origin, and a stage always has a sound to follow.

### Samples and files

`Score.render` plays the compiled events through the engine, offline, and returns the samples of the mix, with a tail of seconds for an echo or a hall to die away. The files library turns samples into a WAV file: 32-bit floating point, or 16-bit or 24-bit integers. The reader takes 16, 24 and 32-bit integers and 32-bit floating point, with one or two channels in the plain form and any number in the extensible form, and a damaged file comes back as a typed error. This block renders `song` and writes `song.wav`: one channel at 48000 hertz, 32-bit floating point, the samples of the song and two seconds of tail. It prints the number of bytes of the file:

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp
let samplesOf phrase =
    phrase
    |> Score.compile 48000<Hz>
    |> Result.mapError (sprintf "compile: %A")
    |> Result.bind (fun compiled -> Score.render 2.0<s> compiled |> Result.mapError (sprintf "render: %A"))

let bytesOf samples =
    Fonia.Wav.Recording.create 48000 [| samples |]
    |> Result.mapError (sprintf "recording: %A")
    |> Result.bind (fun recording ->
        Fonia.Wav.WavWriter.write recording Fonia.Wav.Float32
        |> Result.mapError (sprintf "wav: %A"))

match samplesOf song |> Result.bind bytesOf with
| Ok bytes ->
    System.IO.File.WriteAllBytes("song.wav", bytes.ToArray())
    printfn "song.wav: %d bytes" bytes.Length
| Error fault -> printfn "%s" fault
```

</details>

Rendering is a pure function, so equal input gives equal samples. This line checks it by rendering `song` twice:

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp
printfn "same samples twice: %b" (samplesOf song = samplesOf song)
```

</details>

### The same song from C#

Fonia is a library for C# as it is. The program below needs the package and six `Using` items in its project file. A type and a module of one name are two classes in .NET, and the module's class takes `Module` after its name (`PhraseModule` beside `Phrase`); each `Using` item with an `Alias` gives that class its plain name again in every file of the project, so the lines below read `Phrases.tempo(...)`. `Scoring` is the module that compiles and renders a phrase (`Score.compile` and `Score.render` in F#), and `Score.play` keeps its own name.

```xml
<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup>
    <OutputType>Exe</OutputType>
    <TargetFramework>net10.0</TargetFramework>
    <ImplicitUsings>enable</ImplicitUsings>
    <Nullable>enable</Nullable>
  </PropertyGroup>
  <ItemGroup>
    <PackageReference Include="Fonia" Version="1.0.0-beta.3" />
  </ItemGroup>
  <ItemGroup>
    <Using Include="Fonia.PhraseModule" Alias="Phrases" />
    <Using Include="Fonia.ScoreModule" Alias="Scoring" />
    <Using Include="Fonia.PortModule" Alias="Ports" />
    <Using Include="Fonia.EnvelopeModule" Alias="Envelopes" />
    <Using Include="Fonia.PlaySettingsModule" Alias="PlayDefaults" />
    <Using Include="Fonia.Wav.RecordingModule" Alias="Recordings" />
  </ItemGroup>
</Project>
```

This is the song of the song above in C#, rendered and written to `song-csharp.wav`:

<details>
<summary><img src="assets/readme/tab-csharp.svg" height="30" alt="C#"></summary>

```csharp
using Fonia;
using Fonia.Music;
using Fonia.Wav;
using Microsoft.FSharp.Collections;

var lead = Synth.envelope(
    Envelopes.pluck,
    Filter.lowPass(Ports.cutoff, Q.NewQ(0.8), Synth.saw(Ports.pitch)));

var pad = Synth.envelope(Envelopes.pad, Synth.saw(Ports.pitch));

var riff = ListModule.OfSeq(new[]
{
    Tuple.Create(NoteNames.A4, 0.5),
    Tuple.Create(NoteNames.C5, 0.5),
    Tuple.Create(NoteNames.E5, 1.0),
    Tuple.Create(NoteNames.D5, 2.0),
});

var melody = Phrases.repeat(4, Phrases.notes(lead, riff));

var chords = Phrases.chords(
    pad,
    ListModule.OfSeq(new[]
    {
        Tuple.Create(ListModule.OfSeq(new[] { NoteNames.A2, NoteNames.C3, NoteNames.E3 }), 8.0),
        Tuple.Create(ListModule.OfSeq(new[] { NoteNames.F2, NoteNames.A2, NoteNames.C3 }), 8.0),
    }));

var song = Phrases.tempo(124.0, Phrases.together(ListModule.OfSeq(new[] { melody, chords })));

var compiled = Scoring.compile(48000, song);
var samples = Scoring.render(2.0, compiled.ResultValue);
var recording = Recordings.create(48000, new[] { samples.ResultValue });
var bytes = WavWriter.write(recording.ResultValue, WavFormat.Float32);

File.WriteAllBytes("song-csharp.wav", bytes.ResultValue.ToArray());
Console.WriteLine($"song-csharp.wav: {bytes.ResultValue.Length} bytes");
```

</details>

A sample can read `.ResultValue` straight away; a program checks first. `IsOk` and `IsError` say which an F# `Result` is, and `.ErrorValue` holds the faults. This block compiles a phrase with two mistakes and reads both faults, which come back together as one list:

<details>
<summary><img src="assets/readme/tab-csharp.svg" height="30" alt="C#"></summary>

```csharp
var mistaken = Phrases.tempo(
    124.0,
    Phrases.together(ListModule.OfSeq(new[]
    {
        Phrases.setting(Ports.level, 0.5, Phrases.note(lead, NoteNames.A4, 1.0)),
        Phrases.setting(Ports.cutoff, 40000.0, Phrases.note(lead, NoteNames.C5, 1.0)),
    })));

var refused = Scoring.compile(48000, mistaken);

if (refused.IsError)
{
    Console.WriteLine($"{refused.ErrorValue.Length} faults");
    Console.WriteLine($"the first is a port the sound does not have: {refused.ErrorValue[0].IsPortMissing}");
}
```

</details>

Calling Fonia from C# in practice:

- **Units are plain numbers.** `124.0<bpm>`, `0.5<beat>` and `4000.0<Hz>` are `124.0`, `0.5` and `4000.0`, and the functions carry the unit (`Flow.lastingBeats` and `Flow.lasting`).
- **A pipe reads inside out.** The sound or the phrase is the last argument, so `x |> f |> g` is `g(f(x))`.
- **Lists, tuples and results are the .NET types of `FSharp.Core`** (`FSharpList`, `Tuple`, `FSharpResult`); open
  `Microsoft.FSharp.Collections` to make a list. Read a union by its `Is...` properties and its `Tag`, and make a case
  with fields by `Q.NewQ(0.8)`.
- **A type and a module of one name are two classes**, the module's with `Module` after its name (`PhraseModule`). A
  `Using` alias in your project file gives it its plain name back, as above; the modules the aliases leave out
  (`Fonia.Music`'s `NoteModule` and the like) keep the suffix.
- **A record is made by its constructor** (`new HallSettings(decay, wet)`), and `{ Reverb.medium with Wet = 0.35 }` is written out in full.
- **Put your code in a namespace outside `Fonia`**, and the names `Synth`, `Flow` and the like mean what they mean here.

### Controls that move while a sound plays

Steer a phrase with a list of acts, each at a beat counted from the start of the phrase, the time first and then the act. `Steer.towards` moves a port over a flow, `Steer.bend` adds a movement in cents to a pitch under a named layer, and `Steer.unmodulate` takes that layer away. A flow is built like a sound, by pipes, with its length in beats or in seconds and one of eighteen eases, and the compiler checks that the unit of a flow matches the unit of the port it drives. A note that begins after an act inherits it. A parameter changed while a sound plays starts its ramp from the value it had, so the value glides. This block steers the melody and writes `steered.wav`:

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp
let swell =
    Flow.towards 4000.0<Hz>
    |> Flow.lastingBeats 8.0<beat>
    |> Flow.ease Ease.smooth

let wobble =
    Flow.sine 5.0<Hz>
    |> Flow.scale 12.0<cent>

let vibrato = Layer.named "vibrato"

let steering =
    [ 0.0<beat>, Steer.towards Port.cutoff swell
      8.0<beat>, Steer.bend Port.pitch vibrato wobble
      12.0<beat>, Steer.unmodulate Port.pitch vibrato ]

let steered =
    Phrase.together [ melody |> Phrase.steer steering; chords ]
    |> Phrase.tempo 124.0<bpm>

match samplesOf steered |> Result.bind bytesOf with
| Ok bytes ->
    System.IO.File.WriteAllBytes("steered.wav", bytes.ToArray())
    printfn "steered.wav: %d bytes" bytes.Length
| Error fault -> printfn "%s" fault
```

</details>

### An effect on a group

`Phrase.through` sends the notes of a phrase together through one effect. The function it takes is applied at once, and what it returns is kept as data, so the phrase stays a value. The effect gets its own bus, which opens when the first note of the group starts and closes when the last note and the effect's own ring-out are over. This block puts the chords through a hall and writes `washed.wav`; the melody beside it plays as it was:

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp
let washed =
    Phrase.together
        [ melody |> Phrase.steer steering
          chords |> Phrase.through (Reverb.hall { Reverb.medium with Wet = 0.35 }) ]
    |> Phrase.tempo 124.0<bpm>

match samplesOf washed |> Result.bind bytesOf with
| Ok bytes ->
    System.IO.File.WriteAllBytes("washed.wav", bytes.ToArray())
    printfn "washed.wav: %d bytes" bytes.Length
| Error fault -> printfn "%s" fault
```

</details>

### Where errors appear

Building a sound, a flow or a phrase carries every value as written, and `Score.compile` is the one place that checks. It checks the tempo, the unit of every length, the ports the sound has and the range of every value, and returns every fault of the whole phrase together; faults that depend on the rate are found once a tempo is known. `Score.render` reports any fault the engine meets. This block asks for two notes that each carry a mistake, a setting of an unknown port and a cut-off above what the rate carries, and prints the faults that came back together:

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp
let mistaken =
    Phrase.together
        [ Phrase.note lead A4 1.0<beat> |> Phrase.setting Port.level 0.5
          Phrase.note lead C5 1.0<beat> |> Phrase.setting Port.cutoff 40000.0<Hz> ]
    |> Phrase.tempo 124.0<bpm>
    |> Score.compile 48000<Hz>

match mistaken with
| Ok _ -> printfn "compiled"
| Error faults -> printfn "%d faults: %A" (List.length faults) faults
```

</details>

## Sound in three dimensions

Place a sound anywhere around the listener, up and down included, and let it move. The listener has a place too, and a way of facing. You choose the loudspeaker layout or the headphones where the sound is rendered, so the same piece plays on any of them.

<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="assets/readme/positional-dark.svg">
    <img src="assets/readme/positional-light.svg" width="880" alt="A listener in the middle of a room seen from above and to the side. Eight loudspeakers stand around at ear level and four above, a 7.1.4 layout. A sound starts at the left of the listener at ear level at (-2, 0, -1), rises to directly over the listener at (0, 2, 0) and comes down on the right at (2, 0, -1); the loudspeakers that carry it light up in turn.">
  </picture>
</p>

### Where a sound is

A place is three numbers in metres: to the right, up, and towards the viewer, so straight ahead is a negative third number. The listener stands at the origin and faces ahead, and your program can turn the listener.

<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="assets/readme/axes-dark.svg">
    <img src="assets/readme/axes-light.svg" width="880" alt="To the right is the first number, up is the second, towards the viewer is the third, so straight ahead is a negative third number. The unit is the metre.">
  </picture>
</p>

### The layouts

The standard layouts are one loudspeaker, two, four, 5.1, 7.1, 5.1.2, 5.1.4 and 7.1.4; 7.1 comes in the channel order of Core Audio and in that of Windows. Build any other arrangement from azimuths and elevations.

<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="assets/readme/layouts-dark.svg">
    <img src="assets/readme/layouts-light.svg" width="880" alt="A room with the listener in the middle. One loudspeaker in front becomes two, then four, 5.1, 7.1, 5.1.2, 5.1.4 and 7.1.4, where four loudspeakers stand above ear level. The still picture shows 7.1.4.">
  </picture>
</p>

### What a place does to a sound

- **Panning.** On loudspeakers, a sound is panned between the loudspeakers around its direction: between pairs in a plane and, for layouts with height, between triplets that are the faces of a convex hull of the loudspeakers. The higher it rises, the more the loudspeakers above carry it.
- **Closing the hull.** When the loudspeakers leave the floor open, one imagined loudspeaker straight down closes the hull, and its signal goes to its neighbours.
- **Distance.** A sound farther from the listener is quieter: the level follows the inverse of the distance, with one metre as the reference.
- **Movement.** A sound glides from where it is to another place over a length of time, as the sample below does twice.
- **Changing layout.** The layout can change while a sound plays.

### The listener

A listener has a position and an orientation. On loudspeakers the position is the listening point. On headphones a sound is rendered for each ear by the difference in time and in level between the ears, for a listener whose position and orientation your program supplies, so a sound stays where it is in the world when the head turns. The pose can come from a head tracker or from anywhere else in your program.

### A sound that rises overhead

The tone starts to the left of the listener at ear level, rises to straight overhead in 0.2 seconds and comes down on the right in another 0.2, on a 7.1.4 layout. Up is the second number.

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp placed
open Fonia.Primitives
open Fonia.Patch
open Fonia.Place
open Fonia.Engine
open Fonia.Synth

let voice =
    Synth.sineAt (Synth.parameter "pitch" Frequency 220.0)
    |> Synth.envelope
        [ Synth.straight 0.0 0.01 0.0 1.0
          Synth.exponential 0.01 0.4 1.0 -6.0
          Synth.straight 0.4 0.41 0.015625 0.0 ]

let definitions = [ Score.definition 4 1 0.02 voice ]

let overhead =
    [ Score.writtenAtSecond 0.0 (Score.startPlaced 4 1 (-2.0, 0.0, -1.0) [ "pitch", 220.0 ])
      Score.writtenAtSecond 0.0 (Score.glideTo 1 (0.0, 2.0, 0.0) (InSeconds 0.2))
      Score.writtenAtSecond 0.2 (Score.glideTo 1 (2.0, 0.0, -1.0) (InSeconds 0.2))
      Score.atSecond 0.5 (Score.release 1) ]

match StandardLayout.sevenPointOneFour with
| Error fault -> printfn "layout: %A" fault
| Ok layout ->
    match Score.renderOnLayout 48000 4 0.01 4096 definitions overhead 30000 layout Score.listenerAtOrigin with
    | Ok(samples, _) ->
        let channels = Layout.channelCount layout
        printfn "%d frames of %d channels" (Array.length samples / channels) channels
    | Error fault -> printfn "refused: %A" fault
```

</details>

It prints `30000 frames of 12 channels`.

## What the output tells

A program reads the details of the output it plays on, and the level of every channel while it plays. `Output.describe` reads the details and opens nothing. `Output.levels` gives each channel its peak and its root mean square in decibels of full scale, over the last fifty milliseconds; a silent channel reads -120 dB. `Output.follow` tells the details again each time the default output or its format changes.

<details open>
<summary><img src="assets/readme/tab-fsharp.svg" height="30" alt="F#"></summary>

```fsharp
open Fonia
open Fonia.Music

let details = Output.describe ()
printfn "%A" details

let meters = Audio.openOutput () |> Result.defaultWith (fun fault -> failwith $"%A{fault}")
Synth.sawNote A4 |> Audio.fire meters |> ignore
System.Threading.Thread.Sleep 100
let levels = meters |> Output.levels
printfn "%A" levels
meters |> Audio.closeOutput |> ignore
```

</details>

<details>
<summary><img src="assets/readme/tab-csharp.svg" height="30" alt="C#"></summary>

In C# the same functions are on `OutputModule`:

```csharp output
using Fonia;
using Fonia.Music;

var details = OutputModule.describe();
var output = Audio.openOutput().ResultValue;
Audio.fire(output, Synth.sawNote(NoteNames.A4));
Thread.Sleep(100);
var levels = OutputModule.levels(output);
Audio.closeOutput(output);
```

</details>

What `Output.describe` answers on a Mac with its built-in line output:

```text
Ok { DeviceName = Some "Built-in Line Output"
     DeviceMaker = Some "Apple Inc."
     Chip = ChipNamed ("Realtek", "ALC1220")
     Connection = BuiltIn
     Frequency = Some 44100
     HardwareSamples = WholeSamples 24
     HardwareChannels = Some 2
     Program = Some { ProgramFrequency = 44100
                      ProgramChannels = 2
                      ProgramSamples = FloatingSamples 32 }
     HardwareBuffer = Some 512
     Delay = Some { DelayFrames = 621
                    DelayTime = 0.01408163265 } }
```

What a system does not state reads `None`, `ChipNotStated`, `ConnectionNotStated` or `SampleFormatNotStated`.

## How much it can play

<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="assets/readme/voices-dark.svg">
    <img src="assets/readme/voices-light.svg" width="880" alt="Voices in real time on an Intel Core i9-10900KF, ten cores. Sine voices: 1,677 on one core, 14,446 on all cores; saw voices, each through a low-pass filter and an envelope: 938 on one core, 9,680 on all cores; frequency-modulated voices: 785 on one core, 7,944 on all cores; saw voices, each with an echo and a reverberation: 386 on one core, 909 on all cores; voices placed on an eight-channel layout: 97 on one core, 1,172 on all cores.">
  </picture>
</p>

One core renders 1,677 sine voices at once in real time, and the other cores keep working for you. A program that runs several engines at once, one per core, reaches the second figure: more than 14,000 sine voices on this ten-core processor.

## What is in the engine

The surface above is a part of what the engine can do; the rest is one level down, in the functions the surface compiles to (`Fonia.Synth`, `Fonia.Effects`, `Fonia.Engine`, `Fonia.Place`). Every drawing below is what the engine itself rendered, plotted as it came out.

### Oscillators

Sine, saw, pulse of any width, triangle, noise from a seeded generator, phase-modulation operators arranged freely and an additive bank of partials. Three periods of each at 2400 Hz and 48,000 Hz; each dot is one sample.

<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="assets/readme/engine-oscillators-dark.svg">
    <img src="assets/readme/engine-oscillators-light.svg" width="880" alt="Three periods of a sine, a saw, a triangle, two pulses, an additive bank of four partials and two frequency-modulated tones, each drawn from the samples the engine rendered.">
  </picture>
</p>

### Envelopes

Straight and exponential segments, and the surface's `Envelope.pad` and `Envelope.pluck`. The level of a two-second note under each, and under an envelope of your own.

<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="assets/readme/engine-envelopes-dark.svg">
    <img src="assets/readme/engine-envelopes-light.svg" width="880" alt="The level over time of a note under the pad envelope, the pluck envelope and an envelope with its four values changed.">
  </picture>
</p>

### Filters

Nine biquads and a state-variable filter whose cut-off is a signal that may move at every sample. Each curve is the response of the filter to a click, on a logarithmic frequency axis.

<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="assets/readme/engine-filters-dark.svg">
    <img src="assets/readme/engine-filters-light.svg" width="880" alt="Magnitude responses of the low-pass at three resonances, the high-pass, a band-pass, a notch, the low and high shelves and a peaking filter, and a saw wave before and after a low-pass.">
  </picture>
</p>

### Effects

Echo, comb, all-pass, tremolo, vibrato, chorus, flanger, Schroeder's reverberation, a soft clip, a bit crusher, a compressor and a limiter, each a patch built from the same few operators.

<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="assets/readme/engine-effects-dark.svg">
    <img src="assets/readme/engine-effects-light.svg" width="880" alt="The repeats of an echo, the tail of a reverberation, a tone under tremolo, the frequency of a tone under vibrato, the curves of soft clipping and of the hard clip, a sine before and after clipping, and a sine before and after bit crushing.">
  </picture>
</p>

### Controls

A flow drives any port, over a time, by one of eighteen easing shapes. Eight of them, as the engine evaluates them.

<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="assets/readme/engine-controls-dark.svg">
    <img src="assets/readme/engine-controls-light.svg" width="880" alt="Eight easing shapes of a control moving from one value to another: linear, smooth, quadratic in and out, cubic in and out, exponential in and out, sinusoidal in and out.">
  </picture>
</p>

<details>
<summary><b>The rest of the engine</b>: voices, rate conversion and recordings</summary>

- **Voices.** A definition is instantiated many times with different arguments; instances start, release, are stolen
  and removed at sample-exact times by total functions; events are values ordered by sample and sequence number; the
  engine is one immutable value moved by `advance`, and its journal records every event it handles and replays
  to the same bits.
- **Rate conversion.** `Fonia.Resample` converts between sample rates by a polyphase filter of Kaiser's design, with a
  stop band of at least 120 dB and a pass band to 0.90 of the lower Nyquist frequency.
- **A recording as a source.** `Synth.clipsOfWav` reads a WAV file into clips that a patch can play, and
  `Playing.recording` in `Fonia.Play` plays a recording through the device, converted to the device's rate before it
  starts and with its channels placed by the rules the backends state.

</details>

## How it is built: what F# brings

Each item sets a piece of Fonia's own code beside the problem it solves. The records and unions are the ones in the source, with their documentation lines left out.

<details>
<summary><b>Units of measure</b>: the compiler keeps beats, seconds and hertz apart</summary>

A port carries its unit as a type, and so does a flow. The compiler catches each of these lines, and the messages are
what `dotnet fsi` prints:

```fsharp excerpt
type Port<[<Measure>] 'u> =
    {
        Name: string
        Role: Fonia.Patch.Role
        Default: float<'u>
    }
```

```fsharp rejected
let toLevel = Steer.towards Port.level (Flow.towards 4000.0<Hz> |> Flow.lasting 1.0<s>)
let lastingGivenBeats = Flow.towards 4000.0<Hz> |> Flow.lasting 8.0<beat>
```

```text
error FS0001: Type mismatch. Expecting a
    'Movement<Hz> -> Movement<1>'
but given a
    'Movement<Hz> -> Movement<Hz>'
The unit of measure '1' does not match the unit of measure 'Hz'

error FS0001: Type mismatch. Expecting a
    'float<s>'
but given a
    'float<beat>'
The unit of measure 's' does not match the unit of measure 'beat'
```

F# reference: [Units of measure](https://learn.microsoft.com/dotnet/fsharp/language-reference/units-of-measure)

</details>

<details>
<summary><b>Unions the compiler checks</b>: what a sound starts from and what is done to it are closed sets</summary>

A sound is a start and a list of stages. Each is a union, so the compiler flags a function over them that forgets a case, and
a quantity is either driven by a port a score can steer or held at a value written in the line:

```fsharp excerpt
type Waveform =
    | Sine
    | Saw
    | Triangle

type Source<[<Measure>] 'u> =
    | Driven of Port<'u>
    | Held of float<'u>

type Stage =
    | Detuned of float<cent> list
    | LowPassed of Source<Hz> * Q
    | Levelled of float
    | Enveloped of Envelope
    | Echoed of EchoSettings
    | Hall of HallSettings
```

F# reference: [Discriminated unions](https://learn.microsoft.com/dotnet/fsharp/language-reference/discriminated-unions)

</details>

<details>
<summary><b>A device is a record of functions</b>: the effect lives at the edge, and a platform is one more value</summary>

Everything above the device port is the same on every system. Opening the default output is one function in a record, and
choosing the system's backend is one match:

```fsharp excerpt
type Backend =
    {
        Open: Request -> Result<OpenedDevice, BackendFault>
    }

let forThisSystem level =
    match Environment.GetEnvironmentVariable "FONIA_DEVICE" with
    | Simulated rate -> simulatedAt rate
    | _ ->
        match OperatingSystem.IsMacOS(), OperatingSystem.IsLinux(), OperatingSystem.IsWindows() with
        | true, _, _ -> coreAudio level
        | _, true, _ -> linux level
        | _, _, true -> windows level
        | false, false, false -> { Open = fun _ -> Error(NoBackendForThisSystem RuntimeInformation.OSDescription) }
```

F# reference: [Records](https://learn.microsoft.com/dotnet/fsharp/language-reference/records)

</details>

## Licence and credits

Fonia is licensed under Apache-2.0 ([LICENSE](LICENSE), [NOTICE](NOTICE)). Copyright 2026 The Fonia Authors.

Fonia is an independent project. It is designed for use with [Avalonia](https://avaloniaui.net) and is not affiliated with, sponsored by or endorsed by AvaloniaUI OÜ.

- Avalonia is a registered trademark of AvaloniaUI OÜ. [Avalonia](https://github.com/AvaloniaUI/Avalonia) is distributed under the MIT License, Copyright (c) AvaloniaUI OÜ.
- [Avalonia.FuncUI](https://github.com/fsprojects/Avalonia.FuncUI) is distributed under the MIT License, Copyright (c) 2019 Josua Jäger.

Fonia's packages for these frameworks reference them as packages and contain none of their code.
