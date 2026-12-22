module internal Fonia.Instruments.Circuits

open Fonia.Instruments.Circuit

let voiceDefault =
    { Oscillators = []
      SubOctaves = 0.0
      SubLevel = 0.0
      NoiseLevel = 0.0
      StereoSpread = 0.0
      SlopCents = 0.0
      Cutoff = 2000.0
      Resonance = 1.0
      KeyTrack = 0.5
      FilterEnvAttack = 0.0
      FilterEnvDecay = 0.0
      FilterEnvSustain = 0.0
      FilterEnvAmount = 0.0
      Drive = 1.0
      Attack = 0.01
      Decay = 0.2
      Sustain = 0.7
      Release = 0.15
      VibratoRate = 0.0
      VibratoCents = 0.0
      VibratoDelay = 0.0
      PitchDropCents = 0.0
      PitchDropSeconds = 0.01
      ChorusDepth = 0.006
      ChorusRate = 0.6
      ChorusAmount = 0.0
      DelayTime = 0.375
      DelayAmount = 0.0
      ReverbAmount = 0.0 }

/// <summary>An oscillator slot of a shape, a detune and a level, a single copy at the centre of the field.</summary>
/// <param name="shape">The shape.</param>
/// <param name="detune">The detune in cents.</param>
/// <param name="level">The level.</param>
/// <returns>The oscillator slot.</returns>
let oscillator shape detune level =
    { Shape = shape
      Octave = 0
      Semitone = 0
      DetuneCents = detune
      Level = level
      Pan = 0.0
      PhaseStart = None
      PwmDepth = 0.0
      PwmRate = 0.0
      Unison = 1
      UnisonCents = 0.0 }

/// <summary>An oscillator slot of a shape, a detune and a level with detuned unison copies.</summary>
/// <param name="shape">The shape.</param>
/// <param name="detune">The detune in cents.</param>
/// <param name="level">The level.</param>
/// <param name="unison">The detuned copies, one for a single copy.</param>
/// <param name="unisonCents">The cents spread across the copies.</param>
/// <returns>The oscillator slot.</returns>
let unisonOscillator shape detune level unison unisonCents =
    { oscillator shape detune level with Unison = unison; UnisonCents = unisonCents }

/// <summary>A pulse oscillator slot with pulse-width modulation and detuned unison copies.</summary>
/// <param name="duty">The duty as a fraction of the period.</param>
/// <param name="level">The level.</param>
/// <param name="unison">The detuned copies, one for a single copy.</param>
/// <param name="unisonCents">The cents spread across the copies.</param>
/// <param name="pwmDepth">The depth of the pulse-width modulation as a fraction of the duty.</param>
/// <param name="pwmRate">The rate of the pulse-width modulation in hertz.</param>
/// <returns>The oscillator slot.</returns>
let pwmPulse duty level unison unisonCents pwmDepth pwmRate =
    { unisonOscillator (Pulse duty) 0.0 level unison unisonCents with PwmDepth = pwmDepth; PwmRate = pwmRate }

let warmBassCircuit =
    Subtractive
        { voiceDefault with
            Oscillators = [ unisonOscillator Saw 0.0 0.55 2 12.0; unisonOscillator Saw 0.0 0.45 2 12.0 ]
            SubOctaves = 1.0
            SubLevel = 0.5
            SlopCents = 1.5
            Cutoff = 900.0
            Resonance = 1.0
            KeyTrack = 0.6
            FilterEnvDecay = 0.16
            FilterEnvSustain = 0.25
            FilterEnvAmount = 18.0
            Drive = 2.0
            Attack = 0.004
            Decay = 0.28
            Sustain = 0.55
            Release = 0.12
            PitchDropCents = 22.0
            PitchDropSeconds = 0.02 }

let tightBassCircuit =
    Subtractive
        { voiceDefault with
            Oscillators = [ oscillator (Pulse 0.28) 0.0 0.6 ]
            SubOctaves = 1.0
            SubLevel = 0.6
            Cutoff = 700.0
            Resonance = 0.9
            KeyTrack = 0.5
            FilterEnvDecay = 0.08
            FilterEnvSustain = 0.1
            FilterEnvAmount = 14.0
            Drive = 1.6
            Attack = 0.002
            Decay = 0.2
            Sustain = 0.6
            Release = 0.1 }

let acidBassCircuit =
    Subtractive
        { voiceDefault with
            Oscillators = [ pwmPulse 0.5 0.65 1 0.0 0.35 0.8 ]
            SubOctaves = 1.0
            SubLevel = 0.4
            Cutoff = 1200.0
            Resonance = 1.8
            KeyTrack = 0.6
            FilterEnvDecay = 0.12
            FilterEnvSustain = 0.15
            FilterEnvAmount = 24.0
            Drive = 2.2
            Attack = 0.003
            Decay = 0.15
            Sustain = 0.6
            Release = 0.1 }

let growlBassCircuit =
    Subtractive
        { voiceDefault with
            Oscillators = [ unisonOscillator Saw 0.0 0.5 2 18.0; unisonOscillator Saw 0.0 0.5 2 18.0 ]
            SubOctaves = 1.0
            SubLevel = 0.5
            StereoSpread = 0.0
            SlopCents = 1.5
            Cutoff = 450.0
            Resonance = 1.1
            KeyTrack = 0.5
            FilterEnvDecay = 0.18
            FilterEnvSustain = 0.3
            FilterEnvAmount = 12.0
            Drive = 3.0
            Attack = 0.006
            Decay = 0.25
            Sustain = 0.7
            Release = 0.12
            PitchDropCents = 20.0
            PitchDropSeconds = 0.02 }

let woodBassCircuit =
    Modal
        { Modes =
              [ { Ratio = 1.0; DecaySeconds = 0.55; Gain = 1.0 }
                { Ratio = 2.0; DecaySeconds = 0.40; Gain = 0.5 }
                { Ratio = 4.0; DecaySeconds = 0.28; Gain = 0.45 }
                { Ratio = 6.0; DecaySeconds = 0.18; Gain = 0.22 }
                { Ratio = 2.76; DecaySeconds = 0.12; Gain = 0.12 } ]
          StrikeNoise = 0.22
          StrikeDecay = 0.003
          StrikeBrightness = 3000.0
          Attack = 0.002
          Drive = 1.5 }

let punchBassCircuit =
    Subtractive
        { voiceDefault with
            Oscillators =
                [ oscillator (Pulse 0.32) 0.0 0.55
                  { oscillator Saw 0.0 0.28 with Octave = 1 } ]
            SubOctaves = 1.0
            SubLevel = 0.6
            Cutoff = 750.0
            Resonance = 0.9
            KeyTrack = 0.55
            FilterEnvDecay = 0.1
            FilterEnvSustain = 0.12
            FilterEnvAmount = 14.0
            Drive = 1.7
            Attack = 0.003
            Decay = 0.22
            Sustain = 0.6
            Release = 0.1
            PitchDropCents = 14.0
            PitchDropSeconds = 0.02 }

let pluckedBassCircuit =
    Subtractive
        { voiceDefault with
            Oscillators = [ oscillator Saw 0.0 0.55 ]
            SubOctaves = 1.0
            SubLevel = 0.5
            Cutoff = 900.0
            Resonance = 1.0
            KeyTrack = 0.5
            FilterEnvDecay = 0.09
            FilterEnvSustain = 0.02
            FilterEnvAmount = 20.0
            Drive = 1.6
            Attack = 0.002
            Decay = 0.28
            Sustain = 0.0
            Release = 0.12
            PitchDropCents = 24.0
            PitchDropSeconds = 0.012 }

let wideLeadCircuit =
    Subtractive
        { voiceDefault with
            Oscillators =
                [ unisonOscillator Saw 0.0 0.30 3 16.0
                  unisonOscillator Saw 0.0 0.30 3 16.0
                  unisonOscillator Saw 0.0 0.20 3 16.0
                  pwmPulse 0.42 0.30 3 16.0 0.25 0.35 ]
            StereoSpread = 0.5
            SlopCents = 2.0
            Cutoff = 2100.0
            Resonance = 1.2
            KeyTrack = 0.9
            FilterEnvDecay = 0.22
            FilterEnvSustain = 0.5
            FilterEnvAmount = 8.0
            Drive = 1.7
            Attack = 0.01
            Decay = 0.2
            Sustain = 0.75
            Release = 0.2
            VibratoRate = 5.5
            VibratoCents = 12.0
            VibratoDelay = 0.3 }

let stackedLeadCircuit =
    Subtractive
        { voiceDefault with
            Oscillators =
                [ unisonOscillator Saw 0.0 0.34 6 14.0
                  { unisonOscillator Saw 0.0 0.24 6 14.0 with Octave = 1 }
                  { pwmPulse 0.46 0.20 6 14.0 0.18 0.9 with Semitone = 7 } ]
            StereoSpread = 0.6
            SlopCents = 2.0
            Cutoff = 2200.0
            Resonance = 1.2
            KeyTrack = 0.9
            FilterEnvDecay = 0.18
            FilterEnvSustain = 0.5
            FilterEnvAmount = 8.0
            Drive = 1.6
            Attack = 0.012
            Decay = 0.18
            Sustain = 0.72
            Release = 0.25
            VibratoRate = 5.2
            VibratoCents = 9.0
            VibratoDelay = 0.35 }

let hollowLeadCircuit =
    Subtractive
        { voiceDefault with
            Oscillators =
                [ pwmPulse 0.45 0.55 3 12.0 0.30 0.4
                  { unisonOscillator Triangle 0.0 0.18 2 8.0 with Octave = 1 } ]
            StereoSpread = 0.5
            SlopCents = 2.0
            Cutoff = 2600.0
            Resonance = 1.0
            KeyTrack = 0.9
            FilterEnvDecay = 0.2
            FilterEnvSustain = 0.5
            FilterEnvAmount = 8.0
            Drive = 1.5
            Attack = 0.01
            Decay = 0.2
            Sustain = 0.75
            Release = 0.2
            VibratoRate = 5.2
            VibratoCents = 10.0
            VibratoDelay = 0.3 }

let lushPadCircuit =
    Subtractive
        { voiceDefault with
            Oscillators =
                [ unisonOscillator Saw 0.0 0.45 4 14.0
                  unisonOscillator Triangle 0.0 0.35 4 14.0
                  pwmPulse 0.48 0.20 4 14.0 0.20 0.12 ]
            StereoSpread = 1.0
            SlopCents = 3.0
            Cutoff = 1500.0
            Resonance = 0.7
            KeyTrack = 0.5
            FilterEnvAttack = 1.4
            FilterEnvDecay = 1.8
            FilterEnvSustain = 0.55
            FilterEnvAmount = 7.0
            Drive = 1.2
            Attack = 1.1
            Decay = 0.7
            Sustain = 0.85
            Release = 1.8 }

let bloomPadCircuit =
    AdditiveMorph
        { Partials =
              [ { Harmonic = 1; Level = 0.7; FadeInSeconds = 0.0 }
                { Harmonic = 2; Level = 0.5; FadeInSeconds = 0.8 }
                { Harmonic = 3; Level = 0.38; FadeInSeconds = 1.6 }
                { Harmonic = 4; Level = 0.28; FadeInSeconds = 2.4 }
                { Harmonic = 5; Level = 0.20; FadeInSeconds = 3.2 }
                { Harmonic = 6; Level = 0.13; FadeInSeconds = 4.0 }
                { Harmonic = 7; Level = 0.08; FadeInSeconds = 5.0 }
                { Harmonic = 8; Level = 0.05; FadeInSeconds = 6.0 } ]
          VibratoRate = 0.4
          VibratoDepth = 4.0
          VibratoDelay = 0.8
          Attack = 1.2
          AmpRelease = 2.5
          Drive = 1.05 }

let ensemblePadCircuit =
    Subtractive
        { voiceDefault with
            Oscillators =
                [ unisonOscillator Saw 0.0 0.30 7 18.0
                  unisonOscillator Saw 4.0 0.30 7 18.0
                  { unisonOscillator Triangle 0.0 0.22 7 18.0 with Octave = 1 } ]
            StereoSpread = 1.0
            SlopCents = 3.0
            Cutoff = 1600.0
            Resonance = 0.7
            KeyTrack = 0.5
            FilterEnvAttack = 1.5
            FilterEnvDecay = 2.0
            FilterEnvSustain = 0.6
            FilterEnvAmount = 6.0
            Drive = 1.2
            Attack = 1.3
            Decay = 0.8
            Sustain = 0.85
            Release = 2.2
            ChorusDepth = 0.008
            ChorusRate = 0.35
            ChorusAmount = 0.3 }

let darkPadCircuit =
    Subtractive
        { voiceDefault with
            Oscillators =
                [ unisonOscillator Triangle 0.0 0.52 2 7.0
                  { unisonOscillator Saw 0.0 0.22 2 9.0 with Octave = -1 } ]
            StereoSpread = 0.8
            SlopCents = 1.0
            Cutoff = 1500.0
            Resonance = 0.95
            KeyTrack = 0.5
            FilterEnvAttack = 1.3
            FilterEnvDecay = 1.8
            FilterEnvSustain = 0.55
            FilterEnvAmount = 6.0
            Drive = 1.2
            Attack = 1.4
            Decay = 1.0
            Sustain = 0.85
            Release = 2.8
            ChorusDepth = 0.008
            ChorusRate = 0.30
            ChorusAmount = 0.28 }

let polyPadCircuit =
    Subtractive
        { voiceDefault with
            Oscillators =
                [ pwmPulse 0.5 0.34 4 13.0 0.28 0.10
                  unisonOscillator Saw 0.0 0.24 4 13.0
                  unisonOscillator Saw 6.0 0.20 4 13.0
                  { unisonOscillator Triangle 0.0 0.18 4 13.0 with Octave = 1 } ]
            StereoSpread = 1.0
            SlopCents = 2.5
            Cutoff = 1900.0
            Resonance = 0.9
            KeyTrack = 0.5
            FilterEnvAttack = 1.3
            FilterEnvDecay = 1.9
            FilterEnvSustain = 0.6
            FilterEnvAmount = 6.0
            Drive = 1.2
            Attack = 1.1
            Decay = 0.8
            Sustain = 0.85
            Release = 2.2
            ChorusDepth = 0.008
            ChorusRate = 0.4
            ChorusAmount = 0.32 }

let brightPluckCircuit =
    Subtractive
        { voiceDefault with
            Oscillators =
                [ unisonOscillator Saw 0.0 0.6 2 10.0
                  unisonOscillator (Pulse 0.30) 0.0 0.35 2 10.0 ]
            StereoSpread = 0.35
            SlopCents = 1.5
            Cutoff = 3400.0
            Resonance = 0.9
            KeyTrack = 0.8
            FilterEnvDecay = 0.07
            FilterEnvSustain = 0.04
            FilterEnvAmount = 20.0
            Drive = 1.5
            Attack = 0.001
            Decay = 0.35
            Sustain = 0.0
            Release = 0.14
            PitchDropCents = 28.0
            PitchDropSeconds = 0.008 }

let pluckedStringCircuit =
    StringPluck
        { Damping = 0.995
          Tone = 2600.0
          Drive = 1.2 }

let roundPluckCircuit =
    Subtractive
        { voiceDefault with
            Oscillators =
                [ { unisonOscillator Triangle 0.0 0.5 2 8.0 with PhaseStart = Some 0.0 }
                  { unisonOscillator (Pulse 0.22) 0.0 0.25 2 8.0 with Octave = 1 } ]
            SubOctaves = 1.0
            SubLevel = 0.35
            StereoSpread = 0.3
            SlopCents = 1.0
            Cutoff = 3000.0
            Resonance = 0.8
            KeyTrack = 0.8
            FilterEnvDecay = 0.08
            FilterEnvSustain = 0.03
            FilterEnvAmount = 16.0
            Drive = 1.4
            Attack = 0.001
            Decay = 0.4
            Sustain = 0.0
            Release = 0.15
            PitchDropCents = 20.0
            PitchDropSeconds = 0.008 }

let singingPluckCircuit =
    Subtractive
        { voiceDefault with
            Oscillators =
                [ pwmPulse 0.38 0.55 2 8.0 0.30 0.6
                  { unisonOscillator Triangle 0.0 0.16 2 8.0 with Octave = 1 } ]
            StereoSpread = 0.3
            SlopCents = 1.2
            Cutoff = 2600.0
            Resonance = 0.8
            KeyTrack = 0.75
            FilterEnvDecay = 0.18
            FilterEnvSustain = 0.15
            FilterEnvAmount = 10.0
            Drive = 1.3
            Attack = 0.002
            Decay = 0.5
            Sustain = 0.0
            Release = 0.3
            PitchDropCents = 12.0
            PitchDropSeconds = 0.012
            ChorusDepth = 0.005
            ChorusRate = 0.5
            ChorusAmount = 0.2 }

let arpKeysCircuit =
    Subtractive
        { voiceDefault with
            Oscillators =
                [ unisonOscillator Saw 0.0 0.5 2 9.0
                  pwmPulse 0.5 0.4 2 9.0 0.15 2.2 ]
            StereoSpread = 0.4
            SlopCents = 1.5
            Cutoff = 1800.0
            Resonance = 0.8
            KeyTrack = 0.7
            FilterEnvDecay = 0.2
            FilterEnvSustain = 0.4
            FilterEnvAmount = 8.0
            Drive = 1.4
            Attack = 0.004
            Decay = 0.3
            Sustain = 0.6
            Release = 0.22 }

let electricKeysCircuit =
    Subtractive
        { voiceDefault with
            Oscillators =
                [ unisonOscillator Triangle 0.0 0.42 2 6.0
                  pwmPulse 0.5 0.28 2 6.0 0.16 1.4
                  { unisonOscillator Saw 0.0 0.14 2 6.0 with Octave = 1 } ]
            StereoSpread = 0.35
            SlopCents = 1.2
            Cutoff = 2000.0
            Resonance = 0.7
            KeyTrack = 0.65
            FilterEnvDecay = 0.25
            FilterEnvSustain = 0.45
            FilterEnvAmount = 6.0
            Drive = 1.3
            Attack = 0.006
            Decay = 0.32
            Sustain = 0.62
            Release = 0.25 }

let tineKeysCircuit =
    Modal
        { Modes =
              [ { Ratio = 1.0; DecaySeconds = 1.5; Gain = 1.0 }
                { Ratio = 2.0; DecaySeconds = 1.1; Gain = 0.40 }
                { Ratio = 3.0; DecaySeconds = 0.75; Gain = 0.18 }
                { Ratio = 4.0; DecaySeconds = 0.5; Gain = 0.10 }
                { Ratio = 5.0; DecaySeconds = 0.3; Gain = 0.05 } ]
          StrikeNoise = 0.08
          StrikeDecay = 0.005
          StrikeBrightness = 2200.0
          Attack = 0.006
          Drive = 1.15 }

let organCircuit =
    AdditiveMorph
        { Partials =
              [ { Harmonic = 1; Level = 0.60; FadeInSeconds = 0.0 }
                { Harmonic = 2; Level = 0.50; FadeInSeconds = 0.0 }
                { Harmonic = 3; Level = 0.38; FadeInSeconds = 0.0 }
                { Harmonic = 4; Level = 0.28; FadeInSeconds = 0.0 }
                { Harmonic = 6; Level = 0.18; FadeInSeconds = 0.0 }
                { Harmonic = 8; Level = 0.12; FadeInSeconds = 0.0 } ]
          VibratoRate = 0.6
          VibratoDepth = 3.0
          VibratoDelay = 0.15
          Attack = 0.01
          AmpRelease = 0.15
          Drive = 1.3 }

let airCircuit =
    NoiseTexture
        { BandLow = 6500.0
          BandHigh = 13500.0
          Movement = 0.1
          MovementDepth = 0.5
          LowCut = 4500.0
          Attack = 1.8
          ReleaseSeconds = 2.5 }

let snareCircuit =
    Percussion
        { BurstLevel = 0.85
          NoiseDecay = 0.11
          NoiseLowPass = 9500.0
          NoiseHighPass = 0.0
          ToneShape = Triangle
          TonePitch = 185.0
          ToneDropCents = -350.0
          ToneDropSeconds = 0.04
          ToneDecay = 0.09
          ToneLevel = 0.4
          Drive = 1.5
          ReverbAmount = 0.0 }

let hatCircuit =
    Percussion
        { BurstLevel = 0.7
          NoiseDecay = 0.045
          NoiseLowPass = 16000.0
          NoiseHighPass = 7500.0
          ToneShape = Triangle
          TonePitch = 800.0
          ToneDropCents = 0.0
          ToneDropSeconds = 0.01
          ToneDecay = 0.001
          ToneLevel = 0.0
          Drive = 1.3
          ReverbAmount = 0.0 }

let riserCircuit =
    Riser
        { RiseSemitones = 24.0
          NoiseLevel = 0.25
          FilterStart = 350.0
          FilterEnd = 9000.0
          Resonance = 1.2
          Drive = 1.6
          ReverbAmount = 0.35 }
