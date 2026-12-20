namespace Fonia

open Fonia.Music

module SystemSound =

    let tap =
        Synth.triangleNote A5
        |> Synth.envelope { Envelope.pluck with Attack = 0.003<s>; Decay = 0.04<s> }
        |> Synth.level 0.403

    let press =
        Synth.triangleNote E4
        |> Synth.detune [ 0.0<cent>; 1200.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.005<s>; Decay = 0.085<s> }
        |> Synth.level 0.224

    let release =
        Synth.triangleNote E5
        |> Synth.envelope { Envelope.pluck with Attack = 0.003<s>; Decay = 0.057<s> }
        |> Synth.level 0.388

    let toggleOn =
        Synth.triangleNote E5
        |> Synth.detune [ 0.0<cent>; 400.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.05<s> }
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.06<s>; Feedback = 0.4 }
        |> Synth.level 0.213

    let toggleOff =
        Synth.triangleNote B4
        |> Synth.detune [ 0.0<cent>; 300.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.05<s> }
        |> Filter.lowPassAt 2500.0<Hz> (Q 0.7)
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.06<s>; Feedback = 0.4 }
        |> Synth.level 0.246

    let tick =
        Synth.sineNote A6
        |> Synth.envelope { Envelope.pluck with Attack = 0.003<s>; Decay = 0.035<s> }
        |> Synth.level 0.395

    let keyStroke =
        Synth.triangleNote D5
        |> Synth.envelope { Envelope.pluck with Attack = 0.003<s>; Decay = 0.03<s> }
        |> Filter.lowPassAt 2200.0<Hz> (Q 0.7)
        |> Synth.level 0.44

    let select =
        Synth.sineNote E5
        |> Synth.detune [ 0.0<cent>; 700.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.008<s>; Decay = 0.09<s> }
        |> Reverb.hall { Reverb.small with Decay = 0.25<s>; Wet = 0.15 }
        |> Synth.level 0.16

    let success =
        Synth.triangleNote C5
        |> Synth.detune [ 0.0<cent>; 400.0<cent>; 700.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.25<s> }
        |> Reverb.hall { Reverb.small with Decay = 0.35<s>; Wet = 0.25 }
        |> Synth.level 0.088

    let failure =
        Synth.triangleNote A4
        |> Synth.detune [ 0.0<cent>; 300.0<cent>; 700.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.008<s>; Decay = 0.30<s> }
        |> Filter.lowPassAt 1400.0<Hz> (Q 0.7)
        |> Reverb.hall { Reverb.small with Decay = 0.35<s>; Wet = 0.25 }
        |> Synth.level 0.075

    let warning =
        Synth.sawNote A4
        |> Synth.detune [ 0.0<cent>; 600.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.08<s> }
        |> Filter.lowPassAt 1600.0<Hz> (Q 0.7)
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.12<s>; Feedback = 0.25 }
        |> Synth.level 0.265

    let information =
        Synth.sineNote G5
        |> Synth.detune [ 0.0<cent>; 700.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.006<s>; Decay = 0.17<s> }
        |> Synth.level 0.137

    let question =
        Synth.sineNote D5
        |> Synth.detune [ 0.0<cent>; 500.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.04<s>; Decay = 0.18<s> }
        |> Synth.level 0.128

    let denied =
        Synth.sawNote A3
        |> Synth.detune [ 0.0<cent>; 100.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.08<s> }
        |> Filter.lowPassAt 900.0<Hz> (Q 0.7)
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.09<s>; Feedback = 0.3 }
        |> Synth.level 0.238

    let correct =
        Synth.sineNote C6
        |> Synth.detune [ 0.0<cent>; 700.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.003<s>; Decay = 0.125<s> }
        |> Synth.level 0.154

    let wrong =
        Synth.sineNote B5
        |> Synth.detune [ 0.0<cent>; 100.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.15<s> }
        |> Filter.lowPassAt 3000.0<Hz> (Q 0.7)
        |> Synth.level 0.147

    let add =
        Synth.triangleNote G5
        |> Synth.detune [ 0.0<cent>; 700.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.078<s> }
        |> Synth.level 0.235

    let remove =
        Synth.triangleNote F5
        |> Synth.detune [ 0.0<cent>; 700.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.078<s> }
        |> Filter.lowPassAt 1800.0<Hz> (Q 0.7)
        |> Synth.level 0.245

    let edit =
        Synth.triangleNote F5
        |> Synth.envelope { Envelope.pluck with Attack = 0.003<s>; Decay = 0.03<s> }
        |> Synth.level 0.409

    let save =
        Synth.sineNote G4
        |> Synth.detune [ 0.0<cent>; 700.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.006<s>; Decay = 0.1<s> }
        |> Reverb.hall { Reverb.small with Decay = 0.3<s>; Wet = 0.2 }
        |> Synth.level 0.17

    let undo =
        Synth.triangleNote D5
        |> Synth.detune [ 0.0<cent>; 500.0<cent>; 1200.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.05<s> }
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.055<s>; Feedback = 0.15 }
        |> Synth.level 0.18

    let redo =
        Synth.triangleNote G5
        |> Synth.detune [ 0.0<cent>; 500.0<cent>; 1200.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.05<s> }
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.055<s>; Feedback = 0.15 }
        |> Synth.level 0.176

    let copy =
        Synth.triangleNote G5
        |> Synth.detune [ 0.0<cent>; 1200.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.06<s> }
        |> Synth.level 0.266

    let paste =
        Synth.triangleNote B4
        |> Synth.detune [ 0.0<cent>; 1200.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.07<s> }
        |> Synth.level 0.247

    let notify =
        Synth.triangleNote A5
        |> Synth.detune [ 0.0<cent>; 900.0<cent>; 1200.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.005<s>; Decay = 0.12<s> }
        |> Reverb.hall { Reverb.small with Decay = 0.3<s>; Wet = 0.25 }
        |> Synth.level 0.099

    let send =
        Synth.triangleNote C6
        |> Synth.detune [ 0.0<cent>; 500.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.05<s> }
        |> Synth.level 0.232

    let receive =
        Synth.triangleNote G5
        |> Synth.detune [ 0.0<cent>; 500.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.05<s> }
        |> Synth.level 0.231

    let mention =
        Synth.sineNote D6
        |> Synth.detune [ 0.0<cent>; 300.0<cent>; 1200.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.06<s> }
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.075<s>; Feedback = 0.2 }
        |> Synth.level 0.144

    let reminder =
        Synth.triangleNote B4
        |> Synth.detune [ 0.0<cent>; 900.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.005<s>; Decay = 0.1<s> }
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.12<s>; Feedback = 0.2 }
        |> Synth.level 0.207

    let invite =
        Synth.triangleNote C4
        |> Synth.detune [ 0.0<cent>; 400.0<cent>; 700.0<cent>; 1200.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.025<s>; Decay = 0.3<s> }
        |> Synth.level 0.102

    let ring =
        Synth.triangleNote A4
        |> Synth.detune [ 0.0<cent>; 700.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.08<s> }
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.25<s>; Feedback = 0.7 }
        |> Synth.envelope { Envelope.pluck with Attack = 0.003<s>; Decay = 1.4<s> }
        |> Synth.level 0.234

    let hangUp =
        Synth.triangleNote A3
        |> Synth.detune [ 0.0<cent>; 500.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.1<s> }
        |> Filter.lowPassAt 900.0<Hz> (Q 0.7)
        |> Synth.level 0.216

    let alarm =
        Synth.sawNote C6
        |> Synth.detune [ 0.0<cent>; 600.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.06<s> }
        |> Filter.lowPassAt 3000.0<Hz> (Q 0.7)
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.35<s>; Feedback = 0.7 }
        |> Synth.envelope { Envelope.pluck with Attack = 0.003<s>; Decay = 0.8<s> }
        |> Synth.level 0.269

    let timerStart =
        Synth.triangleNote B6
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.07<s> }
        |> Synth.level 0.351

    let timerDone =
        Synth.sineNote B5
        |> Synth.detune [ 0.0<cent>; 700.0<cent>; 1200.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.006<s>; Decay = 0.22<s> }
        |> Reverb.hall { Reverb.small with Decay = 0.3<s>; Wet = 0.3 }
        |> Synth.level 0.061

    let countdown =
        Synth.sineNote G3
        |> Synth.envelope { Envelope.pluck with Attack = 0.003<s>; Decay = 0.05<s> }
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.35<s>; Feedback = 0.7 }
        |> Synth.envelope { Envelope.pluck with Attack = 0.003<s>; Decay = 1.0<s> }
        |> Synth.level 0.345

    let snooze =
        Synth.triangleNote D3
        |> Synth.envelope { Envelope.pluck with Attack = 0.005<s>; Decay = 0.09<s> }
        |> Filter.lowPassAt 900.0<Hz> (Q 0.7)
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.06<s>; Feedback = 0.2 }
        |> Synth.level 0.299

    let hour =
        Synth.sineNote D4
        |> Synth.detune [ 0.0<cent>; 700.0<cent>; 1200.0<cent>; 1900.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.006<s>; Decay = 0.24<s> }
        |> Reverb.hall { Reverb.small with Decay = 0.3<s>; Wet = 0.3 }
        |> Synth.level 0.048

    let urgent =
        Synth.sawNote E6
        |> Synth.detune [ 0.0<cent>; 100.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.003<s>; Decay = 0.09<s> }
        |> Synth.level 0.233

    let allClear =
        Synth.triangleNote A5
        |> Synth.detune [ 0.0<cent>; 400.0<cent>; 700.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.006<s>; Decay = 0.16<s> }
        |> Reverb.hall { Reverb.small with Decay = 0.35<s>; Wet = 0.3 }
        |> Synth.level 0.075

    let scan =
        Synth.sineNote Gs3
        |> Synth.envelope { Envelope.pluck with Attack = 0.052<s>; Decay = 0.032<s> }
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.09<s>; Feedback = 0.15 }
        |> Reverb.hall { Reverb.small with Decay = 0.18<s>; Wet = 0.12 }
        |> Synth.level 0.332

    let capture =
        Synth.triangleNote Ds4
        |> Synth.envelope { Envelope.pluck with Attack = 0.010<s>; Decay = 0.075<s> }
        |> Filter.lowPassAt 2200.0<Hz> (Q 0.7)
        |> Synth.level 0.326

    let connect =
        Synth.triangleNote D4
        |> Synth.detune [ 0.0<cent>; 700.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.075<s> }
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.07<s>; Feedback = 0.3 }
        |> Synth.level 0.233

    let disconnect =
        Synth.triangleNote As3
        |> Synth.detune [ 0.0<cent>; 700.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.075<s> }
        |> Filter.lowPassAt 1300.0<Hz> (Q 0.7)
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.07<s>; Feedback = 0.3 }
        |> Synth.level 0.237

    let lock =
        Synth.triangleNote B6
        |> Synth.detune [ 0.0<cent>; 700.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.006<s>; Decay = 0.080<s> }
        |> Filter.lowPassAt 2600.0<Hz> (Q 0.7)
        |> Synth.level 0.313

    let unlock =
        Synth.triangleNote Fs7
        |> Synth.detune [ 0.0<cent>; 700.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.003<s>; Decay = 0.080<s> }
        |> Filter.lowPassAt 3000.0<Hz> (Q 0.7)
        |> Synth.level 0.413

    let charging =
        Synth.triangleNote F4
        |> Synth.detune [ 0.0<cent>; 700.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.040<s>; Decay = 0.180<s> }
        |> Reverb.hall { Reverb.small with Decay = 0.2<s>; Wet = 0.15 }
        |> Synth.level 0.120

    let batteryLow =
        Synth.sawNote F4
        |> Synth.detune [ 0.0<cent>; 300.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.090<s> }
        |> Filter.lowPassAt 700.0<Hz> (Q 0.7)
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.15<s>; Feedback = 0.2 }
        |> Synth.level 0.286

    let start =
        Synth.sawNote B3
        |> Synth.detune [ 0.0<cent>; 700.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.13<s> }
        |> Synth.level 0.176

    let step =
        Synth.triangleNote B2
        |> Synth.envelope { Envelope.pluck with Attack = 0.003<s>; Decay = 0.045<s> }
        |> Synth.level 0.426

    let complete =
        Synth.triangleNote A6
        |> Synth.detune [ 0.0<cent>; 400.0<cent>; 700.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.005<s>; Decay = 0.27<s> }
        |> Reverb.hall { Reverb.small with Decay = 0.25<s>; Wet = 0.25 }
        |> Synth.level 0.086

    let pause =
        Synth.sineNote A2
        |> Synth.detune [ 0.0<cent>; 1200.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.05<s> }
        |> Filter.lowPassAt 1000.0<Hz> (Q 0.7)
        |> Synth.level 0.243

    let resume =
        Synth.sineNote D3
        |> Synth.detune [ 0.0<cent>; 1200.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.05<s> }
        |> Synth.level 0.233

    let cancel =
        Synth.sawNote B2
        |> Synth.detune [ 0.0<cent>; 600.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.09<s> }
        |> Filter.lowPassAt 1000.0<Hz> (Q 0.7)
        |> Synth.level 0.244

    let refresh =
        Synth.sineNote C4
        |> Synth.detune [ 0.0<cent>; 700.0<cent> ]
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.10<s> }
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.055<s>; Feedback = 0.2 }
        |> Synth.level 0.177

    let transfer =
        Synth.sineNote E3
        |> Synth.envelope { Envelope.pluck with Attack = 0.004<s>; Decay = 0.03<s> }
        |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.09<s>; Feedback = 0.4 }
        |> Synth.envelope { Envelope.pluck with Attack = 0.003<s>; Decay = 0.3<s> }
        |> Synth.level 0.404

    let all =
        [ "tap", tap
          "press", press
          "release", release
          "toggleOn", toggleOn
          "toggleOff", toggleOff
          "tick", tick
          "keyStroke", keyStroke
          "select", select
          "success", success
          "failure", failure
          "warning", warning
          "information", information
          "question", question
          "denied", denied
          "correct", correct
          "wrong", wrong
          "add", add
          "remove", remove
          "edit", edit
          "save", save
          "undo", undo
          "redo", redo
          "copy", copy
          "paste", paste
          "notify", notify
          "send", send
          "receive", receive
          "mention", mention
          "reminder", reminder
          "invite", invite
          "ring", ring
          "hangUp", hangUp
          "alarm", alarm
          "timerStart", timerStart
          "timerDone", timerDone
          "countdown", countdown
          "snooze", snooze
          "hour", hour
          "urgent", urgent
          "allClear", allClear
          "scan", scan
          "capture", capture
          "connect", connect
          "disconnect", disconnect
          "lock", lock
          "unlock", unlock
          "charging", charging
          "batteryLow", batteryLow
          "start", start
          "step", step
          "complete", complete
          "pause", pause
          "resume", resume
          "cancel", cancel
          "refresh", refresh
          "transfer", transfer ]
