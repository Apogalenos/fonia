namespace Fonia.Ui

/// <summary>
/// The system sounds by name, for a XAML file: the compiler of the XAML refuses a name that is not one of these.
/// </summary>
/// <remarks>
/// The names are those of the module SystemSound with a capital first letter; a test keeps the two lists the same.
/// </remarks>
type SystemSoundName =
    | Tap = 0
    | Press = 1
    | Release = 2
    | ToggleOn = 3
    | ToggleOff = 4
    | Tick = 5
    | KeyStroke = 6
    | Select = 7
    | Success = 8
    | Failure = 9
    | Warning = 10
    | Information = 11
    | Question = 12
    | Denied = 13
    | Correct = 14
    | Wrong = 15
    | Add = 16
    | Remove = 17
    | Edit = 18
    | Save = 19
    | Undo = 20
    | Redo = 21
    | Copy = 22
    | Paste = 23
    | Notify = 24
    | Send = 25
    | Receive = 26
    | Mention = 27
    | Reminder = 28
    | Invite = 29
    | Ring = 30
    | HangUp = 31
    | Alarm = 32
    | TimerStart = 33
    | TimerDone = 34
    | Countdown = 35
    | Snooze = 36
    | Hour = 37
    | Urgent = 38
    | AllClear = 39
    | Scan = 40
    | Capture = 41
    | Connect = 42
    | Disconnect = 43
    | Lock = 44
    | Unlock = 45
    | Charging = 46
    | BatteryLow = 47
    | Start = 48
    | Step = 49
    | Complete = 50
    | Pause = 51
    | Resume = 52
    | Cancel = 53
    | Refresh = 54
    | Transfer = 55
    | Bleep = 56
    | Clack = 57
    | Tack = 58
    | Info = 59
    | Error = 60
    | Beep = 61
    | Woo = 62
    | Foop = 63
    | Tuck = 64
    | Woah = 65
    | Fatal = 66
    | Flock = 67
    | Sha = 68
    | Spin = 69

/// <summary>
/// How strongly a sound of a control is played, for a XAML file.
/// </summary>
type SoundStrength =
    | Normal = 0
    | Soft = 1
    | Strong = 2
