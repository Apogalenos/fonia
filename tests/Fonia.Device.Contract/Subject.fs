namespace Fonia.Device.Contract

open Fonia.Output
open Fonia.Device

/// <summary>
/// What the system does when the device is opened and started.
/// </summary>
type Admission =
    | Admitted
    | AdmittedAfterGesture
    | InterfaceAbsent of name: string
    | RefusesStart of status: SystemStatus

/// <summary>
/// Something the system does to a device that is running, after the start.
/// </summary>
type Happening =
    | GestureMade
    | CallTaken
    | CallEnded

/// <summary>
/// One figure a system reports of its latency: what it covers, and the unit it is told in.
/// </summary>
type Reported =
    | ReportedInFrames of covers: Covers
    | ReportedInSeconds of covers: Covers

/// <summary>
/// A shape of the port that a backend's system may or may not have; a rule about a shape applies only to a subject that declares it.
/// </summary>
/// <remarks>
/// OwnPeriod and OwnBurst say how a device that pushes its own blocks sizes them: always one period, or a burst anywhere from the least to the most frames. A subject declares at most one of the two and, when it declares neither, the system dictates the length of every block. OffersRatesUpTo says that the system's offer is every rate up to a bound, not one rate. ReportsLatencyInFrames and ReportsLatencyInSeconds say that the system reports a buffer, a device and a safety offset, in frames or in seconds; ReportsLatencyOf lists the figures a system reports, whichever they are, each with the unit it is told in. RefusesWithStatus is RefusesStartWith the call AudioOutputUnitStart with the status -10851, and CanBeAbsent is AbsentWithout libpulse.so.0: RefusesStartWith declares the call and the code the port's SystemRefused carries when the fake system refuses the start with that code, and AbsentWithout declares what is looked for, which the port's SystemAbsent names. MayReportNothing says that a system reports no latency when the plan gives none, which a system with a buffer always has cannot; the rule on latency asks it only of a subject that declares it. OffersWhatItOpens says that the system knows its offer only for a stream that is open, so the device is opened for the pure grant of the request and offers exactly that grant: one rate, its channels and its encoding. A subject declares the figures it reports and the rule on latency holds it to those and no others. LatencyOnceStarted says that the system has no stream to ask before the start, so the device's latency is known only once it is started: the rule on latency reads it after a start, which must give a reported latency, and a subject that does not declare it is read before any start.
/// </remarks>
type Shape =
    | RefusesWithStatus
    | CanBeAbsent
    | WaitsForGesture
    | ReportsLatencyInFrames
    | ReportsLatencyInSeconds
    | CanBeInterrupted
    | StopsFaultingSource
    | OwnPeriod of frames: int
    | OwnBurst of least: int * most: int
    | OffersRatesUpTo
    | OffersWhatItOpens
    | RefusesStartWith of status: SystemStatus
    | AbsentWithout of name: string
    | MayReportNothing
    | ReportsLatencyOf of figures: Reported list
    | LatencyOnceStarted

/// <summary>
/// How the length of the blocks a device asks of its source is settled.
/// </summary>
/// <remarks>
/// Dictated: the system asks for the lengths the plan names, as a callback does. OwnBlocks: the device chooses each block's length, never below the least or above the most frames, as a loop that writes a period or a burst does.
/// </remarks>
type Blocking =
    | Dictated
    | OwnBlocks of least: int * most: int

/// <summary>
/// What the system under a device does in one run: what it offers, which blocks it asks for in turn, and whether it goes away or refuses the format.
/// </summary>
type Plan =
    {
        /// What the system reports it offers.
        Offer: Destination
        /// The frames of each block the system asks for, in order; zero is a block of nothing; a negative number is the system's fault. A subject that declares OwnPeriod or OwnBurst reads the count of the blocks that are not empty and nothing of their lengths: that many blocks go to the system before it holds the stream back.
        Blocks: int list
        /// Whether, and when, the device goes away.
        Presence: Presence
        /// Whether the system takes the format the device was granted.
        Acceptance: Acceptance
        /// What the system does when the device is opened and started.
        Admission: Admission
        /// The latency the system reports, when it reports one.
        Reports: Latency option
    }

/// <summary>
/// A device opened over the fake of its system-call seam, with what a test needs to watch it.
/// </summary>
/// <remarks>
/// The fake asks the plan's blocks of the source on the caller's thread while Start runs, and Start returns when they have been asked.
/// </remarks>
[<NoEquality; NoComparison>]
type Rig =
    {
        /// The port under test.
        Device: IDevice
        /// The bytes handed to the system, in the granted format, every block after the one before, over every run.
        Heard: unit -> byte[]
        /// One call of the system's callback of that many frames, on the caller's thread, after a start; none when the backend has no callback (a push loop, the simulated device).
        Callback: (int -> unit) option
        /// The system calls its callback once more after the device was stopped; nothing when the backend has no callback.
        Late: unit -> unit
        /// Makes the fake system do something to the device that runs; nothing happens when the device is not in the state the happening needs.
        Happen: Happening -> unit
    }

/// <summary>
/// What a backend gives the contract: its name, the frames of one period of its system, and the function that opens the device.
/// </summary>
[<NoEquality; NoComparison>]
type Subject =
    {
        /// The backend's name, for the reports.
        Name: string
        /// The frames the system asks for at a time; the block sizes of the checks are cut around it.
        Period: int
        /// The encodings the backend's system can offer, the first its natural one; never empty.
        Encodings: SampleEncoding list
        /// The shapes the backend's system has.
        Shapes: Shape list
        /// Opens the device for a plan and a request, or says why it cannot.
        Open: Plan -> Request -> Result<Rig, DeviceFault>
    }

/// <summary>
/// One rule of the contract, stated as a sentence, with the condition under which it applies to a subject and the check itself.
/// </summary>
[<NoEquality; NoComparison>]
type Check =
    {
        /// The rule as a sentence.
        Sentence: string
        /// Whether the rule applies to the subject.
        Applies: Subject -> bool
        /// Verifies the rule over the subject, failing the test when it does not hold.
        Verify: Subject -> unit
    }
