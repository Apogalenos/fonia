# Reference vector format

A reader in another language needs the vector files, the manifest and the
name rule below. Nothing else is implied.

## Vector file

A vector named `a/b` is stored at `<vectors>/a/b.f64`. The file has no header
and no padding: the elements follow in row-major (C) order, one after another,
each as eight bytes of IEEE 754 binary64, little-endian. A vector is 1-D or
2-D. A `3x4` vector stores rows first, left to right.

Read `count * 8` bytes (the count comes from the manifest) and decode each
eight-byte group as a little-endian float64. The bytes keep the exact bit
pattern, including negative zero, subnormals, infinities and NaN payloads; a
reader that must preserve them reads the raw bits rather than converting to a
host float and back.

## Integers beyond 53 bits

A 64-bit integer (a generator word) is not exact in a binary64. Such a value is stored as two elements, its high 32 bits
then its low 32 bits, each an exact non-negative integer below 2^32; the reader joins them as `high * 2^32 + low` in a
64-bit integer type. No other form of integer is used (`tools/oracles/sets/noise.md`).

## Manifest

`<vectors>/MANIFEST.sha256` is UTF-8 with LF line ends, no header, no comments
and no blank lines, and a final LF after the last line. Each line has five
fields separated by single TAB characters:

1. the path relative to the vectors folder, with forward slashes and `.f64`;
2. the SHA-256 of the file's bytes, 64 lowercase hex digits;
3. the element count, decimal, no sign and no leading zeros;
4. the shape: dimension sizes joined by `x`, such as `12` or `3x4`;
5. the generator versions: `python=... numpy=... scipy=... mpmath=...`.

Lines are sorted by field 1 in plain Unicode code-point order. The manifest is
regenerated whole by `generate.py all` and covers every set; it is never merged with an older file.

## Names

A vector name is its path without `.f64`. It may contain only `a-z`, `0-9`,
`-`, `_` and `/`, and no segment may be empty, `.` or `..`. The generator
checks this when a set is registered and refuses an invalid name.

To find a vector, take its name, append `.f64`, and look it up under the
vectors folder. To verify it, compare the SHA-256 of its bytes with field 2 of
its manifest line.

## Selftest vectors

The `selftest` set (`tools/oracles/sets/selftest.py`) has three vectors. A set is one module there; the contract a
module meets is in `tools/oracles/README.md`, and the manifest always covers every set (`generate.py all`).

- `selftest/awkward`, shape `12`: the twelve doubles whose IEEE bit patterns,
  in order, are `8000000000000000`, `0000000000000000`, `0000000000000001`,
  `8000000000000001`, `7fefffffffffffff`, `ffefffffffffffff`,
  `0010000000000000`, `7ff0000000000000`, `fff0000000000000`,
  `7ff8000000000000`, `3fb999999999999a`, `3fd5555555555555`.
- `selftest/matrix`, shape `3x4`: the doubles zero to eleven in row-major order.
- `selftest/random`, shape `256`: `numpy.random.Generator(numpy.random.PCG64(20261202)).random(256)`.

## Reproducibility

The same set must give byte-identical files and manifest on every run, from any
working directory, independent of dictionary order, file-system order, locale
and time. No file records a timestamp, host, user or path.

## Kernel hashes

`hashes/` holds, for each numerical kernel, two files that are not vectors (the manifest does not list them): `<name>.input`
and `<name>.sha256`. The input is a block of 32-bit patterns, each as four bytes little-endian, with no header: the
float32 patterns of the kernel's input, or the steps of a phase. The hash file is the SHA-256, 64 lower-case hexadecimal
digits and one LF, of the output block's float32 bit patterns written the same way, one after another. A test applies the
kernel to the stored input and compares the hash; an ahead-of-time target does the same (P1.S16).

`tools/hashes/numerics_hashes.py` writes both files. The input is the first column of a stored table rounded to float32
(or a phase set, named in the tool); the output is evaluated there in numpy float32, one rounding per operation, from the
coefficient bits of the generated F# file, so the stored hash does not come from the kernel it checks.

| Name | Input | Kernel |
|---|---|---|
| `sine-radians` | `numerics/sin-quarter-pi`, 2579 inputs | `Sine.radians` |
| `cosine-radians` | `numerics/cos-quarter-pi`, 2579 inputs | `Cosine.radians` |
| `sine-turns` | `numerics/sin-eighth-turn`, 2579 inputs | `Sine.turns` |
| `cosine-turns` | `numerics/cos-eighth-turn`, 2579 inputs | `Cosine.turns` |
| `phase-sine` | 5152 phases, as steps (uint32): the grid j * 2^20 (4096), both sides of every quarter and eighth (offsets -2 to 2), 1024 steps of `numpy.random.PCG64(20261216)` | `PhaseSine.sine` |
| `phase-cosine` | the same phases | `PhaseSine.cosine` |
| `power-of-two` | the 3015 exponents of `numerics/pow2-wide` rounded to float32, then 17 edges: both infinities, a not-a-number, both zeros, the float32 just below 128, 128, -126, the float32 just below -126, 1e30 and -1e30, plus and minus a half and the float32 beyond it, 127.5 and -125.5 | `PowerOfTwo.body` |
| `hyperbolic-tangent` | the 3607 arguments of `numerics/tanh`, column 0 rounded to float32 | `HyperbolicTangent.Body` |
| `tangent` | the 1995 arguments of `numerics/tan-half-turns`, column 0 rounded to float32 | `Tangent.Body` |

### The kernels of phase 2

The same two files for each kernel of `Fonia.Primitives`, from the stored inputs below; each input is a list of 32-bit words (a double as its low half then its high half, a float32 as its pattern) that the case decodes, and the hash is of the output block's float32 patterns, as above. A test (`tests/Fonia.Primitives.Tests/*HashTests.fs`, through `StoredHash.expectHash`) and the benchmark harness (`benchmarks/Fonia.Kernels.Benchmarks/Cases.fs`, shared by the ahead-of-time heads) decode the words by the same layout and compare both block forms. Every kernel has a scalar and a vector form and both give the stored hash. The tools share no code with the F# kernels and are run with the pinned interpreter (`oracle-venv/bin/python tools/hashes/<tool>.py`); each rewrites its own files only.

| Names | Words of the input | Tool | What the hash stands for |
|---|---|---|---|
| `sine-oscillator-held-a`, `-held-b`, `-gliding-a`, `-gliding-b` (4099, 4099, 1203, 1203 samples) | tag 0 (held) or 1 (gliding), rate, start phase, clock, length, then the frequency or the ramp | `primitives_hashes.py` | the increment of each sample by R1, the phase by C1 as an exact integer running sum, the sine of each phase in float32 from the coefficient bits of the generated files |
| `phase-modulation-held-a`, `-held-b`, `-gliding` (1027 samples) | tag 2 or 3, as above, then the index pattern and the modulating patterns | `primitives_hashes.py` | the same, with the offset of each modulating value by R3 as an exact integer |
| `noise-a`, `-b`, `-c`, `-d` (4099, 4099, 1031, 1027 samples) | the two key words, the start index (each as two words), the length | `primitives_hashes.py` | NumPy's own Philox generator, then the conversion of a word to a number |
| `saw-held-a`, `-held-b`, `-gliding-a`, `saw-backward`; `pulse-held-a`, `-held-b`, `-gliding-a`, `pulse-narrow`; `triangle-held-a`, `-held-b`, `-gliding-a`, `-backward`, `-overlap` | as the sine oscillator (tags 0 and 1); a pulse adds the duty's threshold after the pitch | `primitives_hashes.py` | the naive wave from the phase step minus the residual of each step or corner from the neighbouring increments, in float32 |
| `product-ring`, `-gain`, `-ramped-gain`, `-modulation` (1027 samples) | tag 0 to 3, length, then the factor, the clock or the ramp where the product has one, and the source blocks as patterns | `product_hashes.py` | numpy float32, one rounding per operation, on blocks with pinned edge samples |
| `product-sum` (1027 samples) | tag 4, length, then the first and the second block as patterns, with pinned edge cycles (signs of zero, exact cancellation, ties to even, subnormals, overflow, absorption; no not-a-number) | `product_hashes.py` | numpy float32, one addition per sample, the first block first (P3.S04a) |
| `envelope-chain`, `-decay` (1500, 5003 samples) | clock, length, number of operations, then seven words for each (kind, two clocks, two doubles) | `envelope_hashes.py` | each segment in double from the absolute clock rounded once to float32, the power of two from the coefficient bits, the cut-off |
| `envelope-pieces` (3000 samples) | clock, length, number of segments, then seven words for each (kind 0 straight or 1 exponential, two clocks, two doubles: start value, then end value or octaves; every segment carries its own start value) | `envelope_hashes.py` | the same evaluation of each segment from the absolute clock, the last segment that has started giving the value; for `Envelope.ofSegments` (P3.S04a) |
| `additive-bank-steady`, `-moving` (1027 samples) | rate, clock, length, number of partials, then sixteen words for each partial | `bank_hashes.py` | each partial's sine and level in float32, one multiplication per term, one addition per partial in list order from positive zero |

### The reference renders of phase 3

`docs/spec/reference-renders.md` describes seven renders of six small patches and three impulse responses of a feedback delay;
`tools/hashes/render_hashes.py` writes, for each name below, `render-<name>.samples` (the output's float32 bit patterns, four bytes each,
little-endian, no header: a test that finds a different hash reads this file to say at which sample the first difference is) and
`render-<name>.sha256` (the SHA-256 of exactly those bytes, as the kernels' hashes), and one `render-invariants.json` (the bound and
the measured value of each invariant of section 7 of the specification, keys sorted, two-space indent). The tool renders each sample
and node in turn in explicit float32 and checks itself (the kernels' stored hashes through its per-sample nodes, the closed forms of the
impulse responses, every invariant) before it writes; run with the pinned interpreter, twice, it gives identical files.

| Names | Rate, length | What it is |
|---|---|---|
| `pm-pair` | 48000, 24000 | a sine modulator into a sine carrier (ratio 1:2, 2 radians of index) under an exponential decay |
| `bell` | 48000, 48000 | eight inharmonic partials, each with its own level ramp to zero |
| `noise-burst` | 48000, 12000 | seeded noise under a gain ramped from 1 to 0 |
| `ring-pair` | 44100, 22050 | the product of two sines under a two-segment linear envelope |
| `echo-long`, `echo-one` | 48000, 48000 and 12000 | a short enveloped sine through a feedback delay of 9600 samples (gain 0.5) and of one sample (gain 0.75) |
| `forward-delay` | 48000, 28800 | a sine under an exponential decay that falls through 2^-100, summed with its own copy through a feed-forward delay of 4800 samples (written verbatim: section 3.3 and decision D12); the tool also renders it with a cut write and holds that the two differ (P3.S07a) |
| `impulse-1-half`, `impulse-3-three-quarters`, `impulse-9600-half` | 48000, 128, 1000 and 28801 | the feedback delay alone on a unit impulse (delay 1 gain 0.5; delay 3 gain 0.75; delay 9600 gain 0.5), checked against powers of the gain built by hand |

### Every stored file of phase 3 and the tool that makes it

All tools share no code with the F# engine and are run with the pinned interpreter, `oracle-venv/bin/python tools/hashes/<tool>.py`
(`patch_encoding.py` needs only the standard library). Run again at the tip of phase 3 (P3.S11), each reproduced its stored files with
no file changed.

| Stored | Made by | Held by |
|---|---|---|
| `hashes/product-sum.input`, `.sha256` | `tools/hashes/product_hashes.py` | `tests/Fonia.Primitives.Tests` (the sum), the benchmark's `check` |
| `hashes/envelope-pieces.input`, `.sha256` | `tools/hashes/envelope_hashes.py` | `tests/Fonia.Primitives.Tests` (`Envelope.ofSegments`), the benchmark's `check` |
| `hashes/render-<name>.samples`, `.sha256` for `pm-pair`, `bell`, `noise-burst`, `ring-pair`, `echo-long`, `echo-one`, `forward-delay`, `impulse-1-half`, `impulse-3-three-quarters`, `impulse-9600-half` (twenty files) | `tools/hashes/render_hashes.py` | `tests/Fonia.Render.Tests/ReferenceRenderTests.fs` (samples and hash at every pinned block length), the benchmark's `check` (the hash, through `Render.run`), the three heads of the ahead-of-time spike (the hash and the patch's hash on each target) |
| `hashes/render-invariants.json` | `tools/hashes/render_hashes.py` | the tool itself (the bounds of section 7 of the specification; the engine's tests hold identity with the stored samples) |
| the SHA-256 of the canonical encoding of each fixed patch (in the test source, not a file) | `tools/hashes/patch_encoding.py` (printed) | `tests/Fonia.Patch.Tests/PatchHashTests.fs` |

No audio file is stored: `tools/render_demo.fsx` writes WAV files of the seven reference patches outside the repository, for listening.

## Filter hashes (phase 4)

`tools/hashes/filter_hashes.py` writes the filter files of `hashes/`, some in forms other than the float32 patterns above:

- `filter-signals.input`: the four stored inputs of 512 samples (`signals/impulse-512`, `step-512`, `sweep-512`, `noise-512`) each rounded to float32, as four-byte little-endian patterns, one signal after another (2048 words). It is the shared input of the biquad and state-variable hashes.
- `biquad-<kind>-<set>.sha256` (18) and `svf-a.sha256`, `svf-b.sha256`: the SHA-256 of the float32 patterns of the kernel's outputs on the four inputs, concatenated (a biquad: the four outputs; a state-variable set: the twelve outputs, output by output, each of the four inputs), 64 lower-case hexadecimal digits and one LF.
- `biquad-coefficients.input`: **binary64**, little-endian, no header: the sample rate, then four values per request (the index of the kind, the cut-off in hertz, the quality, the gain in decibels); `biquad-coefficients.sha256`: the SHA-256 of the five coefficients of every request (b0, b1, b2, a1, a2) as binary64 patterns.
- `svf-gains.input`: **binary64**: the sample rate, then two values per request (the cut-off, the quality); `svf-gains.sha256`: the SHA-256 of the five float32 gains of every request (warp, damping, weights 1 to 3) as four-byte patterns.

## Effect references and effect renders (phase 4, P4.S18)

`docs/spec/reference-renders.md`, Part II, defines each effect of ADR-0005 rule 2 as the patch it is and these stored files. Two tools write them,
with the pinned interpreter, run twice to the same bytes: `tools/hashes/effect_patch_hashes.py` (the single effects) and
`tools/hashes/effect_render_hashes.py` (the whole patches). Neither imports anything of the engine; both import the other tools' mirrors.

| Stored | What it is | Made by |
|---|---|---|
| `effect-signals.input` | `impulse-4096`, `noise-4096`, `sine-4096`, `levels-4096`, `noise-512` of `tests/vectors/signals` rounded to float32, one after another (16896 four-byte little-endian patterns) | `effect_patch_hashes.py` |
| `effect-soft-clip.input` | the grid `k / 64`, `k` from -256 to 256, float32 patterns (513) | `effect_patch_hashes.py` |
| `effect-<name>.sha256` for `delay-feedback`, `comb`, `allpass`, `comb-damped`, `tremolo`, `vibrato`, `chorus`, `flanger`, `reverb-schroeder`, `reverb-comb-gains`, `soft-clip-hyperbolic`, `-rational`, `-cubic`, `-hard-clip`, `bitcrush-hold`, `compressor`, `compressor-branching`, `limiter` | the SHA-256 of the float32 patterns of the composed form's output, row 0 then row 1 where the stored vector has two rows (the compressors: output, then gain), 64 lower-case hexadecimal digits and one LF | `effect_patch_hashes.py` |
| `effect-allpass-composed.doubles`, `.sha256` | the all-pass in the composed one-delay-line form evaluated in double, both rows (8192 little-endian binary64 values), and its SHA-256 | `effect_patch_hashes.py` |
| `effect-references.json` | per effect and row: the largest running error bound, the largest distance of the float32 composed form from the stored float64 vector, their largest ratio, and the distance of the composed double form (keys sorted, two-space indent) | `effect_patch_hashes.py` |
| `render-<name>.samples`, `.sha256` for `plucked-reverb`, `chorus-bell`, `recording-echo`, `chain-pluck`, `chain-recording`, `compressed-burst` | as the renders of phase 3 (the output's float32 patterns; their SHA-256) | `effect_render_hashes.py` |
| `render-recording.input`, `.sha256` | the 24000 float32 samples that stand for a WAV file, and their SHA-256 | `effect_render_hashes.py` |
| `render-effects-invariants.json` | the bound, the measured value and the verdict of each invariant of section 18 of the specification | `effect_render_hashes.py` |

The float32 composed form is compared with the stored float64 vector within a running error bound (specification, section 14), not bit for bit;
the stored hash is what the engine must reproduce bit for bit. The swept low-pass on a saw waits for the state-variable filter's moving cut-off (P4.S04).
- `svf-moving-ramp-up|ramp-down|step|edges.sha256`: the SHA-256 of the float32 patterns of the low-pass, band-pass and high-pass outputs one after the other (9600 samples each; 2048 for the edges) of the moving filter; there is no `.input`: the noise (a counter hashed with an integer finaliser, seed 12345) and the cut-off blocks are formulas written in `MovingReference.fs` and in `tools/hashes/filter_hashes.py moving`.
- `source-<name>.sha256` for `line`, `constant`, `line-retargeted`, `constant-retargeted`, `jump`, `chain`, `before-the-start`, `on-the-start`, `inside`, `on-the-end`, `after-the-end`, `minus-zero` (P5.S02): the SHA-256 of the float32 patterns, four bytes each, little-endian, of the values of a parameter's source at every clock from 0 to the scenario's length (1500, 300, 1500, 1024, 400, 1200, then 400 for each of the five line cases, 64); there is no `.input`: a scenario is a first source (a constant, or a line by R2 of `docs/spec/phase-conversions.md`) and a list of changes (sample, target, duration), written in `tools/hashes/source_hashes.py` and in `ParameterSourceTests.fs`; from the sample of a change the value is the line from the old source's value at that sample, in double, to the float32 target, each value rounded once to float32.


## Reference scores (phase 5, P5.S07)

`docs/spec/reference-scores.md` defines the engine of ADR-0015 as a naive procedure, nine scores and these stored files. One tool writes them, with the
pinned interpreter, run twice to the same bytes: `tools/hashes/score_hashes.py`. It imports the other tools' mirrors and nothing of the engine.

| Stored | What it is |
|---|---|
| `score-<name>.script` | the script that was rendered, for `<name>` in `chord`, `ramps`, `steals`, `replace`, `late-w1`, `late-w2`, `late-w3`, `refusals`, `echo-release`, `placed-chord`, `placed-glide`, `placed-steals`, `placed-onechannel` |
| `score-<name>.samples` | the float32 bit patterns of the output (the bed, one channel), four bytes each, little-endian, no header |
| `score-<name>.sha256` | the SHA-256 of exactly those bytes, 64 lower-case hexadecimal digits and one LF |
| `score-<name>.journal` | the journal, one entry per line |
| `score-<name>.blocks` | for the four placed scores only: the per-frame table of the published voices (S45), binary, little-endian, no header, one record for each frame: one byte, the number of Sounding slots, then for each in ascending slot order 33 bytes: the slot (1 byte), the generation (`uint32`), the dry sample's float32 bits (`uint32`), the position `x`, `y`, `z` as `uint64` bits of doubles; empty for a score whose engine delivers only the mix |
| `score-<name>.blocks.sha256` | the SHA-256 of the `.blocks` bytes, 64 lower-case hexadecimal digits and one LF |
| `score-<name>-<layout>.sha256` | for the four placed scores on each layout `one`, `two`, `four`, `five-one`, `seven-one` (Core Audio order) and `headphones`: the SHA-256 of the interleaved frames of the score rendered to that layout (little-endian float32, frame by frame, the layout's channels in its order), 64 lower-case hexadecimal digits and one LF. The listener is fixed: the point (0.25, 0, -0.5) for loudspeakers, the same point with the head turned 30 degrees to the left for headphones; the engine delivers voices for all four scores (the stored `placed-onechannel` script is for an engine that delivers only the mix). Written by `score_layout_hashes.py` from the published voices of `score_hashes.py` and the renderers' mirrors of `place_hashes.py` |
| `score-placed-onechannel-two.frames` | the frames themselves of `placed-onechannel` on `two` (6000 frames x 2 channels, little-endian float32, 48000 bytes), the one small case kept whole |
| `score-invariants.json` | the measured value and the verdict of each invariant of section 7 of the specification (keys sorted, two-space indent) |

**Text files.** ASCII, LF line ends, a final LF, **fields separated by one space**, no blank line, no comment. A test splits each line on `' '`. Whole
numbers are decimal (non-negative; a sample or a count); an event's **value is written as `0x` and the 8 lower-case hexadecimal digits of its IEEE 754
binary32 bit pattern** (so a test reads it with `BitConverter.UInt32BitsToSingle`, never by parsing a decimal); a port's name and a label have no space; an
identity of an instance or of a definition is a decimal whole number (`int64`; definitions 1 `tone`, 2 `tone2`, 3 `echoed`, 4 `voice`, 5 `busecho`, 99 unknown).

**The script.** The first line is `engine <rate> <capacity> <fade>`: the sample rate in hertz, the table's capacity `K`, the steal's fade `F` in samples.
An engine that delivers the dry voices of its placed instances (S28) has the word `voices` after the fade, and an engine with a bus capacity `B` has the
words `buses <B>` after `voices` (or after the fade when `voices` is absent; `B` is zero when the words are absent, S56): `engine <rate> <capacity> <fade> [voices] [buses <B>]`.
Then, in the order they are executed, any number of:

    deliver <kind> <seq> <at> <fields>
    advance <length>

`deliver` hands the event to the engine at the clock the previous `advance` lines reached (the sum of their lengths, 0 at first); `advance` is a call of
that many samples (zero allowed). The fields of an event, by kind (the same in the journal):

| Kind | Fields |
|---|---|
| `start` | `<id> <definition> {<port> <value>}*` |
| `set` | `<id> <port> <value>` |
| `ramp` | `<id> <port> <value> <length>` |
| `release` | `<id>` |
| `placed-start` | `<id> <definition> <x> <y> <z> {<port> <value>}*` (a start with a place, S30; the three coordinates are doubles, each written as `0x` and the 16 lower-case hexadecimal digits of its IEEE 754 binary64 bit pattern) |
| `place` | `<id> <x> <y> <z>` |
| `glide` | `<id> <x> <y> <z> <length>` |
| `flow` | `<id> <port> <layer> <unit> <stamp> <expression>` (P8.S05, S46: the layer is `base`, `all`, `mod:<name>` or `ratio:<name>`; the unit `hertz`, `seconds` or `none`; the stamp `<definition>:<revision>` or `none`; the expression the lower-case hexadecimal digits of `FlowEncoding.encode`, in a journal line the expression with every move from now filled) |
| `remove-layer` | `<id> <port> <name>` (S72: the named additive or ratio modulation is taken away at the effective sample; `base` is not a name and cannot be removed) |
| `replace` | `<definition> <label>` (the definition's number; the label of the definition that takes its place; the definitions are written in section 4 of the specification) |
| `declare-bus` | `<name> <definition> <output>` (S55: a bus of that name whose effect is the definition's version current at the event, delivering to `<output>`, which is `main` or `bus:<name>` of a bus already declared; a bus name has no space and at least one character) |
| `route` | `<id> <destination>` (S55: the instance's destination becomes `main` or `bus:<name>`; a placed voice cannot be routed to a bus, S61) |
| `remove-bus` | `<name>` (S62: the bus takes the closing level line from one at the effective sample to zero over the effect's release time and is removed at the end of that time, accepting no new route and no new bus delivering to it) |

A bus (P10.S08, S55 to S60) is an effect applied to the sum of the instances routed to it: the effect is a definition with exactly one `audio-input` port
and one output (in the reference `busecho`, definition 5), its input port is the bus's sum at the sample and no event can set it (`not-drivable`), the
instances and buses summed into it are added in the order of mixing S58 and S59 from positive zero, and a bus is rendered from the latest declared to the
earliest, adding its output to the bed or to the bus it delivers to.

**The journal.** One entry per line, in the order of application:

    applied <kind> <seq> <requested> <effective> <fields>
    refused <reason> <kind> <seq> <requested> <effective> <fields>
    stole <victim> <seq> <effective> <removal>

`<reason>` is one of `unknown-instance`, `unknown-parameter`, `out-of-range`, `duplicate-identity`, `unknown-definition`, `not-sounding`, `unplaceable` (S32), for a flow `wrong-unit`, `revision-missing`, `revision-differs`, `layer-kind-differs`, `unknown-layer` and `flow-refused` (S49, S68 to S72), and for a bus `unknown-bus`, `duplicate-bus`, `buses-full`, `not-a-bus-effect`, `bus-in-use`, `bus-not-sounding`, `routed-placed` and `not-drivable` (S60). `<requested>` is the event's timestamp and `<effective>` the sample it was applied at (they differ for a late event). A `stole` entry follows the `applied` entry of the start that caused it; `<seq>` is that start's. **Replay**
turns each `applied` and `refused` line into `deliver <kind> <seq> <effective> <fields>` (a `stole` line is dropped: it is derived) in order, at clock 0, and
one `advance` of the total length; the engine must then give the same samples and the same journal, **except that each entry's `<requested>` is its `<effective>`**.

The stored ratio scores `ratio-bend`, `ratio-mix` and `ratio-refusals` (S65 to S73) have the four files `<name>.script`, `<name>.samples`, `<name>.sha256` and `<name>.journal` without the `score-` prefix of the older scores, and their invariants are in `ratio-invariants.json`.
