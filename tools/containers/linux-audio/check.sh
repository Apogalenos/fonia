#!/bin/bash
# The play-and-capture check of the Linux backend (P13.L3). Run from anywhere; it needs Docker and the .NET SDK.
# It is not part of the ordinary test run. It builds the backend, builds the image of this folder if it is missing, and
# runs in containers (worktree mounted read-only, a separate output folder, no privilege):
#   1. PulseAudio with a float32 null sink, the sink's monitor recorded;
#   2. PipeWire with its PulseAudio server and a null sink, the monitor recorded;
#   3. ALSA's `file` PCM (what ALSA was handed is written to a file), no server;
#   4. the selector with no server, which must choose ALSA;
#   5. the plain SDK image, which holds none of the libraries: both interfaces must say LibraryAbsent.
# Each of 1 to 4 plays a stored score (tests/vectors/hashes/score-chord) after half a second of silence and exits 0
# only when every sample from the first sound on equals the stored render bit for bit.
set -u
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../../.." && pwd)"
out="${FONIA_CONTAINER_OUT:-${TMPDIR:-/tmp}/fonia-linux-audio-out}"
export FONIA_CONTAINER_OUT="$out"
failed=0
step() { echo; echo "=== $1"; }
run() { "$here/run.sh" "$@"; }
play="dotnet fsi --quiet /src/tools/containers/linux-audio/playcheck.fsx"

step "build the backend"
(cd "$root" && dotnet build -c Release src/Fonia.Device.Linux 2>&1 | tail -3) || exit 1
step "image"
docker image inspect fonia-linux-audio >/dev/null 2>&1 || docker build -t fonia-linux-audio "$here" || exit 1

step "1. PulseAudio, null sink, monitor captured"
run pulseaudio $play pulse pulseaudio || failed=1
step "2. PipeWire (pipewire-pulse), null sink, monitor captured"
run pipewire $play pulse pipewire || failed=1
step "2b. a source that throws in libpulse's callback, on PulseAudio"
run pulseaudio $play fault pulseaudio-fault || failed=1
step "2c. the same on PipeWire"
run pipewire $play fault pipewire-fault || failed=1
step "3. ALSA, file PCM"
run none $play alsa alsa-file fonia_file || failed=1
step "4. the selector with no server chooses ALSA"
run none $play selector selector-alsa fonia_file || failed=1
step "5. the plain SDK image: both libraries absent"
FONIA_CONTAINER_IMAGE=mcr.microsoft.com/dotnet/sdk:10.0 run none $play absent || failed=1

echo
case "$failed" in
0) echo "CHECK PASSED: outputs in $out" ;;
*) echo "CHECK FAILED: outputs in $out" ;;
esac
exit "$failed"
