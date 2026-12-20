#!/bin/bash
set -eu
root="$(cd "$(dirname "$0")/../../.." && pwd)"
here="tools/containers/linux-audio"
out="${FONIA_CONTAINER_OUT:-${TMPDIR:-/tmp}/fonia-linux-audio-out}"
mkdir -p "$out"
chmod 777 "$out"
docker run --rm --user 1000:1000 \
  -e HOME=/tmp/h -e XDG_RUNTIME_DIR=/tmp/run -e DOTNET_CLI_HOME=/tmp/h \
  -e DOTNET_NOLOGO=1 -e DOTNET_CLI_TELEMETRY_OPTOUT=1 -e FONIA_OUT=/work \
  --tmpfs /tmp:exec,mode=1777 \
  -v "$root:/src:ro" -v "$out:/work" \
  "${FONIA_CONTAINER_IMAGE:-fonia-linux-audio}" bash "/src/$here/inside.sh" "$@"
