#!/bin/bash
set -u
mode="$1"
shift
mkdir -p "$HOME" "$XDG_RUNTIME_DIR"
chmod 700 "$XDG_RUNTIME_DIR"
cat > "$HOME/.asoundrc" <<RC
pcm.fonia_null { type null }
pcm.fonia_file { type file; slave.pcm "null"; file "/work/alsa.raw"; format "raw" }
RC
sink="sink_name=fonia format=float32le rate=48000 channels=2 channel_map=front-left,front-right"
case "$mode" in
pulseaudio)
  pulseaudio -n --daemonize=yes --exit-idle-time=-1 --log-target=stderr \
    -L "module-native-protocol-unix" -L "module-null-sink $sink"
  ;;
pipewire)
  if [ -z "${DBUS_SESSION_BUS_ADDRESS:-}" ]; then
    exec dbus-run-session -- bash "$0" "$mode" "$@"
  fi
  pipewire >/work/pipewire.log 2>&1 &
  sleep 1
  wireplumber >/work/wireplumber.log 2>&1 &
  sleep 1
  pipewire-pulse >/work/pipewire-pulse.log 2>&1 &
  sleep 1
  pactl load-module module-null-sink sink_name=fonia rate=48000 channels=2 channel_map=front-left,front-right
  pactl set-default-sink fonia
  ;;
none) ;;
esac
pactl set-default-sink fonia 2>/dev/null || true
pactl info 2>&1 | grep -E "Server (Name|Version)|Default Sink" || true
"$@"
