#!/bin/zsh
# The explicit, documented run that checks the real AudioTrack route (src/Fonia.Device.Android.Track/AudioTrackSystem.fs).
# It is NOT part of the ordinary build or of `dotnet fsi build.fsx all`: it needs the android workload, a JDK 17 to 21,
# the Android SDK and the emulator image Nexus_9_API_33 (x86_64), and it takes a few minutes.
#
# What it does: builds tools/android/play for android-x64, starts the emulator headless and mute (-no-audio: nothing reaches
# this machine's output), installs the application, plays the README score once by the track route (0.75 s, peak 0.09),
# and compares the floats that the route handed to android.media.AudioTrack.write (captured after the call, one point
# below the loop's bytes) with the offline render, bit for bit. It exits 0 only when the report says they are equal.
#
# usage: check-track.sh [log folder]      (the report goes to <log folder>/report.txt; default: a folder under $TMPDIR)
# environment: SDK (default ~/Library/Android/sdk), JDK (default jdk-21), AVD (default Nexus_9_API_33)
SDK=${SDK:-$HOME/Library/Android/sdk}
JDK=${JDK:-/Library/Java/JavaVirtualMachines/jdk-21.jdk/Contents/Home}
AVD=${AVD:-Nexus_9_API_33}
ADB=$SDK/platform-tools/adb
HERE=${0:A:h}
LOG=${1:-${TMPDIR:-/tmp}/fonia-check-track}
mkdir -p $LOG
STARTED=""

cleanup() {
  [ -n "$STARTED" ] && $ADB emu kill > /dev/null 2>&1
}
trap cleanup EXIT

cd $HERE
rm -rf bin obj
dotnet build -c Release -p:JavaSdkDirectory=$JDK -p:AndroidSdkDirectory=$SDK > $LOG/build.txt 2>&1 || { echo "BUILD FAILED, see $LOG/build.txt"; exit 2; }

if ! $ADB devices | grep -q "emulator-.*device$"; then
  nohup $SDK/emulator/emulator -avd $AVD -no-window -no-audio -no-snapshot-save -no-boot-anim -gpu swiftshader_indirect > $LOG/emulator.txt 2>&1 &
  STARTED=$!
  $ADB wait-for-device
  for i in $(seq 1 120); do
    [ "$($ADB shell getprop sys.boot_completed 2> /dev/null | tr -d '\r')" = "1" ] && break
    sleep 3
  done
fi

$ADB install -r bin/Release/net10.0-android/android-x64/org.fonia.androidplay-Signed.apk > $LOG/install.txt 2>&1 || { echo "INSTALL FAILED, see $LOG/install.txt"; exit 2; }
$ADB shell am force-stop org.fonia.androidplay
$ADB logcat -c
ACTIVITY=$($ADB shell cmd package resolve-activity --brief org.fonia.androidplay | tail -1 | tr -d '\r')
$ADB shell am start -n $ACTIVITY --es route track > /dev/null
for i in $(seq 1 60); do
  sleep 2
  $ADB logcat -d -s FoniaPlay:I | grep -q "play: done" && break
done
$ADB logcat -d -s FoniaPlay:I | sed 's/^.*FoniaPlay *: //' > $LOG/report.txt
cat $LOG/report.txt
grep -q "THE BYTES HANDED TO THE SYSTEM EQUAL THE RENDER" $LOG/report.txt && grep -q "THE FLOATS HANDED TO AUDIOTRACK EQUAL THE RENDER" $LOG/report.txt
