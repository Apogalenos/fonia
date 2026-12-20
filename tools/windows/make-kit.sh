#!/bin/sh
# Rebuilds the Windows first-run kits: one zip for each of win-x64 and win-arm64, each complete on its own, the program at the top of the folder
# beside the read-me under the plain name Fonia-Sound-Test.exe.
# Run from anywhere on a machine that has the .NET SDK and, already in its package folder, the runtime packs and the application hosts of both
# platforms. Nothing is downloaded: the restore is given an empty package source, so a missing pack stops the script with the pack's name.
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
kits="${FONIA_KITS:-$PWD/kits}"
hash=$(git -C "$root" rev-parse --short HEAD)
dirty=""
if [ -n "$(git -C "$root" status --porcelain -- src tools tests)" ]; then dirty="-dirty"; fi
stage=$(mktemp -d)
nothing=$(mktemp -d)
trap 'rm -rf "$stage" "$nothing"' EXIT
mkdir -p "$kits"

for pair in win-x64:x64 win-arm64:arm64; do
  rid=${pair%%:*}
  short=${pair##*:}
  name="fonia-windows-kit-$short-$hash$dirty"
  folder="$stage/$short-kit/Fonia-Sound-Test"
  mkdir -p "$folder"
  dotnet publish "$root/tools/windows/first-run" -c Release -r "$rid" --self-contained true \
    -p:PublishSingleFile=true -p:EnableCompressionInSingleFile=true -p:DebugType=None \
    -p:RestoreSources="$nothing" -o "$stage/$short" -nologo -v:q
  cp "$stage/$short/FoniaFirstRun.exe" "$folder/Fonia-Sound-Test.exe"
  sed 's/$/\r/' "$root/tools/windows/kit-files/READ-ME-FIRST.txt" > "$folder/READ-ME-FIRST.txt"
  rm -f "$kits/$name.zip"
  (cd "$stage/$short-kit" && zip -X -9 -r -q "$kits/$name.zip" Fonia-Sound-Test)
  unzip -l "$kits/$name.zip"
  echo "$kits/$name.zip"
done
