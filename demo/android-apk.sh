#!/bin/sh
# android-apk.sh IMAGE OUT.apk [test] [gpu-check] [vr] [xrsim] -- stage's playground as an Android app (demo/android.lisp):
# vessel's host/android/build-apk.sh with the files it loads packed as assets, from the workspace stage is in
# (VESSEL_WORKSPACE, else the directory above stage).  IMAGE is modus's Linux AArch64 CLI.  "test" adds the asset
# stage-test (demo/android-test.lisp checks the running game: "== " lines in logcat); "gpu-check" draws
# demo/gpu-check.lisp's scene instead of the playground.  "vr" makes a headset's app (a Quest's: OpenXR, the
# playground's XR rig); "xrsim" with it packs vessel's xrsim as the runtime, a headset with no hardware for an
# emulator, played by demo/vr-test.script, its frames dumped as xr-NNN.ppm in the app's data dir.
set -eu
HERE=$(cd "$(dirname "$0")" && pwd)
STAGE=$(cd "$HERE/.." && pwd)
WS=${VESSEL_WORKSPACE:-$(dirname "$STAGE")}
A=$(mktemp -d); trap 'rm -rf "$A"' EXIT
mkdir -p "$A/vessel/src" "$A/modus/net" "$A/json-simple/src" "$A/stage/src" "$A/stage/kiln" "$A/stage/demo"
for f in android-jni android-host android-ui-widgets qr android-ui-app android-services ios-swift \
         mac-window gpu gamepad sound xr; do
  cp "$WS/vessel/src/$f.lisp" "$A/vessel/src/"
done
cp "$WS/modus/net/term.lisp" "$A/modus/net/"
cp "$WS/json-simple/src/"*.lisp "$A/json-simple/src/"
cp "$STAGE/src/"*.lisp "$A/stage/src/"
cp "$STAGE/kiln/kiln.lisp" "$A/stage/kiln/"
cp "$STAGE/demo/playground.lisp" "$STAGE/demo/gpu-check.lisp" "$STAGE/demo/android-test.lisp" "$A/stage/demo/"
for opt in "${3:-}" "${4:-}" "${5:-}" "${6:-}"; do
  case $opt in
    "") ;;
    test) echo test > "$A/stage-test" ;;
    gpu-check) echo gpu-check > "$A/stage-scene" ;;
    vr) echo vr > "$A/stage-vr"; export MODUS_ANDROID_VR=1 ;;
    xrsim) sh "$WS/vessel/host/xrsim/build.sh" android >&2
           export MODUS_ANDROID_XRSIM="$WS/vessel/host/xrsim/libxrsim.so"
           cp "$STAGE/demo/vr-test.script" "$A/"
           printf 'XRSIM_SCRIPT=@vr-test.script\nXRSIM_LOG=@xrsim.log\nXRSIM_DUMP=@xr\nXRSIM_DUMP_FRAMES=%s\nXRSIM_SIZE=%s\n' \
             "${XRSIM_DUMP_FRAMES:-30,100,150,200,260}" "${XRSIM_SIZE:-480x528}" > "$A/xrsim.env" ;;
    *) echo "android-apk.sh: test, gpu-check, vr, xrsim, or nothing" >&2; exit 2 ;;
  esac
done
MODUS_ANDROID_ASSETS=$A sh "$WS/vessel/host/android/build-apk.sh" "$1" "$2" "$STAGE/demo/android.lisp"
