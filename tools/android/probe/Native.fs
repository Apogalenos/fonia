namespace Fonia.AndroidProbe

open System.Runtime.InteropServices

module Native =

    [<DllImport("aaudio")>]
    extern int AAudio_createStreamBuilder(nativeint& builder)

    [<DllImport("aaudio")>]
    extern nativeint AAudio_convertResultToText(int result)

    [<DllImport("aaudio")>]
    extern int AAudioStreamBuilder_openStream(nativeint builder, nativeint& stream)

    [<DllImport("aaudio")>]
    extern int AAudioStreamBuilder_delete(nativeint builder)

    [<DllImport("aaudio")>]
    extern void AAudioStreamBuilder_setDirection(nativeint builder, int direction)

    [<DllImport("aaudio")>]
    extern void AAudioStreamBuilder_setSampleRate(nativeint builder, int rate)

    [<DllImport("aaudio")>]
    extern void AAudioStreamBuilder_setChannelCount(nativeint builder, int channels)

    [<DllImport("aaudio")>]
    extern void AAudioStreamBuilder_setFormat(nativeint builder, int format)

    [<DllImport("aaudio")>]
    extern void AAudioStreamBuilder_setSharingMode(nativeint builder, int mode)

    [<DllImport("aaudio")>]
    extern void AAudioStreamBuilder_setPerformanceMode(nativeint builder, int mode)

    [<DllImport("aaudio")>]
    extern void AAudioStreamBuilder_setBufferCapacityInFrames(nativeint builder, int frames)

    [<DllImport("aaudio")>]
    extern void AAudioStreamBuilder_setFramesPerDataCallback(nativeint builder, int frames)

    [<DllImport("aaudio")>]
    extern void AAudioStreamBuilder_setDataCallback(nativeint builder, nativeint callback, nativeint userData)

    [<DllImport("aaudio")>]
    extern void AAudioStreamBuilder_setErrorCallback(nativeint builder, nativeint callback, nativeint userData)

    [<DllImport("aaudio")>]
    extern int AAudioStream_close(nativeint stream)

    [<DllImport("aaudio")>]
    extern int AAudioStream_requestStart(nativeint stream)

    [<DllImport("aaudio")>]
    extern int AAudioStream_requestStop(nativeint stream)

    [<DllImport("aaudio")>]
    extern int AAudioStream_getState(nativeint stream)

    [<DllImport("aaudio")>]
    extern int AAudioStream_getSampleRate(nativeint stream)

    [<DllImport("aaudio")>]
    extern int AAudioStream_getChannelCount(nativeint stream)

    [<DllImport("aaudio")>]
    extern int AAudioStream_getFormat(nativeint stream)

    [<DllImport("aaudio")>]
    extern int AAudioStream_getFramesPerBurst(nativeint stream)

    [<DllImport("aaudio")>]
    extern int AAudioStream_getBufferSizeInFrames(nativeint stream)

    [<DllImport("aaudio")>]
    extern int AAudioStream_getBufferCapacityInFrames(nativeint stream)

    [<DllImport("aaudio")>]
    extern int AAudioStream_getFramesPerDataCallback(nativeint stream)

    [<DllImport("aaudio")>]
    extern int AAudioStream_getPerformanceMode(nativeint stream)

    [<DllImport("aaudio")>]
    extern int AAudioStream_getSharingMode(nativeint stream)

    [<DllImport("aaudio")>]
    extern int AAudioStream_getDeviceId(nativeint stream)

    [<DllImport("aaudio")>]
    extern int AAudioStream_getXRunCount(nativeint stream)

    [<DllImport("aaudio")>]
    extern int64 AAudioStream_getFramesWritten(nativeint stream)

    [<DllImport("aaudio")>]
    extern int AAudioStream_setBufferSizeInFrames(nativeint stream, int frames)

    [<DllImport("aaudio")>]
    extern int AAudioStream_write(nativeint stream, nativeint buffer, int frames, int64 timeoutNanoseconds)

    [<DllImport("aaudio")>]
    extern int AAudio_noSuchFunctionOfOurs(int unused)

    [<DllImport("absent_audio_library")>]
    extern int FoniaNoSuchFunction(int unused)
