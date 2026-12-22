namespace Fonia.Device.Windows

open System

module Identifiers =

    let enumeratorClass = Guid "BCDE0395-E52F-467C-8E3D-C4579291692E"
    let enumeratorInterface = Guid "A95664D2-9614-4F35-A746-DE8DB63617E6"
    let deviceInterface = Guid "D666063F-1587-4E43-81F1-B948E807363F"
    let audioClientInterface = Guid "1CB9AD4C-DBFA-4C32-B178-C2F568A703B2"
    let audioClient3Interface = Guid "7ED4EE07-8E67-4CD4-8C1A-2B7A5987AD42"
    let renderClientInterface = Guid "F294ACFC-3146-4483-A7BF-ADDCA7C260E2"
    let propertyStoreInterface = Guid "886D8EEB-8CF2-4446-8D02-CDBA1DBDCF99"
    let floatSubFormat = Guid "00000003-0000-0010-8000-00AA00389B71"
    let friendlyNameKey = Guid "A45C254E-DF1C-4EFD-8020-67D146A850E0"
    let endpointFormFactorKey = Guid "1DA5D803-D492-4EDD-8C23-E0C0FFEE7F0E"
    let audioEngineDeviceFormatKey = Guid "F19F064D-082C-4E27-BC73-6882A1BB8E4C"
    let deviceInstanceIdKey = Guid "78C34FC8-104A-4ACA-9EA4-524D52996E57"
    let manufacturerNumber = 13
    let friendlyNameNumber = 14
    let enumeratorNameNumber = 24
    let formFactorNumber = 0
    let deviceFormatNumber = 0
    let instanceIdNumber = 256

    module Slots =
        let release = 2
        let enumeratorGetDefaultAudioEndpoint = 4
        let deviceActivate = 3
        let deviceOpenPropertyStore = 4
        let deviceGetId = 5
        let clientInitialize = 3
        let clientGetBufferSize = 4
        let clientGetStreamLatency = 5
        let clientGetCurrentPadding = 6
        let clientIsFormatSupported = 7
        let clientGetMixFormat = 8
        let clientGetDevicePeriod = 9
        let clientStart = 10
        let clientStop = 11
        let clientReset = 12
        let clientSetEventHandle = 13
        let clientGetService = 14
        let client3GetSharedModeEnginePeriod = 18
        let renderGetBuffer = 3
        let renderReleaseBuffer = 4
        let propertyStoreGetValue = 5

    [<Literal>]
    let SharedMode = 0

    [<Literal>]
    let EventCallbackFlag = 0x00040000

    [<Literal>]
    let RenderFlow = 0

    [<Literal>]
    let ConsoleRole = 0

    [<Literal>]
    let AllContexts = 0x17u

    [<Literal>]
    let MultithreadedApartment = 0u

    [<Literal>]
    let SilentBufferFlag = 2

    [<Literal>]
    let ReadAccess = 0
