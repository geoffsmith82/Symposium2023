# Speech To Text demo (FMX)

A minimal FireMonkey app over the Intelligence components: choose an audio
file, play it, transcribe it. It contains no provider-specific code — the
provider list comes from `TIntelligenceProviders.SpeechToTextProviderNames`,
the API key is resolved from the encrypted key store, and `Transcribe` runs
asynchronously with the transcript delivered on the main thread.

The project includes `uAudioPlayer.FMX`, so playback uses `FMX.Media` (which
works on every FMX platform) instead of the default Windows MCI player.

To use it, set `chatgpt_apikey` in the API key store (OpenAI/Whisper), or pick
`MicrosoftSpeech` and set `ms_cognative_service_resource_key`.

## Platform status

| Platform | Status | Notes |
|---|---|---|
| **Win64** | **Builds and runs** | `build.cmd SpeechToTextDemo.dproj Win64 Debug` |
| **macOS** (OSX64 / OSXARM64) | Blocked — two prerequisites | See below |
| **Linux64** | Not possible for an FMX app | See below |

### macOS

The macOS RTL *and FMX* are installed, so the app itself is fine for macOS.
Two things block an actual build, and both need a decision:

1. **`ApiKeyStore.OSX` references `DW.Keychain.Mac`, which is not in this
   repository** (the vendored `Libs/Kastri` copy does not contain it, and it
   exists nowhere else on the machine). This is a pre-existing gap — nothing
   has ever been compiled for macOS here. Fix it by vendoring that unit from
   upstream Kastri, or by writing a small Keychain wrapper against
   `Macapi.Security`.
2. **No macOS SDK is imported.** `HKCU\...\BDS\37.0\PlatformSDKs` lists only
   Android and `ubuntu22.04`, and there is no local SDKs directory. Importing
   one is an IDE operation (Tools ▸ Options ▸ SDK Manager) that needs PAServer
   running on a Mac — the MacInCloud box would serve. Linking cannot succeed
   without it.

### Linux

**FMX does not support Linux in this installation.** The Linux64 RTL is
present (`System.dcu`) but `FMX.Forms.dcu` is not, and FmxLinux — the
third-party package that adds FireMonkey for Linux — is not installed. The
build fails at `FMX.ScrollBox not found`.

Two routes if Linux matters:

- **Buy/install FmxLinux**, after which this project should target Linux64
  with no source changes.
- **Build a console variant** sharing the same Intelligence code. That also
  needs a Linux key store: `ApiKeyStore.pas` only has implementations for
  `MSWINDOWS`, `ANDROID` and `MACOS`, so a `ApiKeyStore.Linux` would be
  required (or use the connection's `OnResolveApiKey` hook to read the key
  from an environment variable, which avoids the key store entirely).
