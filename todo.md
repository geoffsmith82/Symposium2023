# To do: Symposium2023 AI Library

Updated 2027-01-02. The open items were checked against the code on that day. What is finished is under [Done](#done), with the details.

## Needs attention first

- [ ] **Google Custom Search** closed on 1 January 2027. `uGoogleCustomSearch.pas` and the Embeddings demo still use it
- [ ] **Azure tool calls on GPT-6**: a `gpt-4o` deployment may be upgraded to `gpt-6-luna` by 14 April 2027, which refuses `tools` in chat completions unless `reasoning_effort` is `none`. The `AzureResponses` provider avoids this

## To try with the real thing

These are built and pass the offline tests.

- [ ] **Talk while an MCP tool is at work**, with OpenAI, Grok and Gemini in turn
- [ ] **Close VoiceRecognition in the middle of a conversation**: not confirmed since the fix
- [ ] **LiveSpeechDemo** on the system's own WebSocket client. The other voice programs have been tried with it
- [ ] **`Language` of `TIntelligenceLiveSpeechToText`**
- [ ] **Azure voice chat**: needs a voice model deployment, such as `gpt-realtime-2.1`. Check that a conversation works, that interrupting works, and that the default `whisper-1` writes down what the user says without a deployment of its own
- [ ] **AzureResponses**: needs a real Azure resource
- [ ] **Documents**: Mistral (needs a subscription) and OpenRouter (needs $0.50 of credit for files) refused the request because of the account. Office files and web addresses have not been tried
- [ ] **Chat settings, token counts, cancelling and time limits** with Mistral, Azure, Hugging Face and Ollama, and the count of cache writes with any provider
- [ ] **Microsoft speech** refuses the stored key (401). See whether the key is still valid and the speech resource is in `australiaeast`; otherwise set `Region`
- [ ] **Microphone and echo removal on a Mac and an iPhone**: the Mac used for testing has no microphone
- [ ] **ApiKeyStore** on a real Android device or emulator, and on a real iPhone; the Linux keyring part with KWallet
- [ ] **macOS keychain**: click Deny in its prompt, and start ImageGenerationFMX and DescribePicture after that
- [ ] Install `dclIntelligenceComponents.bpl` in the IDE, to see the palette page "Intelligence"

## MCP

- [ ] **Try the client with a program that somebody else wrote** (needs Node.js or uv)
- [ ] **Try our server with an AI application** that uses revision 2026-07-28: so far only our own client and requests written for the tests
- [ ] **Resources and prompts with a real AI provider**: only tried with servers and providers in the tests. IntelligenceDemo has them under the MCP server button
- [ ] **Try the sign-in of our own servers for real**: with an AI application of somebody else, behind a web server with https, and with a service such as Keycloak (`--issuer`). So far our own client, a browser on the same computer, and tokens made for the tests
- [ ] **Sign-in on the other platforms**: a real browser on macOS (not possible over SSH) and on a Linux desktop (only tried with a stand-in for the browser), and iOS and Android as a whole
- [ ] Not built in the server: change notifications, tasks, sampling, and questions to the user during a tool

## Features

- [ ] **Android for live speech and voice chat**: needs a WebSocket client and sound units. Start says that it is not supported yet
- [ ] **Google sign-in with a real account**: since it changed on 2027-01-03, it has only run against a server in the tests
- [ ] **Google's refresh token is not encrypted**: it is in the `.ini` file of the program, and not in the ApiKeyStore
- [ ] **VoiceRecognition has no Google sign-in**: its Google voices only work with a refresh token in its `.ini` file
- [ ] **Amazon Transcribe**: `uSTT.Amazon.pas` was never written, and says so
- [ ] **Sound in the chat classes**: a chat cannot send or receive any, and nothing joins the speech classes to `TBaseLLM`
- [ ] Gemini: no Files API for large media
- [ ] xAI calls chat completions deprecated, with no shutdown date. `XAI` still uses it; consider pointing it at `TXAIResponses`
- [ ] **Try Bedrock with a real AWS account**: built from the documentation and tested offline only. With a `Bedrock_APIKey` in the key store, the tests in `Test.LLM.Bedrock.pas` do this
- [ ] More providers: Cohere, Together AI
- [ ] Keep answers to use again (response caching)

## Code

- [ ] An overload that Anthropic reports inside a stream that has already started is not tried again
- [ ] The ports for signing in to Google (7777 and 7779) are fixed, so two Google demos cannot sign in at once
- [ ] **PasDantic**: `PasDantic.Validator.pas` uses FMX for one debug line, and the tests use that unit. The package on DPM needs publishing again, as 1.0.3 lacks the fixes of 2026-08-29

## Tests

- [ ] Register a self-hosted runner, so that `.github/workflows/tests.yml` runs
- [ ] Live tests for X.AI, OpenRouter and Hugging Face: these have offline tests only
- [ ] `PasDantic.Validator` has no offline tests of its own

## Demos

- [ ] **Agent**: `spawn_agent` and `schedule_task` are written, but not registered until something runs them
- [ ] **DelphiIdeProxy**: a streamed answer arrives whole
- [ ] **DescribePicture** only works with OpenAI
- [ ] **DelphiAITool** is an abandoned experiment: finish or delete
- [ ] **ModelLister** does what LLMLister does, for one provider: fold it in or delete
- [ ] **TestAPIs** loads its picture from a folder of one computer (8 places), and ChatGPTAction has fixed `Z:\` paths
- [ ] `Weather.dproj` finds PasDantic for Win64 only, so a Win32 build fails

TestAPIs, DelphiChatGPT, DescribePicture, StreamingTest and VoiceRecognition do not use the components, on purpose: TestAPIs tries the classes of each provider, and the others would gain little.

## Repository

- [ ] Delete `MCP.old/`, `MCP - Copy/` and `MCP.zip` from the working folder (ignored by git)
- [ ] Stop tracking `VoiceRecognition/chats.mdb` and `ChatGPTAction/alarms.mdb`, which change when the programs run
- [ ] `Symposium2023.groupproj` lacks `Tests\TestAI.dproj`. `Perth-2025-08.groupproj` is not in git, and has a project of another computer

## Keep doing

- Abstract base classes (`TBaseLLM`, `TBaseTextToSpeech`, ...), with what the services share written once
- Keys only in the encrypted `ApiKeyStore`, never in source or forms
- A function registry based on RTTI and attributes
- Offline tests that play the service on 127.0.0.1, and live checks only when asked for
- Requests in the background, with events in the main thread

---

# Done

Each note describes the state on its date. Later work may have changed it.

### Since the check of 2027-01-02

- [x] **Google sign-in on macOS and Linux** (2027-01-03): `uGoogleSignIn.pas` signs in for speech recognition, text to speech, translation and face recognition, and `uBrowserSignIn.pas` has what it shares with MCP. It checks that the answer is for its own request, listens on this computer only, and says in the browser what went wrong. Talk freed its service before the user could sign in
- [x] **Sign-in through the browser for our own MCP servers** (2027-01-03): with users of the server itself (`MCP.Server.SignIn.pas`) or the tokens of an existing service (`MCP.Server.Tokens.pas`); `UserName` tells a tool who is asking. Also fixed: on Linux a program could crash when it stopped its web server, as Indy does not wait for its last threads
- [x] **Tools stop when their client gives up** (2027-01-02): our MCP servers read on while a tool works, so `notifications/cancelled` arrives, and over HTTP in revision 2026-07-28 a closed connection counts too. A tool asks with `IsCancelled`, `CheckCancelled` or `Pause`. Requests are still answered one at a time by each service object
- [x] **Functions that were called** (2027-01-02): `TChatResponse.Tool_Calls` lists them in order, over all rounds, with every provider that calls functions, streamed or not. `RunWithTools` of the Responses providers has them in `ToolCalls`
- [x] **One log type** (2027-01-02): the function registry uses `TOnLog`. That of the Agent demo stays, as it passes the tool and the detail apart
- [x] `TPrompt` moved from `uLLM.pas` into the Embeddings demo (2027-01-02)
- [x] **ElevenLabs model** (2027-01-02): `Model`, also in `Params` of the connection, is `eleven_multilingual_v2` unless set, which is what the service chose by itself. Not tried live
- [x] **Azure embeddings keep the default deployment** `text-embedding-ada-002` (2027-01-02): the Azure resource used for testing has only that one. Set `Model` to use another
- [x] **Anthropic API version 2026-10-21** (2027-01-02): `temperature`, `top_p` and `top_k` are not sent to any Claude model any more, as that version refuses them, and the log says so. Checked live with `claude-sonnet-5-6`: chat, streaming, function calls, a picture, structured output and the list of models

### Found finished in the check of 2027-01-02

- [x] `Tests/Test.LLM.OpenAI.Responses.pas` is in git, and so are the many changed files of August 2026
- [x] Retries for embeddings, images, speech and lists of models
- [x] Tests for errors (`StatusCode`), for `TBaseLLM.Completion` and for image generation, all offline
- [x] Missing parts of an answer (`usage`, `choices`, `candidates`) are checked for before they are read
- [x] FMX is gone from the embeddings, speech and MCP server units
- [x] Old model names: `text-davinci-003` in the demos, no model for Deepgram, and the voices of OpenAI
- [x] VoiceRecognition and VoiceChatDemo tried live on the new WebSocket client
- [x] MCP over HTTP in the client
- [x] Offline tests of whole requests: a server on 127.0.0.1 plays the provider
- [x] `Symposium2023.groupproj` has no projects outside the repository any more, and Embeddings and Translate no fixed paths to source folders

### Security

- [x] **Migrate all keys to ApiKeyStore** — done; 40 files across every demo now use the DPAPI-backed store, zero key strings in tracked source
- [x] **Delete `Libs/aapikey.inc`** — deleted 2026-08-29; `*apikey.inc` added to `.gitignore`
- [x] **Remove hardcoded Replicate token from `ModelLister/Unit3.pas`** — now loads `Replicate_APIKey` from ApiKeyStore (2026-08-29)
- [x] **Verified: no keys ever entered git history** (2026-08-29) — `aapikey.inc` was never committed (only `apikey.inc.example`), ModelLister was untracked until its token was removed, and pickaxe sweeps (`git log -S`) across all commits for every key shape find nothing. Rotating the old Replicate token is optional insurance (it only ever existed in local plaintext), not an emergency
- [x] **.gitignore overhaul** — bare-name platform dirs (`Win32/`, `Win64/`, `Bin/` etc.), `*.dll` restored, editor artifacts, `MCP.old/`/`MCP - Copy/`/`MCP.zip` (2026-08-29)

### Bugs (found 2026-08-29, fixed same day unless noted)

- [x] **Anthropic tool-list double-free/leak** — removed the orphan `FunctionJSON` wrapper; `ToolObject` now has a single owner (`uLLM.Anthropic.pas` `GetAvailableFunctionsJSON`)
- [x] **Gemini tool loop leaks messages** — tool-loop messages now tracked in an owning `LOwnedMessages` list; `TGeminiFunctionCallMessage` owns its own clone of `Args` (new destructor) so `LPendingCall.Args` is freed each iteration
- [x] **`OnLog` silently dead on Anthropic and Mistral** — removed the shadowing `FOnLog`/`OnLog` redeclarations; base property now used
- [x] **Unbounded tool-call recursion** — added `TBaseLLM.MaxToolCallDepth` (default 10) with `EnterToolCall`/`LeaveToolCall` guards; applied to OpenAI, Azure, Groq, DeepSeek, X.AI, OpenRouter, HuggingFace, Anthropic, Mistral; Gemini's loop now uses the same property instead of a hardcoded 5
- [x] **Weather demo UI-thread race** — forecast fetch + question memo updates moved to the main thread; LLM call stays in `TTask`; answer/playback marshalled via `TThread.Queue`; errors now surfaced instead of silently swallowed
- [x] **Mistral discards error details** — added `HandleErrorResponse` parsing the error body into `EMistralError` with `StatusCode`/`ErrorType`; Gemini's handler now passes `StatusCode` too
- [x] **Anthropic `json_mode` sent OpenAI-shaped `response_format`** — removed the invalid parameter (Anthropic has no such API field; use prompt-based fallback)
- [x] **`TGemini` shadowed base `FAPIKey`/`FModelInfo`** — removed duplicate fields; base-managed fields used
- [x] `LLMLister` `FormDestroy` now frees `FDeepSeek`
- [x] **PasDantic schema generator fixed** (2026-08-29, in `C:\Programming\Components\PasDantic`): Boolean → `"type":"boolean"`, Int64/WideString/Char handled, plain enums → string enums via RTTI names, `TArray<T>` supported, `PropObj`/`RequiredArr` leaks fixed, unknown kinds default to string (strict-mode safe); new `[Description('...')]` attribute emits schema `description`; `CharInSet` warning fixed. PasDantic's own suite 42/42 green. **Still needs a DPM republish** (Win64 builds consume the cached 1.0.3 package; only source-path builds like TestAI Win32 pick up the fix)

### Dead / broken default models (fixed 2026-08-29)

- [x] **Groq** — default now `llama-3.3-70b-versatile`; TestAPIs' decommissioned `llama-3.2-90b-vision-preview` → `meta-llama/llama-4-scout-17b-16e-instruct`, `mixtral-8x7b-32768` → `llama-3.3-70b-versatile`
- [x] **X.AI** — default now `grok-4`; TestAPIs' `grok-beta`/`grok-vision-beta` → `grok-4`
- [x] **OpenRouter** — default now `openai/gpt-4o-mini` (vendor-prefixed form)
- [x] **HuggingFace** — default now `meta-llama/Llama-3.1-70B-Instruct`; `gpt2`-era fallback list replaced with current models (host migration to HF router still open, below)
- [x] **Anthropic/Gemini/Mistral now have defaults** (`claude-opus-5` / `gemini-2.5-flash` / `mistral-small-latest`) — previously an empty model was a hard API error
- [x] **OpenAI Embeddings** — new `TEmbeddingService.Model` property honoured in the request; defaults to `text-embedding-3-small` (was hardcoded `text-embedding-ada-002`); also fixed a leaked `TRESTResponse`
- [x] **OpenAI TTS** — new `Model` property, defaults to `gpt-4o-mini-tts` (was hardcoded `tts-1`)
- [x] `README.md` Anthropic model list updated to current generation
- [x] **Defaults verified against live `/models` endpoints** (2026-08-29, via a throwaway checker tool) and corrected from real catalog data: Groq → `openai/gpt-oss-120b` (all Llama chat models retired), xAI → `grok-4.6`, DeepSeek → `deepseek-v4-flash` (the `deepseek-chat` alias is gone; catalog is now `deepseek-v4-flash`/`-pro`/`-flash-vision-exp`), Gemini → `gemini-3.6-flash` (2.5 retired for new users, per the API's own error). Confirmed valid: OpenAI `gpt-5.2`, Anthropic `claude-opus-5`, Mistral `mistral-small-latest`. OpenRouter unverified (no key configured). Groq currently has **no vision-capable chat model**; its vision test now skips
- [x] **HuggingFace host** — moved to `router.huggingface.co` (2026-12-23)

### Deprecated API surfaces

- [x] **`uLLM.Google.PaLM.pas` removed** (2026-08-29) — unit deleted; references removed from Tests/DescribePicture/EmbeddingsDemo (the class was never actually used)
- [x] **Legacy `Completion()` replaced** (2026-08-29) — `TOpenAICompatibleLLM.Completion` is now a wrapper over `ChatCompletion`; the dead `/v1/completions` calls are gone from the six OpenAI-family providers. `DelphiChatGPT`/`DescribePicture` ini defaults moved off `text-davinci-003` to `DEFAULT_MODEL_OPENAI` (their model *menus* still list davinci-era entries — cosmetic). Anthropic/Mistral wrap chat already; Gemini/Azure/PaLM/Replicate `Completion` still raise
- [x] **ProcessInvoice migrated to the Responses API** (2026-08-29) — PDF uploaded via new `TOpenAIResponses.UploadFile` (Files API) and attached as an `input_file` content part (new in the Responses types); JSON reply guaranteed via `rtfJSONObject`. `uLLM.OpenAI.Assistants.pas` deleted (nothing else used it)
- [x] **Azure api-version unified** (2026-08-29) — single `AZURE_OPENAI_API_VERSION = '2024-10-21'` const used by chat, models and streaming. Azure embeddings still on `2023-03-15-preview` with hardcoded `text-embedding-ada-002` deployment (open)
- [x] **MCP protocol version negotiation** (2026-08-29) — server echoes the client's requested revision when known (`2024-11-05`/`2025-03-26`/`2025-06-18`), otherwise offers `2025-06-18`
- [x] `DelphiChatGPT` menu now lists current models (2026-12-23)

### Public documentation review (2026-12-23), then MCP and live speech

- [x] **OpenAI TTS** — moved from `/v1/audio/speech`, which ends on 6 January 2027, to `gpt-audio-1.5` on Chat Completions. The voices `nova`, `onyx` and `fable` are gone
- [x] **ElevenLabs** — the default voices end on 31 December 2026; `ReplaceMissingVoice` speaks with a voice of the account instead, and the Weather demo uses it
- [x] **Imagen** — replaced by `uImageGeneration.Gemini.pas` (Nano Banana models) and added to both image demos
- [x] **Azure** — default is now `gpt-5.4`, and chat uses the v1 API with `max_completion_tokens`
- [x] **MCP revisions 2025-11-25 and 2026-07-28** (2027-01-02) — in `MCP.BaseService.pas`, for local (stdio) servers; older clients get the same answers as before. A service sets how long its lists may be kept in `GetCaching`. Not built: change notifications (`subscriptions/listen`), tasks, questions to the user during a tool
- [x] **MCP tool arguments are checked** (2027-01-02) — a missing or wrong argument gives an error that the AI can correct; the tool used to run with an empty value or 0
- [x] **MCP client** (2027-01-02) — `TIntelligenceMCPServer` gives a chat the tools of an MCP server, old or new revision, with any provider; `MCP.Client.pas` is the class below it. Tested with the weather server and a made-up key, and with servers written for the tests
- [x] **MCP client live** (2027-01-02) — works in IntelligenceDemo with OpenAI and the weather server. One 403 from the weather service did not come back
- [x] **MCP servers on the web** (2027-01-02) — set `URL` of `TIntelligenceMCPServer`. Tested live with Microsoft Learn, DeepWiki, Cloudflare and Hugging Face in both revisions, from Windows; the first two also from a Mac, DeepWiki also from Ubuntu. Android and iOS only compile
- [x] **Sign in to MCP servers through the browser (OAuth)** (2027-01-02) — `SignIn` of `TIntelligenceMCPServer`, `MCP.Client.OAuth.pas`. Tested against a server in the tests, on Windows, macOS and Ubuntu. With 12 real services (Linear, Notion, GitHub, ...) only checked up to the page where the user signs in
- [x] **Sign in to a real MCP service** (2027-01-02) — works in IntelligenceDemo on Windows
- [x] **Cancelling on Linux** (2027-01-02) — Delphi's `IHTTPRequest.Cancel` frees the curl handle while it is in use, and chats, images, speech and embeddings hung. Curl now asks whether to stop (`uAIRequest`, and its own version in `MCP.Client.Http`), which takes up to a second. The cancel, image, speech, embedding and retry tests pass on Ubuntu
- [x] **MCP resources and prompts in the client** (2027-01-02) — `AddResourceTo` and `PreparePrompt` of `TIntelligenceMCPServer` put them in a chat, and there are methods to list and read them without one. The program or its user picks them, not the model. Not built: telling when a resource changes, sound in a prompt
- [x] **MCP tools in a voice chat** (2027-01-02) — they run in the background now; before, the window froze until a tool was done. Functions of the program itself still run in the main thread, as they may use the screen. An answer about the result waits for one that is being made, and for the user to finish talking. Gemini can take a call back, and that stops the tool. VoiceChatDemo has a button for an MCP server
- [x] **MCP tools in a real voice chat** (2027-01-02) — the user tried it in VoiceChatDemo, and it worked
- [x] **MCP servers as programs on macOS and Linux** (2027-01-02) — `MCP.Client.Process` uses the DPM package VSoft.Process on every system. The same tests pass on Windows, a Mac and Ubuntu. Its line output cuts lines at 1 MB, so ours splits the bytes itself
- [x] **Our own MCP servers on the web** (2027-01-02) — `TMCPHttpServer` in `MCP.Server.Http.pas`, and `--http` for WeatherMCPService. Only for this computer until told otherwise, and then it needs a key. Old and new revisions at one address, without sessions. The tests use our own client and requests written by hand, on Windows, a Mac and Ubuntu, and the weather server on Ubuntu was called from Windows
- [x] **Our own MCP servers on macOS and Linux** (2027-01-02) — `MCP.BaseService` and `MCP.MethodProcessor` no longer use FMX, and WeatherMCPService has the Mac and Linux platforms. Run on a Mac and Ubuntu, started by our own client. The weather itself was only asked for with a made-up key there
- [x] **DosCommand replaced by VSoft.Process in ChatGPTAction** (2027-01-02) — the output of FixInsight was lost before, as its event was not connected
- [x] **Live speech to text component** (2027-01-01) — `TIntelligenceLiveSpeechToText` with Deepgram, AssemblyAI and Rev AI, in the voice chat package, and `LiveSpeechDemo`. The recognition classes share one socket class (`uWebSocketSpeechRecognition.pas`) and report partial text. Their queue has no limit any more: a slow connection could block the microphone and hang the program when it closed
- [x] **Live speech to text with the real services** (2027-01-01) — the user talked to Deepgram, AssemblyAI and Rev AI in `LiveSpeechDemo`, and all three worked
- [x] **VoiceRecognition on the reworked classes** (2027-01-01) — the user tried it live, and Deepgram, AssemblyAI and Rev AI all worked
- [x] **Live speech and voice chat in FMX** (2027-01-02) — both components now work in VCL and FMX on Windows, and on macOS and iOS. The connection is the system's own WebSocket client (`Libs/WebSocket/uWebSocketClient.pas`: WinHTTP, NSURLSession) instead of ICS, which only the tests still need. Sound is behind `Libs/Audio/uSoundSystem.pas`. `VoiceDemoFMX` shows both
- [x] **The new connection with the real services** (2027-01-02) — the user tried both tabs of `VoiceDemoFMX` on Windows, and both worked
- [x] **OpenAI for live speech to text** (2027-01-02) — `uOpenAI.SpeechToText.pas`, with `gpt-live-transcribe` and `gpt-realtime-whisper`. OpenAI does not look for pauses, so the class does, and then asks for the final text. `OnStarted` now waits until a service has accepted the settings
- [x] **OpenAI live speech to text with the real service** (2027-01-02) — the user tried it in `VoiceDemoFMX`, and it worked
- [x] **OpenAI in the speech recognition menu of VoiceRecognition** (2027-01-02) — silence that is left when listening stops is no longer sent off to be written down, as a model may make up words for it
- [x] **OpenAI in VoiceRecognition with the real service** (2027-01-02) — the user tried it, and it worked

### Ollama / local models (done 2026-08-29)

- [x] **`uEmbeddings.Ollama.pas` fixed** — configurable `Endpoint` (default localhost:11434), unconditional proxy removed, `Model` property honoured, response leak fixed; Embeddings demo reads the `OllamaEndpoint` setting
- [x] **Ollama LLM chat provider added** — `Libs/LLM/uLLM.Ollama.pas`, a ~60-line `TOpenAICompatibleLLM` subclass (chat, tools, model listing and SSE streaming inherited); test fixture skips unless the `OllamaEndpoint` setting is configured
- [x] `uRevAI.SpeechToText.pas` unconditional debug proxy removed
- [x] **SpeechToText units fixed for ICS 9.6+** — `WSConnect` now takes the URL argument in AssemblyAI/DeepGram/RevAI; VoiceRecognition builds again

### Testing (infrastructure fixed 2026-08-29)

- [x] **`RequireLiveTests` re-enabled** — live tests skip unless `RUN_LIVE_API_TESTS=1`. New `RequireApiKey`/`RequireSetting` helpers skip tests whose key/setting is missing instead of failing with 401s; every fixture's `CreateLLM`/`CreateImageGen` uses them. (Note: the RAD Studio-bundled DUnitX fork has no runtime `Assert.Ignore`, so skips are signalled via `Assert.Pass('SKIPPED: ...')` — green with the reason in the message.)
- [x] **Real assertions added** to `TestBase.LLM.pas`: function-calling test now asserts the "28 degrees" from `GetWeather` is relayed (single and multi-call), system-prompt test asserts the reply says "HAL", vision test asserts the chicken photo description mentions chickens/birds
- [x] **`FailsOnNoAsserts := True`** — verified: 55/55 pass (44 live tests skip, 11 offline tests assert)
- [x] **CI scaffolding** — `.github/workflows/tests.yml` (needs a self-hosted Windows runner with the labels `[self-hosted, windows, delphi]`; GitHub-hosted runners have no Delphi) + `Tests\RunTests.cmd` (`RunTests.cmd live` to include live API tests)
- [x] Duplicate fixture class renamed: `Test.ImageGen.OpenAI.pas` now declares `TOpenAIImageGenTests`
- [x] Dead `DisableSpecificTests` machinery removed from `TestAI.dpr` (with its FMX.Types dependency); DeepSeek vision suppression collapsed to `DefaultVisionModel = ''` + the base test's skip
- [x] Mistral test pins updated off legacy `mistral-medium` → `mistral-small-latest` / `pixtral-12b-latest`
- [x] **Offline unit tests added** (2026-08-29, `Tests/Test.Offline.pas`, 14 tests): `TSSEParserStream` (frame splitting, UTF-8 across chunk boundaries, CRLF, comments, event names, multi-line data, flush), `TFunctionRegistry` (JSON shape, invocation with string-encoded arguments, unregistered-function raises via the suite's first `Assert.WillRaise`), and `BuildSchemaJSON` (Boolean/Int64 types present, strict-mode `additionalProperties`/`required`)
- [x] **MCP offline tests** (2026-08-29, `Tests/Test.MCP.pas`, 7 tests through `ProcessRequest` with no transport): protocol negotiation both ways, `tools/list`, `resources/read` (description fallback + `-32002` for unknown URIs), `prompts/get` (`{variable}` substitution + error path)
- [x] **ApiKeyStore round-trip tests** (2026-08-29) — encrypted key + setting round-trips through the platform store with throwaway names
- [x] **ApiKeyStore on every platform** (2027-01-01): compiles with Delphi 12 and 13 for all nine platforms. Saved in one process and read in another on Windows, macOS (arm64 and x64), the iOS simulator and Ubuntu. Linux had no store, Android did not compile, and iOS did not compile with Delphi 13
- [x] **Keys encrypted on Linux** (2027-01-01): AES-256-GCM, with a secret from the desktop keyring or a passphrase. Both were run on Ubuntu 26.04 and on 24.04 in WSL, with GNOME Keyring
- [x] **Keys locked to the user and the computer** (2027-01-01): Windows encrypts for the user instead of the whole computer, and converts older keys. Linux uses systemd 256 or later when it is there, run on Ubuntu 26.04
- [x] **macOS key store with several programs** (2027-01-01): a save no longer removes keys that another program saved, and a keychain that cannot be read raises an error instead of looking empty. Run on macOS with two programs at once

### Streaming (integrated into the base class 2026-08-29)

- [x] **`TBaseLLM.ChatCompletionStream`** — new virtual with a `TOnChatChunk` callback (`AChunk`, `ADone`); default falls back to a regular `ChatCompletion` delivering one final chunk, so it is safe to call on any provider
- [x] **`TOpenAICompatibleLLM` streams via SSE** — one implementation covers OpenAI, Groq, X.AI, OpenRouter, DeepSeek and HuggingFace (reusable `TSSEParserStream` sink over `THTTPClient`; `stream_options.include_usage` for token counts). Falls back to non-streaming when functions are registered (tool loop needs whole responses)
- [x] **Anthropic streams via SSE** (`message_start`/`content_block_delta`/`message_delta` events)
- [x] `Chat_Streaming_Test` added to the shared base tests (all 8 LLM fixtures); **live-verified against OpenAI and Anthropic** — accumulated chunks equal final content, done fires once
- [x] StreamingTest demo rewritten on the new API (leaky `TOpenAIStreamer` thread retired from the project; `uLLM.Streaming.OpenAI.pas` left on disk but no longer compiled)
- [x] **Tool-call delta streaming** (2026-08-29) — `TOpenAICompatibleLLM.ChatCompletionStream` accumulates tool-call fragments (id/name once, arguments in pieces), invokes the functions, replays the assistant turn and streams the continuation, guarded by `MaxToolCallDepth`. **Live-verified on OpenAI and Groq**; a `Chat_Streaming_Function_Test` runs in every LLM fixture
- [x] **Anthropic and Gemini streamed tool loops** (2026-08-29) — Anthropic accumulates `tool_use` blocks from `content_block_start` + `input_json_delta` fragments (a forced structured-output tool's JSON streams as content chunks); Gemini captures whole `functionCall` parts including the `thoughtSignature`. Both invoke, replay and stream the continuation. **Live-verified on both**
- [x] **Gemini and Mistral streaming** (2026-08-29) — Gemini streams via `streamGenerateContent?alt=sse`; Mistral gained streaming by becoming a `TOpenAICompatibleLLM` subclass. Both **live-verified** (Azure also inherits streaming from its conversion)

### Structured outputs (partially landed)

- [x] Base plumbing (`ResponseSchema`, `BuildResponseFormatJSON`, `EnforceStrictSchema`, `SchemaFallbackPrompt`) + native support in 8 OpenAI-family providers
- [x] **Anthropic native structured output** (2026-08-29) — forced-tool technique: a single tool whose `input_schema` is the generated schema, `tool_choice` pinned to it, and the `tool_use` input becomes the reply. **Live-verified**
- [x] **Gemini native structured output** (2026-08-29) — `responseMimeType`/`responseSchema` in generationConfig (non-strict schema form since Gemini rejects `additionalProperties`); `json_mode` also honoured; Gemini `Completion` now wraps `ChatCompletion` instead of raising. **Live-verified**; new Gemini structured-output test fixture added

### `TChatSettings` / `TChatResponse` contract

- [x] **`TChatSettings.Initialize` zero-fills every field** (2026-08-29) — a record with a custom `Initialize` operator gets no automatic zero-fill, so bare locals carried stack garbage in `temperature`/`top_p`/`top_k`/etc., which Gemini's `> 0` guards then sent to the API (live 400 on `topK` with a denormal double, seen in StructuredOutputDemo). Fixed, `topK` now sent as an integer, and a regression test pins the contract
- [x] **Chat settings are sent or reported** (2026-12-28) — every provider sends the settings it documents, and logs the ones it does not take with the reason (`TBaseLLM.SettingProblem`). `Stop` and the penalties are now on `TIntelligenceChat.Settings`. `temperature` is -1 when not set, so 0 can be sent. Covered by `Tests/Test.ChatSettings.pas`; the rules for OpenAI, Gemini and Grok models follow what the live services answered, and Anthropic (claude-opus-5) was checked on 2027-01-01. Mistral (subscription), Hugging Face (no key) and Azure (no deployment) could not be tried
- [x] **Responses providers keep nothing unless asked** (2026-12-28) — `store` is always sent, and is false unless `Store` or `ServerSideHistory` is on. Function calling then sends the whole conversation back, with the encrypted reasoning, instead of `previous_response_id`. Checked live with OpenAI and Grok: the responses cannot be retrieved afterwards. Code that uses `TBaseLLM` directly and follows on from `Log_Id` has to set `store` on the first request
- [x] **Token use and cost** (2026-12-28) — every provider fills `TChatResponse.Usage` the same way, added up over all rounds of function calls; `TIntelligenceChat` has `TotalUsage`, and `TryGetCost` / `TryGetTotalCost` from `TIntelligenceConnection.Prices` or the charge that OpenRouter and xAI report. Covered by `Tests/Test.TokenUsage.pas`. Live-checked 2026-12-28 with function calls, streamed and not: OpenAI, OpenAIResponses, Anthropic, Gemini, Groq, XAI, XAIResponses, OpenRouter, DeepSeek. Not yet: Mistral (needs a subscription), Azure, Hugging Face, Ollama, and cache writes on any provider

### Function calling

- [x] **Registry dialects unified** (2026-08-29) — `TFunctionRegistry` gained two virtual hooks: `ExtractArguments` (OpenAI string-arguments by default; Anthropic/Gemini override to read their `input` object) and `EmitAdditionalProperties` (Gemini's schema rejects it). The Claude registry's ~85 copied lines and Gemini's duplicate `GenerateParameterJSON` are deleted; registry logs now flow into `TBaseLLM.OnLog` for Anthropic/Gemini too. **This exposed and fixed three stacked live bugs in Gemini function calling**: the base couldn't parse Gemini's `input` wrapper, the `tool` role is rejected by the current API (function responses ride in a `user` turn), and Gemini 3.x requires the model's `thoughtSignature` to be echoed when replaying `functionCall` parts. Anthropic + Gemini function calling both **live-verified**
- [x] **`TFunctionRegistry` overhauled** (2026-08-30) — new `RegisterFunctions(AInstance)` scans for `[FunctionDescription]` methods (no code pointer, "implemented but unregistered" impossible); the pointer overload now **raises** when the method isn't found instead of failing silently; `[FunctionName('wire_name')]` decouples tool names from Delphi method names; `[OptionalParam]` leaves parameters out of `required` and defaults them when missing; anonymous-handler registration with an explicit schema. Marshalling now supports **enums** (string enums via RTTI names, invalid values raise), **`TArray<T>`** (integer/double/string/class elements), and **class parameters** (PasDantic nested schema; instance constructed, populated via RTTI, owned and freed by the registry) — the unsafe integer→`TObject` cast is gone; floats parse locale-safely; numeric returns are stringified. 10 new offline unit tests cover every case; live-verified on OpenAI/Anthropic/Gemini/Mistral

### Resilience

- [x] **Function-call limit of the Responses providers and Gemini** (2026-12-28) — without streaming, and in `RunWithTools`, they now stop at `MaxToolCallDepth` with an error, instead of after 8 rounds with an empty answer. Gemini without streaming raises it too, instead of answering "Exceeded function call limit." a round early. Covered by `Tests/Test.LocalServer.pas` and `Tests/Test.ApiDocs.AnthropicGemini.pas`
- [x] **A failed function is an error with Gemini too** (2026-12-28) — without streaming it used to come back as the answer "Error invoking function: ...". Covered by `Tests/Test.ApiDocs.AnthropicGemini.pas`
- [x] **A reply that cannot be read is an error** (2027-01-01) — one that is not JSON, without streaming, used to come back as Gemini's answer, and gave an access violation with the OpenAI-compatible providers and Anthropic. Covered by `Tests/Test.Retries.pas`
- [x] `TIntelligenceChat.Ask` returned the previous answer when a request failed and `OnError` was assigned; it is '' now
- [x] With streaming, a reply that is not an event stream is an error too (2027-01-01); it used to give an empty answer
- [x] **Automatic retries** (2026-12-28) — `TBaseLLM.ExecuteRequest` and `ExecuteStream` try again when a chat provider is busy (429) or has a brief fault (408, 498, 500, 502, 503, 504, 529), after the wait the provider asks for. `MaxRetries` (3) is also on `TIntelligenceConnection`. Document uploads are covered too. Covered by `Tests/Test.Retries.pas`
- [x] **Cancelling and time limits** (2027-01-01) — `TIntelligenceChat.Cancel` and `TIntelligenceConnection.TimeLimit` work with every chat provider, streamed or not, through `TBaseLLM.RunStoppable`. Freeing a chat no longer waits for its reply, and asynchronous requests no longer leak about 650 bytes each. Covered by `Tests/Test.Cancel.pas`. Live-checked 2027-01-01, streamed and not: OpenAI, OpenAIResponses, Anthropic, Gemini, Groq, XAI, XAIResponses, OpenRouter, DeepSeek. Not yet: Mistral (needs a subscription), Azure, Hugging Face, Ollama
- [x] **Retries, cancelling and time limits for images** (2027-01-01) — the code that chat used is in `uAIRequest.pas` now (`TRequestRunner`), and every image provider sends its requests through it. `TIntelligenceImageGen` has `Cancel` and `OnCancelled`; `MaxRetries` and `TimeLimit` of the connection apply. Replicate is told to stop the model when nobody waits for it. xAI images no longer fail after 30 seconds, and images nobody received are freed. Covered by `Tests/Test.ImageRequests.pas`, with pretend servers only
- [x] **Retries, cancelling and time limits for speech** (2027-01-01) — text to speech and speech to text descend from `TAIService` in `uAIRequest.pas`, like images. `Cancel` and `OnCancelled` on both components; cancelling or freeing the component also stops speech that is playing. Long recordings get five minutes with OpenAI, not one; the others two minutes, not half a one. Not covered: Amazon Polly (its requests go through the AWS SDK), the Windows voices, and Google's token request. Covered by `Tests/Test.SpeechRequests.pas`, with pretend servers only
- [x] **Retries, cancelling and time limits for embeddings and lists of models** (2027-01-01) — `TEmbeddingService` descends from `TAIService`, and the three providers share one request (`RequestEmbeddings`). `Cancel` and `OnCancelled` on `TIntelligenceEmbeddings`. `TIntelligenceConnection.ListModels` lists models in the background, with `CancelListModels`. A list that fails now raises with the OpenAI-compatible providers and Replicate, where it was empty before, and a list that stops half way is not kept. Covered by `Tests/Test.EmbeddingRequests.pas`, with pretend servers only
- [x] **Live check of speech, embeddings, images and lists of models** (2027-01-01) — one short request of each kind, and one cancelled part way, which stopped within about 0.1 s. Embeddings: OpenAI, Azure. Speech: OpenAI both ways, ElevenLabs. Image: one with OpenAI, not cancelled. Lists: all but Hugging Face (no key) and Ollama (not running). `OpenAIResponses` has a fixed list, so there is nothing to cancel
- [x] Configurable timeout (2027-01-01) — `TIntelligenceConnection.TimeLimit`; see "Cancelling and time limits"
- [x] **Async surface** (2026-08-30) — the `TIntelligence*` component layer (below) runs requests on `TTask` with events marshalled to the main thread via `TThread.Queue`; sync mode (`Asynchronous := False` / `Ask` / `EmbedSync`) remains for console use. `TBaseLLM` itself stays synchronous by design (the components own the threading)

### FMX Log dependency (partially fixed)

- [x] `uLLM.Functions.pas` — fixed, now uses `OnLog` callback

### Architecture refactors

- [x] **`TOpenAICompatibleLLM` extracted** (2026-08-29) — new `Libs/LLM/uLLM.OpenAICompatible.pas` holds the REST plumbing, request body, tool loop, response parsing, error handling and model listing once, with virtual knobs (`BaseURL`, `DefaultModel`, `ErrorClass`, resources, `MaxTokensParamName`, `SupportsStoreParam`, `UseStrictFunctionSchema`). OpenAI/Groq/X.AI/OpenRouter/DeepSeek/HuggingFace are now ~50-line subclasses: 2,416 lines → 701 (**−1,715 lines**). The redundant `TDeepSeekFunctionRegistry` is gone (base registry already parses string-encoded `arguments`), and the function registry's `OnLog` is now wired to the LLM's `Log`. Added to all 12 consuming `.dpr` files; 11 build clean + 55/55 tests green (VoiceRecognition fails on a pre-existing ICS/AssemblyAI-v3 work-in-progress unrelated to this)
- [x] **Azure and Mistral folded into `TOpenAICompatibleLLM`** (2026-08-29) — Mistral is a thin subclass (its wire format matches the base, including string-encoded tool arguments; custom registry/message classes deleted; **function calling live-verified**); Azure overrides the REST setup (deployment URL, `api-key` header, api-version query) plus a new `ConfigureStreamRequest` hook, keeping its model DTOs. Both gain SSE streaming — Mistral's **live-verified**
- [x] **Provider factory** (2026-08-30) — `TIntelligenceProviders` registry (`Libs/Intelligence/Intelligence.Providers.pas`) maps provider name → factory closure + metadata (key name, default models, capabilities, param definitions); all 11 chat providers + 3 embedding providers registered in `Intelligence.Providers.Builtin.pas`. Demos can drop their `case ProviderIndex of` blocks

### Vision / audio

- [x] Anthropic vision: picture links are sent as links
- [x] Gemini vision: picture links are sent as links
- [x] **PDF and other documents** (2026-12-27) — `TChatVisionMessage.AddDocumentFile/Stream/URL` and `TIntelligenceChat.AddUserDocument`; each provider says what it takes through `TBaseLLM.DocumentProblem`. Plain text files go to every provider as text. Covered by `Tests/Test.Documents.pas`
- [x] **Grok and Azure through the Responses API** (2026-12-27) — providers `XAIResponses` and `AzureResponses` (`TXAIResponses`, `TAzureResponses`), both based on `TOpenAIResponses`. They read PDF files and store history on the server. Grok checked live: chat, streaming, function calling, structured output, stored history and PDF files. Covered by `Tests/Test.ResponsesProviders.pas`
- [x] **Each chat has its own functions** (2026-12-28) — `TIntelligenceChat` components that share a connection no longer clash over function names, see each other's functions, or share a `MaxToolCallDepth`, and a freed chat leaves nothing behind. `TBaseLLM.RunWithFunctions` does the same for code that uses the LLM directly. Covered by `Tests/Test.ChatFunctions.pas`

### MCP

- [x] **`resources/read` and `prompts/get` implemented** (2026-08-29) — generic handlers over the JSON resource/prompt arrays with an overridable `ReadResourceContent` hook (default serves local files referenced by `url`); `prompts/get` substitutes `{variable}` placeholders from `arguments`

### Half-finished newer projects

- [x] **Agent/** (2026-08-29) — `grep_files`/`glob_files`/`web_fetch`/`manage_tasks` now registered (10 working tools); system prompt updated. `spawn_agent`/`schedule_task` stay unregistered until their `OnSpawnAgent`/`OnScheduleTask` backends are wired (open)
- [x] **DelphiIdeProxy** (2026-08-29) — `/v1/models` works (GET carries no body), `ResponseBody` nil-initialised, missing Authorization header no longer range-errors, missing `SystemMsg.txt` no longer 500s. Streaming pass-through still open
- [x] **DescribePicture model menu wired** (2026-08-29) — items get `OnClick`, selection is check-marked and persisted to the ini, and the describe action uses the selected model. Still OpenAI-only (open)

### Repo hygiene

- [x] `.gitignore` bare-name overhaul (2026-08-29)

### Intelligence component layer (new 2026-08-30)

- [x] Registry + built-in provider table (11 chat / 3 embedding providers, capabilities, param defs with ApiKeyStore-setting fallbacks)
- [x] `TIntelligenceConnection` — `Provider`/`Params`/`ApiKeyName`/`Connected`, lazy `Open`, `GetModels`, `CreateEmbeddingService`, busy-guarded `Close`
- [x] `TIntelligenceChat` — provider-neutral history (survives provider switches), streaming chunks, structured output (`SendStructured` + RTTI-populated schema object), function replay across provider switches (generation-counter based), vision attachments, `Ask` sync helper
- [x] `TIntelligenceEmbeddings` — `Embed`/`EmbedSync` + `OnEmbeddings`
- [x] 31 offline component tests on mock providers (suite now 144 green incl. async pump, destroy-while-busy, leak checks) + 1 gated live smoke test (**live-verified against OpenAI**)
- [x] Runtime package `IntelligenceComponents` (Win32+Win64, `{$RUNONLY}`, requires only rtl+RESTComponents — no VCL/FMX) + design package `dclIntelligenceComponents` (Win64) with palette icons and a Provider dropdown property editor
- [x] VCL + FMX demos (`IntelligenceDemo/`) — zero provider-specific code; provider switchable mid-conversation
- [x] Drive-by: LLMLister `'Deekseek_Key'` typo → `'Deepseek_Key'` (silently broke DeepSeek listing)
- [x] **`TIntelligenceImageGen`** (2026-08-30) — image generation on the same base: `Generate` (async, `OnImages`, result freed after the event) / `GenerateSync` (caller owns); `Model`/`N`/`Size` published; providers OpenAI (`gpt-image-1`), XAI (`grok-2-image-1212`) and a new image-only Replicate entry (`Replicate_APIKey`; Model must name a catalog model). Imagen left out (its OAuth token retrieval is a stub). Recraft added 2026-09-08 (`Recraft_APIKey`, default `recraftv4_1`, optional `Style` param; `*_vector` models return SVG, which the ImageGeneration demos cannot render; they say so). 5 new offline tests (suite 149 green)
- [x] **Request chaining + concurrency** (2026-08-30) — every request method has a `Context: TValue` overload (`Send(Text, Ctx)`, `Embed(Texts, Ctx)`, `Generate(Prompt, Ctx)`); the value is re-asserted into the component's `Context` property immediately before that request's events fire, so handlers correlate/chain without extra state. Multiple requests may be in flight per component (pending counter + task list; `OnBusyChanged` on 0↔1); `TIntelligenceChat` still serializes when `KeepHistory=True` (shared history needs ordering) but allows concurrent one-shots with `KeepHistory=False`; `TBaseLLM` tool-call depth counter made atomic. 4 new tests incl. overlapping-request correlation and a chat→image chain (suite 153 green)
- [x] **Server-side history + conversation forking** (2026-08-30) — new `OpenAIResponses` provider (Responses API, same `chatgpt_apikey`); `TIntelligenceChat.ServerSideHistory` stores the conversation at OpenAI and transmits ONLY the newest turn per request (chained via `TChatSettings.PreviousResponseID` → `previous_response_id`; the new response id returns in `Log_Id` and is exposed as `TIntelligenceChat.ConversationHandle`). Assigning one chat's handle to another **forks** the stored context - any number of sessions chain off the same seed without retransmitting it, and the shared prefix hits OpenAI's prompt cache. Handle state is per-chat (many chats can share one connection). Capability-gated via `TBaseLLM.SupportsServerSideHistory`; other providers fall back to full history. 3 offline tests + live-verified incl. a real fork (suite 157 green)
- [x] **`OpenAIResponses` SSE streaming** (2026-08-30) — `TOpenAIResponses.ChatCompletionStream` runs `TOpenAIResponsesStream` (output_text deltas → chunks; usage/model/response id from the completed event, so `ConversationHandle` chaining works while streaming; error events raise). Single-chunk fallback while functions are registered (tool loop needs whole responses). **Live-verified**: multiple chunks concatenate to the final content
- [x] **Demos migrated onto the components** (2026-08-31) — StructuredOutputDemo (provider table + `CreateLLM` case gone; now async and shows the parsed object), LLMLister (nine provider blocks → one loop over `ChatProviderNames`), Embeddings (`EmbedSync`, provider now a one-line change), Weather (47-line `TTask`/`TThread.Queue` block → `Send` + main-thread events). All build and launch
- [x] **Packages build on Delphi 11, 12 and 13** (2026-08-31) — `{$LIBSUFFIX AUTO}` names them 280/290/370 so all coexist. Delphi 12 needed no source change; Delphi 11 needed a workaround for compiler bug **C24524** (an anonymous method cannot capture a custom managed record, i.e. `TChatSettings` with its `class operator Initialize`) — `DoExecute` now keeps the settings on a `TChatRequestState` object and captures that reference. PasDantic also needed a guard: `TRttiField.IsReadable` is Delphi 12+. **Delphi 11 cannot build a Win64 *design* package** (32-bit IDE, no Win64 designide) — install the Win32 one there
- [x] **Speech components + cross-platform playback** (2026-08-31) — `TIntelligenceTextToSpeech` (Voice/AutoPlay/SaveToFile, `Speak` async with `OnSpeech`+`OnFinishedPlaying`, `SpeakSync`, `GetVoices`) and `TIntelligenceSpeechToText` (`Transcribe`/`TranscribeSync`, `IsFileSupported`, `GetSupportedFormats`). Providers: OpenAI (TTS + Whisper STT), ElevenLabs (TTS), MicrosoftSpeech (TTS + STT, Region param). New `Libs/Audio/uAudioPlayer.pas` gives pluggable playback — Windows MCI by default (winmm only: no DirectShow, VCL or FMX) with `uAudioPlayer.FMX` as an opt-in `FMX.Media` player for macOS/iOS/Android. **`uTTS.pas` no longer depends on DirectShow/ActiveX** and the three TTS provider units lost an unused `Vcl.Controls`, so the runtime package stays framework-neutral. 9 offline tests + a live TTS→STT round trip (suite 169 green); playback verified against a generated WAV
- [x] Real-time/streaming STT (`uBaseSpeechRecognition` websocket providers: AssemblyAI/Deepgram/RevAI) is wrapped by `TIntelligenceLiveSpeechToText` (2027-01-01)
