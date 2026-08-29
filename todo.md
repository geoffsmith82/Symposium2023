# Project Review: Symposium2023 AI Library

Updated 2026-08-29 from a full four-dimension review (models, testing, incomplete features, architecture).
Items from the previous review that have since been completed are marked done.

## Project Scope

Delphi AI integration library covering 16 LLM providers, 8+ TTS providers, 7+ STT providers,
4 image generators, 3 translation services, embeddings, face recognition, MCP protocol, and 20+ demo apps.
Well-architected at the seams (`TBaseLLM`, `TFunctionRegistry`, PasDantic, `ApiKeyStore`); the problems
are in the fill: cloned providers, dead default models, smoke-test-only coverage, and a handful of real bugs.

---

## CRITICAL: Security

- [x] **Migrate all keys to ApiKeyStore** — done; 40 files across every demo now use the DPAPI-backed store, zero key strings in tracked source
- [x] **Delete `Libs/aapikey.inc`** — deleted 2026-08-29; `*apikey.inc` added to `.gitignore`
- [x] **Remove hardcoded Replicate token from `ModelLister/Unit3.pas`** — now loads `Replicate_APIKey` from ApiKeyStore (2026-08-29)
- [x] **Verified: no keys ever entered git history** (2026-08-29) — `aapikey.inc` was never committed (only `apikey.inc.example`), ModelLister was untracked until its token was removed, and pickaxe sweeps (`git log -S`) across all commits for every key shape find nothing. Rotating the old Replicate token is optional insurance (it only ever existed in local plaintext), not an emergency
- [x] **.gitignore overhaul** — bare-name platform dirs (`Win32/`, `Win64/`, `Bin/` etc.), `*.dll` restored, editor artifacts, `MCP.old/`/`MCP - Copy/`/`MCP.zip` (2026-08-29)

---

## High Priority: Bugs (found 2026-08-29, fixed same day unless noted)

- [x] **Anthropic tool-list double-free/leak** — removed the orphan `FunctionJSON` wrapper; `ToolObject` now has a single owner (`uLLM.Anthropic.pas` `GetAvailableFunctionsJSON`)
- [x] **Gemini tool loop leaks messages** — tool-loop messages now tracked in an owning `LOwnedMessages` list; `TGeminiFunctionCallMessage` owns its own clone of `Args` (new destructor) so `LPendingCall.Args` is freed each iteration
- [x] **`OnLog` silently dead on Anthropic and Mistral** — removed the shadowing `FOnLog`/`OnLog` redeclarations; base property now used
- [x] **Unbounded tool-call recursion** — added `TBaseLLM.MaxToolCallDepth` (default 10) with `EnterToolCall`/`LeaveToolCall` guards; applied to OpenAI, Azure, Groq, DeepSeek, X.AI, OpenRouter, HuggingFace, Anthropic, Mistral; Gemini's loop now uses the same property instead of a hardcoded 5
- [x] **Weather demo UI-thread race** — forecast fetch + question memo updates moved to the main thread; LLM call stays in `TTask`; answer/playback marshalled via `TThread.Queue`; errors now surfaced instead of silently swallowed
- [x] **Mistral discards error details** — added `HandleErrorResponse` parsing the error body into `EMistralError` with `StatusCode`/`ErrorType`; Gemini's handler now passes `StatusCode` too
- [x] **Anthropic `json_mode` sent OpenAI-shaped `response_format`** — removed the invalid parameter (Anthropic has no such API field; use prompt-based fallback)
- [x] **`TGemini` shadowed base `FAPIKey`/`FModelInfo`** — removed duplicate fields; base-managed fields used
- [x] `LLMLister` `FormDestroy` now frees `FDeepSeek`
- [ ] **PasDantic schema generator** (external repo, consumed via DPM — fix in `C:\Programming\Components\PasDantic`): Boolean fields emit no `type` key (strict mode rejects); no Int64/enum/`TArray<T>`; `PropObj` orphan leak; empty `RequiredArr` leak; no `description` output

Verified 2026-08-29: `Tests\TestAI.dproj` (Win32), `Weather\Weather.dproj` (Win64), `LLMLister\LLMLister.dproj` (Win64) all build clean after the fixes.
Note: `Weather.dproj` only resolves PasDantic via DPM on Win64 (`DPMSearch` condition) — Win32 build fails on `PasDantic.SchemaGenerator` not found; pre-existing, worth fixing in the .dproj.

## High Priority: Dead / broken default models (fixed 2026-08-29)

All library default models are now centralized as `DEFAULT_MODEL_*` constants in `uLLM.pas` — a model refresh is a one-file change.

- [x] **Groq** — default now `llama-3.3-70b-versatile`; TestAPIs' decommissioned `llama-3.2-90b-vision-preview` → `meta-llama/llama-4-scout-17b-16e-instruct`, `mixtral-8x7b-32768` → `llama-3.3-70b-versatile`
- [x] **X.AI** — default now `grok-4`; TestAPIs' `grok-beta`/`grok-vision-beta` → `grok-4`
- [x] **OpenRouter** — default now `openai/gpt-4o-mini` (vendor-prefixed form)
- [x] **HuggingFace** — default now `meta-llama/Llama-3.1-70B-Instruct`; `gpt2`-era fallback list replaced with current models (host migration to HF router still open, below)
- [x] **Anthropic/Gemini/Mistral now have defaults** (`claude-opus-5` / `gemini-2.5-flash` / `mistral-small-latest`) — previously an empty model was a hard API error
- [x] **OpenAI Embeddings** — new `TEmbeddingService.Model` property honoured in the request; defaults to `text-embedding-3-small` (was hardcoded `text-embedding-ada-002`); also fixed a leaked `TRESTResponse`
- [x] **OpenAI TTS** — new `Model` property, defaults to `gpt-4o-mini-tts` (was hardcoded `tts-1`)
- [x] `README.md` Anthropic model list updated to current generation
- [ ] Verify the new defaults against each provider's live `/models` endpoint (they were chosen from current catalogs + models the repo's own tests/demos already use, but only Groq/OpenRouter values are exercised in-repo)
- [ ] Remaining stale pins: Anthropic tests on `claude-sonnet-4-5-20250929`, `DescribePicture` ini default `text-davinci-003`, Whisper demo `whisper-1`, ElevenLabs sends no `model_id`, DeepGram no `model=` param, OpenAI TTS voice list missing newer voices
- [ ] **HuggingFace host** — `api-inference.huggingface.co` is the legacy Inference API; migrate to the HF router

Verified 2026-08-29: `TestAI` (Win32), `TestAPIs` (Win64), `EmbeddingsDemo` (Win64) build clean after these changes.

## High Priority: Deprecated API surfaces

- [ ] **Remove `uLLM.Google.PaLM.pas`** — targets the shut-down v1beta2 endpoint yet still compiled into `Tests/TestAI.dpr`, `DescribePicture`, `EmbeddingsDemo`
- [x] **Legacy `Completion()` replaced** (2026-08-29) — `TOpenAICompatibleLLM.Completion` is now a wrapper over `ChatCompletion`; the dead `/v1/completions` calls are gone from the six OpenAI-family providers. `DelphiChatGPT`/`DescribePicture` ini defaults moved off `text-davinci-003` to `DEFAULT_MODEL_OPENAI` (their model *menus* still list davinci-era entries — cosmetic). Anthropic/Mistral wrap chat already; Gemini/Azure/PaLM/Replicate `Completion` still raise
- [ ] **Migrate `ProcessInvoice` off the deprecated Assistants API** to the in-repo Responses API; then retire `uLLM.OpenAI.Assistants.pas`
- [ ] **Anthropic API version** — `uLLM.Anthropic.pas:137` pinned to `2023-06-01` (original GA version; gates newer response fields). Note current Anthropic models also removed assistant-prefill and use adaptive thinking
- [ ] **Azure** — three different `api-version` values in one unit (`uLLM.Azure.pas:76,113,323`); Azure embeddings on `2023-03-15-preview` with hardcoded `text-embedding-ada-002` deployment
- [ ] **MCP protocol version** pinned to `2024-11-05` (`MCP.BaseService.pas:85`); spec is at `2025-06-18`
- [ ] `DelphiChatGPT` still defaults to `text-davinci-003` with a curie/babbage/ada menu

## High Priority: Ollama / local models

- [ ] **Fix `uEmbeddings.Ollama.pas`** — hardcoded LAN IP `192.168.1.8:11434` (:50), *unconditional* localhost:8888 debug proxy (:44-45), hardcoded model (:100); only works on the author's machine
- [ ] **Add Ollama LLM chat provider** — biggest missing capability for local-LLM users
- [ ] Same unconditional debug proxy in `uRevAI.SpeechToText.pas:139-140`

---

## Medium Priority

### Testing (infrastructure fixed 2026-08-29)

- [x] **`RequireLiveTests` re-enabled** — live tests skip unless `RUN_LIVE_API_TESTS=1`. New `RequireApiKey`/`RequireSetting` helpers skip tests whose key/setting is missing instead of failing with 401s; every fixture's `CreateLLM`/`CreateImageGen` uses them. (Note: the RAD Studio-bundled DUnitX fork has no runtime `Assert.Ignore`, so skips are signalled via `Assert.Pass('SKIPPED: ...')` — green with the reason in the message.)
- [x] **Real assertions added** to `TestBase.LLM.pas`: function-calling test now asserts the "28 degrees" from `GetWeather` is relayed (single and multi-call), system-prompt test asserts the reply says "HAL", vision test asserts the chicken photo description mentions chickens/birds
- [x] **`FailsOnNoAsserts := True`** — verified: 55/55 pass (44 live tests skip, 11 offline tests assert)
- [x] **CI scaffolding** — `.github/workflows/tests.yml` (needs a self-hosted Windows runner with the labels `[self-hosted, windows, delphi]`; GitHub-hosted runners have no Delphi) + `Tests\RunTests.cmd` (`RunTests.cmd live` to include live API tests)
- [x] Duplicate fixture class renamed: `Test.ImageGen.OpenAI.pas` now declares `TOpenAIImageGenTests`
- [x] Dead `DisableSpecificTests` machinery removed from `TestAI.dpr` (with its FMX.Types dependency); DeepSeek vision suppression collapsed to `DefaultVisionModel = ''` + the base test's skip
- [x] Mistral test pins updated off legacy `mistral-medium` → `mistral-small-latest` / `pixtral-12b-latest`
- [ ] Register a self-hosted runner (or a build box) so the workflow actually executes
- [ ] Commit `Tests/Test.LLM.OpenAI.Responses.pas` — the best test unit in the repo is untracked
- [ ] Unit-test the pure-logic units offline: `TFunctionRegistry` (uLLM.Functions), `PasDantic.Validator`, `MCP.MethodProcessor`, `EnforceStrictSchema`
- [ ] Add a mock/replay transport via the existing `OnRESTClientCreated` hook (`uLLM.pas`) so function-calling/parsing tests can run offline
- [ ] Add tests for untested providers (X.AI, OpenRouter, HuggingFace, Replicate) and untested subsystems (STT ×11, TTS ×12, Embeddings ×4, MCP ×6, ApiKeyStore)
- [ ] Error-path tests: nothing asserts `ELLMException.StatusCode`; no `Assert.WillRaise` in Tests/
- [ ] Test `TBaseLLM.Completion` and `TBaseImageGeneration.Generate` (currently zero coverage)

### Streaming (integrated into the base class 2026-08-29)

- [x] **`TBaseLLM.ChatCompletionStream`** — new virtual with a `TOnChatChunk` callback (`AChunk`, `ADone`); default falls back to a regular `ChatCompletion` delivering one final chunk, so it is safe to call on any provider
- [x] **`TOpenAICompatibleLLM` streams via SSE** — one implementation covers OpenAI, Groq, X.AI, OpenRouter, DeepSeek and HuggingFace (reusable `TSSEParserStream` sink over `THTTPClient`; `stream_options.include_usage` for token counts). Falls back to non-streaming when functions are registered (tool loop needs whole responses)
- [x] **Anthropic streams via SSE** (`message_start`/`content_block_delta`/`message_delta` events)
- [x] `Chat_Streaming_Test` added to the shared base tests (all 8 LLM fixtures); **live-verified against OpenAI and Anthropic** — accumulated chunks equal final content, done fires once
- [x] StreamingTest demo rewritten on the new API (leaky `TOpenAIStreamer` thread retired from the project; `uLLM.Streaming.OpenAI.pas` left on disk but no longer compiled)
- [ ] Stream tool-call deltas (currently function-registered calls fall back to non-streaming)
- [ ] Gemini and Mistral streaming (different wire formats; Gemini uses `streamGenerateContent`)
- [ ] `DelphiIdeProxy` cannot pass `stream:true` through (buffers whole response)

### Structured outputs (partially landed)

- [x] Base plumbing (`ResponseSchema`, `BuildResponseFormatJSON`, `EnforceStrictSchema`, `SchemaFallbackPrompt`) + native support in 8 OpenAI-family providers
- [ ] **Anthropic** — no native support (tool-based schema forcing); demo labels it "Fallback"
- [ ] **Gemini** — `responseSchema`/`responseMimeType` simply not sent (`uLLM.Google.Gemini.pas:576-599`) though the API supports it

### `TChatSettings` / `TChatResponse` contract

- [ ] `temperature`/`top_p` ignored by 8 of 11 providers; `presence_penalty`/`frequency_penalty`/`stop`/`n` read by zero — wire through or remove
- [ ] `TChatResponse.Tool_Calls` declared (`uLLM.pas:113`) but never populated by any provider
- [ ] Gemini never fills top-level token counts (only the `Usage` sub-record)
- [ ] Remove dead `TPrompt` class (`uLLM.pas:125-137`)

### Function calling

- [ ] **Normalize the four dialects in the base registry** — a virtual "extract args / wrap result" hook pair replaces `TClaudeFunctionRegistry`'s ~60 verbatim-copied lines, `TMistralFunctionRegistry`'s re-wrapping, and `TGeminiFunctionRegistry`'s duplicate `GenerateParameterJSON`
- [ ] `TFunctionRegistry`: every parameter forced into `required` (`uLLM.Functions.pas:148`); unknown types silently degrade to `string` (:177); unsafe integer→`TObject` cast (:243); no array/object/enum params

### Resilience

- [ ] `ExecuteWithRetry` with exponential backoff in the base class; zero 429/`Retry-After` handling exists anywhere
- [ ] Configurable timeout in `TChatSettings` (currently hardcoded 80s/60s/180s/unset per provider)
- [ ] Null-check JSON access: unguarded `GetValue<...>('usage')` in OpenAI/Anthropic, `Items[0]` without count check in OpenAI (:181), unguarded `model`/`finish_reason` in Mistral (:251-252)
- [ ] **Async surface** — no `ChatCompletionAsync`; every demo blocks the UI thread (~35 sync call sites in TestAPIs alone) or rolls its own TTask

### FMX Log dependency (partially fixed)

- [x] `uLLM.Functions.pas` — fixed, now uses `OnLog` callback
- [ ] Same fix needed in: `PasDantic.Validator.pas:10,58` (drags FMX into the console test runner!), `MCP.BaseService.pas` + `MCP.MethodProcessor.pas` (FMX inside stdio MCP servers), `uEmbeddings.Ollama.pas:12`, `uRevAI`/`uDeepGram`/`uAssemblyAI` STT units. Kastri's `DW.OSLog` is already vendored as a drop-in

---

## Lower Priority

### Architecture refactors

- [x] **`TOpenAICompatibleLLM` extracted** (2026-08-29) — new `Libs/LLM/uLLM.OpenAICompatible.pas` holds the REST plumbing, request body, tool loop, response parsing, error handling and model listing once, with virtual knobs (`BaseURL`, `DefaultModel`, `ErrorClass`, resources, `MaxTokensParamName`, `SupportsStoreParam`, `UseStrictFunctionSchema`). OpenAI/Groq/X.AI/OpenRouter/DeepSeek/HuggingFace are now ~50-line subclasses: 2,416 lines → 701 (**−1,715 lines**). The redundant `TDeepSeekFunctionRegistry` is gone (base registry already parses string-encoded `arguments`), and the function registry's `OnLog` is now wired to the LLM's `Log`. Added to all 12 consuming `.dpr` files; 11 build clean + 55/55 tests green (VoiceRecognition fails on a pre-existing ICS/AssemblyAI-v3 work-in-progress unrelated to this)
- [ ] **Azure** deliberately left outside the new base (deployment-URL scheme, `api-key` header, `api-version` query, own model DTOs) — could derive with more virtuals later
- [ ] **Provider factory** (name→class registry) — every demo re-implements `case ProviderIndex of` construction
- [ ] Unify the three unrelated log callback types (`TOnLog`, `TFunctionLogProc`, `TAgentLogProc`) — partially improved: function-registry logs now flow into `TBaseLLM.OnLog` for OpenAI-family providers

### Vision / audio

- [ ] Anthropic vision: base64 only; `AddImageURL` produces malformed request (`source.type="url"` not implemented)
- [ ] Gemini vision: URL attachments silently dropped; no Files API for large media
- [ ] No PDF/document attachment kind (`TChatAttachment` is mime+data+url only)
- [ ] Audio in/out at the LLM layer entirely absent (README matrix column is honest); no bridge from TTS/STT hierarchies to `TBaseLLM`

### MCP

- [ ] **Implement `resources/read` and `prompts/get`** — capabilities are advertised in `initialize` but the dispatcher (`MCP.BaseService.pas:514-551`) can't serve them
- [ ] SSE/HTTP transport (stdio-only today); sampling; server-initiated notifications (`listChanged` hardcoded False)

### Half-finished newer projects

- [ ] **Agent/** — 12 tools implemented, only 6 registered (`Agent.dpr:114-119`); `grep_files`/`glob_files`/`web_fetch`/`manage_tasks`/`spawn_agent`/`schedule_task` dead; system prompt says "six tools"
- [ ] **DelphiIdeProxy** — `/v1/models` can never succeed (parses GET body then raises, `DelphiIdeProxyController.pas:99-132`); uninitialised `ResponseBody` FreeAndNil'd; no streaming pass-through
- [ ] **DescribePicture** — model menu items have no `OnClick` (menu inert); hardcoded `gpt-4.1`; OpenAI-only despite working Anthropic/Gemini vision paths
- [ ] **DelphiAITool** — abandoned scratch (leftover `ShowMessage('Intercepted')`, dummy `asdf.pas` message, frees a form it doesn't own); finish or delete
- [ ] **ModelLister** — duplicates LLMLister for one provider; fold into LLMLister or delete

### Repo hygiene

- [x] `.gitignore` bare-name overhaul (2026-08-29)
- [ ] Delete `MCP.old/` (59 MB), `MCP - Copy/`, `MCP.zip` (17 MB) from the working tree (now ignored)
- [ ] Stop tracking churning binaries: `VoiceRecognition/chats.mdb`, `ChatGPTAction/alarms.mdb`, the three modified `.res` files
- [ ] Fix groupproj files: both reference projects outside the repo (`..\..\DelphiCMSEngine`, `Z:\Projects\...`) so neither opens on a clean clone; `Tests\TestAI.dproj` is in neither group; `Perth-2025-08.groupproj` is untracked
- [ ] Commit or triage the 58 modified-uncommitted files — the tree has drifted far from HEAD
- [ ] Remove absolute local paths from demos (`D:\Programming\...` in Embeddings/Translate; `C:\Users\geoff\Pictures\...` ×8 in TestAPIs)
- [ ] Fixed OAuth redirect ports (7777/7779) collide if two Google demos run at once

### New provider / feature ideas (unchanged)

- [ ] Cohere, Together AI, AWS Bedrock (SDK already vendored)
- [ ] Token counting / cost tracking / response caching / conversation manager

---

## Architecture Strengths (Keep Doing)

- Clean abstract base class pattern (`TBaseLLM`, `TBaseTextToSpeech`, etc.)
- `ApiKeyStore` with platform-specific encryption — now comprehensively adopted, zero keys in tracked source
- `NotifyRESTClientCreated` hook pattern (also the ready-made seam for a test mock transport)
- RTTI-based function registry with attributes
- The OpenAI Responses implementation and its offline serialization tests — the quality bar the rest of the suite should meet
- PasDantic validation framework
- `LLMLister`'s `TTask.Run` + `TThread.Queue` threading discipline — the pattern the other demos should copy

---

## Suggested Priority Order

1. Rotate the exposed Replicate token (and any legacy exposed keys)
2. Fix the six memory/logging/threading bugs (Anthropic double-free, Gemini leaks, shadowed `OnLog`, recursion cap, Weather threading, Mistral errors)
3. Replace the four dead default models; centralize defaults
4. Re-enable `RequireLiveTests` + missing-key skips; real assertions; `FailsOnNoAsserts := True`; offline CI
5. Extract `TOpenAICompatibleLLM`; fold streaming into the base class (OpenAI, then Anthropic)
6. Remove PaLM + legacy `Completion()` + Assistants; add Ollama chat provider
7. Anthropic + Gemini structured outputs; MCP `resources/read`/`prompts/get`
