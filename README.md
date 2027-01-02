# Artificial Intelligence and ChatGPT
Source code and Documentation for my [ADUG](https://www.adug.org.au) [Symposium Talk presented on the 28th of April 2023](https://www.youtube.com/watch?v=7HNiOMcHBW8). 

**I have since added to and continue to enhance the code to further demonstrate capabilities of AI, adding things that wasn't available at the time.**

The goal of this project is to enable delphi users to be able to use AI technology in their applications.  There are many different types of AI and thousands of different models.  This project is working on creating generalized interfaces to the different types of AI models and make them easily accessible.

Artificial intelligence (AI) is an interdisciplinary field that combines computer science, mathematics, and cognitive psychology to create intelligent systems capable of performing complex tasks. Its rapid advancements have led to a wide array of applications demonstrating AI's versatility.

Language translation is one such application, where AI-powered tools efficiently translate between languages, simplifying tasks like translating software programs for global audiences. AI also excels in human-like conversations, with interactive applications that understand and respond to human language naturally. Voice recognition and real-time speech-to-text allow conversion and seamless voice-based interactions, making AI-driven applications more accessible and user-friendly.

In creative and artistic domains, AI can generate images based on textual descriptions, showcasing its capacity to understand and produce visual content. AI's computer vision capabilities enable it to accurately recognize faces and other objects in photographs and documents, illustrating its potential in visual recognition tasks and diverse applications like security and automation.

AI's ability to analyze and process data, and generate comprehensive reports highlights its value in various domains. Furthermore, AI-powered tools can transcribe audio files into written text, making transcription tasks more efficient and accurate.

The example programs below is an attempt to demonstrate the capabilities available to Delphi programmers today. I have worked on creating generic API's so that different providers can be swapped in or out to:
- experiment
- follow the current leading AI model
- make it easy to change based on price
- avoid vendor lockin
- or for any other reason.

## ChatGPT Prompts  

[Some Example GPT Prompts](./Documentation/Prompts.md) 

## Presentation Slides from Original 2023 ADUG Symposium
  - [AI and ChatGPT](./Documentation/AI%20and%20ChatGPT.pptx)
## Example programs

#### Chat and language models
  - [IntelligenceDemo](./IntelligenceDemo)
    - Chat with any of the supported LLM providers using the [Delphi components](#delphi-components). You can change provider in the middle of a conversation, and the VCL version can use the tools of an MCP server. There are VCL and [FMX](./IntelligenceDemo/FMX) versions.
  - [DelphiChatGPT](./DelphiChatGPT)
    - Write questions to ChatGPT and have it speak the answer.
    ![image](./DelphiChatGPT/delphichatgpt.png)
  - [Weather](./Weather)
    - Get the weather forecast for Bendigo from the Bureau of Meteorology, have an LLM write a paragraph or two about it, and read it out.
    ![image](./Weather/WeatherScreenshot.png)
  - [StructuredOutputDemo](./StructuredOutputDemo)
    - Have an LLM answer with JSON that matches a Delphi class, and load the answer into an object using [PasDantic](https://github.com/geoffsmith82/PasDantic).
  - [StreamingTest](./StreamingTest)
    - Show an answer from OpenAI as it is being written.
  - [ResponsesDemo](./Libs/LLM/Responses/Demo)
    - Console program showing the OpenAI Responses API: web search, function calling and streaming.
  - [LLMLister](./LLMLister)
    - List the models available from each LLM provider (FMX).

#### Documents and data
  - [EmbeddingsDemo](./Embeddings)
    - Import text files, find the parts related to a question using Embeddings, and have an LLM answer it. See the [setup instructions](./Embeddings/EmbeddingsSetup.md).
  - [ProcessInvoice](./ProcessInvoice)
    - Use OpenAI to extract the important details from a PDF invoice as machine readable JSON.
  - [Translate](./Translate)
    - Translate between languages using the various cloud API's.
    - Simplify translating Delphi programs when using Delphi's built-in multi language resource support.

#### Speech
  - [VoiceRecognition](./VoiceRecognition)
    - Convert speech to text in real-time straight from your microphone with OpenAI, Deepgram, AssemblyAI or Rev AI, feed it to OpenAI's GPT and have the response read back to you.
    ![image](./VoiceRecognition/screenshot-hal9000.png)
  - [VoiceChatDemo](./VoiceChatDemo)
    - Hold a spoken conversation with OpenAI, Azure, Grok or Gemini using their real-time voice models, and interrupt them while they talk.
  - [VoiceDemoFMX](./VoiceDemoFMX)
    - Hold a spoken conversation, or have what you say written down, on Windows, macOS or iOS (FMX).
  - [LiveSpeechDemo](./LiveSpeechDemo)
    - Show what you say as text while you are still talking, using OpenAI, Deepgram, AssemblyAI or Rev AI.
  - [Talk](./Talk)
    - Try the various Text to Speech API's and the different voices available (FMX).
  - [SpeechToTextDemo](./SpeechToTextDemo)
    - Choose an audio file, play it and transcribe it, using the Delphi components (FMX).
  - [TranscribeAudio](./TranscribeAudio)
    - Transcribe an audio file using a cloud Speech to Text API.
  - [VoiceDetection](./Libs/PorcupineDelphi/Demo)
    - Listen for a wake word using Picovoice Porcupine.

#### Images
  - [Image generation](./ImageGeneration)
    - Generate an image from a text prompt using OpenAI, Google Gemini, xAI, Replicate or Recraft. There is also an [FMX version](./ImageGenerationFMX).
  - [DescribePicture](./DescribePicture)
    - Have an OpenAI model describe a picture (FMX).
  - [FaceDetection](./FaceDetection)
    - Detect faces in a photo.
    ![image](./FaceDetection/FaceDetectionScreenshot.png)

#### Agents and servers
  - [Agent](./Agent)
    - Console coding agent that can read, search and edit files. It edits files without asking, but needs your approval to run a command.
  - [MCP](./MCP)
    - A Model Context Protocol (MCP) server that gives an AI application the current weather conditions. It works with every revision of the protocol from 2024-11-05 to 2026-07-28, and runs on Windows, macOS and Linux. It runs as a local program or [on the web](#your-own-mcp-server).
  - [ChatGPTAction](./ChatGPTAction)
    - Simple server app that can be added to a ChatGPT GPT action to allow your computer to write Delphi code. See [AI Generated Delphi](https://github.com/geoffsmith82/AIGeneratedDelphi) for some example programs created with ChatGPTAction.
  - [DelphiIdeProxy](./DelphiIdeProxy)
    - Server that passes OpenAI chat requests from the Delphi IDE on to OpenAI.

#### Testing
  - [TestAPIs](./TestAPIs)
    - Try out the functionality of the different API's.

### Delphi Components

The [Intelligence components](./Libs/Intelligence) let you add AI features to an application without writing code for a particular provider. Set `Provider` on the connection, and the other components work through it, much like FireDAC's connection and query components.

| Component | What it does | Main methods | Main events |
|-----------|--------------|--------------|-------------|
| **TIntelligenceConnection** | Selects the provider and its settings. The other components link to it. | `Open`, `GetModels`, `ListModels`, `CancelListModels` | `OnBeforeConnect`, `OnAfterConnect`, `OnModels` |
| **TIntelligenceChat** | Chat with history, streaming, function calling, images, documents and structured output. | `Send`, `Ask`, `SendStructured`, `AddUserDocument` | `OnResponse`, `OnChunk`, `OnStructuredResponse` |
| **TIntelligenceEmbeddings** | Turns text into embeddings. | `Embed`, `EmbedSync`, `Cancel` | `OnEmbeddings`, `OnCancelled` |
| **TIntelligenceImageGen** | Generates images from a prompt. | `Generate`, `GenerateSync`, `Cancel` | `OnImages`, `OnCancelled` |
| **TIntelligenceTextToSpeech** | Speaks text or saves the speech to a file. | `Speak`, `SpeakSync`, `GetVoices`, `Cancel` | `OnSpeech`, `OnFinishedPlaying`, `OnCancelled` |
| **TIntelligenceSpeechToText** | Transcribes an audio file. | `Transcribe`, `TranscribeSync`, `Cancel` | `OnTranscription`, `OnCancelled` |
| **TIntelligenceLiveSpeechToText** | Writes down what is said into the microphone, while it is being said. | `Start`, `Stop`, `SendAudio` | `OnPartialText`, `OnText`, `OnStopped` |
| **TIntelligenceVoiceChat** | Holds a spoken conversation, using the microphone and speakers. Can call Delphi functions and the tools of MCP servers. | `Start`, `Stop`, `SendText`, `Interrupt` | `OnStarted`, `OnStopped`, `OnTranscript` |
| **TIntelligenceMCPServer** | Lets a chat use the tools of an MCP server, on the web or on this computer. | `Open`, `OpenInBackground`, `Close`, `CallTool` | `OnApproveCall`, `OnOpened`, `OnError` |

The components are non-visual and work in VCL, FMX and console applications. TIntelligenceVoiceChat and TIntelligenceLiveSpeechToText work on Windows, macOS and iOS, but not yet on Android or Linux. Requests run in the background by default, with events on the main thread. `Ask` and the methods ending in `Sync` wait for the result instead.

#### Providers for each component

| Component | `Provider` values |
|-----------|-------------------|
| **TIntelligenceChat** | `OpenAI`, `OpenAIResponses`, `Azure`, `AzureResponses`, `Anthropic`, `Gemini`, `Groq`, `XAI`, `XAIResponses`, `Bedrock`, `Mistral`, `DeepSeek`, `OpenRouter`, `HuggingFace`, `Ollama` |
| **TIntelligenceEmbeddings** | `OpenAI`, `Azure`, `Ollama` |
| **TIntelligenceImageGen** | `OpenAI`, `XAI`, `Replicate`, `Recraft` |
| **TIntelligenceTextToSpeech** | `OpenAI`, `ElevenLabs`, `MicrosoftSpeech` |
| **TIntelligenceSpeechToText** | `OpenAI`, `MicrosoftSpeech` |
| **TIntelligenceLiveSpeechToText** | `OpenAI`, `AssemblyAI`, `Deepgram`, `RevAI` |
| **TIntelligenceVoiceChat** | `OpenAI`, `Azure`, `XAI`, `Gemini` |

#### Using the components

```delphi
uses
  Intelligence.Connection, Intelligence.Chat, Intelligence.Providers.Builtin;

var
  Connection: TIntelligenceConnection;
  Chat: TIntelligenceChat;
begin
  Connection := TIntelligenceConnection.Create(nil);
  Chat := TIntelligenceChat.Create(nil);
  try
    Connection.Provider := 'Anthropic'; // or 'OpenAI', 'Gemini', 'Ollama' ...
    Chat.Connection := Connection;
    Writeln(Chat.Ask('What is Delphi?'));
  finally
    Chat.Free;
    Connection.Free;
  end;
end.
```

To ask about a document, attach it before sending the message:

```delphi
Chat.AddUserDocument('C:\Invoices\invoice.pdf'); // a file, or a web address
Writeln(Chat.Ask('What is the total, and when is it due?'));
```

Plain text files, such as `.txt`, `.csv` and source code, work with every provider. The others depend on the provider, and sending one it cannot read raises an error:

| Provider | PDF | Office files | Web address |
|----------|:---:|:------------:|:-----------:|
| `OpenAIResponses`, `Mistral` | ✔ | ✔ | ✔ |
| `Gemini` | ✔ | Depends on the model | ✔ |
| `Anthropic`, `AzureResponses`, `XAIResponses` | ✔ | | PDF only |
| `DeepSeek` | ✔ | ✔ | |
| `Bedrock` | Depends on the model | Depends on the model | |
| `OpenAI`, `OpenRouter` | ✔ | | |

The providers whose names end in `Responses` use the newer Responses API. The provider can store the conversation, so with `ServerSideHistory` only new messages are sent. OpenAI, Azure and xAI keep these conversations for 30 days. Without `ServerSideHistory` or `Settings.Store`, the provider is told not to keep anything.

DeepSeek charges for each page it reads, and so does OpenRouter when the model cannot read PDF files itself.

API keys are read from the encrypted key store, and are never saved in the form. Enter them with the TestAPIs project, as described in [Getting the projects working](#getting-the-projects-working).

To use the components in the form designer, open the packages in [Libs/Intelligence/Packages](./Libs/Intelligence/Packages), build `IntelligenceComponents`, then install `dclIntelligenceComponents`. They appear on the **Intelligence** page of the palette. The packages support Delphi 11, 12 and 13. They need the [PasDantic](https://github.com/geoffsmith82/PasDantic) library on the search path, and the `VSoft.Process` package from DPM. The projects refer to the DPM package for Delphi 13. For another version, run `dpm install VSoft.Process -compiler=delphi12.0 IntelligenceComponents.dproj`, and the same for the other packages.

TIntelligenceVoiceChat and TIntelligenceLiveSpeechToText share packages of their own. After the two above, build `IntelligenceVoiceChat`, then install `dclIntelligenceVoiceChat`.

`Bedrock` gives access to the models that Amazon hosts, from Anthropic, Amazon, OpenAI, Mistral, Meta and others. Create a [Bedrock API key](https://docs.aws.amazon.com/bedrock/latest/userguide/api-keys.html) in the AWS console and store it as `Bedrock_APIKey`. The access key and secret of an AWS user do not work here. `Region` in the `Params` of the connection, or the `AWSRegion` setting in the key store, names the AWS region, such as `ap-southeast-2`; without one it is `us-east-1`. The default model is `global.anthropic.claude-haiku-5-5`, which may process a request in any region. To keep it in one part of the world, choose a model whose name starts with `au.`, `eu.`, `jp.` or `us.`, as `GetModels` lists them. **Testing needed:** this was built from the documentation and has not been tried with a real AWS account yet.

For voice chat with Azure, `Model` is the name of your deployment, and the address comes from the `AzureOpenAIEndpoint` setting in the key store. `TranscriptionDeployment` in the `Params` of the connection names the deployment that writes down what the user says. **Testing needed:** this has not been tried with a real Azure resource yet.

[IntelligenceDemo](./IntelligenceDemo) shows the components in VCL and FMX applications. [VoiceChatDemo](./VoiceChatDemo) shows TIntelligenceVoiceChat, also with the tools of an MCP server, [LiveSpeechDemo](./LiveSpeechDemo) shows TIntelligenceLiveSpeechToText, and [VoiceDemoFMX](./VoiceDemoFMX) shows both in an FMX application.

On macOS and iOS, a program that uses the microphone must say why: set `NSMicrophoneUsageDescription` in the version information of the project, as VoiceDemoFMX does. The system asks the user for permission the first time. **Testing needed:** the connection and the speakers have been tested on a Mac and in the iOS simulator, but the microphone and the echo removal have not been tried on either, nor on a real iPhone.

#### Live speech to text
Call `Start`, and talk. `OnPartialText` gives what has been understood so far of the current sentence, and each call replaces the one before. `OnText` gives the finished text, which no longer changes. After `Stop`, the last text still comes, and then `OnStopped`.

```delphi
procedure TForm1.LiveSpeech1PartialText(Sender: TObject; const AText: string);
begin
  Label1.Caption := AText;
end;

procedure TForm1.LiveSpeech1Text(Sender: TObject; const AText: string);
begin
  Label1.Caption := '';
  Memo1.Lines.Add(AText);
end;
```

`Language` takes a code such as `en`, `es` or `zh`. Without one, Deepgram and Rev AI expect English, and AssemblyAI and OpenAI work out the language. For sound that does not come from the microphone, turn `UseMicrophone` off and pass it to `SendAudio`.

#### Chat settings
`TIntelligenceChat.Settings` works the same way with every provider, but not every provider and model takes every setting. A setting that is known not to be accepted is left out, and the connection's `OnLog` event says which one and why. Any other setting is sent, so a model that refuses it reports an error.

| Provider | Temperature | TopP | TopK | Seed | N | Stop | Penalties | User |
|----------|:-:|:-:|:-:|:-:|:-:|:-:|:-:|:-:|
| `OpenAI`, `Azure` | ✔ 1 | ✔ 1 | | ✔ | ✔ | ✔ 1 | ✔ 1 | ✔ |
| `OpenAIResponses`, `AzureResponses` | ✔ 1 | ✔ 1 | | | | | | ✔ |
| `Anthropic` | | | | | | ✔ | | ✔ |
| `Bedrock` | ✔ 5 | ✔ 5 | ✔ 5 | | | ✔ | | |
| `Gemini` | ✔ 2 | ✔ 2 | ✔ 2 | ✔ | | ✔ | ✔ 2 | |
| `Groq` | ✔ | ✔ | | ✔ | | ✔ | | ✔ |
| `XAI` | ✔ | ✔ | | ✔ | ✔ 3 | ✔ 3 | | ✔ |
| `XAIResponses` | ✔ | ✔ | ✔ | | | | | ✔ |
| `DeepSeek` | ✔ 4 | ✔ 4 | | | | ✔ | | ✔ |
| `Mistral` | ✔ | ✔ | ✔ | ✔ | ✔ | ✔ | ✔ | |
| `OpenRouter` | ✔ | ✔ | ✔ | ✔ | | ✔ | ✔ | ✔ |
| `HuggingFace`, `Ollama` | ✔ | ✔ | | ✔ | | ✔ | ✔ | |

1. `Stop` only before GPT-5. The others only before GPT-5.5. The same applies to OpenAI models used through `OpenRouter`.
2. Only before Gemini 3.6, and the penalties only before Gemini 3.
3. `N` not with Grok 4.6 or 4.7. `Stop` only with models that do not reason.
4. Depends on whether the model is thinking, which it does unless functions are registered.
5. Not with Claude 4.7 or later. Older Claude models take `Temperature` or `TopP`, but not both, so `TopP` is then left out. `TopK` only with Claude and Nova.

`N` asks for several answers, but only the first is returned, and the provider charges for all of them.

A model that thinks before it answers may also stop at the `Stop` text in its thoughts, and then answer nothing. Groq's `gpt-oss` models do this.

A `Temperature` of -1, the default, leaves the choice to the provider. 0 asks for the most predictable answer. With `TBaseLLM`, call `SettingProblem` to find out beforehand whether a setting will be sent.

#### Tools of MCP servers

TIntelligenceMCPServer gives a chat the tools of any [MCP](https://modelcontextprotocol.io) server, on the web or as a program on this computer. It works with every chat provider that supports functions, and with TIntelligenceVoiceChat.

```delphi
MCPServer.Command := 'C:\Servers\WeatherMCPService.exe';
MCPServer.OnApproveCall := AskTheUser;
MCPServer.Open;
Chat.RegisterFunctions(MCPServer);
```

For a server on the web, set `URL` instead of `Command`. This one searches the documentation of Microsoft and needs no key:

```delphi
MCPServer.URL := 'https://learn.microsoft.com/api/mcp';
```

If a server needs a key, put it in the ApiKeyStore and its name in `TokenKey`. Keys are not sent to an address without encryption, unless it is on this computer.

Many services have you sign in through the browser instead. Set `SignIn` for those:

```delphi
MCPServer.URL := 'https://mcp.linear.app/mcp';
MCPServer.SignIn := True;
MCPServer.OpenInBackground;
```

The browser opens when the server asks for it. The sign-in is kept encrypted in the ApiKeyStore and renewed by itself, so the next start needs no browser. `SignOut` removes it from this computer, but does not end it at the service. `OnOpenBrowser` lets a program open the browser in its own way, which it has to do on iOS and Android.

Some services, such as GitHub, only accept programs that were registered with them beforehand. Register yours there and set `ClientId`. If you also get a secret, put it in the ApiKeyStore and its name in `ClientSecretKey`. If the service wants a fixed address to return to, set `RedirectPort` and register `http://127.0.0.1:<port>/callback`.

Both kinds of server work on Windows, macOS and Linux. On iOS and Android the code for a server on the web compiles, but has not been tried. Starting a program is not possible there.

For a server that npm or uv installs, set `Command` to `npx` or `uvx` and put the rest in `Arguments`, one on each line. `OpenInBackground` does not hold up the program while such a server is downloaded.

The model decides which tools to call, and text that it reads may mislead it. Each call therefore needs the approval of `OnApproveCall`, which gets the tool and its arguments. `Approval` can leave out tools that only read, but it is the server that says which those are. `AllowedTools` limits the tools that the chat gets.

A server that is started does not get all environment variables of your program, as there may be secrets among them. Add what it needs to `Environment`. For keys, use `StoredKeys`: `WEATHER_API_KEY=name` passes on the key with that name in the ApiKeyStore.

In a voice chat the tools run in the background, and the conversation goes on meanwhile. The assistant talks about the result when it is there. The tools are those that the server had when the conversation started. `Stop` also stops a tool that is still at work. Delphi functions of your own run in the main thread in a voice chat, so keep those short.

A server may also have resources, such as files, and prompts, which are texts with values to fill in. The model does not get these by itself. Your program or its user picks them:

```delphi
MCPServer.AddResourceTo(Chat, 'file:///project/readme.md');
Chat.Send('What is this about?');

Chat.Send(MCPServer.PreparePrompt(Chat, 'code_review', ['language=Delphi']));
```

`ListResources`, `ListResourceTemplates` and `ListPrompts` tell what there is, and `ReadResource` and `GetPrompt` get it without a chat. Text works with every provider. Pictures, PDFs and other files need a provider that takes them. `PreparePrompt` gives back the question, so you can show it to the user before you send it. These methods wait for the server.

Subscribing to changes of a resource is not supported, and neither is sound in a prompt. To use a server without a chat, see [TMCPClient](./Libs/MCP/MCP.Client.pas).

#### Your own MCP server

A service is a class that descends from `TMCPBaseService`, with an `[MCPTool]` attribute on each method that is a tool. [WeatherService](./MCP/WeatherService.pas) is an example. It can run as a program that an AI application starts, or at a web address, without changes to the class. `RunMCPService` in the main program does both:

```
WeatherMCPService
WeatherMCPService --http 8080
WeatherMCPService --http 8080 --address 0.0.0.0
```

The second one is at `http://127.0.0.1:8080/mcp`, and only programs on the same computer can reach it. The third one can be used from other computers, and does not start without a key of at least 16 characters. The key comes from the environment variable `MCP_SERVER_KEY`, or from the ApiKeyStore under that name. Clients send it as their access token.

[TMCPHttpServer](./Libs/MCP/MCP.Server.Http.pas) puts a service on the web inside a program of your own:

```delphi
Server := TMCPHttpServer.Create(
  function: TMCPBaseService
  begin
    Result := TWeatherMCPService.Create(WeatherKey);
  end);
Server.Port := 8080;
Server.Start;
```

- Requests that arrive together each get a service object of their own, so what the service keeps in its fields is not the same for every request.
- `OnCheckKey` replaces `Key` when each client has its own.
- Web pages are refused, as a page that a user happens to visit could otherwise use the tools. Put the sites that may use the server in `AllowedOrigins`.
- The connection is not encrypted. Outside a network that you trust, put a web server such as Caddy or nginx in front of it for https. TIntelligenceMCPServer does not send a key to another computer without encryption.

It works with clients of every revision from 2025-03-26 on. The older way of MCP over HTTP, with a separate address for events, is not supported.

##### Signing in through the browser

Instead of one key for everybody, users can sign in. The first time, the AI application opens a page of your server in the browser, where they give their name and password. After that it stays signed in by itself. TIntelligenceMCPServer can do this too. In a tool, `UserName` says who is asking.

The server can have its own users, in a file:

```
WeatherMCPService --add-user anna --users users.json
WeatherMCPService --http 8080 --users users.json --public https://mcp.example.com
```

The first line asks for a password. `--remove-user` takes a user out again, also while the server runs. In a program of your own:

```delphi
SignIn := TMCPPasswordSignIn.Create(TMCPUsers.Create('users.json'), 'signins.json');
SignIn.Title := 'Weather';
Server.SignIn := SignIn;
Server.PublicURL := 'https://mcp.example.com';
```

Or users sign in at an existing service, and the server only checks its tokens. That can be any service that gives JSON Web Tokens signed with RS256 or ES256, such as Keycloak, Auth0 or Microsoft Entra. This has been tested with tokens made for the purpose, and not yet with one of these services:

```
WeatherMCPService --http 8080 --public https://mcp.example.com --issuer https://login.example.com/realms/work --audience weather --scope weather
```

- `PublicURL` (`--public`) is the address that clients use. It has to be https, unless the server is only for this computer. The web server in front of yours has to pass on everything at that address, not only `/mcp`, and add the address of the client as `X-Forwarded-For`, as Caddy does by itself.
- Passwords and tokens are kept only as hashes. Still, keep `users.json` and `signins.json` in a folder that others cannot read. On macOS and Linux the server sees to that.
- After 5 wrong passwords a user has to wait half a minute, and longer each time after that. Whoever changes a password or is removed has to sign in again everywhere.
- Programs can only be sent back to an https address or to this computer, as MCP asks. An AI application that uses an address of its own kind, such as `cursor://`, cannot sign in.
- On Linux this needs OpenSSL (`libcrypto`).

##### Long tools

A client can give up on a tool, by cancelling the request or by closing the connection. The tool gets no answer across then, but it only stops if it looks. In one that takes long, call `CheckCancelled` now and then, which raises an exception, or look at `IsCancelled`. `Pause` sleeps, and returns False as soon as the client gives up:

```delphi
function TReportService.MakeReport(const Name: string): string;
begin
  while not ReportIsReady(Name) do
    if not Pause(500) then
      Exit;
  Result := ReadReport(Name);
end;
```

A tool that uses the AI classes of this project can have their requests stopped too, with `SetRequestCancelled` of [uAIRequest](./Libs/LLM/uAIRequest.pas):

```delphi
Old := SetRequestCancelled(IsCancelled);
try
  Result := LLM.ChatCompletion(Settings, Messages).Content;
finally
  SetRequestCancelled(Old);
end;
```

A program whose client has gone finishes what it was asked, but not for longer than 30 seconds (`EndWait`).

#### When a provider is busy
A request of any component except TIntelligenceVoiceChat and TIntelligenceLiveSpeechToText that fails because the provider is busy or has a brief fault is sent again, up to 3 times. This works the same way with every provider of the components, and for chat streamed or not. The wait is what the provider asks for, or else about 1, 2 and then 4 seconds. The connection's `OnLog` event reports each new try. Set `TIntelligenceConnection.MaxRetries` (or `MaxRetries` of `TBaseLLM`, `TBaseImageGeneration`, `TBaseTextToSpeech`, `TBaseSpeechToText` or `TEmbeddingService`) to change the number, or to 0 to turn it off.

These fail straight away:

- Limits that waiting does not lift, such as having no credit or having used up a daily quota.
- A provider that asks for a wait of more than a minute (`TBaseLLM.MaxRetryWait`).
- A lost connection or a timeout, because the provider may already have done the work, and would charge for it twice.
- An answer that fails after it has started to stream.

#### Cancelling and time limits
`TIntelligenceChat.Cancel` stops the request in flight with every provider, streamed or not. Retries stop, and no more functions are called. `OnCancelled` fires when it has stopped, usually within a fraction of a second, and no `OnChunk` or `OnResponse` comes after `Cancel`. The question is taken out of the history. Synchronous calls such as `Ask` raise `EIntelligenceCancelled`.

`TIntelligenceImageGen.Cancel` does the same for images: it stops every request started with `Generate`, `OnCancelled` fires for each, and no `OnImages` follows. With Replicate, which charges for as long as a model runs, the model is told to stop as well.

`TIntelligenceTextToSpeech.Cancel` also stops the speech while it is playing, and `TIntelligenceSpeechToText.Cancel` stops a transcription. A player of your own, registered with `TAudioPlayer`, can be stopped when it implements `IStoppableAudioPlayer`.

`TIntelligenceEmbeddings.Cancel` stops every request started with `Embed`.

`TIntelligenceConnection.ListModels` asks for the provider's models in the background, where `GetModels` waits for them. It ends in `OnModels`, `OnModelsError` or `OnModelsCancelled`. `CancelListModels` stops it, and so does choosing another `Provider`.

`TIntelligenceConnection.TimeLimit` is the longest a reply, an image, speech, a transcript, embeddings or a list of models may take, in seconds. The time that speech plays does not count. It covers the whole reply, with its retries and function calls. When the time is up, `OnError` gets an `ELLMTimeLimit`. At 0, the default, only a server that stays silent for a long time makes a request fail.

- A function of your program that is already running is not broken off.
- The provider may still charge for a request it had started on. Its cost is not known, so `TryGetTotalCost` returns False until `ResetUsage`.

#### Token use and cost
`TIntelligenceChat` counts tokens the same way with every provider. `LastResponse.Usage` has the latest reply, including every request it took when functions were called, and `TotalUsage` has everything since the component was created or `ResetUsage` was called.

| Field | Counts |
|-------|--------|
| `InputTokens` | Everything sent |
| `CachedTokens`, `CacheWriteTokens` | The part of the input that was read from, or stored in, the provider's cache |
| `OutputTokens` | Everything the model wrote, its reasoning included |
| `ReasoningTokens` | The part of the output that was reasoning |

For the cost, put the prices in the connection's `Prices`, in US dollars for a million tokens: `model=input,output,cached input,cache write`. The last two may be left out. The prices here are made up:

```
some-model=2.50,15,0.25
other-model=3,15,0.30,3.75
```

`TryGetCost` then gives the cost of the latest reply and `TryGetTotalCost` that of everything. They return False when the cost is not known, instead of a figure that is too low. OpenRouter and xAI say what they charged, and that is used when they do. Anything else is an estimate: it leaves out charges for tools such as web search, and prices that depend on the length of the prompt or the service level.

#### Other components

- **[TBubbleText](./Libs/Bubble)** - a VCL chat bubble, used by VoiceRecognition to display the conversation.

#### Voice chat classes

TIntelligenceVoiceChat is built on these classes, which can also be used without it. [TBaseVoiceChat](./Libs/VoiceChat/uVoiceChat.pas) holds a spoken conversation with a real-time voice model. A program uses it the same way whichever provider is behind it: `TOpenAIVoiceChat`, `TAzureVoiceChat`, `TXAIVoiceChat` or `TGeminiVoiceChat`. It reports what both sides say, stops talking when it is interrupted, and can call Delphi functions. [TEchoFreeRecorder](./Libs/Audio/uEchoFreeRecorder.pas) keeps the sound of the speakers out of the microphone, so that the model does not hear itself.

### Project Supports LLM Features

| Provider | Streaming | Vision Support | PDF Documents | Function Calling | Structured Outputs | Image Generation | Audio Output |
|----------|:---------:|:--------------:|:-------------:|:----------------:|:------------------:|:----------------:|:------------:|
| **OpenAI**               | ✔ | ✔   | ✔ ^ | ✔   | ✔   | ✔ % | ✔ % |
| **Azure OpenAI Service** | ✔ | ✔   | ✔ ^ | ✔   | ✔   |     |     |
| **Anthropic's Claude**   | ✔ | ✔   | ✔   | ✔   | ✔   |     |     |
| **Amazon Bedrock**       | ✔ | ✔ # | ✔ # | ✔ # | ✔ # |     |     |
| **Google's Gemini**      | ✔ | ✔   | ✔   | ✔   | ✔   | ✔ % |     |
| **xAI's Grok**           | ✔ | ✔   | ✔ ^ | ✔   | ✔   | ✔ % |     |
| **Mistral**              | ✔ | ✔   | ✔   | ✔   | ✔   |     |     |
| **Groq**                 | ✔ | ✔ # |     | ✔   | ✔ + |     |     |
| **DeepSeek**             | ✔ | ✔ # | ✔   | ✔   | *   |     |     |
| **OpenRouter**           | ✔ | ✔ # | ✔   | ✔ # | ✔ # |     |     |
| **Hugging Face**         | ✔ | ✔ # |     | ✔ # |     |     |     |
| **Ollama** (local)       | ✔ | ✔ # |     | ✔ # |     |     |     |

A blank means the feature is not implemented in this project. The provider itself may still offer it.

 \# Depends on the model you choose. For example, Groq's default model in this project does not accept images, and only DeepSeek's `deepseek-flash` does.

 ^ Through the Responses API: the `OpenAIResponses`, `AzureResponses` and `XAIResponses` providers. The `OpenAI` provider also accepts PDF files, but not Office files or web addresses. `AzureResponses` has not been tried with a real Azure resource yet.

 % Supported via a separate class: [image generation](./Libs/ImageGeneration) or [text to speech](./Libs/TextToSpeech).

 \+ Cannot be used in the same request as function calling.

 \* DeepSeek can return JSON, but does not enforce a schema.

[Replicate](https://www.replicate.com) and [Recraft](https://www.recraft.ai) are supported for image generation only.
	
### Questions / Need Help?	
   Create an issue and I will respond to it.
	
### Providers Used/Available

#### Several services
  - [OpenAI](https://platform.openai.com) - LLM, Embeddings, Image Generation, Text to Speech, Speech to Text, Voice Chat
  - Google - [Gemini](https://ai.google.dev) LLM, Image Generation and Voice Chat, [Text to Speech](https://cloud.google.com/text-to-speech), [Speech to Text](https://cloud.google.com/speech-to-text), [Translate](https://cloud.google.com/translate), [Face Detection](https://cloud.google.com/vision), Custom Search (Google closes this service on 1 January 2027)
  - Microsoft Azure - [OpenAI models](https://azure.microsoft.com/en-us/products/ai-foundry/models/openai) and Embeddings, Voice Chat, [Text to Speech, Speech to Text](https://azure.microsoft.com/en-us/products/ai-foundry/tools/speech), [Translate](https://azure.microsoft.com/en-us/products/ai-foundry/tools/translator), Face Detection
  - Amazon - [Bedrock](https://aws.amazon.com/bedrock/) LLM, [Text to Speech](https://aws.amazon.com/polly/), [Translate](https://aws.amazon.com/translate/)
  - [xAI](https://x.ai) - Grok LLM, Image Generation, Voice Chat

#### LLM
  - [Anthropic](https://www.anthropic.com) - Claude models
  - [DeepSeek](https://www.deepseek.com) - DeepSeek models
  - [Mistral](https://mistral.ai) - Mistral models
  - [Groq](https://groq.com) - fast access to open models
  - [Hugging Face](https://huggingface.co/) - access a wide range of models
  - [OpenRouter](https://openrouter.ai) - access a wide range of models from many providers
  - [Ollama](https://ollama.com) - run LLM and Embedding models locally

#### Image Generation
  - [Recraft](https://www.recraft.ai) - raster and vector (SVG) images
  - [Replicate](https://www.replicate.com) - access a wide range of image models

#### Speech
  - [ElevenLabs](https://elevenlabs.io) - Text to Speech
  - [Coqui](https://github.com/coqui-ai/TTS) - run a variety of Text to Speech models locally
  - Windows - the Text to Speech voices built into Windows
  - [AssemblyAI](https://www.assemblyai.com) - Speech to Text, live from the microphone
  - [Deepgram](https://deepgram.com/) - Speech to Text, live from the microphone
  - [Rev AI](https://www.rev.ai) - Speech to Text, live from the microphone
  - [Picovoice Porcupine](https://picovoice.ai) - wake word detection

#### Other
  - [CodeProject.AI](https://codeproject.github.io/codeproject.ai/) - local Face Detection
  - [WeatherAPI](https://www.weatherapi.com) - weather data for the MCP server

### Getting the projects working	
  - Each of the cloud API's need to have been setup in their respective developer consoles.  
  - Run the TestAPIs project and select the Settings->API Keys... menu item.  Add the api for the providers you want to use.
  - If you're not using a particular provider you don't need a key for it. Just leave the key blank in the API Keys dialog.

#### Signing in to Google

Google's speech recognition, text to speech, translation and face recognition take no API key. They need an OAuth client, and a user who signs in through the browser. This works on Windows, macOS and Linux.

1. In the [Google Cloud console](https://console.cloud.google.com/apis/credentials), turn on the services that you want, and create an OAuth client ID.
2. If it is a client of the type Web application, add `http://localhost:7777/` and `http://localhost:7779/` to its authorized redirect URIs.
3. Enter its ID and secret as `google_clientid` and `google_clientsecret` in the API Keys dialog.
4. Choose the Google sign-in in the menu of the example program.

After that the program renews the sign-in by itself. What it needs for that is in its `.ini` file, which is not encrypted, so keep it to yourself. In your own code, `Authenticate` opens the browser, and `SignIn.OnFinished` says when the user is done. Do not free the service before that.

#### Where the API keys are kept

| Platform | Where | Notes |
|----------|-------|-------|
| Windows | `ApiKeys.json` in Documents | Encrypted by Windows (DPAPI) for your user. Keys that older versions encrypted for every user of the computer are converted when a key is read |
| macOS | The keychain | Sign the app with a fixed identity, or macOS asks for permission after each build |
| iOS | The keychain | The app must be signed with a provisioning profile, or iOS refuses it (-34018) |
| Android | `ApiKeys.json` in the app's own folder | Encrypted with a key in the Android Keystore. **Testing needed:** this builds, but has not been run on a device yet |
| Linux | `~/.config/DelphiApiKeyStore/ApiKeys.json` | Encrypted for this computer and your user, or with the desktop keyring or a passphrase. See below |

On Linux, the first of these that is available is used:
  1. systemd 256 or later (Ubuntu 26.04 has it, 24.04 does not) locks the keys to this computer and your user. Nobody has to enter anything, and it also works for services. If the computer is reinstalled, you have to enter the keys again. This needs OpenSSL.
  2. The desktop keyring (GNOME Keyring or KWallet), which needs `libsecret` and OpenSSL. This has been tested with GNOME Keyring, but not with KWallet yet.
  3. A passphrase in the `APIKEYSTORE_PASSPHRASE` environment variable, for servers and containers. This needs OpenSSL. If you lose the passphrase, you have to enter the keys again.
  4. None of these: the keys are **not encrypted**, but only your own user can read the file. `TApiKeyStore.GetInstance.EncryptsKeys` is then False, so a program can warn about it. Each key is encrypted the next time it is read with one of these available.

For a file that has to work on more than one computer, set `TLinuxApiKeyStore.SharedBetweenComputers` to True and use a passphrase.

## Questions about code and how to set things up
  - Please feel free to raise issues about any questions you have about the code.  I know there is a lot to this project and lots to setup, so I would like to improve the documentation to make it easy for everyone to use all the parts of this project.

### Potential future areas of research/study
  - Speech
    - Make TIntelligenceVoiceChat and TIntelligenceLiveSpeechToText work on Android
    - Add more providers to TIntelligenceLiveSpeechToText
  - Embeddings
    - Search large collections of documents, building on [EmbeddingsDemo](./Embeddings)
  - Agents and tools
    - Let users sign in through the browser to MCP servers of your own
    - Have agents work together, by letting the [Agent](./Agent) example hand tasks to other agents
  - Language models
    - Keep track of tokens used and what they cost
    - Add more providers, such as Cohere and Together AI
  - Python
    - Use [Python4Delphi](https://github.com/pyscripter/python4delphi) to call Python AI libraries from Delphi

### Artificial Intelligence Related links

#### Delphi and Lazarus
- [DelphiOpenAI](https://github.com/HemulGM/DelphiOpenAI) - a Delphi library for OpenAI and compatible services such as DeepSeek, Azure OpenAI and Ollama
- [DelphiGenAI](https://github.com/MaxiDonkey/DelphiGenAI) - a Delphi wrapper for the OpenAI API
- [DelphiAnthropic](https://github.com/MaxiDonkey/DelphiAnthropic) - a Delphi wrapper for Anthropic's Claude API
- [ChatGPT](https://github.com/HemulGM/ChatGPT) - a FireMonkey ChatGPT application for Windows, Mac, Linux, Android and iOS
- [FusionAI](https://github.com/AliDehbansiahkarbon/ChatGPTWizard) - a ChatGPT, Gemini, Claude and Ollama plug-in for the Delphi IDE
- [ChatGPTPluginForLazarus](https://github.com/AliDehbansiahkarbon/ChatGPTPluginForLazarus) - a ChatGPT plug-in for the Lazarus IDE
- [RDOpenAI](https://github.com/baumwollschaf/RDOpenAI) - an event based ChatGPT component for Delphi

#### Running AI yourself
- [llama.cpp](https://github.com/ggml-org/llama.cpp) - run LLMs on your own computer
- [whisper.cpp](https://github.com/ggml-org/whisper.cpp) - run OpenAI's Whisper voice recognition on your own computer
- [pgvector](https://github.com/pgvector/pgvector) - store and search vectors/embeddings in a PostgreSQL database

#### Models, data and standards
- [Hugging Face](https://huggingface.co/) - models and datasets
- [Common Voice](https://commonvoice.mozilla.org/en/datasets) - public dataset of recordings for voice recognition
- [Model Context Protocol](https://modelcontextprotocol.io) - the standard for connecting AI applications to tools and data

#### AI websites
- [ChatGPT](https://chatgpt.com)
- [Claude](https://claude.ai)
- [Gemini](https://gemini.google.com)
- [Bing Image Creator](https://www.bing.com/images/create/)

#### Older projects
These have had no updates since 2024 or earlier, but may still be useful.
- [TensorFlow.Delphi](https://github.com/Pigrecos/TensorFlow.Delphi) - TensorFlow for Delphi
- [llama-pas](https://github.com/Kagamma/llama-pas) - Free Pascal bindings for llama.cpp
- [AI-Playground-DesktopClient](https://github.com/FMXExpress/AI-Playground-DesktopClient) - a FireMonkey playground for language models such as StableLM and ChatGPT
- [AI-Code-Translator](https://github.com/FMXExpress/AI-Code-Translator) - use GPT to translate other programming languages to Delphi
- [TOpenALPR](https://github.com/r1me/TOpenALPR) - number plate recognition for Delphi
- [Open-Assistant](https://github.com/LAION-AI/Open-Assistant) - an open source chat assistant

### External Libraries required to build projects

You only need the libraries for the projects you want to build.

| Library | Needed by | Where to get it |
|---------|-----------|-----------------|
| [PasDantic](https://github.com/geoffsmith82/PasDantic) | Every project that uses an LLM, and the [Delphi components](#delphi-components) | GitHub, or the `geoffsmith82.PasDantic` package in [DPM](https://github.com/DelphiPackageManager/DPM) |
| [ICS](https://wiki.overbyte.eu/wiki/index.php/ICS_Download) 9.6 or later | The tests, for their local WebSocket servers | GetIt, or the ICS website |
| [aws-sdk-delphi](https://github.com/landgraf-dev/aws-sdk-delphi) | DelphiChatGPT, Talk, TestAPIs, Translate, VoiceRecognition, Weather and the tests, for Amazon services | Git submodule |
| [DelphiMVCFramework](https://github.com/danieleteti/delphimvcframework) | ChatGPTAction and DelphiIdeProxy | Git submodule |
| [VSoft.Process](https://github.com/VSoftTechnologies/VSoft.Process) 1.0.4 or later, with [VSoft.CancellationToken](https://github.com/VSoftTechnologies/VSoft.CancellationToken) | The [Delphi components](#delphi-components), IntelligenceDemo, ChatGPTAction and the tests, to run other programs | The `VSoft.Process` package in [DPM](https://github.com/DelphiPackageManager/DPM), or GitHub |
| [JVCL](https://github.com/project-jedi/jvcl) and [JCL](https://github.com/project-jedi/jcl) | FaceDetection | GetIt, or GitHub |

GetIt is the package manager built into Delphi. To download the Git submodules into the `Libs` folder, run this in the project's folder:

```
git submodule update --init
```

Some projects look for a library in a folder on my computer, such as `C:\Programming\Components\PasDantic\Source`. If Delphi can't find a unit, add the folder where you put that library to the project's search path.

#### Needed to run some of the projects
 - [sqlite-vec](https://github.com/asg017/sqlite-vec) for EmbeddingsDemo. The Win64 `vec0.dll` is included in `Bin/Win64/Debug`.
 - [Picovoice Porcupine](https://github.com/Picovoice/porcupine) for VoiceDetection. Copy its DLL, `porcupine_params.pv` and a keyword file (`.ppn`) next to the program.

### Tools used to create example projects
 - [Delphi](https://www.embarcadero.com/products/delphi), including these built-in tools:
   - XML Data Binding Wizard, for the Bureau of Meteorology weather forecast in the Weather project
   - Type Library importer, for the Windows speech engine
   - [DUnitX](https://github.com/VSoftTechnologies/DUnitX), for the [tests](./Tests)
 - [JsonToDelphiClass](https://github.com/PKGeorgiev/Delphi-JsonToDelphiClass) - creates Delphi classes from sample JSON
 - [Fiddler](https://www.telerik.com/fiddler) - shows the requests sent to each API and the replies
 - [Claude Code](https://claude.com/product/claude-code) - AI coding assistant, used for some of the code, tests and documentation
