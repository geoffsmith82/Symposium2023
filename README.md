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
  - [ChatGPTAction](./ChatGPTAction) 
    - Simple Server app that can be added to a ChatGPT GPT action to allow your computer to write delphi code. See [AI Generated Delphi](https://github.com/geoffsmith82/AIGeneratedDelphi) for some example programs created with ChatGPTAction.
  - [EmbeddingsDemo](./EmbeddingsDemo)
	- Simple demo showing how Embeddings work
  - [Talk](./Talk)
    - Program demonstrating calling various Text to Speech API's and the different voices available (FMX)
  - [Translate](./Translate)
	- translates between languages using the various cloud API's.  
	- Simplify translating Delphi programs when using Delphi's built-in multi language resource support.
  - [DelphiChatGPT](./DelphiChatGPT) 
	- write questions to ChatGPT and have it speak the answer.
	![image](./DelphiChatGPT/delphichatgpt.png)
  - [FaceDetection](./FaceDetection)  
	- Detect faces in a photo.
	![image](./FaceDetection/FaceDetectionScreenshot.png)	
  - [Weather](./Weather)  
	- Query the weather forcast for Bendigo from the bureau of meteorology generate a paragraph or two and read it out
	![image](./Weather/WeatherScreenshot.png)	
  - [TranscribeAudio](./TranscribeAudio)
    - Upload a audio file and have it translated via a cloud speech to text api.
  - [VoiceRecognition](./VoiceRecognition)
    - convert speech to text in real-time straight from your microphone, feed it to OpenAI's GPT and have the response 
	read back to you.
	![image](./VoiceRecognition/screenshot-hal9000.png)
  - [Image generation](./ImageGeneration)
    - generate an image using text that you provide using OpenAI's image API, Google Gemini, xAI, Replicate or Recraft.
  - [MCP](./MCP)
    - creates a Media Context Protocol (MCP) Server demonstrates the MCP protocol querying for current weather conditions.
  - [ProcessInvoice](./ProcessInvoice)
    - from a pdf invoice extract out the important details and format as a machine readable JSON string
  - [TestAPIs](./TestAPIs)
	- A project to test out the different API's and the functionality of the API's
	
	
### Delphi Components

The [Intelligence components](./Libs/Intelligence) let you add AI features to an application without writing code for a particular provider. Set `Provider` on the connection, and the other components work through it, much like FireDAC's connection and query components.

| Component | What it does | Main methods | Main events |
|-----------|--------------|--------------|-------------|
| **TIntelligenceConnection** | Selects the provider and its settings. The other components link to it. | `Open`, `GetModels` | `OnBeforeConnect`, `OnAfterConnect` |
| **TIntelligenceChat** | Chat with history, streaming, function calling, images and structured output. | `Send`, `Ask`, `SendStructured` | `OnResponse`, `OnChunk`, `OnStructuredResponse` |
| **TIntelligenceEmbeddings** | Turns text into embeddings. | `Embed`, `EmbedSync` | `OnEmbeddings` |
| **TIntelligenceImageGen** | Generates images from a prompt. | `Generate`, `GenerateSync` | `OnImages` |
| **TIntelligenceTextToSpeech** | Speaks text or saves the speech to a file. | `Speak`, `SpeakSync`, `GetVoices` | `OnSpeech`, `OnFinishedPlaying` |
| **TIntelligenceSpeechToText** | Transcribes an audio file. | `Transcribe`, `TranscribeSync` | `OnTranscription` |

The components are non-visual and work in VCL, FMX and console applications. Requests run in the background by default, with events on the main thread. `Ask` and the methods ending in `Sync` wait for the result instead.

#### Providers for each component

| Component | `Provider` values |
|-----------|-------------------|
| **TIntelligenceChat** | `OpenAI`, `OpenAIResponses`, `Azure`, `Anthropic`, `Gemini`, `Groq`, `XAI`, `Mistral`, `DeepSeek`, `OpenRouter`, `HuggingFace`, `Ollama` |
| **TIntelligenceEmbeddings** | `OpenAI`, `Azure`, `Ollama` |
| **TIntelligenceImageGen** | `OpenAI`, `XAI`, `Replicate`, `Recraft` |
| **TIntelligenceTextToSpeech** | `OpenAI`, `ElevenLabs`, `MicrosoftSpeech` |
| **TIntelligenceSpeechToText** | `OpenAI`, `MicrosoftSpeech` |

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

API keys are read from the encrypted key store, and are never saved in the form. Enter them with the TestAPIs project, as described in [Getting the projects working](#getting-the-projects-working).

To use the components in the form designer, open the packages in [Libs/Intelligence/Packages](./Libs/Intelligence/Packages), build `IntelligenceComponents`, then install `dclIntelligenceComponents`. They appear on the **Intelligence** page of the palette. The packages support Delphi 11, 12 and 13. They need the [PasDantic](https://github.com/geoffsmith82/PasDantic) library on the search path.

[IntelligenceDemo](./IntelligenceDemo) shows the components in VCL and FMX applications.

#### Other components

- **[TBubbleText](./Libs/Bubble)** - a VCL chat bubble, used by VoiceRecognition to display the conversation.

### Project Supports LLM Features

| Provider | Streaming | Vision Support | Function Calling | Structured Outputs | Image Generation | Audio Output |
|----------|:---------:|:--------------:|:----------------:|:------------------:|:----------------:|:------------:|
| **OpenAI**               | ✔ | ✔   | ✔   | ✔   | ✔ % | ✔ % |
| **Azure OpenAI Service** | ✔ | ✔   | ✔   | ✔   |     |     |
| **Anthropic's Claude**   | ✔ | ✔   | ✔   | ✔   |     |     |
| **Google's Gemini**      | ✔ | ✔   | ✔   | ✔   | ✔ % |     |
| **xAI's Grok**           | ✔ | ✔   | ✔   | ✔   | ✔ % |     |
| **Mistral**              | ✔ | ✔   | ✔   | ✔   |     |     |
| **Groq**                 | ✔ | ✔ # | ✔   | ✔ + |     |     |
| **DeepSeek**             | ✔ | ✔ # | ✔   | *   |     |     |
| **OpenRouter**           | ✔ | ✔ # | ✔ # | ✔ # |     |     |
| **Hugging Face**         | ✔ | ✔ # | ✔ # |     |     |     |
| **Ollama** (local)       | ✔ | ✔ # | ✔ # |     |     |     |

A blank means the feature is not implemented in this project. The provider itself may still offer it.

 \# Depends on the model you choose. For example, Groq's default model in this project does not accept images, and only DeepSeek's `deepseek-flash` does.

 % Supported via a separate class: [image generation](./Libs/ImageGeneration) or [text to speech](./Libs/TextToSpeech).

 \+ Cannot be used in the same request as function calling.

 \* DeepSeek can return JSON, but does not enforce a schema.

[Replicate](https://www.replicate.com) and [Recraft](https://www.recraft.ai) are supported for image generation only.
	
### Questions / Need Help?	
   Create an issue and I will respond to it.
	
### Providers Used/Available

#### Several services
  - [OpenAI](https://platform.openai.com) - LLM, Embeddings, Image Generation, Text to Speech, Speech to Text
  - Google - [Gemini](https://ai.google.dev) LLM and Image Generation, [Text to Speech](https://cloud.google.com/text-to-speech), [Speech to Text](https://cloud.google.com/speech-to-text), [Translate](https://cloud.google.com/translate), [Face Detection](https://cloud.google.com/vision), Custom Search (Google closes this service on 1 January 2027)
  - Microsoft Azure - [OpenAI models](https://azure.microsoft.com/en-us/products/ai-foundry/models/openai) and Embeddings, [Text to Speech, Speech to Text](https://azure.microsoft.com/en-us/products/ai-foundry/tools/speech), [Translate](https://azure.microsoft.com/en-us/products/ai-foundry/tools/translator), Face Detection
  - Amazon - [Text to Speech](https://aws.amazon.com/polly/), [Translate](https://aws.amazon.com/translate/)
  - [xAI](https://x.ai) - Grok LLM, Image Generation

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

## Questions about code and how to set things up
  - Please feel free to raise issues about any questions you have about the code.  I know there is a lot to this project and lots to setup, so I would like to improve the documentation to make it easy for everyone to use all the parts of this project.

### Potential future areas of research/study
  - Using Embeddings to search large datasets
  - Using [Python4Delphi](https://github.com/pyscripter/python4delphi) to be able to call various Python AI libraries from Delphi.


### Artificial Intelligence Related links
- [TensorFlow.Delphi](https://github.com/Pigrecos/TensorFlow.Delphi)
- [whisper.cpp](https://github.com/ggerganov/whisper.cpp) Voice Recognition
- [llama.cpp](https://github.com/ggerganov/llama.cpp)
- [llama-pas](https://github.com/Kagamma/llama-pas)
- [Bing Image Creator](https://www.bing.com/images/create/)
- [Bing](https://www.bing.com/)
- [RDOpenAI](https://github.com/baumwollschaf/RDOpenAI) Delphi implementation of ChatGPT - an event based component 
- [ChatGPT](https://chat.openai.com/chat) OpenAI ChatGPT
- [DelphiOpenAI](https://github.com/HemulGM/DelphiOpenAI) a Delphi Library for OpenAI 
- [ChatGPTPluginForLazarus](https://github.com/AliDehbansiahkarbon/ChatGPTPluginForLazarus)  An OpenAI (ChatGPT) plug-in for Lazarus IDE. 
- [ChatGPT](https://github.com/HemulGM/ChatGPT) a Firemonkey ChatGPT interface written in Delphi.
- [AI-Playground-DesktopClient](https://github.com/FMXExpress/AI-Playground-DesktopClient) A Firemonkey Language model playground to access languages models like StableLM, ChatGPT, and more.
- [AI-Code-Translator](https://github.com/FMXExpress/AI-Code-Translator) Use GPT to translate between programming languages		
- [TOpenALPR](https://github.com/r1me/TOpenALPR) Open Source Number Plate recognition
- [PgVector](https://github.com/pgvector/pgvector) PgVector allows storing and querying of Vectors/Embeddings in an SQL database



- [CommonVoice](https://commonvoice.mozilla.org/en/languages) Public dataset of recordings for Voice Recognition
- [Huggingface](https://huggingface.co/)
- [Open-Assistant](https://open-assistant.io/)

### External Libraries required to build projects
 - [ICS 9.0](http://wiki.overbyte.eu/wiki/index.php/ICS_Download) or from the GetIt package manager built into Delphi. - For Web Sockets to support Voice recognition
 - [landgraf-dev/aws-sdk-delphi](https://github.com/landgraf-dev/aws-sdk-delphi) AWS SDK
 - [DelphiMVCFramework](https://github.com/danieleteti/delphimvcframework) for ChatGPTAction 

### Tools used to create example projects
 - https://github.com/PKGeorgiev/Delphi-JsonToDelphiClass
 - [Fiddler](https://www.fiddler.com)
 - XML Data Binder in Delphi