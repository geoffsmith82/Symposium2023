program TestAI;

{$IFNDEF TESTINSIGHT}
{$APPTYPE CONSOLE}
{$ENDIF}
{$STRONGLINKTYPES ON}
uses
  FastMM4,
  DUnitX.MemoryLeakMonitor.FastMM4,
  System.SysUtils,
  {$IFDEF TESTINSIGHT}
  TestInsight.DUnitX,
  {$ELSE}
  DUnitX.Loggers.Console,
  DUnitX.Loggers.Xml.NUnit,
  DUnitX.Extensibility,
  {$ENDIF }
  DUnitX.TestFramework,
  TestBase.AI in 'TestBase.AI.pas',
  TestBase.LLM in 'TestBase.LLM.pas',
  TestBase.ImageGen in 'TestBase.ImageGen.pas',
  Test.LLM.Groq in 'Test.LLM.Groq.pas',
  Test.LLM.OpenAI in 'Test.LLM.OpenAI.pas',
  Test.LLM.OpenAI.Responses in 'Test.LLM.OpenAI.Responses.pas',
  uLLM.OpenAI.Responses.Types in '..\Libs\LLM\Responses\uLLM.OpenAI.Responses.Types.pas',
  uLLM.OpenAI.Responses in '..\Libs\LLM\Responses\uLLM.OpenAI.Responses.pas',
  uLLM.X.Ai.Responses in '..\Libs\LLM\Responses\uLLM.X.Ai.Responses.pas',
  uLLM.Azure.Responses in '..\Libs\LLM\Responses\uLLM.Azure.Responses.pas',
  uLLM.OpenAI.Responses.Streaming in '..\Libs\LLM\Responses\uLLM.OpenAI.Responses.Streaming.pas',
  Test.ImageGen.Replicate in 'Test.ImageGen.Replicate.pas',
  Test.ImageGen.Neutral in 'Test.ImageGen.Neutral.pas',
  Test.LocalServer in 'Test.LocalServer.pas',
  Test.ApiDocs.OpenAI in 'Test.ApiDocs.OpenAI.pas',
  Test.ApiDocs.AnthropicGemini in 'Test.ApiDocs.AnthropicGemini.pas',
  Test.ApiDocs.Providers in 'Test.ApiDocs.Providers.pas',
  Test.ApiDocs.MCP in 'Test.ApiDocs.MCP.pas',
  Test.Documents in 'Test.Documents.pas',
  Test.ResponsesProviders in 'Test.ResponsesProviders.pas',
  Test.ChatSettings in 'Test.ChatSettings.pas',
  Test.Retries in 'Test.Retries.pas',
  Test.ChatFunctions in 'Test.ChatFunctions.pas',
  Test.TokenUsage in 'Test.TokenUsage.pas',
  Test.Cancel in 'Test.Cancel.pas',
  Test.ImageRequests in 'Test.ImageRequests.pas',
  Test.SpeechRequests in 'Test.SpeechRequests.pas',
  Test.EmbeddingRequests in 'Test.EmbeddingRequests.pas',
  Test.ApiDocs.Speech in 'Test.ApiDocs.Speech.pas',
  Test.Speech.Playback in 'Test.Speech.Playback.pas',
  Test.SecureWebSocket in 'Test.SecureWebSocket.pas',
  Test.VoiceChat in 'Test.VoiceChat.pas',
  uAudioStream in '..\Libs\Audio\uAudioStream.pas',
  uAudioStream.Windows in '..\Libs\Audio\uAudioStream.Windows.pas',
  uAutoVolume in '..\Libs\Audio\uAutoVolume.pas',
  uWebSocketClient in '..\Libs\WebSocket\uWebSocketClient.pas',
  uWebSocketClient.Windows in '..\Libs\WebSocket\uWebSocketClient.Windows.pas',
  uVoiceChat in '..\Libs\VoiceChat\uVoiceChat.pas',
  uVoiceChat.Realtime in '..\Libs\VoiceChat\uVoiceChat.Realtime.pas',
  uVoiceChat.OpenAI in '..\Libs\VoiceChat\uVoiceChat.OpenAI.pas',
  uVoiceChat.Azure in '..\Libs\VoiceChat\uVoiceChat.Azure.pas',
  uVoiceChat.Gemini in '..\Libs\VoiceChat\uVoiceChat.Gemini.pas',
  uVoiceChat.XAI in '..\Libs\VoiceChat\uVoiceChat.XAI.pas',
  Test.ApiDocs.Services in 'Test.ApiDocs.Services.pas',
  Test.ApiDocs.GeminiImages in 'Test.ApiDocs.GeminiImages.pas',
  uOpenAIRelay in '..\DelphiIdeProxy\uOpenAIRelay.pas',
  Picovoice in '..\Libs\PorcupineDelphi\Picovoice.pas',
  Pv_Porcupine in '..\Libs\PorcupineDelphi\Pv_Porcupine.pas',
  Pv_Recorder in '..\Libs\PorcupineDelphi\Pv_Recorder.pas',
  uTTS.Coqui in '..\Libs\TextToSpeech\uTTS.Coqui.pas',
  uTTS.GoogleSpeech in '..\Libs\TextToSpeech\uTTS.GoogleSpeech.pas',
  uTTS.GoogleSpeech.DTO in '..\Libs\TextToSpeech\uTTS.GoogleSpeech.DTO.pas',
  uTTS.Amazon.Polly in '..\Libs\TextToSpeech\uTTS.Amazon.Polly.pas',
  uSTT.Google in '..\Libs\SpeechToText\uSTT.Google.pas',
  uSTT.Google.DTO in '..\Libs\SpeechToText\uSTT.Google.DTO.pas',
  REST.Authenticator.EnhancedOAuth in '..\Libs\REST.Authenticator.EnhancedOAuth.pas',
  uBrowserSignIn in '..\Libs\uBrowserSignIn.pas',
  uGoogleSignIn in '..\Libs\uGoogleSignIn.pas',
  uBaseSpeechRecognition in '..\Libs\SpeechToText\uBaseSpeechRecognition.pas',
  uDeepGram.SpeechToText in '..\Libs\SpeechToText\uDeepGram.SpeechToText.pas',
  uAssemblyAI.SpeechToText in '..\Libs\SpeechToText\uAssemblyAI.SpeechToText.pas',
  uWebSocketSpeechRecognition in '..\Libs\SpeechToText\uWebSocketSpeechRecognition.pas',
  uOpenAI.SpeechToText in '..\Libs\SpeechToText\uOpenAI.SpeechToText.pas',
  uRevAI.SpeechToText in '..\Libs\SpeechToText\uRevAI.SpeechToText.pas',
  uTranslate in '..\Libs\Translate\uTranslate.pas',
  uTranslate.LanguageCodes in '..\Libs\Translate\uTranslate.LanguageCodes.pas',
  uTranslate.Microsoft in '..\Libs\Translate\uTranslate.Microsoft.pas',
  uTranslate.Google in '..\Libs\Translate\uTranslate.Google.pas',
  uTranslate.Amazon in '..\Libs\Translate\uTranslate.Amazon.pas',
  uGoogleCustomSearch in '..\Libs\Search\uGoogleCustomSearch.pas',
  uBaseFaceRecognition in '..\Libs\FaceRecognition\uBaseFaceRecognition.pas',
  uGoogle.FaceRecognition in '..\Libs\FaceRecognition\uGoogle.FaceRecognition.pas',
  uCodeProject.FaceRecognition in '..\Libs\FaceRecognition\uCodeProject.FaceRecognition.pas',
  uMicrosoft.FaceRecognition in '..\Libs\FaceRecognition\uMicrosoft.FaceRecognition.pas',
  WeatherAPI in '..\MCP\WeatherApi.pas',
  WeatherService in '..\MCP\WeatherService.pas',
  uAttributes in '..\Libs\LLM\uAttributes.pas',
  uLLM.Anthropic in '..\Libs\LLM\uLLM.Anthropic.pas',
  uLLM.Bedrock in '..\Libs\LLM\uLLM.Bedrock.pas',
  uLLM.Azure in '..\Libs\LLM\uLLM.Azure.pas',
  uLLM.OpenAICompatible in '..\Libs\LLM\uLLM.OpenAICompatible.pas',
  uLLM.DeepSeek in '..\Libs\LLM\uLLM.DeepSeek.pas',
  uLLM.Functions in '..\Libs\LLM\uLLM.Functions.pas',
  uLLM.Google.Gemini in '..\Libs\LLM\uLLM.Google.Gemini.pas',
  uLLM.Groq in '..\Libs\LLM\uLLM.Groq.pas',
  uLLM.HuggingFace in '..\Libs\LLM\uLLM.HuggingFace.pas',
  uLLM.Mistral in '..\Libs\LLM\uLLM.Mistral.pas',
  uLLM.OpenAI in '..\Libs\LLM\uLLM.OpenAI.pas',
  uLLM.Ollama in '..\Libs\LLM\uLLM.Ollama.pas',
  uLLM.OpenRouter in '..\Libs\LLM\uLLM.OpenRouter.pas',
  uLLM in '..\Libs\LLM\uLLM.pas',
  uAIRequest in '..\Libs\LLM\uAIRequest.pas',
  uLLM.Replicate in '..\Libs\LLM\uLLM.Replicate.pas',
  uLLM.X.Ai in '..\Libs\LLM\uLLM.X.Ai.pas',
  uDALLe2.DTO in '..\Libs\ImageGeneration\uDALLe2.DTO.pas',
  uImageGeneration.Gemini in '..\Libs\ImageGeneration\uImageGeneration.Gemini.pas',
  uImageGeneration.OpenAI in '..\Libs\ImageGeneration\uImageGeneration.OpenAI.pas',
  uImageGeneration in '..\Libs\ImageGeneration\uImageGeneration.pas',
  uImageGeneration.Replicate in '..\Libs\ImageGeneration\uImageGeneration.Replicate.pas',
  uImageGeneration.XAI in '..\Libs\ImageGeneration\uImageGeneration.XAI.pas',
  uImageGeneration.Recraft in '..\Libs\ImageGeneration\uImageGeneration.Recraft.pas',
  ApiKeyStore in '..\Libs\ApiKeyStore\ApiKeyStore.pas',
  ApiKeyStore.Windows in '..\Libs\ApiKeyStore\ApiKeyStore.Windows.pas',
  Test.ImageGen.XAI in 'Test.ImageGen.XAI.pas',
  Test.ImageGen.Recraft in 'Test.ImageGen.Recraft.pas',
  Test.ImageGen.OpenAI in 'Test.ImageGen.OpenAI.pas',
  Test.LLM.Anthropic in 'Test.LLM.Anthropic.pas',
  Test.LLM.Bedrock in 'Test.LLM.Bedrock.pas',
  Test.LLM.AzureOpenAI in 'Test.LLM.AzureOpenAI.pas',
  Test.LLM.Gemini in 'Test.LLM.Gemini.pas',
  Test.LLM.DeepSeek in 'Test.LLM.DeepSeek.pas',
  Test.LLM.Mistral in 'Test.LLM.Mistral.pas',
  Test.LLM.Ollama in 'Test.LLM.Ollama.pas',
  Test.Offline in 'Test.Offline.pas',
  uEmbeddings in '..\Libs\Embeddings\uEmbeddings.pas',
  uEmbeddings.OpenAI in '..\Libs\Embeddings\uEmbeddings.OpenAI.pas',
  uEmbeddings.Microsoft.OpenAI in '..\Libs\Embeddings\uEmbeddings.Microsoft.OpenAI.pas',
  uEmbeddings.Ollama in '..\Libs\Embeddings\uEmbeddings.Ollama.pas',
  Intelligence.Types in '..\Libs\Intelligence\Intelligence.Types.pas',
  Intelligence.Providers in '..\Libs\Intelligence\Intelligence.Providers.pas',
  Intelligence.Providers.Builtin in '..\Libs\Intelligence\Intelligence.Providers.Builtin.pas',
  Intelligence.Connection in '..\Libs\Intelligence\Intelligence.Connection.pas',
  Intelligence.Chat in '..\Libs\Intelligence\Intelligence.Chat.pas',
  Intelligence.Embeddings in '..\Libs\Intelligence\Intelligence.Embeddings.pas',
  Intelligence.Images in '..\Libs\Intelligence\Intelligence.Images.pas',
  Intelligence.Speech in '..\Libs\Intelligence\Intelligence.Speech.pas',
  uAudioPlayer in '..\Libs\Audio\uAudioPlayer.pas',
  uTTS in '..\Libs\TextToSpeech\uTTS.pas',
  uTTS.OpenAI in '..\Libs\TextToSpeech\uTTS.OpenAI.pas',
  uElevenLabs.Voices.DTO in '..\Libs\TextToSpeech\uElevenLabs.Voices.DTO.pas',
  uTTS.ElevenLabs in '..\Libs\TextToSpeech\uTTS.ElevenLabs.pas',
  uTTS.Microsoft.Cognitive.Voices.DTO in '..\Libs\TextToSpeech\uTTS.Microsoft.Cognitive.Voices.DTO.pas',
  uTTS.Microsoft.Cognitive in '..\Libs\TextToSpeech\uTTS.Microsoft.Cognitive.pas',
  uSTT in '..\Libs\SpeechToText\uSTT.pas',
  uSTT.OpenAI.Whisper.Online in '..\Libs\SpeechToText\uSTT.OpenAI.Whisper.Online.pas',
  uSTT.Microsoft in '..\Libs\SpeechToText\uSTT.Microsoft.pas',
  Test.Intelligence.Mock in 'Test.Intelligence.Mock.pas',
  Test.Intelligence in 'Test.Intelligence.pas',
  Test.Intelligence.VoiceChat in 'Test.Intelligence.VoiceChat.pas',
  Intelligence.VoiceChat in '..\Libs\Intelligence\Intelligence.VoiceChat.pas',
  Test.Intelligence.LiveSpeechToText in 'Test.Intelligence.LiveSpeechToText.pas',
  Intelligence.LiveSpeechToText in '..\Libs\Intelligence\Intelligence.LiveSpeechToText.pas',
  uEchoFreeRecorder in '..\Libs\Audio\uEchoFreeRecorder.pas',
  uSoundSystem in '..\Libs\Audio\uSoundSystem.pas',
  uAudioRecorder in '..\Libs\SpeechToText\uAudioRecorder.pas',
  Test.Intelligence.Live in 'Test.Intelligence.Live.pas',
  MCP.Attributes in '..\Libs\MCP\MCP.Attributes.pas',
  MCP.ServiceInterface in '..\Libs\MCP\MCP.ServiceInterface.pas',
  MCP.MethodProcessor in '..\Libs\MCP\MCP.MethodProcessor.pas',
  MCP.BaseService in '..\Libs\MCP\MCP.BaseService.pas',
  MCP.Resources in '..\Libs\MCP\MCP.Resources.pas',
  MCP.Server.Http in '..\Libs\MCP\MCP.Server.Http.pas',
  MCP.Server.SignIn in '..\Libs\MCP\MCP.Server.SignIn.pas',
  MCP.Server.Tokens in '..\Libs\MCP\MCP.Server.Tokens.pas',
  MCP.Server.Crypto in '..\Libs\MCP\MCP.Server.Crypto.pas',
  MCP.Prompts in '..\Libs\MCP\MCP.Prompts.pas',
  Test.MCP in 'Test.MCP.pas',
  MCP.Client in '..\Libs\MCP\MCP.Client.pas',
  MCP.Client.Process in '..\Libs\MCP\MCP.Client.Process.pas',
  MCP.Client.Http in '..\Libs\MCP\MCP.Client.Http.pas',
  MCP.Client.OAuth in '..\Libs\MCP\MCP.Client.OAuth.pas',
  MCP.OAuth.Common in '..\Libs\MCP\MCP.OAuth.Common.pas',
  Intelligence.MCP in '..\Libs\Intelligence\Intelligence.MCP.pas',
  Test.MCP.Client in 'Test.MCP.Client.pas',
  Test.MCP.Content in 'Test.MCP.Content.pas',
  Test.MCP.Http in 'Test.MCP.Http.pas',
  Test.Bedrock in 'Test.Bedrock.pas',
  Test.MCP.Cancel in 'Test.MCP.Cancel.pas',
  Test.MCP.Server.Http in 'Test.MCP.Server.Http.pas',
  Test.GoogleSignIn in 'Test.GoogleSignIn.pas',
  Test.MCP.SignIn in 'Test.MCP.SignIn.pas',
  Test.MCP.OAuth in 'Test.MCP.OAuth.pas',
  Test.StructuredOutput in 'Test.StructuredOutput.pas',
  uSchemaModels in '..\StructuredOutputDemo\uSchemaModels.pas';

{ keep comment here to protect the following conditional from being removed by the IDE when adding a unit }
{$IFNDEF TESTINSIGHT}
var
  runner: ITestRunner;
  results: IRunResults;
  logger: ITestLogger;
  nunitLogger : ITestLogger;
{$ENDIF}
begin
{$IFDEF TESTINSIGHT}
  TestInsight.DUnitX.RunRegisteredTests;
{$ELSE}
  try
    if GetEnvironmentVariable('RESTDEBUG') = '1' then
      TBaseAITest.EnableRESTDebug;

    //Check command line options, will exit if invalid
    TDUnitX.CheckCommandLine;
    //Create the test runner
    runner := TDUnitX.CreateRunner;
    //Tell the runner to use RTTI to find Fixtures
    runner.UseRTTI := True;
    //When true, Assertions must be made during tests;
    runner.FailsOnNoAsserts := True;

    //tell the runner how we will log things
    //Log to the console window if desired
    if TDUnitX.Options.ConsoleMode <> TDunitXConsoleMode.Off then
    begin
      logger := TDUnitXConsoleLogger.Create(TDUnitX.Options.ConsoleMode = TDunitXConsoleMode.Quiet);
      runner.AddLogger(logger);
    end;
    //Generate an NUnit compatible XML File
    nunitLogger := TDUnitXXMLNUnitFileLogger.Create(TDUnitX.Options.XMLOutputFile);
    runner.AddLogger(nunitLogger);

    //Run tests
    results := runner.Execute;
    if not results.AllPassed then
      System.ExitCode := EXIT_ERRORS;

    {$IFNDEF CI}
    //We don't want this happening when running under CI.
    if TDUnitX.Options.ExitBehavior = TDUnitXExitBehavior.Pause then
    begin
      System.Write('Done.. press <Enter> key to quit.');
      System.Readln;
    end;
    {$ENDIF}
  except
    on E: Exception do
      System.Writeln(E.ClassName, ': ', E.Message);
  end;
{$ENDIF}
end.
