unit uDeepGram.SpeechToText;

// Live speech recognition by Deepgram:
// https://developers.deepgram.com/reference/speech-to-text/listen-streaming

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  uBaseSpeechRecognition,
  uWebSocketSpeechRecognition;

type
  TDeepGramSendThread = class(TWebSocketSendThread)
  strict private
    FUtterance : string; // the final parts of what is being said
    procedure CompleteUtterance;
  protected
    class function ServiceName: string; override;
    function ConnectURL: string; override;
    procedure AddHeaders(AHeaders: TStrings); override;
    function EndMessage: string; override;
    function KeepAliveMessage: string; override;
  public
    procedure HandlePacket(const APacket: string); override;
    constructor Create(CreateSuspended: Boolean; const AApiKey: string); override;
  end;

  TDeepGramRecognition = class(TBaseSpeechRecognition)
  protected
    function CreateSendThread: TBaseSendThread; override;
  public
    class function ProviderName: string; override;
    class function Models: TArray<string>; override;
  end;

implementation

const
  // Without a model the service uses its oldest
  DEFAULT_MODEL = 'nova-3';

{ TDeepGramSendThread }

constructor TDeepGramSendThread.Create(CreateSuspended: Boolean; const AApiKey: string);
begin
  inherited;
  // Its default of 10 ms for endpointing splits sentences. utterance_end_ms
  // needs the interim results.
  URL := 'wss://api.deepgram.com/v1/listen?sample_rate=16000&encoding=linear16' +
    '&punctuate=true&endpointing=300&interim_results=true&utterance_end_ms=1000';
end;

class function TDeepGramSendThread.ServiceName: string;
begin
  Result := 'Deepgram';
end;

function TDeepGramSendThread.ConnectURL: string;
begin
  if Model <> '' then
    Result := WithParam(URL, 'model', Model)
  else
    Result := WithParam(URL, 'model', DEFAULT_MODEL);
  if Language <> '' then
    Result := WithParam(Result, 'language', Language);
end;

procedure TDeepGramSendThread.AddHeaders(AHeaders: TStrings);
begin
  AHeaders.Add('Authorization: Token ' + ApiKey);
  AHeaders.Add('Origin: api.deepgram.com');
end;

procedure TDeepGramSendThread.CompleteUtterance;
var
  LText: string;
begin
  LText := FUtterance.Trim;
  FUtterance := '';
  if LText <> '' then
    ReportText(LText)
  else
    ReportPartial(''); // what seemed to be said was not
end;

// Long speech arrives as several parts with is_final set. Only the last one
// has speech_final too, so its text alone is not the whole utterance. With
// noise there may be no speech_final at all. UtteranceEnd, or a part in which
// nothing was said, then marks the end.
procedure TDeepGramSendThread.HandlePacket(const APacket: string);
var
  LMessage: TJSONValue;
  LType, LText: string;
  LEnded: Boolean;
begin
  LMessage := TJSONObject.ParseJSONValue(APacket);
  try
    if not (LMessage is TJSONObject) then
      Exit;
    LType := LMessage.GetValue<string>('type', '');
    // Metadata is the last message of a stream
    LEnded := LMessage.GetValue<Boolean>('speech_final', False) or
      (LType = 'UtteranceEnd') or (LType = 'Metadata');
    LText := LMessage.GetValue<string>('channel.alternatives[0].transcript', '');
    if LMessage.GetValue<Boolean>('is_final', False) then
    begin
      FUtterance := FUtterance + ' ' + LText;
      LEnded := LEnded or (LText = '');
      LText := '';
    end;
    if LEnded then
      CompleteUtterance
    else if LType = 'Results' then
      ReportPartial(Trim(FUtterance.Trim + ' ' + LText));
  finally
    LMessage.Free;
  end;
end;

function TDeepGramSendThread.EndMessage: string;
begin
  Result := '{"type":"CloseStream"}';
end;

// It closes the connection after about 12 seconds without anything
function TDeepGramSendThread.KeepAliveMessage: string;
begin
  Result := '{"type":"KeepAlive"}';
end;

{ TDeepGramRecognition }

function TDeepGramRecognition.CreateSendThread: TBaseSendThread;
begin
  Result := TDeepGramSendThread.Create(True, FResourceKey);
end;

class function TDeepGramRecognition.ProviderName: string;
begin
  Result := 'Deepgram';
end;

class function TDeepGramRecognition.Models: TArray<string>;
begin
  Result := [DEFAULT_MODEL, 'nova-3-medical', 'nova-2'];
end;

end.
