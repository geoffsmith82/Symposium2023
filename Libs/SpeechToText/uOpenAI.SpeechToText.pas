unit uOpenAI.SpeechToText;

// Live speech recognition by OpenAI:
// https://developers.openai.com/api/docs/guides/realtime-transcription
//
// Its live models do not look for pauses: text comes while somebody talks, but
// the program has to say where a sentence ends. That is done here, when there
// is a pause in the sound.

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Generics.Collections,
  uBaseSpeechRecognition,
  uWebSocketSpeechRecognition;

type
  TOpenAISendThread = class(TWebSocketSendThread)
  strict private
  type
    TItem = record
      Id: string;
      Text: string;
      Done: Boolean;
    end;
  var
    // Used by the thread itself
    FBuffered : Integer;      // ms of sound since the last commit
    FQuiet : Integer;         // ms that the pause has lasted
    FLoudest : Double;        // recently
    FSpoken : Boolean;        // something loud enough to be speech
    FHasText : Boolean;       // some text of what is not committed yet
    FLastText : UInt64;       // when it came
    FTextItem : string;       // what it belongs to
    FAwaited : Integer;       // commits without their final text
    FPrevious : SmallInt;     // the last sample of the piece before
    // Used by the main thread: in the order in which they were said
    FItems : TList<TItem>;
    function IndexOfItem(const AId: string): Integer;
    procedure ReportCompleted;
    function SettingsMessage: string;
    function Resampled(ASource: TStream): TBytes;
    procedure Listen(ASource: TMemoryStream);
    procedure CommitAtPause;
    procedure Commit;
  protected
    class function ServiceName: string; override;
    function ConnectURL: string; override;
    procedure AddHeaders(AHeaders: TStrings); override;
    procedure NoteMessage(const APacket: string); override;
    procedure WaitUntilReady; override;
    procedure ProcessMessages; override;
    function EndMessage: string; override;
    procedure SendEnd; override;
    function HasLastResults: Boolean; override;
    function LastResultsTime: Integer; override;
    function MaxChunk: Integer; override;
    function SmallestChunk: Integer; override;
  public
    procedure HandlePacket(const APacket: string); override;
    procedure WriteDataStream(m: TStream); override;
    constructor Create(CreateSuspended: Boolean; const AApiKey: string); override;
    destructor Destroy; override;
  end;

  TOpenAIRecognition = class(TBaseSpeechRecognition)
  protected
    function CreateSendThread: TBaseSendThread; override;
  public
    class function ProviderName: string; override;
    class function Models: TArray<string>; override;
  end;

implementation

uses
  System.Math,
  System.NetEncoding;

const
  DEFAULT_MODEL = 'gpt-live-transcribe';
  // The only one that takes a single language, by another name
  MODEL_WHISPER = 'gpt-realtime-whisper';

  PIECE_BYTES = 3200; // the sound is sent in pieces of 100 ms
  PIECE_MS = 100;

  PAUSE_MS = 700;
  // Without text so far: it may have been a noise, or the text is slow
  PAUSE_WITHOUT_TEXT_MS = 2000;
  // With a noise in the background the sound never pauses, but the text does
  TEXT_PAUSE_MS = 2500;
  // Then any pause will do, also when nothing was said
  LONG_MS = 60000;

  // From 32767
  SPEECH_LEVEL = 400;

{ TOpenAISendThread }

constructor TOpenAISendThread.Create(CreateSuspended: Boolean; const AApiKey: string);
begin
  inherited;
  FItems := TList<TItem>.Create;
  URL := 'wss://api.openai.com/v1/realtime?intent=transcription';
end;

destructor TOpenAISendThread.Destroy;
begin
  inherited; // first: it waits for the thread
  FItems.Free;
end;

class function TOpenAISendThread.ServiceName: string;
begin
  Result := 'OpenAI';
end;

// The model is not part of it: that would start a conversation instead
function TOpenAISendThread.ConnectURL: string;
begin
  Result := URL;
end;

procedure TOpenAISendThread.AddHeaders(AHeaders: TStrings);
begin
  AHeaders.Add('Authorization: Bearer ' + ApiKey);
end;

function TOpenAISendThread.SettingsMessage: string;
var
  LMessage, LSession, LAudio, LInput, LFormat, LTranscription: TJSONObject;
  LModel: string;
begin
  LModel := Model;
  if LModel = '' then
    LModel := DEFAULT_MODEL;
  LMessage := TJSONObject.Create;
  try
    LMessage.AddPair('type', 'session.update');
    LSession := TJSONObject.Create;
    LMessage.AddPair('session', LSession);
    LSession.AddPair('type', 'transcription');
    LAudio := TJSONObject.Create;
    LSession.AddPair('audio', LAudio);
    LInput := TJSONObject.Create;
    LAudio.AddPair('input', LInput);

    LFormat := TJSONObject.Create;
    LInput.AddPair('format', LFormat);
    LFormat.AddPair('type', 'audio/pcm');
    LFormat.AddPair('rate', TJSONNumber.Create(24000)); // it takes no other

    LTranscription := TJSONObject.Create;
    LInput.AddPair('transcription', LTranscription);
    LTranscription.AddPair('model', LModel);
    if Language <> '' then
      if SameText(LModel, MODEL_WHISPER) then
        LTranscription.AddPair('language', Language)
      else
        LTranscription.AddPair('languages', TJSONArray.Create.Add(Language));
    LInput.AddPair('turn_detection', TJSONNull.Create);
    Result := LMessage.ToJSON;
  finally
    LMessage.Free;
  end;
end;

// Anything wrong with the settings is only known after they are sent
procedure TOpenAISendThread.WaitUntilReady;
begin
  FBuffered := 0;
  FQuiet := 0;
  FLoudest := 0;
  FSpoken := False;
  FHasText := False;
  FTextItem := '';
  FAwaited := 0;
  FPrevious := 0;
  WriteData(SettingsMessage);
  WaitForReady;
end;

{ --- Sound --- }

// All pieces are of one size, which is also the least that can be committed
function TOpenAISendThread.MaxChunk: Integer;
begin
  Result := PIECE_BYTES;
end;

function TOpenAISendThread.SmallestChunk: Integer;
begin
  Result := PIECE_BYTES;
end;

// From 16 to 24 kHz: 3 samples for every 2, on the lines between them
function TOpenAISendThread.Resampled(ASource: TStream): TBytes;
var
  LIn, LOut: TArray<SmallInt>;
  LPairs, I, A, B: Integer;
begin
  LPairs := ASource.Size div (2 * SizeOf(SmallInt));
  SetLength(LIn, LPairs * 2);
  SetLength(LOut, LPairs * 3);
  SetLength(Result, LPairs * 3 * SizeOf(SmallInt));
  if LPairs = 0 then
    Exit;
  ASource.Position := 0;
  ASource.ReadBuffer(LIn[0], LPairs * 2 * SizeOf(SmallInt));
  for I := 0 to LPairs - 1 do
  begin
    A := LIn[I * 2];
    B := LIn[I * 2 + 1];
    LOut[I * 3] := FPrevious;
    LOut[I * 3 + 1] := (FPrevious + 2 * A) div 3;
    LOut[I * 3 + 2] := (2 * A + B) div 3;
    FPrevious := B;
  end;
  Move(LOut[0], Result[0], Length(Result));
end;

// Notices pauses. What counts as quiet depends on how loud it has been.
procedure TOpenAISendThread.Listen(ASource: TMemoryStream);
const
  DECAY = 0.985; // halves it in about 5 seconds
  QUIET_PART = 0.2;
var
  LSample: PSmallInt;
  LSum, LLevel: Double;
  LCount, I: Integer;
begin
  LCount := ASource.Size div SizeOf(SmallInt);
  LSum := 0;
  LSample := ASource.Memory;
  for I := 1 to LCount do
  begin
    LSum := LSum + Sqr(LSample^ * 1.0);
    Inc(LSample);
  end;
  LLevel := Sqrt(LSum / Max(LCount, 1));

  FLoudest := Max(LLevel, FLoudest * DECAY);
  Inc(FBuffered, PIECE_MS);
  if (LLevel = 0) or (LLevel < FLoudest * QUIET_PART) then
    Inc(FQuiet, PIECE_MS)
  else
  begin
    FQuiet := 0;
    FSpoken := FSpoken or (LLevel >= SPEECH_LEVEL);
  end;
end;

procedure TOpenAISendThread.WriteDataStream(m: TStream);
begin
  WriteData('{"type":"input_audio_buffer.append","audio":"' +
    TNetEncoding.Base64String.EncodeBytesToString(Resampled(m)) + '"}');
  Listen(m as TMemoryStream);
  CommitAtPause;
end;

procedure TOpenAISendThread.CommitAtPause;
begin
  if (FBuffered = 0) or not Connected then
    Exit;
  if (FHasText and (FQuiet >= PAUSE_MS)) or
     (FHasText and (TThread.GetTickCount64 - FLastText >= TEXT_PAUSE_MS)) or
     (FSpoken and (FQuiet >= PAUSE_WITHOUT_TEXT_MS)) or
     ((FBuffered >= LONG_MS) and (FQuiet >= PAUSE_MS)) then
    Commit;
end;

procedure TOpenAISendThread.Commit;
begin
  WriteData(EndMessage);
  Inc(FAwaited);
  FBuffered := 0;
  FSpoken := False;
  FHasText := False;
end;

function TOpenAISendThread.EndMessage: string;
begin
  Result := '{"type":"input_audio_buffer.commit"}';
end;

// Committing nothing is an error, and a model may make up words for silence
procedure TOpenAISendThread.SendEnd;
begin
  if FHasText or (FBuffered > FQuiet) then
    Commit;
end;

// It leaves the connection open after them
function TOpenAISendThread.HasLastResults: Boolean;
begin
  Result := FAwaited <= 0;
end;

function TOpenAISendThread.LastResultsTime: Integer;
begin
  Result := 8000;
end;

{ --- Messages --- }

procedure TOpenAISendThread.ProcessMessages;
begin
  inherited;
  CommitAtPause; // the text may have come after the pause
end;

// In the thread itself
procedure TOpenAISendThread.NoteMessage(const APacket: string);
var
  LMessage: TJSONValue;
  LType, LId, LError: string;
begin
  LMessage := TJSONObject.ParseJSONValue(APacket);
  try
    if not (LMessage is TJSONObject) then
      Exit;
    LType := LMessage.GetValue<string>('type', '');
    LId := LMessage.GetValue<string>('item_id', '');
    LError := LMessage.GetValue<string>('error.message', '');
    if LType = 'session.updated' then
      NoteReady
    else if LType = 'conversation.item.input_audio_transcription.delta' then
    begin
      if (LId = FTextItem) and not FHasText then
        Exit; // the rest of what is committed already
      FTextItem := LId;
      FHasText := True;
      FLastText := TThread.GetTickCount64;
    end
    else if LType = 'input_audio_buffer.committed' then
    begin
      if not FHasText then
        FTextItem := LId;
    end
    else if LType = 'conversation.item.input_audio_transcription.completed' then
      Dec(FAwaited)
    else if LType = 'conversation.item.input_audio_transcription.failed' then
    begin
      Dec(FAwaited);
      FProblem := 'OpenAI could not write down what was said: ' + LError;
    end
    else if LType = 'error' then
    begin
      FErrorMessage := LError;
      if LMessage.GetValue<string>('error.code', '') = 'input_audio_buffer_commit_empty' then
        Dec(FAwaited) // nothing is lost
      // The end of a long session is no fault: the next sound connects again
      else if LMessage.GetValue<string>('error.code', '') <> 'session_expired' then
        FProblem := 'OpenAI reported an error: ' + LError;
    end;
  finally
    LMessage.Free;
  end;
end;

function TOpenAISendThread.IndexOfItem(const AId: string): Integer;
var
  LItem: TItem;
begin
  for Result := 0 to FItems.Count - 1 do
    if FItems[Result].Id = AId then
      Exit;
  LItem := Default(TItem);
  LItem.Id := AId;
  Result := FItems.Add(LItem);
end;

// The final texts may come in another order than in which they were said
procedure TOpenAISendThread.ReportCompleted;
var
  LItem: TItem;
  LPartial: string;
begin
  while (FItems.Count > 0) and FItems[0].Done do
  begin
    LItem := FItems[0];
    FItems.Delete(0);
    if LItem.Text.Trim <> '' then
      ReportText(LItem.Text.Trim);
  end;
  LPartial := '';
  for LItem in FItems do
    LPartial := LPartial + ' ' + LItem.Text.Trim;
  ReportPartial(LPartial.Trim);
end;

// In the main thread
procedure TOpenAISendThread.HandlePacket(const APacket: string);
var
  LMessage: TJSONValue;
  LType: string;
  LIndex: Integer;
  LItem: TItem;
begin
  LMessage := TJSONObject.ParseJSONValue(APacket);
  try
    if not (LMessage is TJSONObject) then
      Exit;
    LType := LMessage.GetValue<string>('type', '');
    if LType = 'session.created' then
    begin
      // What an earlier connection did not complete stays as it is
      for LIndex := 0 to FItems.Count - 1 do
      begin
        LItem := FItems[LIndex];
        LItem.Done := True;
        FItems[LIndex] := LItem;
      end;
      if FItems.Count > 0 then
        ReportCompleted;
    end
    else if LType = 'input_audio_buffer.committed' then
      IndexOfItem(LMessage.GetValue<string>('item_id', '')) // takes its place in the order
    else if (LType = 'conversation.item.input_audio_transcription.delta') or
      (LType = 'conversation.item.input_audio_transcription.completed') then
    begin
      LIndex := IndexOfItem(LMessage.GetValue<string>('item_id', ''));
      LItem := FItems[LIndex];
      LItem.Done := LType.EndsWith('completed');
      if LItem.Done then
        LItem.Text := LMessage.GetValue<string>('transcript', '')
      else
        LItem.Text := LItem.Text + LMessage.GetValue<string>('delta', '');
      FItems[LIndex] := LItem;
      ReportCompleted;
    end;
  finally
    LMessage.Free;
  end;
end;

{ TOpenAIRecognition }

function TOpenAIRecognition.CreateSendThread: TBaseSendThread;
begin
  Result := TOpenAISendThread.Create(True, FResourceKey);
end;

class function TOpenAIRecognition.ProviderName: string;
begin
  Result := 'OpenAI';
end;

class function TOpenAIRecognition.Models: TArray<string>;
begin
  Result := [DEFAULT_MODEL, MODEL_WHISPER];
end;

end.
