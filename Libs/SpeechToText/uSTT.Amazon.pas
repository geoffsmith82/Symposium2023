unit uSTT.Amazon;

interface

uses
  System.SysUtils,
  System.Classes,
  Vcl.Controls,
  uSTT
  ;

type
  TAmazonSpeechToText = class(TBaseSpeechToText)
  strict private
    FAccessKey: string;
    FSecretKey: string;
    FRegion: string;
    FBucket: string;
  public
    constructor Create(Sender: TWinControl; const AccessKey:string; const SecretKey: string; const Region: string; bucket: string);
    function SupportedFormats: TArray<string>; override;
    function TranscribeAudio(const FilePath, ModelName: string): string; override;
  end;

implementation

{ TAmazonSpeechToText }

constructor TAmazonSpeechToText.Create(Sender: TWinControl; const AccessKey:string; const SecretKey: string; const Region: string; bucket: string);
begin
  inherited Create('','', '');
  FAccessKey := AccessKey;
  FSecretKey := SecretKey;
  FRegion := Region;
  FBucket := Bucket;
end;

function TAmazonSpeechToText.SupportedFormats: TArray<string>;
begin
  SetLength(Result, 1);
  Result[0] := 'wav';
end;

// Amazon Transcribe only reads files from S3, so this has to upload the file,
// start a job with its MediaFileUri, language and name, poll GetTranscriptionJob
// until it is COMPLETED, and download TranscriptFileUri. None of that was
// written: the requests used to be sent empty.
function TAmazonSpeechToText.TranscribeAudio(const FilePath, ModelName: string): string;
begin
  raise ENotImplemented.Create('Amazon Transcribe is not implemented yet');
end;

end.
