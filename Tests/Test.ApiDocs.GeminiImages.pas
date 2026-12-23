unit Test.ApiDocs.GeminiImages;

// Checks the Gemini image client against the public documentation, read on
// 2026-12-23. No network and no API key: TLocalServer plays the service.
//   https://ai.google.dev/gemini-api/docs/image-generation
//   https://ai.google.dev/api/interactions-api

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TGeminiImageDocTests = class
  public
    [Test] procedure Request_Matches;
    [Test] procedure Aspect_Is_Left_Out_By_Default;
    [Test] procedure Image_Is_Returned_Without_The_Drafts;
    [Test] procedure Error_Is_Raised;
    [Test] procedure Refusal_Is_Explained;
    [Test] procedure Failure_Is_Explained;
    [Test] procedure Recommended_Model_Is_Listed_First;
  end;

implementation

uses
  System.SysUtils,
  System.JSON,
  uImageGeneration,
  uImageGeneration.Gemini,
  uDALLe2.DTO,
  Test.LocalServer;

const
  // 'draft' and 'image' in base64
  ONE_IMAGE = '{"id":"i1","status":"completed","steps":[' +
    '{"type":"thought","summary":[{"type":"image","mime_type":"image/png","data":"ZHJhZnQ="}]},' +
    '{"type":"model_output","content":[{"type":"text","text":"Here it is"},' +
    '{"type":"image","mime_type":"image/png","data":"aW1hZ2U="}]}]}';

function Reply(AStatusCode: Integer; const AReply: string): TLocalServer;
begin
  Result := TLocalServer.Create(
    function(const ARequest, ABody: string; var AStatus: Integer): string
    begin
      AStatus := AStatusCode;
      Result := AReply;
    end);
end;

function Generate(AServer: TLocalServer; AAspect: TImageAspect): TGeneratedImagesClass;
var
  LGen: TImageGenerationGemini;
begin
  LGen := TImageGenerationGemini.Create('k', AServer.URL);
  try
    LGen.Aspect := AAspect;
    Result := LGen.Generate('A cat', 1, DALLE1024);
  finally
    LGen.Free;
  end;
end;

procedure CheckMessage(AStatus: Integer; const AReply, AExpected: string);
var
  LServer: TLocalServer;
begin
  LServer := Reply(AStatus, AReply);
  try
    Assert.WillRaiseWithMessageRegex(
      procedure
      begin
        Generate(LServer, iaDefault).Free;
      end, Exception, AExpected);
  finally
    LServer.Free;
  end;
end;

procedure TGeminiImageDocTests.Request_Matches;
var
  LServer: TLocalServer;
  LBody: TJSONValue;
begin
  LServer := Reply(200, ONE_IMAGE);
  LBody := nil;
  try
    Generate(LServer, iaLandscape16x9).Free;
    Assert.AreEqual('POST /v1beta/interactions', LServer.Request(0));
    Assert.AreEqual('k', LServer.Header(0, 'x-goog-api-key'));
    Assert.AreEqual('2026-05-20', LServer.Header(0, 'Api-Revision'));
    LBody := TJSONObject.ParseJSONValue(LServer.Body(0));
    Assert.AreEqual('gemini-nano-banana-3', LBody.GetValue<string>('model'));
    Assert.AreEqual('A cat', LBody.GetValue<string>('input'));
    Assert.IsFalse(LBody.GetValue<Boolean>('store'));
    Assert.AreEqual('image', LBody.GetValue<string>('response_format.type'));
    Assert.AreEqual('image/png', LBody.GetValue<string>('response_format.mime_type'));
    Assert.AreEqual('16:9', LBody.GetValue<string>('response_format.aspect_ratio'));
  finally
    LBody.Free;
    LServer.Free;
  end;
end;

procedure TGeminiImageDocTests.Aspect_Is_Left_Out_By_Default;
var
  LServer: TLocalServer;
begin
  LServer := Reply(200, ONE_IMAGE);
  try
    Generate(LServer, iaDefault).Free;
    Assert.DoesNotContain(LServer.Body(0), 'aspect_ratio');
  finally
    LServer.Free;
  end;
end;

procedure TGeminiImageDocTests.Image_Is_Returned_Without_The_Drafts;
var
  LServer: TLocalServer;
  LImages: TGeneratedImagesClass;
begin
  LImages := nil;
  LServer := Reply(200, ONE_IMAGE);
  try
    LImages := Generate(LServer, iaDefault);
    Assert.AreEqual(1, Integer(Length(LImages.data)));
    Assert.AreEqual('image', TEncoding.ASCII.GetString(LImages.data[0].InlineBytes));
    Assert.AreEqual('image/png', LImages.data[0].mimeType);
  finally
    LImages.Free;
    LServer.Free;
  end;
end;

procedure TGeminiImageDocTests.Error_Is_Raised;
begin
  // The service wraps some errors in an array
  CheckMessage(403, '[{"error":{"code":403,"message":"Permission denied","status":"PERMISSION_DENIED"}}]',
    '403.*Permission denied');
end;

procedure TGeminiImageDocTests.Refusal_Is_Explained;
begin
  CheckMessage(200, '{"status":"completed","steps":[{"type":"model_output","content":' +
    '[{"type":"text","text":"I cannot draw that"}]}]}', 'I cannot draw that');
end;

procedure TGeminiImageDocTests.Failure_Is_Explained;
begin
  CheckMessage(200, '{"status":"failed","errors":[{"message":"Out of capacity"}]}', 'failed.*Out of capacity');
end;

procedure TGeminiImageDocTests.Recommended_Model_Is_Listed_First;
var
  LGen: TImageGenerationGemini;
begin
  LGen := TImageGenerationGemini.Create('k');
  try
    Assert.AreEqual('gemini-nano-banana-3', LGen.ModelInfo[0].modelName);
    Assert.AreEqual(1, LGen.ClampCount('gemini-nano-banana-3', 4));
  finally
    LGen.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TGeminiImageDocTests);

end.
