unit Test.ImageGen.Neutral;

// Offline tests for the provider-neutral vocabulary in uImageGeneration and the
// result carrier in uDALLe2.DTO. No network, no API keys, no cost.
//
// These cover the parts every provider now shares: how an aspect ratio turns
// into what an API wants, what each model declares it can do, and how a result
// that arrives as bytes rather than a link is carried.

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TAspectTests = class
  public
    [Test] procedure Default_Has_No_Ratio_Text;
    [Test] procedure Ratio_Text_Matches_Aspect;
    [Test] procedure Size_Text_Keeps_Long_Edge;
    [Test] procedure Size_Text_Edges_Are_Multiples_Of_16;
    [Test] procedure Portrait_Is_Taller_Than_Wide;
  end;

  [TestFixture]
  TModelCapabilityTests = class
  public
    [Test] procedure Recraft_Vector_Models_Declare_Vector_Output;
    [Test] procedure Recraft_Raster_Models_Do_Not_Declare_Vector_Output;
    [Test] procedure Recraft_Negative_Prompt_Only_On_V2_And_V3;
    [Test] procedure OpenAI_Lists_Only_Live_Models;
    [Test] procedure OpenAI_Models_Allow_Multiple_Images;
    [Test] procedure FindModel_Is_Case_Insensitive;
    [Test] procedure FindModel_Returns_Nil_For_Unknown;
    [Test] procedure ClampCount_Respects_Model_Limit;
    [Test] procedure ClampCount_Never_Returns_Less_Than_One;
    [Test] procedure Recraft_ModelInfo_Survives_Repeated_Reads;
    [Test] procedure OpenAI_ModelInfo_Survives_Repeated_Reads;
    [Test] procedure Recraft_ModelInfo_Rebuilds_When_Vector_Flag_Changes;
    [Test] procedure Recraft_Style_Reference_Models_Need_A_StyleId;
  end;

  [TestFixture]
  TResultCarrierTests = class
  public
    [Test] procedure Empty_Entry_Has_No_Content;
    [Test] procedure Url_Entry_Has_Content_But_No_Inline_Data;
    [Test] procedure Base64_Entry_Round_Trips_To_Bytes;
    [Test] procedure Inline_Bytes_Of_Empty_Entry_Is_Empty;
  end;

implementation

uses
  System.SysUtils,
  System.NetEncoding,
  uImageGeneration,
  uImageGeneration.OpenAI,
  uImageGeneration.Recraft,
  uDALLe2.DTO;

{ TAspectTests }

procedure TAspectTests.Default_Has_No_Ratio_Text;
begin
  // iaDefault means "say nothing and let the model choose", so it has to
  // produce an empty string rather than a 1:1 that would override the model.
  Assert.AreEqual('', AspectRatioText(iaDefault));
end;

procedure TAspectTests.Ratio_Text_Matches_Aspect;
begin
  Assert.AreEqual('1:1', AspectRatioText(iaSquare));
  Assert.AreEqual('3:2', AspectRatioText(iaLandscape3x2));
  Assert.AreEqual('2:3', AspectRatioText(iaPortrait2x3));
  Assert.AreEqual('4:3', AspectRatioText(iaLandscape4x3));
  Assert.AreEqual('3:4', AspectRatioText(iaPortrait3x4));
  Assert.AreEqual('16:9', AspectRatioText(iaLandscape16x9));
  Assert.AreEqual('9:16', AspectRatioText(iaPortrait9x16));
end;

procedure TAspectTests.Size_Text_Keeps_Long_Edge;
begin
  Assert.AreEqual('1024x1024', AspectSizeText(iaSquare, 1024));
  // 3:2 at a 1536 long edge is 1536x1024.
  Assert.AreEqual('1536x1024', AspectSizeText(iaLandscape3x2, 1536));
  Assert.AreEqual('1024x1536', AspectSizeText(iaPortrait2x3, 1536));
end;

procedure TAspectTests.Size_Text_Edges_Are_Multiples_Of_16;
var
  LAspect: TImageAspect;
  LText: string;
  LSplit: TArray<string>;
  LW, LH: Integer;
begin
  // Several APIs reject an edge that is not a multiple of 16, so every size
  // this produces has to satisfy that regardless of the ratio.
  for LAspect := Low(TImageAspect) to High(TImageAspect) do
  begin
    LText := AspectSizeText(LAspect, 1000);
    LSplit := LText.Split(['x']);
    Assert.AreEqual(2, Integer(Length(LSplit)), 'expected WxH, got ' + LText);
    LW := StrToInt(LSplit[0]);
    LH := StrToInt(LSplit[1]);
    Assert.AreEqual(0, LW mod 16, Format('width %d not a multiple of 16 for %s',
      [LW, LText]));
    Assert.AreEqual(0, LH mod 16, Format('height %d not a multiple of 16 for %s',
      [LH, LText]));
  end;
end;

procedure TAspectTests.Portrait_Is_Taller_Than_Wide;
var
  LWide, LTall: Integer;
begin
  AspectRatio(iaPortrait9x16, LWide, LTall);
  Assert.IsTrue(LTall > LWide, 'a portrait aspect must be taller than it is wide');
  AspectRatio(iaLandscape16x9, LWide, LTall);
  Assert.IsTrue(LWide > LTall, 'a landscape aspect must be wider than it is tall');
end;

{ TModelCapabilityTests }

procedure TModelCapabilityTests.Recraft_Vector_Models_Declare_Vector_Output;
var
  LGen: TImageGenerationRecraft;
  LInfo: TImageModelInfo;
  LChecked: Integer;
begin
  LGen := TImageGenerationRecraft.Create('dummy-key');
  try
    LChecked := 0;
    for LInfo in LGen.ModelInfo do
      if LInfo.modelName.EndsWith('_vector') then
      begin
        Assert.IsTrue(icVectorOutput in LInfo.Capabilities,
          LInfo.modelName + ' should declare icVectorOutput');
        Inc(LChecked);
      end;
    Assert.IsTrue(LChecked > 0, 'no vector models were listed');
  finally
    LGen.Free;
  end;
end;

procedure TModelCapabilityTests.Recraft_Raster_Models_Do_Not_Declare_Vector_Output;
var
  LGen: TImageGenerationRecraft;
  LInfo: TImageModelInfo;
begin
  LGen := TImageGenerationRecraft.Create('dummy-key');
  try
    for LInfo in LGen.ModelInfo do
      if not LInfo.modelName.EndsWith('_vector') then
        Assert.IsFalse(icVectorOutput in LInfo.Capabilities,
          LInfo.modelName + ' is raster but declares icVectorOutput');
  finally
    LGen.Free;
  end;
end;

procedure TModelCapabilityTests.Recraft_Negative_Prompt_Only_On_V2_And_V3;
var
  LGen: TImageGenerationRecraft;
  LInfo: TImageModelInfo;
  LExpected: Boolean;
begin
  // Recraft honours negative_prompt on the V2 and V3 models only, so a UI must
  // not offer the field for V4.
  LGen := TImageGenerationRecraft.Create('dummy-key');
  try
    for LInfo in LGen.ModelInfo do
    begin
      LExpected := LInfo.modelName.StartsWith('recraftv2') or
                   LInfo.modelName.StartsWith('recraftv3');
      Assert.AreEqual(LExpected, icNegativePrompt in LInfo.Capabilities,
        'negative prompt capability wrong for ' + LInfo.modelName);
    end;
  finally
    LGen.Free;
  end;
end;

procedure TModelCapabilityTests.OpenAI_Lists_Only_Live_Models;
var
  LGen: TImageGenerationOpenAI;
  LInfo: TImageModelInfo;
begin
  // DALL-E 2 and 3 stopped answering API calls on 12 May 2026. Listing them
  // offers the user a model that can only fail.
  LGen := TImageGenerationOpenAI.Create('dummy-key');
  try
    Assert.IsTrue(LGen.ModelInfo.Count > 0, 'no OpenAI models listed');
    for LInfo in LGen.ModelInfo do
      Assert.IsFalse(LInfo.modelName.StartsWith('dall-e'),
        'retired model still listed: ' + LInfo.modelName);
  finally
    LGen.Free;
  end;
end;

procedure TModelCapabilityTests.OpenAI_Models_Allow_Multiple_Images;
var
  LGen: TImageGenerationOpenAI;
  LInfo: TImageModelInfo;
begin
  LGen := TImageGenerationOpenAI.Create('dummy-key');
  try
    for LInfo in LGen.ModelInfo do
    begin
      Assert.IsTrue(icMultiple in LInfo.Capabilities,
        LInfo.modelName + ' should allow more than one image');
      Assert.IsTrue(LInfo.MaxImages > 1,
        LInfo.modelName + ' should report a MaxImages above 1');
    end;
  finally
    LGen.Free;
  end;
end;

procedure TModelCapabilityTests.FindModel_Is_Case_Insensitive;
var
  LGen: TImageGenerationRecraft;
begin
  LGen := TImageGenerationRecraft.Create('dummy-key');
  try
    Assert.IsNotNull(LGen.FindModel('RECRAFTV3'), 'lookup should ignore case');
    Assert.IsNotNull(LGen.FindModel('recraftv3'));
  finally
    LGen.Free;
  end;
end;

procedure TModelCapabilityTests.FindModel_Returns_Nil_For_Unknown;
var
  LGen: TImageGenerationRecraft;
begin
  LGen := TImageGenerationRecraft.Create('dummy-key');
  try
    Assert.IsNull(LGen.FindModel('no-such-model'));
  finally
    LGen.Free;
  end;
end;

procedure TModelCapabilityTests.ClampCount_Respects_Model_Limit;
var
  LGen: TImageGenerationRecraft;
begin
  // Recraft accepts at most 6 per request, so asking for 99 must not be sent.
  LGen := TImageGenerationRecraft.Create('dummy-key');
  try
    Assert.AreEqual(6, LGen.ClampCount('recraftv3', 99));
    Assert.AreEqual(3, LGen.ClampCount('recraftv3', 3));
  finally
    LGen.Free;
  end;
end;

procedure TModelCapabilityTests.ClampCount_Never_Returns_Less_Than_One;
var
  LGen: TImageGenerationRecraft;
begin
  LGen := TImageGenerationRecraft.Create('dummy-key');
  try
    Assert.AreEqual(1, LGen.ClampCount('recraftv3', 0));
    Assert.AreEqual(1, LGen.ClampCount('recraftv3', -5));
    // An unknown model has no declared limit, so one image is the safe answer.
    Assert.AreEqual(1, LGen.ClampCount('no-such-model', 4));
  finally
    LGen.Free;
  end;
end;

procedure TModelCapabilityTests.Recraft_ModelInfo_Survives_Repeated_Reads;
var
  LGen: TImageGenerationRecraft;
  LFirst: TImageModelInfo;
begin
  // FModelInfo owns its items, so a GetModelInfo that cleared and rebuilt the
  // list freed every record it had already handed out. Generate reads the
  // property itself, through ClampCount, so generating anything left a caller
  // that had kept those records - a UI, for instance - reading freed memory.
  LGen := TImageGenerationRecraft.Create('dummy-key');
  try
    LFirst := LGen.ModelInfo[0];
    Assert.IsTrue(LGen.ModelInfo[0] = LFirst,
      'a second read must return the same records, not rebuilt ones');
    LGen.ClampCount('recraftv3', 1);
    Assert.IsTrue(LGen.ModelInfo[0] = LFirst,
      'ClampCount must not invalidate records already handed out');
    LGen.FindModel('recraftv3');
    Assert.IsTrue(LGen.ModelInfo[0] = LFirst,
      'FindModel must not invalidate records already handed out');
  finally
    LGen.Free;
  end;
end;

procedure TModelCapabilityTests.OpenAI_ModelInfo_Survives_Repeated_Reads;
var
  LGen: TImageGenerationOpenAI;
  LFirst: TImageModelInfo;
begin
  LGen := TImageGenerationOpenAI.Create('dummy-key');
  try
    LFirst := LGen.ModelInfo[0];
    LGen.ClampCount('gpt-image-2', 1);
    Assert.IsTrue(LGen.ModelInfo[0] = LFirst,
      'ClampCount must not invalidate records already handed out');
  finally
    LGen.Free;
  end;
end;

procedure TModelCapabilityTests.Recraft_ModelInfo_Rebuilds_When_Vector_Flag_Changes;
var
  LGen: TImageGenerationRecraft;
  LInfo: TImageModelInfo;
  LWithVectors: Integer;
begin
  // Caching must not stop the list responding to the setting that shapes it.
  LGen := TImageGenerationRecraft.Create('dummy-key');
  try
    LWithVectors := LGen.ModelInfo.Count;
    LGen.IncludeVectorModels := False;
    Assert.IsTrue(LGen.ModelInfo.Count < LWithVectors,
      'clearing IncludeVectorModels should shorten the list');
    for LInfo in LGen.ModelInfo do
      Assert.IsFalse(LInfo.modelName.EndsWith('_vector'),
        'vector model still listed: ' + LInfo.modelName);
    LGen.IncludeVectorModels := True;
    Assert.AreEqual(LWithVectors, Integer(LGen.ModelInfo.Count),
      'setting it back should restore the full list');
  finally
    LGen.Free;
  end;
end;

procedure TModelCapabilityTests.Recraft_Style_Reference_Models_Need_A_StyleId;
var
  LGen: TImageGenerationRecraft;
  LInfo: TImageModelInfo;
  LFound: Integer;
begin
  // The recraftv4_styles family answers "style references are required for
  // model recraftv4_styles" unless a style_id is sent, so offering them without
  // one only produces a 400.
  LGen := TImageGenerationRecraft.Create('dummy-key');
  try
    for LInfo in LGen.ModelInfo do
      Assert.IsFalse(LInfo.modelName.Contains('_styles'),
        'style-reference model offered with no StyleId: ' + LInfo.modelName);

    LGen.StyleId := '00000000-0000-0000-0000-000000000000';
    LFound := 0;
    for LInfo in LGen.ModelInfo do
      if LInfo.modelName.Contains('_styles') then
        Inc(LFound);
    Assert.IsTrue(LFound > 0,
      'setting a StyleId should make the style-reference models available');
  finally
    LGen.Free;
  end;
end;

{ TResultCarrierTests }

procedure TResultCarrierTests.Empty_Entry_Has_No_Content;
var
  LItem: TDataClass;
begin
  LItem := TDataClass.Create;
  try
    Assert.IsFalse(LItem.HasContent);
    Assert.IsFalse(LItem.HasInlineData);
  finally
    LItem.Free;
  end;
end;

procedure TResultCarrierTests.Url_Entry_Has_Content_But_No_Inline_Data;
var
  LItem: TDataClass;
begin
  LItem := TDataClass.Create;
  try
    LItem.url := 'https://example.com/image.png';
    Assert.IsTrue(LItem.HasContent);
    Assert.IsFalse(LItem.HasInlineData, 'a URL is not inline data');
  finally
    LItem.Free;
  end;
end;

procedure TResultCarrierTests.Base64_Entry_Round_Trips_To_Bytes;
var
  LItem: TDataClass;
  LOriginal, LDecoded: TBytes;
  I: Integer;
begin
  // This is the shape every current OpenAI image model answers in.
  LOriginal := TBytes.Create($89, $50, $4E, $47, $0D, $0A, $1A, $0A, $00, $FF);
  LItem := TDataClass.Create;
  try
    LItem.b64 := TNetEncoding.Base64.EncodeBytesToString(LOriginal);
    LItem.mimeType := 'image/png';
    Assert.IsTrue(LItem.HasContent);
    Assert.IsTrue(LItem.HasInlineData);

    LDecoded := LItem.InlineBytes;
    Assert.AreEqual(Integer(Length(LOriginal)), Integer(Length(LDecoded)), 'byte count changed');
    for I := 0 to High(LOriginal) do
      Assert.AreEqual(LOriginal[I], LDecoded[I], Format('byte %d differs', [I]));
  finally
    LItem.Free;
  end;
end;

procedure TResultCarrierTests.Inline_Bytes_Of_Empty_Entry_Is_Empty;
var
  LItem: TDataClass;
begin
  LItem := TDataClass.Create;
  try
    Assert.AreEqual(0, Integer(Length(LItem.InlineBytes)));
  finally
    LItem.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TAspectTests);
  TDUnitX.RegisterTestFixture(TModelCapabilityTests);
  TDUnitX.RegisterTestFixture(TResultCarrierTests);

end.
