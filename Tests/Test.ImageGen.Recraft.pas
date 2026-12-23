unit Test.ImageGen.Recraft;

interface

uses
  DUnitX.TestFramework,
  uImageGeneration,
  uImageGeneration.Recraft,
  ApiKeyStore,
  TestBase.ImageGen;

type
  [TestFixture]
  TRecraftImageGenTests = class(TBaseImageGenTests)
  protected
    function CreateImageGen: TBaseImageGeneration; override;
  public
    // Offline: the model list is static, so no key or network is needed.
    [Test] procedure Vector_Models_Listed_And_Switchable;
    // Live and paid: generates one recraftv3 image (about $0.04).
    [Test] procedure Generate_One_Image;
  end;

implementation

uses
  System.SysUtils,
  uDALLe2.DTO;

function TRecraftImageGenTests.CreateImageGen: TBaseImageGeneration;
begin
  Result := TImageGenerationRecraft.Create(RequireApiKey('Recraft_APIKey'));
end;

procedure TRecraftImageGenTests.Vector_Models_Listed_And_Switchable;
var
  LGen: TImageGenerationRecraft;
  LInfo: TImageModelInfo;
  LVectorCount: Integer;
begin
  LGen := TImageGenerationRecraft.Create('dummy-key');
  try
    LVectorCount := 0;
    for LInfo in LGen.ModelInfo do
      if LInfo.modelName.EndsWith('_vector') then
        Inc(LVectorCount);
    Assert.IsTrue(LVectorCount > 0, 'vector models should be listed by default');

    LGen.IncludeVectorModels := False;
    for LInfo in LGen.ModelInfo do
      Assert.IsFalse(LInfo.modelName.EndsWith('_vector'),
        'vector model listed with IncludeVectorModels = False: ' + LInfo.modelName);
    Assert.IsTrue(LGen.ModelInfo.Count > 0, 'raster models should remain');
  finally
    LGen.Free;
  end;
end;

procedure TRecraftImageGenTests.Generate_One_Image;
var
  LGen: TBaseImageGeneration;
  LImages: TGeneratedImagesClass;
begin
  RequireLiveTests;
  LGen := CreateImageGen;
  try
    LImages := LGen.Generate('a red circle on a white background', 1, DALLE1024, 'recraftv3');
    try
      Assert.AreEqual(1, Integer(Length(LImages.data)), 'one image expected');
      Assert.IsNotNull(LImages.data[0]);
      Assert.IsTrue(LImages.data[0].url.StartsWith('http'), 'image URL expected, got: ' + LImages.data[0].url);
    finally
      LImages.Free;
    end;
  finally
    LGen.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TRecraftImageGenTests);

end.
