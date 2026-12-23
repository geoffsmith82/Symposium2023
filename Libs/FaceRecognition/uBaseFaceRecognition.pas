unit uBaseFaceRecognition;

interface

uses
  System.Classes,
  System.Types,
  System.JSON
  ;

type
  TBaseFaceRecognition = class
  protected
    FResourceKey : string;
    FHost : string;
  public
    function DetectFacesFromURL(imageUrl: string): string; virtual; abstract;
    function DetectFacesFromStream(imageStream: TStream): string; virtual; abstract;
    function DetectFacesFromFile(imageFilename: string): string; virtual; abstract;
    constructor Create(const AResourceKey: string; const AHost: string);
  end;

// Where the faces are, from the reply of any of the services
function FaceRectangles(const AReply: string): TArray<TRect>;

implementation

{ TBaseFaceRecognition }

constructor TBaseFaceRecognition.Create(const AResourceKey: string; const AHost: string);
begin
  FResourceKey := AResourceKey;
  FHost := AHost;
end;

function FaceRectangles(const AReply: string): TArray<TRect>;
var
  LReply, LFace, LCorner: TJSONValue;
  LFaces, LCorners: TJSONArray;
  LRect: TRect;
  LX, LY: Integer;
begin
  Result := [];
  LReply := TJSONObject.ParseJSONValue(AReply);
  try
    if LReply is TJSONArray then
    begin
      // Microsoft: [{"faceRectangle":{"top","left","width","height"}}]
      for LFace in TJSONArray(LReply) do
      begin
        LRect.Left := LFace.GetValue<Integer>('faceRectangle.left', 0);
        LRect.Top := LFace.GetValue<Integer>('faceRectangle.top', 0);
        LRect.Width := LFace.GetValue<Integer>('faceRectangle.width', 0);
        LRect.Height := LFace.GetValue<Integer>('faceRectangle.height', 0);
        Result := Result + [LRect];
      end;
    end
    else if Assigned(LReply) and LReply.TryGetValue<TJSONArray>('predictions', LFaces) then
    begin
      // CodeProject.AI: {"predictions":[{"x_min","y_min","x_max","y_max"}]}
      for LFace in LFaces do
        Result := Result + [TRect.Create(LFace.GetValue<Integer>('x_min', 0), LFace.GetValue<Integer>('y_min', 0),
          LFace.GetValue<Integer>('x_max', 0), LFace.GetValue<Integer>('y_max', 0))];
    end
    else if Assigned(LReply) and LReply.TryGetValue<TJSONArray>('responses[0].faceAnnotations', LFaces) then
      // Google: the corners in boundingPoly.vertices. A coordinate of 0 is left out.
      for LFace in LFaces do
        if LFace.TryGetValue<TJSONArray>('boundingPoly.vertices', LCorners) and (LCorners.Count > 0) then
        begin
          LRect := TRect.Create(MaxInt, MaxInt, 0, 0);
          for LCorner in LCorners do
          begin
            LX := LCorner.GetValue<Integer>('x', 0);
            LY := LCorner.GetValue<Integer>('y', 0);
            if LX < LRect.Left then LRect.Left := LX;
            if LY < LRect.Top then LRect.Top := LY;
            if LX > LRect.Right then LRect.Right := LX;
            if LY > LRect.Bottom then LRect.Bottom := LY;
          end;
          Result := Result + [LRect];
        end;
  finally
    LReply.Free;
  end;
end;

end.
