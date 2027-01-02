unit uLLM.Functions;

interface

uses
  System.SysUtils,
  System.Classes,
  System.JSON,
  System.Rtti,
  System.TypInfo,
  System.Generics.Collections,
  uAttributes
  ;

type
  // Handler for anonymous-method tool registrations; receives the parsed
  // argument object (owned by the registry) and returns the tool result.
  TFunctionHandler = reference to function(const AArguments: TJSONObject): string;

  TFunctionDescription = class
    Name: string;        // wire name presented to the model
    MethodName: string;  // Delphi method name used for RTTI dispatch
    Method: System.TMethod;
    Handler: TFunctionHandler; // set instead of Method for anonymous tools
    Description: string;
    Parameters: TJSONObject;
    // The schema comes from elsewhere, and may use any part of JSON Schema.
    // Providers accept less than that in strict mode, or in their own dialect.
    FreeSchema: Boolean;
    // It belongs to an IFunctionSource, and so may be called in any thread
    AnyThread: Boolean;
    constructor Create(const AName, ADescription: string; const AParameters: TJSONObject);
    destructor Destroy; override;
  end;

  TFunctionLogProc = reference to procedure(const AMessage: string);

  TFunctionRegistry = class;

  // An object that has functions of its own to add, such as those of an MCP
  // server. Pass it to RegisterFunctions. Its functions must be safe to call in
  // any thread, and stop soon when IsRequestCancelled (uAIRequest) returns True.
  IFunctionSource = interface
    ['{5B0C4D0E-7C5D-4B0B-9C56-5B3C8E0A3F21}']
    procedure AddFunctionsTo(ARegistry: TFunctionRegistry);
  end;

  TFunctionRegistry = class
  protected
    FMethods: TObjectDictionary<string, TFunctionDescription>;
    FOnLog: TFunctionLogProc;
    FBeforeCall: TProc;
    FAddingSource: Boolean;
    // Extracts the argument object from a provider's tool-call JSON. The base
    // handles the OpenAI dialect (arguments as a JSON-encoded string);
    // providers with a different shape override this one hook. Caller owns
    // the returned object.
    function ExtractArguments(const AJSONObject: TJSONObject): TJSONObject; virtual;
    // Some providers (Gemini) reject additionalProperties in parameter schemas
    function EmitAdditionalProperties: Boolean; virtual;
    procedure InvokeFunctionFromJSON(const ADescription: TFunctionDescription; const JSONObject: TJSONObject; out ReturnValue: string); virtual;
    function GenerateParameterJSON(Method: TRttiMethod): TJSONObject; virtual;
    function GetJSONTypeFromRTTI(AType: TRttiType): string;
    procedure AddDescription(ADescription: TFunctionDescription);
    procedure RegisterRttiMethod(const AMethodRtti: TRttiMethod; const AInstance: TObject; ASkipIfRegistered: Boolean = False);
    function JSONValueToTValue(AValue: TJSONValue; AType: TRttiType; AOwnedObjects: TObjectList<TObject>): TValue;
    function DefaultTValueFor(AType: TRttiType): TValue;
  public
    constructor Create;
    destructor Destroy; override;
    // Registers every method of AInstance that carries [FunctionDescription].
    // The wire name is the method name, or [FunctionName('...')] if present.
    // When AInstance is an IFunctionSource, it registers its own.
    procedure RegisterFunctions(const AInstance: TObject); virtual;
    // Registers a single method by code pointer. Raises if the pointer does
    // not match a method with RTTI on AInstance's class.
    procedure RegisterFunction(const Func: Pointer; const Instance: TObject); overload; virtual;
    // Registers an anonymous handler with an explicit JSON-schema parameters
    // object (ownership of AParametersSchema transfers to the registry).
    procedure RegisterFunction(const AName, ADescription: string; AParametersSchema: TJSONObject; const AHandler: TFunctionHandler; AFreeSchema: Boolean = False); overload;
    procedure InvokeFunction(const JSONObject: TJSONObject; out ReturnValue: string); virtual;
    function GetAvailableFunctionsJSON(UseStrict: Boolean = True): TJSONArray; virtual;
    function Count: Integer;
    function Contains(const AName: string): Boolean;
    // True for the functions of an IFunctionSource. Those of the program itself
    // may count on the thread that they have always been called in.
    function RunsInAnyThread(const AName: string): Boolean;
    property OnLog: TFunctionLogProc read FOnLog write FOnLog;
    // Runs before each function that the model calls. Raise an exception in it
    // to prevent the call.
    property BeforeCall: TProc read FBeforeCall write FBeforeCall;
  end;

  TFunctionRegistryClass = class of TFunctionRegistry;

// AObject may be nil
function IsFunctionSource(AObject: TObject): Boolean;

implementation

uses
  PasDantic.SchemaGenerator,
  uLLM;

function IsFunctionSource(AObject: TObject): Boolean;
begin
  Result := Assigned(AObject) and Assigned(AObject.GetInterfaceEntry(IFunctionSource));
end;

{ TFunctionDescription }

constructor TFunctionDescription.Create(const AName, ADescription: string; const AParameters: TJSONObject);
begin
  Name := AName;
  Description := ADescription;
  Parameters := AParameters;
end;

destructor TFunctionDescription.Destroy;
begin
  FreeAndNil(Parameters);
  inherited;
end;

{ TFunctionRegistry }

function TFunctionRegistry.Contains(const AName: string): Boolean;
begin
  Result := FMethods.ContainsKey(AName);
end;

function TFunctionRegistry.RunsInAnyThread(const AName: string): Boolean;
var
  LInfo: TFunctionDescription;
begin
  Result := FMethods.TryGetValue(AName, LInfo) and LInfo.AnyThread;
end;

function TFunctionRegistry.Count: Integer;
begin
  Result := FMethods.Count;
end;

constructor TFunctionRegistry.Create;
begin
  FMethods := TObjectDictionary<string, TFunctionDescription>.Create([doOwnsValues]);
end;

destructor TFunctionRegistry.Destroy;
begin
  FMethods.Free;
  inherited;
end;

procedure TFunctionRegistry.AddDescription(ADescription: TFunctionDescription);
begin
  if FMethods.ContainsKey(ADescription.Name) then
  begin
    var LName := ADescription.Name;
    ADescription.Free;
    raise ELLMFunctionError.CreateFmt('A function named "%s" is already registered', [LName]);
  end;
  ADescription.AnyThread := FAddingSource;
  FMethods.Add(ADescription.Name, ADescription);
end;

procedure TFunctionRegistry.RegisterRttiMethod(const AMethodRtti: TRttiMethod; const AInstance: TObject; ASkipIfRegistered: Boolean);
var
  LName: string;
  LDescription: string;
  Attr: TCustomAttribute;
  LInfo: TFunctionDescription;
begin
  LName := AMethodRtti.Name;
  LDescription := '';
  for Attr in AMethodRtti.GetAttributes do
  begin
    if Attr is FunctionDescriptionAttribute then
      LDescription := FunctionDescriptionAttribute(Attr).Description;
    if Attr is FunctionNameAttribute then
      LName := FunctionNameAttribute(Attr).Name;
  end;

  // A scan can see the same method twice (override + inherited declaration);
  // GetMethods lists the most-derived first, so keeping the first wins.
  if ASkipIfRegistered and FMethods.ContainsKey(LName) then
    Exit;

  LInfo := TFunctionDescription.Create(LName, LDescription, GenerateParameterJSON(AMethodRtti));
  LInfo.MethodName := AMethodRtti.Name;
  LInfo.Method.Code := AMethodRtti.CodeAddress;
  LInfo.Method.Data := AInstance;
  AddDescription(LInfo);
end;

procedure TFunctionRegistry.RegisterFunctions(const AInstance: TObject);
var
  Context: TRttiContext;
  Typ: TRttiType;
  MethodRtti: TRttiMethod;
  Attr: TCustomAttribute;
  LFound: Boolean;
  LSource: IFunctionSource;
begin
  if AInstance.GetInterface(IFunctionSource, LSource) then
  begin
    FAddingSource := True;
    try
      LSource.AddFunctionsTo(Self);
    finally
      FAddingSource := False;
    end;
    Exit;
  end;
  Context := TRttiContext.Create;
  try
    Typ := Context.GetType(AInstance.ClassType);
    for MethodRtti in Typ.GetMethods do
    begin
      LFound := False;
      for Attr in MethodRtti.GetAttributes do
        if Attr is FunctionDescriptionAttribute then
        begin
          LFound := True;
          Break;
        end;
      if LFound then
        RegisterRttiMethod(MethodRtti, AInstance, True);
    end;
  finally
    Context.Free;
  end;
end;

procedure TFunctionRegistry.RegisterFunction(const Func: Pointer; const Instance: TObject);
var
  Context: TRttiContext;
  Typ: TRttiType;
  MethodRtti: TRttiMethod;
begin
  Context := TRttiContext.Create;
  try
    Typ := Context.GetType(Instance.ClassType);
    for MethodRtti in Typ.GetMethods do
    begin
      if MethodRtti.CodeAddress = Func then
      begin
        RegisterRttiMethod(MethodRtti, Instance);
        Exit;
      end;
    end;
  finally
    Context.Free;
  end;
  raise ELLMFunctionError.CreateFmt(
    'RegisterFunction: the method pointer was not found on %s. ' +
    'Ensure the method is public or published (has RTTI), or use RegisterFunctions.',
    [Instance.ClassName]);
end;

procedure TFunctionRegistry.RegisterFunction(const AName, ADescription: string; AParametersSchema: TJSONObject; const AHandler: TFunctionHandler; AFreeSchema: Boolean);
var
  LInfo: TFunctionDescription;
begin
  if not Assigned(AHandler) then
  begin
    AParametersSchema.Free;
    raise ELLMFunctionError.Create('RegisterFunction: a handler is required');
  end;
  LInfo := TFunctionDescription.Create(AName, ADescription, AParametersSchema);
  LInfo.Handler := AHandler;
  LInfo.FreeSchema := AFreeSchema;
  AddDescription(LInfo);
end;

function TFunctionRegistry.GenerateParameterJSON(Method: TRttiMethod): TJSONObject;
var
  Params: TJSONObject;
  Properties: TJSONObject;
  RequiredArray: TJSONArray;
  Param: TRttiParameter;
  Attr: TCustomAttribute;
  ParamDesc: string;
  ParamObj: TJSONObject;
  LOptional: Boolean;
  LElemType: TRttiType;
begin
  Properties := TJSONObject.Create;
  RequiredArray := TJSONArray.Create;
  for Param in Method.GetParameters do
  begin
    ParamDesc := '';
    LOptional := False;
    for Attr in Param.GetAttributes do
    begin
      if Attr is ParamDescriptionAttribute then
        ParamDesc := ParamDescriptionAttribute(Attr).Description;
      if Attr is OptionalParamAttribute then
        LOptional := True;
    end;

    case Param.ParamType.TypeKind of
      tkEnumeration:
        if Param.ParamType.Handle = TypeInfo(Boolean) then
        begin
          ParamObj := TJSONObject.Create;
          ParamObj.AddPair('type', 'boolean');
        end
        else
        begin
          // Enums become string enums using the RTTI names
          ParamObj := TJSONObject.Create;
          ParamObj.AddPair('type', 'string');
          var LEnumArr := TJSONArray.Create;
          var LOrd := Param.ParamType.AsOrdinal;
          for var i := LOrd.MinValue to LOrd.MaxValue do
            LEnumArr.Add(GetEnumName(Param.ParamType.Handle, i));
          ParamObj.AddPair('enum', LEnumArr);
        end;
      tkDynArray:
        begin
          ParamObj := TJSONObject.Create;
          ParamObj.AddPair('type', 'array');
          LElemType := TRttiDynamicArrayType(Param.ParamType).ElementType;
          if Assigned(LElemType) then
          begin
            if LElemType.TypeKind = tkClass then
              ParamObj.AddPair('items', GenerateJSONSchema(LElemType.AsInstance.MetaclassType))
            else
              ParamObj.AddPair('items',
                TJSONObject.Create.AddPair('type', GetJSONTypeFromRTTI(LElemType)));
          end;
        end;
      tkClass:
        // Nested object parameters described via the PasDantic schema
        ParamObj := GenerateJSONSchema(Param.ParamType.AsInstance.MetaclassType);
    else
      ParamObj := TJSONObject.Create;
      ParamObj.AddPair('type', GetJSONTypeFromRTTI(Param.ParamType));
    end;

    if ParamDesc <> '' then
      ParamObj.AddPair('description', ParamDesc);
    Properties.AddPair(Param.Name, ParamObj);

    if not LOptional then
      RequiredArray.AddElement(TJSONString.Create(Param.Name));
  end;

  Params := TJSONObject.Create;
  Params.AddPair('type', 'object');
  Params.AddPair('properties', Properties);
  Params.AddPair('required', RequiredArray);
  if EmitAdditionalProperties then
    Params.AddPair('additionalProperties', TJSONBool.Create(false));
  Result := Params;
end;

function TFunctionRegistry.EmitAdditionalProperties: Boolean;
begin
  Result := True;
end;

function TFunctionRegistry.ExtractArguments(const AJSONObject: TJSONObject): TJSONObject;
var
  LArgsValue: TJSONValue;
begin
  // OpenAI dialect: "arguments" is a JSON-encoded string
  LArgsValue := AJSONObject.GetValue('arguments');
  if not Assigned(LArgsValue) then
    raise ELLMFunctionError.Create('Invalid JSON: "arguments" field is missing');
  Result := TJSONObject.ParseJSONValue(LArgsValue.Value) as TJSONObject;
  if Result = nil then
    raise ELLMFunctionError.Create('Invalid JSON: "arguments" field is missing or not a valid JSON object');
end;

function TFunctionRegistry.GetJSONTypeFromRTTI(AType: TRttiType): string;
begin
  case AType.TypeKind of
    tkInteger, tkInt64:
      Result := 'integer';
    tkFloat:
      if AType.Handle = TypeInfo(TDateTime) then
        Result := 'string' // JSON Schema does not have a date type, use string
      else
        Result := 'number';
    tkChar, tkWChar, tkString, tkLString, tkUString, tkWString:
      Result := 'string';
    tkEnumeration:
      if AType.Handle = TypeInfo(Boolean) then
        Result := 'boolean'
      else
        Result := 'string';
    else
      Result := 'string'; // Default to string for any other type
  end;
end;

function TFunctionRegistry.DefaultTValueFor(AType: TRttiType): TValue;
var
  LNil: TObject;
begin
  case AType.TypeKind of
    tkInteger: Result := 0;
    tkInt64: Result := Int64(0);
    tkFloat: Result := 0.0;
    tkChar, tkWChar, tkString, tkLString, tkUString, tkWString: Result := '';
    tkEnumeration: Result := TValue.FromOrdinal(AType.Handle, AType.AsOrdinal.MinValue);
    tkDynArray: Result := TValue.FromArray(AType.Handle, []);
    tkClass:
      begin
        LNil := nil;
        TValue.Make(@LNil, AType.Handle, Result);
      end;
  else
    Result := TValue.Empty;
  end;
end;

function TFunctionRegistry.JSONValueToTValue(AValue: TJSONValue; AType: TRttiType; AOwnedObjects: TObjectList<TObject>): TValue;
var
  LArr: TJSONArray;
  LValues: TArray<TValue>;
  LElemType: TRttiType;
  LObj: TObject;
  LObjType: TRttiType;
  LField: TRttiField;
  LPair: TJSONPair;
  LOrdValue: Integer;
  i: Integer;
  LContext: TRttiContext;
begin
  case AType.TypeKind of
    tkInteger:
      if AValue is TJSONNumber then
        Result := TJSONNumber(AValue).AsInt
      else
        Result := StrToIntDef(AValue.Value, 0);
    tkInt64:
      if AValue is TJSONNumber then
        Result := TJSONNumber(AValue).AsInt64
      else
        Result := StrToInt64Def(AValue.Value, 0);
    tkFloat:
      if AValue is TJSONNumber then
        Result := TJSONNumber(AValue).AsDouble
      else
        Result := StrToFloatDef(AValue.Value, 0.0, TFormatSettings.Invariant);
    tkChar, tkWChar:
      begin
        if AValue.Value <> '' then
          Result := TValue.From<Char>(AValue.Value[1])
        else
          Result := TValue.From<Char>(#0);
      end;
    tkString, tkLString, tkUString, tkWString:
      Result := AValue.Value;
    tkEnumeration:
      if AType.Handle = TypeInfo(Boolean) then
        Result := SameText(AValue.Value, 'true')
      else
      begin
        LOrdValue := GetEnumValue(AType.Handle, AValue.Value);
        if LOrdValue < 0 then
          raise ELLMFunctionError.CreateFmt('"%s" is not a valid value for %s',
            [AValue.Value, AType.Name]);
        Result := TValue.FromOrdinal(AType.Handle, LOrdValue);
      end;
    tkDynArray:
      begin
        if not (AValue is TJSONArray) then
          raise ELLMFunctionError.CreateFmt('Expected a JSON array for %s', [AType.Name]);
        LArr := TJSONArray(AValue);
        LElemType := TRttiDynamicArrayType(AType).ElementType;
        SetLength(LValues, LArr.Count);
        for i := 0 to LArr.Count - 1 do
          LValues[i] := JSONValueToTValue(LArr.Items[i], LElemType, AOwnedObjects);
        Result := TValue.FromArray(AType.Handle, LValues);
      end;
    tkClass:
      begin
        if not (AValue is TJSONObject) then
          raise ELLMFunctionError.CreateFmt('Expected a JSON object for %s', [AType.Name]);
        LObj := AType.AsInstance.MetaclassType.Create;
        AOwnedObjects.Add(LObj); // the registry owns arguments it constructs
        LContext := TRttiContext.Create;
        try
          LObjType := LContext.GetType(LObj.ClassType);
          for LField in LObjType.GetFields do
          begin
            LPair := nil;
            for i := 0 to TJSONObject(AValue).Count - 1 do
              if SameText(TJSONObject(AValue).Pairs[i].JsonString.Value, LField.Name) then
              begin
                LPair := TJSONObject(AValue).Pairs[i];
                Break;
              end;
            if Assigned(LPair) and not (LPair.JsonValue is TJSONNull) then
              LField.SetValue(LObj, JSONValueToTValue(LPair.JsonValue, LField.FieldType, AOwnedObjects));
          end;
        finally
          LContext.Free;
        end;
        TValue.Make(@LObj, AType.Handle, Result);
      end;
  else
    raise ELLMFunctionError.CreateFmt('Unsupported parameter type %s', [AType.Name]);
  end;
end;

procedure TFunctionRegistry.InvokeFunction(const JSONObject: TJSONObject; out ReturnValue: string);
var
  FunctionName: string;
  LInfo: TFunctionDescription;
  LArgs: TJSONObject;
begin
  if Assigned(FBeforeCall) then
    FBeforeCall();
  FunctionName := JSONObject.GetValue<string>('name');
  if not FMethods.TryGetValue(FunctionName, LInfo) then
    raise ELLMFunctionError.Create('Function not registered');

  if Assigned(LInfo.Handler) then
  begin
    if Assigned(FOnLog) then
      FOnLog(JSONObject.ToJSON);
    LArgs := ExtractArguments(JSONObject);
    try
      ReturnValue := LInfo.Handler(LArgs);
    finally
      LArgs.Free;
    end;
  end
  else
    InvokeFunctionFromJSON(LInfo, JSONObject, ReturnValue);
end;

procedure TFunctionRegistry.InvokeFunctionFromJSON(const ADescription: TFunctionDescription; const JSONObject: TJSONObject; out ReturnValue: string);
var
  ArgsObject: TJSONObject;
  OwnedObjects: TObjectList<TObject>;
  Context: TRttiContext;
  MethodType: TRttiMethod;
  Params: TArray<TRttiParameter>;
  Args: TArray<TValue>;
  ParamValue: TJSONValue;
  I: Integer;
  ResultValue: TValue;
  LOptional: Boolean;
  Attr: TCustomAttribute;
begin
  if Assigned(FOnLog) then
    FOnLog(JSONObject.ToJSON);

  // Provider-dialect hook: OpenAI-style string arguments by default;
  // Anthropic/Gemini override to read their "input" object instead.
  ArgsObject := ExtractArguments(JSONObject);
  OwnedObjects := TObjectList<TObject>.Create(True);
  try
    Context := TRttiContext.Create;
    try
      MethodType := Context.GetType(TObject(ADescription.Method.Data).ClassType)
        .GetMethod(ADescription.MethodName);

      if not Assigned(MethodType) then
        raise ELLMFunctionError.Create('Method not found');

      Params := MethodType.GetParameters;
      SetLength(Args, Length(Params));

      for I := 0 to High(Params) do
      begin
        ParamValue := ArgsObject.GetValue(Params[I].Name);

        if (ParamValue = nil) or (ParamValue is TJSONNull) then
        begin
          LOptional := False;
          for Attr in Params[I].GetAttributes do
            if Attr is OptionalParamAttribute then
            begin
              LOptional := True;
              Break;
            end;
          if not LOptional then
            raise ELLMFunctionError.CreateFmt('Missing required parameter: %s', [Params[I].Name]);
          Args[I] := DefaultTValueFor(Params[I].ParamType);
        end
        else
          Args[I] := JSONValueToTValue(ParamValue, Params[I].ParamType, OwnedObjects);
      end;

      ResultValue := MethodType.Invoke(TObject(ADescription.Method.Data), Args);
      case ResultValue.Kind of
        tkString, tkLString, tkUString, tkWString:
          ReturnValue := ResultValue.AsString;
        tkInteger, tkInt64, tkFloat, tkEnumeration:
          ReturnValue := ResultValue.ToString;
      else
        ReturnValue := '';
      end;
    finally
      Context.Free;
    end;
  finally
    OwnedObjects.Free;
    ArgsObject.Free;
  end;
end;

// Whether every object in a schema lists all its properties as required and
// allows no others, which is what strict function calling demands.
function MeetsStrictRules(ASchema: TJSONValue): Boolean;
var
  LObject, LProperties: TJSONObject;
  LRequired: TJSONArray;
  LNames: TStringList;
  LPair: TJSONPair;
  LValue: TJSONValue;
begin
  Result := True;
  if ASchema is TJSONArray then
  begin
    for LValue in TJSONArray(ASchema) do
      if not MeetsStrictRules(LValue) then
        Exit(False);
    Exit;
  end;
  if not (ASchema is TJSONObject) then
    Exit;
  LObject := TJSONObject(ASchema);
  LValue := LObject.GetValue('type');
  if Assigned(LValue) and (LValue.Value = 'object') then
  begin
    LValue := LObject.GetValue('additionalProperties');
    if not (LValue is TJSONBool) or TJSONBool(LValue).AsBoolean then
      Exit(False);
    if LObject.GetValue('properties') is TJSONObject then
    begin
      LProperties := TJSONObject(LObject.GetValue('properties'));
      LNames := TStringList.Create;
      try
        LNames.CaseSensitive := True;
        if LObject.GetValue('required') is TJSONArray then
        begin
          LRequired := TJSONArray(LObject.GetValue('required'));
          for LValue in LRequired do
            LNames.Add(LValue.Value);
        end;
        for LPair in LProperties do
          if (LNames.IndexOf(LPair.JsonString.Value) < 0) or not MeetsStrictRules(LPair.JsonValue) then
            Exit(False);
      finally
        LNames.Free;
      end;
    end;
  end;
  Result := MeetsStrictRules(LObject.GetValue('items')) and
    MeetsStrictRules(LObject.GetValue('anyOf')) and
    MeetsStrictRules(LObject.GetValue('$defs'));
end;

function TFunctionRegistry.GetAvailableFunctionsJSON(UseStrict: Boolean): TJSONArray;
var
  ToolsArray: TJSONArray;
  FuncDesc: TFunctionDescription;
  FunctionJSON, ToolObject: TJSONObject;
  functionArray: TArray<string>;
  functionName: string;
begin
  ToolsArray := TJSONArray.Create;
  functionArray := FMethods.Keys.ToArray;

  for functionName in functionArray do
  begin
    if FMethods.TryGetValue(functionName, FuncDesc) then
    begin
      ToolObject := TJSONObject.Create;
      try
        ToolObject.AddPair('name', FuncDesc.Name);
        ToolObject.AddPair('description', FuncDesc.Description);
        // Strict mode rejects a schema with optional parameters or open
        // objects, so it can only be claimed for one that has neither. False
        // is sent explicitly: the Responses API assumes strict otherwise.
        if UseStrict then
          ToolObject.AddPair('strict', TJSONBool.Create(
            not FuncDesc.FreeSchema and MeetsStrictRules(FuncDesc.Parameters)));
        ToolObject.AddPair('parameters', FuncDesc.Parameters.Clone as TJSONObject);

        FunctionJSON := TJSONObject.Create;
        try
          FunctionJSON.AddPair('type', 'function'); // Ensure 'type' is included
          FunctionJSON.AddPair('function', ToolObject);

          ToolsArray.AddElement(FunctionJSON);
        except
          FreeAndNil(FunctionJSON);
          raise;
        end;
      except
        FreeAndNil(ToolObject);
        raise;
      end;
    end;
  end;

  Result := ToolsArray;
end;

end.
