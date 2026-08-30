unit uAttributes;

interface

uses
  System.SysUtils;

type
  FunctionDescriptionAttribute = class(TCustomAttribute)
  private
    FDescription: string;
  public
    constructor Create(const ADescription: string);
    property Description: string read FDescription;
  end;

  ParamDescriptionAttribute = class(TCustomAttribute)
  private
    FDescription: string;
  public
    constructor Create(const ADescription: string);
    property Description: string read FDescription;
  end;

  // Wire name for a tool, decoupled from the Delphi method name -
  // [FunctionName('read_file')] on a method called ReadFile.
  FunctionNameAttribute = class(TCustomAttribute)
  private
    FName: string;
  public
    constructor Create(const AName: string);
    property Name: string read FName;
  end;

  // Marks a tool parameter as optional: it is left out of the schema's
  // required array, and a missing argument becomes the type's default
  // instead of an invocation error.
  OptionalParamAttribute = class(TCustomAttribute)
  end;

implementation

constructor FunctionNameAttribute.Create(const AName: string);
begin
  inherited Create;
  FName := AName;
end;

constructor ParamDescriptionAttribute.Create(const ADescription: string);
begin
  inherited Create;
  FDescription := ADescription;
end;

{ FunctionDescription }

constructor FunctionDescriptionAttribute.Create(const ADescription: string);
begin
  inherited Create;
  FDescription := ADescription;
end;

end.
