unit uCalculator;

interface

uses
  System.SysUtils;

type
  TCalculator = class
  public
    class function Add(A, B: Double): Double;
    class function Subtract(A, B: Double): Double;
    class function Multiply(A, B: Double): Double;
    class function Divide(A, B: Double): Double;
  end;

implementation

class function TCalculator.Add(A, B: Double): Double;
begin
  Result := A + B;
end;

class function TCalculator.Subtract(A, B: Double): Double;
begin
  Result := A - B;
end;

class function TCalculator.Multiply(A, B: Double): Double;
begin
  Result := A * B;
end;

class function TCalculator.Divide(A, B: Double): Double;
begin
  if B = 0 then
    raise EZeroDivide.Create('Division by zero is not allowed.');

  Result := A / B;
end;

end.
