unit uCalculatorLogicTests;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  uCalculator;

type
  [TestFixture]
  TCalculatorLogicTests = class
  public
    [Test] procedure Add_ReturnsSum;
    [Test] procedure Subtract_ReturnsDifference;
    [Test] procedure Multiply_ReturnsProduct;
    [Test] procedure Divide_ReturnsQuotient;
    [Test] procedure Divide_ByZero_Raises;
  end;

implementation

procedure TCalculatorLogicTests.Add_ReturnsSum;
begin
  Assert.AreEqual(5.0, TCalculator.Add(2, 3), 0.000001);
end;

procedure TCalculatorLogicTests.Subtract_ReturnsDifference;
begin
  Assert.AreEqual(-1.0, TCalculator.Subtract(2, 3), 0.000001);
end;

procedure TCalculatorLogicTests.Multiply_ReturnsProduct;
begin
  Assert.AreEqual(6.0, TCalculator.Multiply(2, 3), 0.000001);
end;

procedure TCalculatorLogicTests.Divide_ReturnsQuotient;
begin
  Assert.AreEqual(5.0, TCalculator.Divide(10, 2), 0.000001);
end;

procedure TCalculatorLogicTests.Divide_ByZero_Raises;
begin
  Assert.WillRaise(
    procedure
    begin
      TCalculator.Divide(10, 0);
    end,
    EZeroDivide
  );
end;

initialization
  TDUnitX.RegisterTestFixture(TCalculatorLogicTests);

end.