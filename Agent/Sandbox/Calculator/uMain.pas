unit uMain;

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Dialogs, FMX.StdCtrls,
  FMX.Edit, System.Math, uCalculator;

type
  TfrmCalculator = class(TForm)
    edtDisplay: TEdit;
    btnCE: TButton;
    btnC: TButton;
    btnBack: TButton;
    btnPercent: TButton;
    btnSqrt: TButton;
    btnSquare: TButton;
    btnReciprocal: TButton;
    btn7: TButton;
    btn8: TButton;
    btn9: TButton;
    btnDiv: TButton;
    btn4: TButton;
    btn5: TButton;
    btn6: TButton;
    btnMul: TButton;
    btn1: TButton;
    btn2: TButton;
    btn3: TButton;
    btnSub: TButton;
    btnSign: TButton;
    btn0: TButton;
    btnDot: TButton;
    btnAdd: TButton;
    btnEquals: TButton;
    procedure FormCreate(Sender: TObject);
    procedure DigitClick(Sender: TObject);
    procedure DecimalClick(Sender: TObject);
    procedure OperatorClick(Sender: TObject);
    procedure EqualsClick(Sender: TObject);
    procedure ClearClick(Sender: TObject);
    procedure ClearEntryClick(Sender: TObject);
    procedure BackspaceClick(Sender: TObject);
    procedure SignClick(Sender: TObject);
    procedure UnaryClick(Sender: TObject);
  private
    FStoredValue: Double;
    FPendingOp: string;
    FNewEntry: Boolean;
    FLastOperand: Double;
    FLastOpForRepeat: string;
    function GetDisplayValue: Double;
    procedure SetDisplayValue(const Value: Double);
    procedure UpdateDisplay(const S: string);
    procedure ApplyPendingOperation(const Operand: Double);
    procedure ResetCalculator;
    procedure ShowError(const Msg: string);
  end;

var
  frmCalculator: TfrmCalculator;

implementation

{$R *.fmx}

procedure TfrmCalculator.FormCreate(Sender: TObject);
begin
  Caption := 'Calculator';
  ResetCalculator;
end;

procedure TfrmCalculator.ResetCalculator;
begin
  FStoredValue := 0;
  FPendingOp := '';
  FNewEntry := True;
  FLastOperand := 0;
  FLastOpForRepeat := '';
  UpdateDisplay('0');
end;

procedure TfrmCalculator.UpdateDisplay(const S: string);
begin
  edtDisplay.Text := S;
end;

function TfrmCalculator.GetDisplayValue: Double;
begin
  if not TryStrToFloat(edtDisplay.Text, Result) then
    Result := 0;
end;

procedure TfrmCalculator.SetDisplayValue(const Value: Double);
begin
  UpdateDisplay(FloatToStr(Value));
end;

procedure TfrmCalculator.ShowError(const Msg: string);
begin
  MessageDlg(Msg, TMsgDlgType.mtError, [TMsgDlgBtn.mbOK], 0);
  UpdateDisplay('0');
  FNewEntry := True;
end;

procedure TfrmCalculator.DigitClick(Sender: TObject);
var
  D: string;
begin
  D := (Sender as TButton).Text;
  if FNewEntry or (edtDisplay.Text = '0') then
    UpdateDisplay(D)
  else
    UpdateDisplay(edtDisplay.Text + D);
  FNewEntry := False;
end;

procedure TfrmCalculator.DecimalClick(Sender: TObject);
begin
  if FNewEntry then
  begin
    UpdateDisplay('0' + FormatSettings.DecimalSeparator);
    FNewEntry := False;
    Exit;
  end;

  if Pos(FormatSettings.DecimalSeparator, edtDisplay.Text) = 0 then
    UpdateDisplay(edtDisplay.Text + FormatSettings.DecimalSeparator);
end;

procedure TfrmCalculator.ApplyPendingOperation(const Operand: Double);
begin
  if FPendingOp = '+' then
    FStoredValue := TCalculator.Add(FStoredValue, Operand)
  else if FPendingOp = '-' then
    FStoredValue := TCalculator.Subtract(FStoredValue, Operand)
  else if FPendingOp = '×' then
    FStoredValue := TCalculator.Multiply(FStoredValue, Operand)
  else if FPendingOp = '÷' then
    FStoredValue := TCalculator.Divide(FStoredValue, Operand);
end;

procedure TfrmCalculator.OperatorClick(Sender: TObject);
var
  Op: string;
  Current: Double;
begin
  Op := (Sender as TButton).Text;
  Current := GetDisplayValue;

  try
    if FPendingOp = '' then
      FStoredValue := Current
    else if not FNewEntry then
      ApplyPendingOperation(Current);

    SetDisplayValue(FStoredValue);
    FPendingOp := Op;
    FNewEntry := True;
    FLastOpForRepeat := '';
  except
    on E: Exception do
      ShowError(E.Message);
  end;
end;

procedure TfrmCalculator.EqualsClick(Sender: TObject);
var
  Current: Double;
begin
  try
    Current := GetDisplayValue;

    if (FPendingOp <> '') then
    begin
      if not FNewEntry then
      begin
        FLastOperand := Current;
        FLastOpForRepeat := FPendingOp;
        ApplyPendingOperation(Current);
      end
      else if FLastOpForRepeat <> '' then
      begin
        FPendingOp := FLastOpForRepeat;
        ApplyPendingOperation(FLastOperand);
      end;

      SetDisplayValue(FStoredValue);
      FPendingOp := '';
      FNewEntry := True;
    end;
  except
    on E: Exception do
      ShowError(E.Message);
  end;
end;

procedure TfrmCalculator.ClearClick(Sender: TObject);
begin
  ResetCalculator;
end;

procedure TfrmCalculator.ClearEntryClick(Sender: TObject);
begin
  UpdateDisplay('0');
  FNewEntry := True;
end;

procedure TfrmCalculator.BackspaceClick(Sender: TObject);
var
  S: string;
begin
  if FNewEntry then
    Exit;

  S := edtDisplay.Text;
  if Length(S) > 1 then
    Delete(S, Length(S), 1)
  else
    S := '0';

  if (S = '-') or (S = '') then
    S := '0';

  UpdateDisplay(S);
end;

procedure TfrmCalculator.SignClick(Sender: TObject);
var
  V: Double;
begin
  V := GetDisplayValue;
  V := -V;
  SetDisplayValue(V);
  FNewEntry := False;
end;

procedure TfrmCalculator.UnaryClick(Sender: TObject);
var
  Op: string;
  V: Double;
begin
  Op := (Sender as TButton).Text;
  V := GetDisplayValue;

  try
    if Op = '%' then
      V := V / 100
    else if Op = '√' then
    begin
      if V < 0 then
        raise Exception.Create('Cannot take square root of a negative number.');
      V := Sqrt(V);
    end
    else if Op = 'x²' then
      V := Sqr(V)
    else if Op = '1/x' then
    begin
      if V = 0 then
        raise EZeroDivide.Create('Division by zero is not allowed.');
      V := 1 / V;
    end;

    SetDisplayValue(V);
    FNewEntry := True;
  except
    on E: Exception do
      ShowError(E.Message);
  end;
end;

end.
