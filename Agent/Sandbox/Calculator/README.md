# Calculator

A Delphi FMX desktop calculator with a Windows-style button layout.

## Features

- Numeric keypad (`0..9`), decimal point, sign toggle (`±`)
- Binary operations: add (`+`), subtract (`-`), multiply (`×`), divide (`÷`)
- Unary operations: percent (`%`), square root (`√`), square (`x²`), reciprocal (`1/x`)
- Control operations: `CE`, `C`, backspace (`⌫`), equals (`=`)
- Input and operation chaining behavior similar to a standard desktop calculator

## Running the app

Build and run the FMX project (`Calculator.dproj`) in Delphi.

## Tests

A DUnitX test runner is included:

- `CalculatorTests.dpr`
- `uCalculatorLogicTests.pas`

Run `CalculatorTests.dpr` to execute unit tests for core calculator arithmetic behavior.