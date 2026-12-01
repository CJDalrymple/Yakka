//  The MIT License (MIT)

//  Chess Engine Yakka
//  Copyright (c) 2026 Christopher Crone

//  Permission is hereby granted, free of charge, to any person obtaining a copy
//  of this software and associated documentation files (the "Software"), to deal
//  in the Software without restriction, including without limitation the rights
//  to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
//  copies of the Software, and to permit persons to whom the Software is
//  furnished to do so, subject to the following conditions:

//  The above copyright notice and this permission notice shall be included in all
//  copies or substantial portions of the Software.

//  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
//  IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
//  FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
//  AUTHOR OR COPYRIGHT HOLDER BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
//  LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
//  OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
//  SOFTWARE.


program Yakka;

{$APPTYPE CONSOLE}

{$R *.res}

{$R *.dres}

uses
  Winapi.Windows,
  System.SysUtils,
  System.StrUtils,
  System.Math,
  Common in 'Common.pas',
  CPU_Info in 'CPU_Info.pas',
  EndGame in 'EndGame.pas',
  GameDef in 'GameDef.pas',
  OpenBook in 'OpenBook.pas',
  Search in 'Search.pas',
  UCI in 'UCI.pas',
  GameNet in 'GameNet.pas',
  Bench in 'Bench.pas',
  Syzygy in 'Syzygy.pas';

begin
  try
  {$IfDef DEBUG}
  ReportMemoryLeaksOnShutDown := true;
  {$EndIf}

  UCI.ExecuteProgram;

  except
    on E: Exception do
      begin
      WriteLn('Program terminated due to an exception');
      Writeln(E.ClassName, ': ', E.Message);
      flush(output);
      readln;

      // Set ExitCode <> 0 to flag error condition (by convention)
      ExitCode := 1;
      end;

  end;

end.
