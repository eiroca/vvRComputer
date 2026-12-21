unit uLCLUtils;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms;

const
  CUR_CHAR: array [boolean] of char = (' ', '|');

const
  FIXED_FONTS: array of string = (
    'Cascadia Mono',
    'SF Mono',
    'DejaVu Sans Mono',
    'Consolas',
    'Menlo',
    'Monaco',
    'Noto Sans Mono',
    'Lucida Console',
    'Courier New',
    'Courier',
    'Liberation Mono',
    'Noto Sans Mono',
    'Ubuntu Mono',
    'monospace'
    );

function IsFontAvailable(const FontName: string): boolean;
function PickFont(const Candidates: array of string): string;
function SystemMonospaceFont: string;

implementation

function IsFontAvailable(const FontName: string): boolean;
var
  i: integer;
begin
  Result := False;
  if (Screen = nil) or (FontName = '') then begin
    Exit;
  end;
  Result := Screen.Fonts.IndexOf(FontName) >= 0;
end;

function PickFont(const Candidates: array of string): string;
var
  FontName: string;
begin
  for FontName in Candidates do begin
    if Screen.Fonts.IndexOf(FontName) >= 0 then begin
      Exit(FontName);
    end;
  end;
  Result := 'default';
end;

function SystemMonospaceFont: string;
begin
  Result := PickFont(FIXED_FONTS);
end;

end.
