{******************************************************************************}
{* This file is part of SAS.Planet project.                                   *}
{*                                                                            *}
{* Copyright (C) 2007-Present, SAS.Planet development team.                   *}
{*                                                                            *}
{* SAS.Planet is free software: you can redistribute it and/or modify         *}
{* it under the terms of the GNU General Public License as published by       *}
{* the Free Software Foundation, either version 3 of the License, or          *}
{* (at your option) any later version.                                        *}
{*                                                                            *}
{* SAS.Planet is distributed in the hope that it will be useful,              *}
{* but WITHOUT ANY WARRANTY; without even the implied warranty of             *}
{* MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the               *}
{* GNU General Public License for more details.                               *}
{*                                                                            *}
{* You should have received a copy of the GNU General Public License          *}
{* along with SAS.Planet. If not, see <http://www.gnu.org/licenses/>.         *}
{*                                                                            *}
{* https://github.com/sasgis/sas.planet.src                                   *}
{******************************************************************************}

unit u_DebugInfoIniFunc;

interface

uses
  SysUtils,
  Classes,
  IniFiles,
  Grids;

const
  cIniFileName = 'DebugInfo.ini';
  cIniFileSection = 'Main';

procedure SaveGridColumnWidths(
  const AIniFile: TIniFile;
  const AGrid: TStringGrid;
  const AKey: string
);

procedure LoadGridColumnWidths(
  const AIniFile: TIniFile;
  const AGrid: TStringGrid;
  const AKey: string
);

implementation

procedure SaveGridColumnWidths(
  const AIniFile: TIniFile;
  const AGrid: TStringGrid;
  const AKey: string
);
var
  I: Integer;
  VText: string;
begin
  VText := '';
  for I := 0 to AGrid.ColCount - 1 do begin
    if I > 0 then begin
      VText := VText + ',';
    end;
    VText := VText + IntToStr(AGrid.ColWidths[I]);
  end;
  AIniFile.WriteString(cIniFileSection, AKey, VText);
end;

procedure LoadGridColumnWidths(
  const AIniFile: TIniFile;
  const AGrid: TStringGrid;
  const AKey: string
);
var
  I: Integer;
  VWidths: TStringList;
begin
  VWidths := TStringList.Create;
  try
    VWidths.Delimiter := ',';
    VWidths.StrictDelimiter := True;
    VWidths.DelimitedText := AIniFile.ReadString(cIniFileSection, AKey, '');
    for I := 0 to VWidths.Count - 1 do begin
      if I < AGrid.ColCount then begin
        AGrid.ColWidths[I] := StrToIntDef(VWidths[I], AGrid.ColWidths[I]);
      end;
    end;
  finally
    VWidths.Free;
  end;
end;

end.
