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

unit i_GeoCalcCache;

interface

uses
  t_GeoTypes,
  t_Hash;

type
  IGeoCalcCache = interface
    ['{FF6D2E9F-D4EC-477E-9A5F-C9744F87F547}']
    function CalcKey(
      const APoints: PDoublePointArray;
      const ACount: Integer;
      const AHash: THashValue // hash of the points, 0 = unknown
    ): THashValue;

    function TryGetArea(
      const AKey: THashValue;
      out AArea: Double
    ): Boolean;

    procedure AddArea(
      const AKey: THashValue;
      const AArea: Double
    );

    function TryGetPerimeter(
      const AKey: THashValue;
      out APerimeter: Double
    ): Boolean;

    procedure AddPerimeter(
      const AKey: THashValue;
      const APerimeter: Double
    );
  end;

implementation

end.
