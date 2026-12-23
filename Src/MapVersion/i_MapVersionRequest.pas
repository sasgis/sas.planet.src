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

unit i_MapVersionRequest;

interface

uses
  i_MapVersionInfo;

type
  IMapVersionRequest = interface
    ['{B3E6C934-8B70-40AF-9E29-50CD46D1F1F7}']
    function GetBaseVersion: IMapVersionInfo;
    property BaseVersion: IMapVersionInfo read GetBaseVersion;

    function GetShowOtherVersions: Boolean;
    property ShowOtherVersions: Boolean read GetShowOtherVersions;

    function GetIsValidVersion(const AVersion: IMapVersionInfo): Boolean;
  end;

implementation

end.
