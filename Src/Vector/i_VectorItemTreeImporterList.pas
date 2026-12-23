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

unit i_VectorItemTreeImporterList;

interface

uses
  Types,
  i_Changeable,
  i_VectorItemTreeImporter;

type
  IVectorItemTreeImporterListItem = interface
    ['{FB337A45-374A-49AE-BEAD-459D7858E025}']
    function GetImporter: IVectorItemTreeImporter;
    property Importer: IVectorItemTreeImporter read GetImporter;

    function GetSupportedExt: TStringDynArray;
    property SupportedExt: TStringDynArray read GetSupportedExt;

    function GetName: string;
    property Name: string read GetName;
  end;

  IVectorItemTreeImporterListStatic = interface
    ['{008F8FC6-3BA4-479A-8617-D063169321E0}']
    function GetCount: Integer;
    property Count: Integer read GetCount;

    function GetItem(const AIndex: Integer): IVectorItemTreeImporterListItem;
    property Items[const AIndex: Integer]: IVectorItemTreeImporterListItem read GetItem;

    function GetImporterByExt(const AExt: string): IVectorItemTreeImporter;
  end;

  IVectorItemTreeImporterListChangeable = interface(IChangeable)
    ['{9E9E8788-5BE5-4F6C-9897-071B9FF615A2}']
    function GetStatic: IVectorItemTreeImporterListStatic;
  end;

implementation

end.
