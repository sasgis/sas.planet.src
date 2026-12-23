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

unit i_VectorItemTree;

interface

uses
  i_VectorItemSubset;

type
  IVectorItemTree = interface
    ['{3A133F85-81C4-4804-8E14-F07DF83AF182}']
    function GetName: string;
    property Name: string read GetName;

    function GetSubTreeItemCount: Integer;
    property SubTreeItemCount: Integer read GetSubTreeItemCount;

    function GetSubTreeItem(const AIndex: Integer): IVectorItemTree;

    function GetItems: IVectorItemSubset;
    property Items: IVectorItemSubset read GetItems;
  end;

implementation

end.
