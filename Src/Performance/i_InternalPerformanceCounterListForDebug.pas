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

unit i_InternalPerformanceCounterListForDebug;

interface

uses
  i_InterfaceListSimple,
  i_InternalPerformanceCounter;

type
  IInternalPerformanceCounterListForDebugOneClass = interface
    ['{660EF2E5-EE59-4E22-AE9E-0E56199CA281}']
    function GetCounterCreate: IInternalPerformanceCounter;
    property CounterCreate: IInternalPerformanceCounter read GetCounterCreate;

    function GetCounterDestroy: IInternalPerformanceCounter;
    property CounterDestroy: IInternalPerformanceCounter read GetCounterDestroy;
  end;

  IInternalPerformanceCounterListForDebug = interface
    ['{4DC6155E-CE87-48EB-B9A0-BF7DD39FFE01}']
    function GetCounterByClass(AClass: TClass): IInternalPerformanceCounterListForDebugOneClass;
    procedure AddStaticDataToList(const AList: IInterfaceListSimple);
  end;

implementation

end.
