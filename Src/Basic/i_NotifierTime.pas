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

unit i_NotifierTime;

interface

uses
  i_ListenerTime;

type
  INotifierTime = interface
    ['{91D40422-C434-43B0-8C5A-D7F774C51773}']
    procedure Add(const AListener: IListenerTime);
    procedure Remove(const AListener: IListenerTime);
  end;

  INotifierTimeInternal = interface(INotifierTime)
    ['{A692DC0E-371A-4F22-BFA1-7EB458046E67}']
    procedure Notify(const ANow: Cardinal);
  end;

implementation

end.
