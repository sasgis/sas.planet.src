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

unit u_NetworkConnectionsInfo;

interface

uses
  Windows;

type
  TNetworkConnectionProtocol = (ncpTcp, ncpUdp);

  // The binary identity of a connection (its 5-tuple): packed and zero-filled
  // before use, so it can be compared and hashed as a block of bytes
  TNetworkConnectionKey = packed record
    Protocol: Byte;
    IsIPv6: Byte;
    LocalPort: Word;
    RemotePort: Word;
    // 0 in the enumeration result: a free slot for the caller to tell apart
    // the connections with an equal 5-tuple
    Duplicate: DWORD;
    LocalScopeId: DWORD;
    RemoteScopeId: DWORD;
    LocalAddr: array [0..15] of Byte;
    RemoteAddr: array [0..15] of Byte;
  end;

  TNetworkConnectionInfo = record
    Protocol: TNetworkConnectionProtocol;
    IsIPv6: Boolean;
    // IPv6 addresses with a non-zero scope id (link-local ones) get the
    // "%<scope id>" suffix, so the addresses of different interfaces differ
    LocalAddress: string;
    LocalPort: Word;
    RemoteAddress: string;
    RemotePort: Word;
    StateText: string;
    // True for a listening TCP socket (always False for UDP)
    IsListening: Boolean;
    Key: TNetworkConnectionKey;
    // Cumulative byte counters from the TCP extended statistics; they only
    // cover the traffic since the collection was enabled by the first enumeration
    BytesSent: UInt64;
    BytesReceived: UInt64;
    HasByteCounters: Boolean;
  end;

  TNetworkConnectionInfoArray = array of TNetworkConnectionInfo;

  // The state of the TCP byte counters as it is known from the enumerations done so far
  TNetworkByteCountersStatus = (
    // nothing is known yet: no non-listening TCP connection has been queried
    nbcUnknown,
    // the counters were obtained for at least one connection
    nbcAvailable,
    // the TCP_ESTATS API is missing (Windows before Vista)
    nbcNotSupported,
    // the process has no administrator rights; no counters obtained so far
    nbcAccessDenied
  );

// Enumerates the TCP and UDP endpoints owned by the current process.
// The result is grouped by protocol: TCP (IPv4, IPv6) first, then UDP (IPv4, IPv6).
function GetNetworkConnectionsInfo: TNetworkConnectionInfoArray;

// Compares two connection keys (all the fields, including Duplicate)
function IsSameNetworkConnectionKey(const AKey1, AKey2: TNetworkConnectionKey): Boolean; inline;

// Hash of a connection key (FNV-1a over all the bytes of the record)
function GetNetworkConnectionKeyHash(const AKey: TNetworkConnectionKey): Integer;

// Why the byte counters are (not) present; the status is refined by every
// enumeration call. Thread-safe.
function GetNetworkByteCountersStatus: TNetworkByteCountersStatus;

implementation

uses
  SysUtils;

const
  // Address family constants (AF_INET / AF_INET6 from winsock2.h)
  cAddressFamilyIPv4 = 2;
  cAddressFamilyIPv6 = 23;

  // TCP_TABLE_CLASS / UDP_TABLE_CLASS values from tcpmib.h / udpmib.h
  cTcpTableOwnerPidAll = 5;
  cUdpTableOwnerPid = 1;

  // The iphlpapi table may grow between the size query and the data query
  cMaxQueryAttempts = 3;
  // ... so some extra space is reserved on top of the size reported by the API
  cTableSizeSlackBytes = 256;

  // TCP_ESTATS_TYPE value TcpConnectionEstatsData (data-transfer statistics)
  cTcpEstatsTypeData = 1;

  // MIB_TCP_STATE_LISTEN value from tcpmib.h
  cMibTcpStateListen = 2;

  // LOAD_LIBRARY_SEARCH_SYSTEM32 from libloaderapi.h (not declared in the old
  // Windows units)
  cLoadLibrarySearchSystem32 = $00000800;

type
  // Every extended table: a DWORD with the row count (dwNumEntries) followed by
  // the rows, accessed by GetTableRow without a fixed-size row array

  PMibTcpRowOwnerPid = ^TMibTcpRowOwnerPid;
  TMibTcpRowOwnerPid = packed record
    dwState: DWORD;
    dwLocalAddr: DWORD;
    dwLocalPort: DWORD;
    dwRemoteAddr: DWORD;
    dwRemotePort: DWORD;
    dwOwningPid: DWORD;
  end;

  PMibTcp6RowOwnerPid = ^TMibTcp6RowOwnerPid;
  TMibTcp6RowOwnerPid = packed record
    ucLocalAddr: array [0..15] of Byte;
    dwLocalScopeId: DWORD;
    dwLocalPort: DWORD;
    ucRemoteAddr: array [0..15] of Byte;
    dwRemoteScopeId: DWORD;
    dwRemotePort: DWORD;
    dwState: DWORD;
    dwOwningPid: DWORD;
  end;

  // MIB_TCP6ROW: not a prefix of MIB_TCP6ROW_OWNER_PID (the state field has a
  // different position), so the row is rebuilt for the extended statistics API
  PMibTcp6Row = ^TMibTcp6Row;
  TMibTcp6Row = packed record
    dwState: DWORD;
    ucLocalAddr: array [0..15] of Byte;
    dwLocalScopeId: DWORD;
    dwLocalPort: DWORD;
    ucRemoteAddr: array [0..15] of Byte;
    dwRemoteScopeId: DWORD;
    dwRemotePort: DWORD;
  end;

  PMibUdpRowOwnerPid = ^TMibUdpRowOwnerPid;
  TMibUdpRowOwnerPid = packed record
    dwLocalAddr: DWORD;
    dwLocalPort: DWORD;
    dwOwningPid: DWORD;
  end;

  PMibUdp6RowOwnerPid = ^TMibUdp6RowOwnerPid;
  TMibUdp6RowOwnerPid = packed record
    ucLocalAddr: array [0..15] of Byte;
    dwLocalScopeId: DWORD;
    dwLocalPort: DWORD;
    dwOwningPid: DWORD;
  end;

  // TCP_ESTATS_DATA_ROD_v0; the padding is spelled out because the C compiler
  // aligns the UInt64 fields to 8 bytes, independent of the {$A} setting
  TTcpEstatsDataRod = packed record
    DataBytesOut: UInt64;
    DataSegsOut: UInt64;
    DataBytesIn: UInt64;
    DataSegsIn: UInt64;
    SegsOut: UInt64;
    SegsIn: UInt64;
    SoftErrors: DWORD;
    SoftErrorReason: DWORD;
    SndUna: DWORD;
    SndNxt: DWORD;
    SndMax: DWORD;
    Padding1: DWORD;
    ThruBytesAcked: UInt64;
    RcvNxt: DWORD;
    Padding2: DWORD;
    ThruBytesReceived: UInt64;
  end;

// The table functions are resolved dynamically: they are missing in the first
// Windows XP releases, so a static import would break the process loading there
type
  TGetExtendedTable = function(
    pTable: Pointer;
    var pdwSize: DWORD;
    bOrder: BOOL;
    ulAf: ULONG;
    tableClass: ULONG;
    reserved: ULONG
  ): DWORD; stdcall;

  TRtlIpv6AddressToStringW = function(
    const addr: Pointer;
    addressString: PWideChar
  ): PWideChar; stdcall;

// TCP extended statistics (tcpestats.h); resolved dynamically, the functions
// exist only since Windows Vista. ARow points to MIB_TCPROW or MIB_TCP6ROW
type
  TGetPerTcpConnectionEStats = function(
    row: Pointer;
    estatsType: ULONG;
    rw: PByte;
    rwVersion: ULONG;
    rwSize: ULONG;
    ros: PByte;
    rosVersion: ULONG;
    rosSize: ULONG;
    rod: Pointer;
    rodVersion: ULONG;
    rodSize: ULONG
  ): DWORD; stdcall;

  TSetPerTcpConnectionEStats = function(
    row: Pointer;
    estatsType: ULONG;
    rw: PByte;
    rwVersion: ULONG;
    rwSize: ULONG;
    offset: ULONG
  ): DWORD; stdcall;

var
  GGetExtendedTcpTable: TGetExtendedTable = nil;
  GGetExtendedUdpTable: TGetExtendedTable = nil;
  GRtlIpv6AddressToStringW: TRtlIpv6AddressToStringW = nil;
  GGetPerTcpConnectionEStats: TGetPerTcpConnectionEStats = nil;
  GSetPerTcpConnectionEStats: TSetPerTcpConnectionEStats = nil;
  GGetPerTcp6ConnectionEStats: TGetPerTcpConnectionEStats = nil;
  GSetPerTcp6ConnectionEStats: TSetPerTcpConnectionEStats = nil;

  // Ord(TNetworkByteCountersStatus); accessed with the interlocked
  // functions only, because the enumeration may run in any thread
  GByteCountersStatus: Integer = Ord(nbcUnknown);
  // set once the system refuses the statistics setter (not elevated): saves a
  // doomed call for every connection of every following enumeration
  GEnableStatsAccessDenied: Integer = 0;

// Fallback formatting (full form, no zero compression) for the case when
// RtlIpv6AddressToStringW cannot be resolved
function Ipv6AddressToStrPlain(const AAddr: Pointer): string;
var
  I: Integer;
  VBytes: PByteArray;
begin
  VBytes := PByteArray(AAddr);
  Result := '';
  for I := 0 to 7 do begin
    if I > 0 then begin
      Result := Result + ':';
    end;
    Result := Result + LowerCase(IntToHex((VBytes^[I * 2] shl 8) or VBytes^[I * 2 + 1], 1));
  end;
end;

function Ipv4AddressToStr(const AAddr: DWORD): string;
begin
  // The address is stored in network byte order: the first octet is the
  // least significant byte of the value on a little-endian machine
  Result :=
    IntToStr(AAddr and $FF) + '.' +
    IntToStr((AAddr shr 8) and $FF) + '.' +
    IntToStr((AAddr shr 16) and $FF) + '.' +
    IntToStr((AAddr shr 24) and $FF);
end;

function Ipv6AddressToStr(const AAddr: Pointer; const AScopeId: DWORD): string;
var
  VBuffer: array [0..46] of WideChar;
begin
  // RtlIpv6AddressToStringW needs a buffer of at least 46 characters and does
  // not append the scope id
  if Assigned(GRtlIpv6AddressToStringW) then begin
    FillChar(VBuffer, SizeOf(VBuffer), 0);
    GRtlIpv6AddressToStringW(AAddr, @VBuffer[0]);
    Result := VBuffer;
  end else begin
    Result := Ipv6AddressToStrPlain(AAddr);
  end;
  // without the scope id the link-local addresses (fe80::/10) of different
  // interfaces are indistinguishable
  if AScopeId <> 0 then begin
    Result := Result + '%' + IntToStr(AScopeId);
  end;
end;

function IsSameNetworkConnectionKey(const AKey1, AKey2: TNetworkConnectionKey): Boolean;
begin
  // the record is packed and always zero-filled, so there is no garbage in it
  Result := CompareMem(@AKey1, @AKey2, SizeOf(TNetworkConnectionKey));
end;

function GetNetworkConnectionKeyHash(const AKey: TNetworkConnectionKey): Integer;
var
  I: Integer;
  VBytes: PByte;
  VHash: Cardinal;
begin
  VHash := $811C9DC5; // FNV offset basis
  VBytes := @AKey;
  for I := 0 to SizeOf(TNetworkConnectionKey) - 1 do begin
    // the multiplication is done in 64 bits and truncated explicitly, so it
    // cannot raise an overflow error when the overflow checking is enabled
    VHash := Cardinal((UInt64(VHash xor VBytes^) * 16777619) and $FFFFFFFF);
    Inc(VBytes);
  end;
  Result := Integer(VHash);
end;

// Zero-fills the key and sets its protocol part
procedure InitConnectionKey(
  out AKey: TNetworkConnectionKey;
  const AProtocol: TNetworkConnectionProtocol;
  const AIsIPv6: Boolean
);
begin
  FillChar(AKey, SizeOf(AKey), 0);
  AKey.Protocol := Ord(AProtocol);
  AKey.IsIPv6 := Ord(AIsIPv6);
end;

function NetworkPortToHostPort(const ANetworkPort: DWORD): Word; inline;
begin
  // The port is stored in network byte order in the low 16 bits of the field
  Result := Swap(Word(ANetworkPort));
end;

function MibTcpStateToStr(const AState: DWORD): string;
const
  // MIB_TCP_STATE enum values from tcpmib.h (numbering starts at 1)
  CMibTcpStateNames: array [1..12] of PChar = (
    'CLOSED',       // MIB_TCP_STATE_CLOSED
    'LISTEN',       // MIB_TCP_STATE_LISTEN
    'SYN_SENT',     // MIB_TCP_STATE_SYN_SENT
    'SYN_RCVD',     // MIB_TCP_STATE_SYN_RCVD
    'ESTABLISHED',  // MIB_TCP_STATE_ESTAB
    'FIN_WAIT1',    // MIB_TCP_STATE_FIN_WAIT1
    'FIN_WAIT2',    // MIB_TCP_STATE_FIN_WAIT2
    'CLOSE_WAIT',   // MIB_TCP_STATE_CLOSE_WAIT
    'CLOSING',      // MIB_TCP_STATE_CLOSING
    'LAST_ACK',     // MIB_TCP_STATE_LAST_ACK
    'TIME_WAIT',    // MIB_TCP_STATE_TIME_WAIT
    'DELETE_TCB'    // MIB_TCP_STATE_DELETE_TCB
  );
begin
  if (AState >= Low(CMibTcpStateNames)) and (AState <= High(CMibTcpStateNames)) then begin
    Result := CMibTcpStateNames[AState];
  end else begin
    Result := 'UNKNOWN(' + IntToStr(AState) + ')';
  end;
end;

procedure ReportByteCountersObtained; inline;
begin
  if GByteCountersStatus <> Ord(nbcAvailable) then begin
    InterlockedExchange(GByteCountersStatus, Ord(nbcAvailable));
  end;
end;

procedure ReportEnableStatsAccessDenied; inline;
begin
  InterlockedExchange(GEnableStatsAccessDenied, 1);
  // "available" wins: the statistics of some connections may have been
  // enabled by another (elevated) process
  InterlockedCompareExchange(GByteCountersStatus, Ord(nbcAccessDenied), Ord(nbcUnknown));
end;

// Enables the TCP_ESTATS data collection and queries the cumulative byte
// counters; returns False if the query failed
function QueryTcpByteCounters(
  const AIsIPv6: Boolean;
  const ARow: Pointer;
  out ABytesSent: UInt64;
  out ABytesReceived: UInt64
): Boolean;
var
  VEnableCollection: Byte;
  VEstatsData: TTcpEstatsDataRod;
  VGet: TGetPerTcpConnectionEStats;
  VSet: TSetPerTcpConnectionEStats;
  VErrorCode: DWORD;
begin
  Result := False;
  ABytesSent := 0;
  ABytesReceived := 0;
  // the whole TCP_ESTATS API is resolved as a set, so one nil check is enough
  if AIsIPv6 then begin
    VGet := GGetPerTcp6ConnectionEStats;
    VSet := GSetPerTcp6ConnectionEStats;
  end else begin
    VGet := GGetPerTcpConnectionEStats;
    VSet := GSetPerTcpConnectionEStats;
  end;
  if not Assigned(VGet) then begin
    Exit;
  end;

  // The setter MUST run before the query: on a never-enabled connection the
  // query "succeeds" and returns an uninitialized structure
  if not Assigned(VSet) then begin
    Exit;
  end;
  if GEnableStatsAccessDenied <> 0 then begin
    // the system has already refused the setter in this process, so there is no
    // point in paying for a failing call on every connection of every refresh
    Exit;
  end;
  VEnableCollection := 1;
  VErrorCode := VSet(ARow, cTcpEstatsTypeData, @VEnableCollection, 0, SizeOf(VEnableCollection), 0);
  if VErrorCode <> NO_ERROR then begin
    if VErrorCode = ERROR_ACCESS_DENIED then begin
      ReportEnableStatsAccessDenied;
    end;
    // the collection is not enabled, so the query would return an uninitialized
    // structure; the counters are simply reported as unavailable
    Exit;
  end;

  // the counters are only valid after a successful query; make sure that a
  // partially filled structure cannot leak the previous socket data
  ZeroMemory(@VEstatsData, SizeOf(VEstatsData));
  VErrorCode := VGet(ARow, cTcpEstatsTypeData, nil, 0, 0, nil, 0, 0, @VEstatsData, 0, SizeOf(VEstatsData));
  if VErrorCode <> NO_ERROR then begin
    if VErrorCode = ERROR_ACCESS_DENIED then begin
      ReportEnableStatsAccessDenied;
    end;
    Exit;
  end;
  ABytesSent := VEstatsData.DataBytesOut;
  ABytesReceived := VEstatsData.DataBytesIn;
  Result := True;
  ReportByteCountersObtained;
end;

// Appends the connection to the list, growing the array geometrically; ACount
// is the number of valid items (the array may have reserved tail slots)
procedure AddConnectionToList(
  var AList: TNetworkConnectionInfoArray;
  var ACount: Integer;
  var ACapacity: Integer;
  const AConnection: TNetworkConnectionInfo
);
begin
  if ACount >= ACapacity then begin
    // grow geometrically instead of one element at a time: the record contains
    // managed fields, so every reallocation would also touch all the strings
    if ACapacity < 16 then begin
      ACapacity := 16;
    end else begin
      ACapacity := ACapacity * 2;
    end;
    SetLength(AList, ACapacity);
  end;
  AList[ACount] := AConnection;
  Inc(ACount);
end;

// Queries the extended table of the requested family into a byte buffer.
// Returns False if the query failed; AData is left empty in that case.
function QueryNetworkTable(
  const AIsTcp: Boolean;
  const AAddressFamily: ULONG;
  const ATableClass: ULONG;
  out AData: TBytes
): Boolean;
var
  VSize: DWORD;
  VBufferSize: Integer;
  VResultCode: DWORD;
  VAttempts: Integer;
  // the TCP and UDP functions have the same signature
  VGetTable: TGetExtendedTable;
begin
  Result := False;
  AData := nil;

  if AIsTcp then begin
    VGetTable := GGetExtendedTcpTable;
  end else begin
    VGetTable := GGetExtendedUdpTable;
  end;
  if not Assigned(VGetTable) then begin
    Exit;
  end;

  VSize := 0;
  VResultCode := VGetTable(nil, VSize, False, AAddressFamily, ATableClass, 0);
  if VResultCode <> ERROR_INSUFFICIENT_BUFFER then begin
    Exit;
  end;

  VAttempts := 0;
  while True do begin
    // the table may grow between the calls, so the buffer gets some extra space;
    // the real number of the rows is taken from the table header anyway
    VBufferSize := Integer(VSize) + Integer(VSize) div 8 + cTableSizeSlackBytes;
    SetLength(AData, VBufferSize);
    VSize := DWORD(VBufferSize);
    VResultCode :=
      VGetTable(Pointer(AData), VSize, False, AAddressFamily, ATableClass, 0);
    if VResultCode = NO_ERROR then begin
      Result := True;
      Exit;
    end;
    SetLength(AData, 0);
    if VResultCode <> ERROR_INSUFFICIENT_BUFFER then begin
      Exit;
    end;
    Inc(VAttempts);
    if VAttempts >= cMaxQueryAttempts then begin
      Exit;
    end;
  end;
end;

// The number of rows that can be safely read from the table buffer: the header
// value limited by the buffer size, so a corrupted header cannot overrun it
function GetTableRowCount(const AData: TBytes; const ARowSize: Integer): Integer;
var
  VDeclared: DWORD;
  VFitting: Integer;
begin
  Result := 0;
  if Length(AData) < SizeOf(DWORD) then begin
    Exit;
  end;
  VDeclared := PDWORD(Pointer(AData))^;
  VFitting := (Length(AData) - SizeOf(DWORD)) div ARowSize;
  if VDeclared > DWORD(VFitting) then begin
    Result := VFitting;
  end else begin
    Result := Integer(VDeclared);
  end;
end;

// Returns the pointer to the row with the given index; the index must be
// less than GetTableRowCount returned for the same buffer.
function GetTableRow(
  const AData: TBytes;
  const AIndex: Integer;
  const ARowSize: Integer
): Pointer; inline;
begin
  Result :=
    Pointer(
      NativeUInt(Pointer(AData)) + SizeOf(DWORD) +
      NativeUInt(AIndex) * NativeUInt(ARowSize)
    );
end;

procedure AppendTcpConnections(
  var AList: TNetworkConnectionInfoArray;
  var ACount: Integer;
  var ACapacity: Integer;
  const AProcessId: DWORD;
  const AIsIPv6: Boolean
);
var
  VData: TBytes;
  VFamily: ULONG;
  VRow4: PMibTcpRowOwnerPid;
  VRow6: PMibTcp6RowOwnerPid;
  VRow6Estats: TMibTcp6Row;
  VEntry: TNetworkConnectionInfo;
  VRowCount: Integer;
  I: Integer;
begin
  if AIsIPv6 then begin
    VFamily := cAddressFamilyIPv6;
  end else begin
    VFamily := cAddressFamilyIPv4;
  end;
  if not QueryNetworkTable(True, VFamily, cTcpTableOwnerPidAll, VData) then begin
    Exit;
  end;

  VEntry.Protocol := ncpTcp;
  VEntry.IsIPv6 := AIsIPv6;

  if not AIsIPv6 then begin
    VRowCount := GetTableRowCount(VData, SizeOf(TMibTcpRowOwnerPid));
    for I := 0 to VRowCount - 1 do begin
      VRow4 := PMibTcpRowOwnerPid(GetTableRow(VData, I, SizeOf(TMibTcpRowOwnerPid)));
      if VRow4.dwOwningPid <> AProcessId then begin
        Continue;
      end;
      VEntry.LocalAddress := Ipv4AddressToStr(VRow4.dwLocalAddr);
      VEntry.LocalPort := NetworkPortToHostPort(VRow4.dwLocalPort);
      VEntry.RemoteAddress := Ipv4AddressToStr(VRow4.dwRemoteAddr);
      VEntry.RemotePort := NetworkPortToHostPort(VRow4.dwRemotePort);
      VEntry.StateText := MibTcpStateToStr(VRow4.dwState);
      VEntry.IsListening := VRow4.dwState = cMibTcpStateListen;

      // the key is rebuilt from scratch for every row: no value of the
      // previous row may leak into this one
      InitConnectionKey(VEntry.Key, ncpTcp, False);
      VEntry.Key.LocalPort := VEntry.LocalPort;
      VEntry.Key.RemotePort := VEntry.RemotePort;
      Move(VRow4.dwLocalAddr, VEntry.Key.LocalAddr[0], SizeOf(DWORD));
      Move(VRow4.dwRemoteAddr, VEntry.Key.RemoteAddr[0], SizeOf(DWORD));

      // a listening socket has no counters of its own, and the values of the
      // previous row must not leak into this one
      VEntry.BytesSent := 0;
      VEntry.BytesReceived := 0;
      VEntry.HasByteCounters := False;
      if not VEntry.IsListening then begin
        VEntry.HasByteCounters :=
          QueryTcpByteCounters(False, VRow4, VEntry.BytesSent, VEntry.BytesReceived);
      end;
      AddConnectionToList(AList, ACount, ACapacity, VEntry);
    end;
  end else begin
    VRowCount := GetTableRowCount(VData, SizeOf(TMibTcp6RowOwnerPid));
    for I := 0 to VRowCount - 1 do begin
      VRow6 := PMibTcp6RowOwnerPid(GetTableRow(VData, I, SizeOf(TMibTcp6RowOwnerPid)));
      if VRow6.dwOwningPid <> AProcessId then begin
        Continue;
      end;
      VEntry.LocalAddress := Ipv6AddressToStr(@VRow6.ucLocalAddr, VRow6.dwLocalScopeId);
      VEntry.LocalPort := NetworkPortToHostPort(VRow6.dwLocalPort);
      VEntry.RemoteAddress := Ipv6AddressToStr(@VRow6.ucRemoteAddr, VRow6.dwRemoteScopeId);
      VEntry.RemotePort := NetworkPortToHostPort(VRow6.dwRemotePort);
      VEntry.StateText := MibTcpStateToStr(VRow6.dwState);
      VEntry.IsListening := VRow6.dwState = cMibTcpStateListen;

      InitConnectionKey(VEntry.Key, ncpTcp, True);
      VEntry.Key.LocalPort := VEntry.LocalPort;
      VEntry.Key.RemotePort := VEntry.RemotePort;
      VEntry.Key.LocalScopeId := VRow6.dwLocalScopeId;
      VEntry.Key.RemoteScopeId := VRow6.dwRemoteScopeId;
      Move(VRow6.ucLocalAddr[0], VEntry.Key.LocalAddr[0], SizeOf(VEntry.Key.LocalAddr));
      Move(VRow6.ucRemoteAddr[0], VEntry.Key.RemoteAddr[0], SizeOf(VEntry.Key.RemoteAddr));

      VEntry.BytesSent := 0;
      VEntry.BytesReceived := 0;
      VEntry.HasByteCounters := False;
      if not VEntry.IsListening then begin
        // the extended statistics API expects MIB_TCP6ROW, whose layout differs
        // from MIB_TCP6ROW_OWNER_PID
        VRow6Estats.dwState := VRow6.dwState;
        Move(VRow6.ucLocalAddr[0], VRow6Estats.ucLocalAddr[0], SizeOf(VRow6Estats.ucLocalAddr));
        VRow6Estats.dwLocalScopeId := VRow6.dwLocalScopeId;
        VRow6Estats.dwLocalPort := VRow6.dwLocalPort;
        Move(VRow6.ucRemoteAddr[0], VRow6Estats.ucRemoteAddr[0], SizeOf(VRow6Estats.ucRemoteAddr));
        VRow6Estats.dwRemoteScopeId := VRow6.dwRemoteScopeId;
        VRow6Estats.dwRemotePort := VRow6.dwRemotePort;
        VEntry.HasByteCounters :=
          QueryTcpByteCounters(True, @VRow6Estats, VEntry.BytesSent, VEntry.BytesReceived);
      end;
      AddConnectionToList(AList, ACount, ACapacity, VEntry);
    end;
  end;
end;

procedure AppendUdpConnections(
  var AList: TNetworkConnectionInfoArray;
  var ACount: Integer;
  var ACapacity: Integer;
  const AProcessId: DWORD;
  const AIsIPv6: Boolean
);
var
  VData: TBytes;
  VFamily: ULONG;
  VRow4: PMibUdpRowOwnerPid;
  VRow6: PMibUdp6RowOwnerPid;
  VEntry: TNetworkConnectionInfo;
  VRowCount: Integer;
  I: Integer;
begin
  if AIsIPv6 then begin
    VFamily := cAddressFamilyIPv6;
  end else begin
    VFamily := cAddressFamilyIPv4;
  end;

  if not QueryNetworkTable(False, VFamily, cUdpTableOwnerPid, VData) then begin
    Exit;
  end;

  VEntry.Protocol := ncpUdp;
  VEntry.IsIPv6 := AIsIPv6;
  VEntry.RemoteAddress := '';
  VEntry.RemotePort := 0;
  VEntry.StateText := '';
  VEntry.IsListening := False;
  VEntry.BytesSent := 0;
  VEntry.BytesReceived := 0;
  VEntry.HasByteCounters := False; // there are no per-socket byte counters for UDP sockets

  if not AIsIPv6 then begin
    VRowCount := GetTableRowCount(VData, SizeOf(TMibUdpRowOwnerPid));
    for I := 0 to VRowCount - 1 do begin
      VRow4 := PMibUdpRowOwnerPid(GetTableRow(VData, I, SizeOf(TMibUdpRowOwnerPid)));
      if VRow4.dwOwningPid <> AProcessId then begin
        Continue;
      end;
      VEntry.LocalAddress := Ipv4AddressToStr(VRow4.dwLocalAddr);
      VEntry.LocalPort := NetworkPortToHostPort(VRow4.dwLocalPort);
      InitConnectionKey(VEntry.Key, ncpUdp, False);
      VEntry.Key.LocalPort := VEntry.LocalPort;
      Move(VRow4.dwLocalAddr, VEntry.Key.LocalAddr[0], SizeOf(DWORD));
      AddConnectionToList(AList, ACount, ACapacity, VEntry);
    end;
  end else begin
    VRowCount := GetTableRowCount(VData, SizeOf(TMibUdp6RowOwnerPid));
    for I := 0 to VRowCount - 1 do begin
      VRow6 := PMibUdp6RowOwnerPid(GetTableRow(VData, I, SizeOf(TMibUdp6RowOwnerPid)));
      if VRow6.dwOwningPid <> AProcessId then begin
        Continue;
      end;
      VEntry.LocalAddress := Ipv6AddressToStr(@VRow6.ucLocalAddr, VRow6.dwLocalScopeId);
      VEntry.LocalPort := NetworkPortToHostPort(VRow6.dwLocalPort);
      InitConnectionKey(VEntry.Key, ncpUdp, True);
      VEntry.Key.LocalPort := VEntry.LocalPort;
      VEntry.Key.LocalScopeId := VRow6.dwLocalScopeId;
      Move(VRow6.ucLocalAddr[0], VEntry.Key.LocalAddr[0], SizeOf(VEntry.Key.LocalAddr));
      AddConnectionToList(AList, ACount, ACapacity, VEntry);
    end;
  end;
end;

const
  CIphlpApiDllName = 'iphlpapi.dll';
  CNtDllName = 'ntdll.dll';

  // states of the lazy initialization
  cInitStateNotStarted = 0;
  cInitStateInProgress = 1;
  cInitStateDone = 2;

var
  // loaded by the first initialization, released in the finalization section
  GIphlpApiModule: HMODULE = 0;
  GInitState: Integer = cInitStateNotStarted;

// Loads a system DLL without searching for it in the application directory
// and the other places that a library planting attack could use.
function LoadSystemLibrary(const AName: string): HMODULE;
var
  VDir: array [0..MAX_PATH] of Char;
  VLen: UINT;
  VPath: string;
begin
  // preferred way: restrict the search to System32 (Windows 8 and later,
  // Windows Vista/7 with the KB2533623 update)
  Result := LoadLibraryEx(PChar(AName), 0, cLoadLibrarySearchSystem32);
  if Result <> 0 then begin
    Exit;
  end;
  // the older systems do not know the flag (the call fails with
  // ERROR_INVALID_PARAMETER): load the DLL by the full path instead
  VLen := GetSystemDirectory(@VDir[0], Length(VDir));
  if (VLen > 0) and (VLen < UINT(Length(VDir))) then begin
    SetString(VPath, PChar(@VDir[0]), VLen);
    Result := LoadLibrary(PChar(IncludeTrailingPathDelimiter(VPath) + AName));
  end;
end;

procedure ResolveImportedFunctions;
var
  VModule: HMODULE;
begin
  // ntdll.dll is mapped into every process, so no reference is needed
  VModule := GetModuleHandle(CNtDllName);
  if VModule <> 0 then begin
    @GRtlIpv6AddressToStringW := GetProcAddress(VModule, 'RtlIpv6AddressToStringW');
  end;

  VModule := LoadSystemLibrary(CIphlpApiDllName);
  if VModule = 0 then begin
    Exit;
  end;
  GIphlpApiModule := VModule;

  @GGetExtendedTcpTable := GetProcAddress(VModule, 'GetExtendedTcpTable');
  @GGetExtendedUdpTable := GetProcAddress(VModule, 'GetExtendedUdpTable');

  @GGetPerTcpConnectionEStats := GetProcAddress(VModule, 'GetPerTcpConnectionEStats');
  @GSetPerTcpConnectionEStats := GetProcAddress(VModule, 'SetPerTcpConnectionEStats');
  @GGetPerTcp6ConnectionEStats := GetProcAddress(VModule, 'GetPerTcp6ConnectionEStats');
  @GSetPerTcp6ConnectionEStats := GetProcAddress(VModule, 'SetPerTcp6ConnectionEStats');

  // treat the whole TCP_ESTATS API as unavailable if any of the functions is missing
  if not (
    Assigned(GGetPerTcpConnectionEStats) and
    Assigned(GSetPerTcpConnectionEStats) and
    Assigned(GGetPerTcp6ConnectionEStats) and
    Assigned(GSetPerTcp6ConnectionEStats)
  ) then begin
    GGetPerTcpConnectionEStats := nil;
    GSetPerTcpConnectionEStats := nil;
    GGetPerTcp6ConnectionEStats := nil;
    GSetPerTcp6ConnectionEStats := nil;
  end;
end;

procedure ReleaseImportedFunctions;
begin
  GGetExtendedTcpTable := nil;
  GGetExtendedUdpTable := nil;
  GRtlIpv6AddressToStringW := nil;
  GGetPerTcpConnectionEStats := nil;
  GSetPerTcpConnectionEStats := nil;
  GGetPerTcp6ConnectionEStats := nil;
  GSetPerTcp6ConnectionEStats := nil;
  if GIphlpApiModule <> 0 then begin
    FreeLibrary(GIphlpApiModule);
    GIphlpApiModule := 0;
  end;
  GByteCountersStatus := Ord(nbcUnknown);
  GEnableStatsAccessDenied := 0;
  GInitState := cInitStateNotStarted;
end;

// Resolves all the DLL functions used by the unit on demand (the unit has no
// static imports); idempotent, a concurrent caller waits for the winner
procedure InitNetworkConnectionsInfo;
var
  VState: Integer;
begin
  VState := GInitState;
  if VState = cInitStateNotStarted then begin
    VState := InterlockedCompareExchange(GInitState, cInitStateInProgress, cInitStateNotStarted);
    if VState = cInitStateNotStarted then begin
      // this thread won the race and performs the resolution
      try
        ResolveImportedFunctions;
      finally
        // the state is published even on an exception, otherwise the waiting
        // threads would spin forever
        InterlockedExchange(GInitState, cInitStateDone);
      end;
      Exit;
    end;
  end;

  // another thread is resolving the functions right now; wait for it
  while VState = cInitStateInProgress do begin
    Sleep(1);
    VState := GInitState;
  end;
end;

function GetNetworkByteCountersStatus: TNetworkByteCountersStatus;
begin
  InitNetworkConnectionsInfo;
  if not Assigned(GGetPerTcpConnectionEStats) then begin
    Result := nbcNotSupported;
  end else begin
    Result := TNetworkByteCountersStatus(GByteCountersStatus);
  end;
end;

function GetNetworkConnectionsInfo: TNetworkConnectionInfoArray;
var
  VProcessId: DWORD;
  VCount: Integer;
  VCapacity: Integer;
begin
  Result := nil;
  InitNetworkConnectionsInfo;

  VProcessId := GetCurrentProcessId;
  VCount := 0;
  VCapacity := 0;

  AppendTcpConnections(Result, VCount, VCapacity, VProcessId, False);
  AppendTcpConnections(Result, VCount, VCapacity, VProcessId, True);
  AppendUdpConnections(Result, VCount, VCapacity, VProcessId, False);
  AppendUdpConnections(Result, VCount, VCapacity, VProcessId, True);

  // drop the reserved tail: the callers rely on Length() being the item count
  if Length(Result) <> VCount then begin
    SetLength(Result, VCount);
  end;
end;

initialization
  // guard against a wrong layout of TCP_ESTATS_DATA_ROD_v0
  Assert(SizeOf(TTcpEstatsDataRod) = 96);
  // the key is hashed and compared as a block of bytes: it must have no padding
  Assert(SizeOf(TNetworkConnectionKey) = 50);

finalization
  ReleaseImportedFunctions;

end.
