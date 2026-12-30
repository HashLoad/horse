unit Horse.Provider.IOCP;

{$IF DEFINED(FPC)}
  {$MODE DELPHI}{$H+}
{$ENDIF}

interface

{$IFDEF MSWINDOWS}
uses
  {$IF DEFINED(FPC)}
    SysUtils,
    Classes,
    Generics.Collections,
    Windows,
    WinSock2,
    syncobjs,
  {$ELSE}
    System.SysUtils,
    System.Classes,
    System.SyncObjs,
    System.Generics.Collections,
    Winapi.Windows,
    Winapi.WinSock2,
  {$ENDIF}
  Horse.Provider.Abstract,
  Horse.Provider.Config,
  Horse.Request,
  Horse.Response,
  Horse.Provider.RawInterfaces,
  Horse.Provider.RawAdapters,
  Horse.Commons,
  Horse.Proc,
  Horse.Exception.Interrupted,
  Horse.Core,
  Horse.Core.WebSocket,
  Horse.Utils,
  Horse.Provider.Socket.WebSocket;

type
  TIocpConnectionContext = class;

  {$IF DEFINED(FPC)}
    THorseProviderCallback = Horse.Proc.TProc;
  {$ELSE}
    THorseProviderCallback = System.SysUtils.TProc;
  {$ENDIF}

  THeaderSegment = record
    KeyStart: Integer;
    KeyLen: Integer;
    ValueStart: Integer;
    ValueLen: Integer;
  end;

  THeaderSegments = TArray<THeaderSegment>;

  { Parser HTTP incremental e extremamente rápido idêntico ao do Epoll }
  THorseHttpParser = class
  private
    class function FindByte(const ABuffer: TBytes; AStart, AEnd: Integer; AByte: Byte): Integer; static; inline;
    class function FindCRLF(const ABuffer: TBytes; AStart, AEnd: Integer): Integer; static; inline;
    class function CompareBytesCI(const ABuffer: TBytes; AStart, ALen: Integer; const AStr: string): Boolean; static; inline;
    class function GetMethodString(const ABuffer: TBytes; AStart, ALen: Integer): string; static; inline;
    class function ScanChunkedBody(var ABuffer: TBytes; ALength, ABodyOffset: Integer;
      ACompact: Boolean; out ADecodedLength: Int64): Boolean; static;
  public
    class function TryParseRequest(
      const ABuffer: TBytes; 
      ALength: Integer;
      out AMethod: string;
      out APath: string;
      out AQuery: string;
      out AVersion: string;
      out AHeaders: THeaderSegments;
      out ABodyOffset: Integer;
      out AContentLength: Int64;
      out AIsChunked: Boolean
    ): Boolean; static;

    { Fix G — Transfer-Encoding: chunked support. Returns False while the
      terminating zero-size chunk has not arrived yet (read more and retry).
      On True the chunk data has been compacted in place at ABodyOffset,
      ADecodedLength holds the de-chunked body size and ALength is adjusted
      to ABodyOffset + ADecodedLength. }
    class function TryDecodeChunkedBody(var ABuffer: TBytes; var ALength: Integer;
      ABodyOffset: Integer; out ADecodedLength: Int64): Boolean; static;
  end;

  TIocpReadOnlyBytesStream = class(TCustomMemoryStream)
  public
    constructor Create(const ABytes: TBytes; AOffset, ALen: Integer);
  end;

  { Adaptador de requisição que implementa IHorseRawRequest com Lazy Loading }
  TIocpRawRequest = class(TInterfacedObject, IHorseRawRequest)
  private
    FBuffer: TBytes;
    FMethod: string;
    FPath: string;
    FQuery: string;
    FVersion: string;
    FBodyOffset: Integer;
    FContentLength: Int64;
    FHeaders: THeaderSegments;
    FBodyStream: TStream;
    FTempFileName: string;
    FResolvedHeaders: TDictionary<string, string>;
    FClientIP: string;
    FClientPort: Integer;
    procedure EnsureBodyStream;
    function ResolveHeader(const AName: string): string;
  public
    constructor Create(
      const ABuffer: TBytes;
      ABufferLength: Integer;
      const AMethod, APath, AQuery, AVersion: string;
      AHeaders: THeaderSegments;
      ABodyOffset: Integer;
      AContentLength: Int64;
      ABodyStream: TStream;
      const ATempFileName: string;
      const AClientIP: string;
      AClientPort: Integer
    );

    destructor Destroy; override;

    function GetMethod: string;
    function GetProtocolVersion: string;
    function GetURL: string;
    function GetPathInfo: string;
    function GetQueryString: string;
    function GetHost: string;
    function GetRemoteAddr: string;
    function GetServerPort: Integer;
    function GetContentType: string;
    function GetContent: string;
    
    {$IFDEF FPC}
    function GetContentLength: Integer;
    {$ELSE}
      {$IF CompilerVersion >= 32.0}
        function GetContentLength: Int64;
      {$ELSE}
        function GetContentLength: Integer;
      {$ENDIF}
    {$ENDIF}

    function GetFieldByName(const AName: string): string;
    procedure PopulateHeaders(ADest: TStrings);
    procedure PopulateQueryFields(ADest: TStrings);
    procedure PopulateContentFields(ADest: TStrings);
    procedure PopulateCookieFields(ADest: TStrings);
    function ReadBody(var Buffer; Count: Integer): Integer;
    function GetBody: TStream;
  end;

  { The low-level sends of a response. Both return the number of
    bytes the socket accepted, which may be fewer than offered, or SOCKET_ERROR.
    Tests replace them to force partial sends and failures. }
  TIocpSendFunction = function(ASocket: TSocket; const ABuffer; ALength: Integer): Integer;
  TIocpGatherSendFunction = function(ASocket: TSocket; const AHeaderBytes, ABodyBytes: TBytes): Integer;

  { Adaptador de resposta que implementa IHorseRawResponse }
  TIocpRawResponse = class(TInterfacedObject, IHorseRawResponse)
  private
    FContext: TIocpConnectionContext;
    FHeaders: TDictionary<string, string>;
    FHeadersSent: Boolean;
    { Set when the response can no longer be delivered whole: a
      send failed, or bytes arrived after the response was already delimited.
      The connection is then closed through the registry and never re-armed. }
    FDeliveryFailed: Boolean;
    FIsKeepAlive: Boolean;
    FStatusCode: Integer;
    FStatusReason: string;
    { REPEATHDR-1 — non-owning reference to ARes.RepeatHeaders (Set-Cookie et al).
      Emitted directly in PrepareHeaders, bypassing the FHeaders dedup dict.
      nil unless SendResponse assigned it this request (fresh per request). }
    FRepeatHeaders: TStrings;
    function PrepareHeaders: TBytes;
    function SendAll(const AData: TBytes; AOffset, ACount: Integer): Boolean;
    procedure WriteV(const AHeaderBytes, ABodyBytes: TBytes);
    procedure SendHeaders;
    procedure SendStreamResponse(AStream: TStream; AHeadersList: {$IFDEF FPC}TStrings{$ELSE}TDictionary<string, string>{$ENDIF});
    function HasPendingBody(const ARes: THorseResponse): Boolean;
    function HasHeader(const AName: string): Boolean;
    procedure RemoveHeader(const AName: string);
    function StatusForbidsContentLength: Boolean;
    procedure CloseConnection;
    procedure AbandonConnection;
    procedure FinalizeResponse;
  public
    class var SendFunction: TIocpSendFunction;
    class var GatherSendFunction: TIocpGatherSendFunction;

    constructor Create(AContext: TIocpConnectionContext; AIsKeepAlive: Boolean = True);
    destructor Destroy; override;

    procedure SetCustomHeader(const AName, AValue: string);
    procedure SendResponse(const ARes: THorseResponse);
  end;

  { Tipos e estruturas do Winsock2 IOCP }
  TIocpOpType = (ioAccept, ioRead, ioWrite);

  PIocpOverlapped = ^TIocpOverlapped;
  TIocpOverlapped = record
    Overlapped: OVERLAPPED;
    OpType: TIocpOpType;
    Socket: TSocket;
    Buffer: array[0..16383] of Byte;
    BytesTransferred: DWORD;
    Context: Pointer;
  end;

  TAcceptEx = function(sListenSocket, sAcceptSocket: TSocket; lpOutputBuffer: Pointer;
    dwReceiveDataLength, dwLocalAddressLength, dwRemoteAddressLength: DWORD;
    var lpdwBytesReceived: DWORD; lpOverlapped: POverlapped): BOOL; stdcall;

  TGetAcceptExSockaddrs = procedure(lpOutputBuffer: Pointer;
    dwReceiveDataLength, dwLocalAddressLength, dwRemoteAddressLength: DWORD;
    var LocalSockaddr: PSockAddr; var LocalSockaddrLength: Integer;
    var RemoteSockaddr: PSockAddr; var RemoteSockaddrLength: Integer); stdcall;

  { Contexto de Conexão ativa no IOCP (Com campos publicos para performance e compatibilidade var/out) }
  TIocpConnectionContext = class
  public
    Socket: TSocket;
    ReadOverlapped: TIocpOverlapped;
    WriteOverlapped: TIocpOverlapped;
    AcceptOverlapped: TIocpOverlapped;
    Buffer: TBytes;
    BytesReceived: Integer;
    BodyOffset: Integer;
    ContentLength: Int64;
    IsKeepAlive: Boolean;
    Processing: Boolean;
    Closed: Integer;
    RefCount: Integer;
    LastActive: Int64;
    Accepted: Boolean;
    ClientIP: string;
    ClientPort: Integer;

    constructor Create(ASocket: TSocket);
    destructor Destroy; override;
    procedure AddRef;
    procedure Release;
  end;

  { Registro compartilhado por todos os workers que consomem o mesmo IOCP. }
  TIocpConnectionRegistry = class
  private
    FConnections: TList<TIocpConnectionContext>;
    FSync: TCriticalSection;
    FPendingIO: Integer;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Add(AContext: TIocpConnectionContext);
    procedure BeginIO(AContext: TIocpConnectionContext);
    procedure EndIO(AContext: TIocpConnectionContext);
    function HasPendingIO: Boolean;
    procedure Close(AContext: TIocpConnectionContext);
    procedure CloseAll;
    function Count: Integer;
    procedure CollectExpired(AExpired: TList<TIocpConnectionContext>; const ANow: Int64);
  end;

  { Thread worker que consome o Completion Port do Windows }
  THorseIocpWorker = class(TThread)
  private
    FListenSocket: TSocket;
    FIocpHandle: THandle;
    FRunning: Boolean;
    FRegistry: TIocpConnectionRegistry;
    FChecksTimeouts: Boolean;
    procedure ProcessClientRead(AContext: TIocpConnectionContext; ABytesTransferred: DWORD);
    procedure ProcessClientWrite(AContext: TIocpConnectionContext; ABytesTransferred: DWORD);
    procedure CloseConnection(AContext: TIocpConnectionContext);
    procedure CheckTimeouts;
    procedure PostAccept;
    procedure PostRead(AContext: TIocpConnectionContext);
  protected
    procedure Execute; override;
  public
    constructor Create(AListenSocket: TSocket; AIocpHandle: THandle;
      ARegistry: TIocpConnectionRegistry; AChecksTimeouts: Boolean);
    destructor Destroy; override;
    procedure TerminateWorker;
  end;

  { Classe Provider concreta do Horse para Windows baseada em IOCP }
  THorseProviderIOCP = class(THorseProviderAbstract)
  private
    class var FPort: Integer;
    class var FHost: string;
    class var FRunning: Boolean;
    class var FListenSocket: TSocket;
    class var FIocpHandle: THandle;
    class var FWorkers: TObjectList<THorseIocpWorker>;
    class var FRegistry: TIocpConnectionRegistry;
    { Set by a successful WSAStartup, so that a failed or
      repeated stop never calls WSACleanup without its matching startup. }
    class var FWinsockStarted: Boolean;
    { 1 from the moment a Listen is accepted until its thread
      has run DoOnStopListen and returns, failure included. Taken atomically,
      so that one Listen cycle runs at a time. }
    class var FListenCycle: Integer;
    { Set as the last step of releasing the listen resources;
      the Listen thread waits on it, so that its cycle ends only after the
      release is over. }
    class var FStopSignal: TEvent;
    { Serializes opening and releasing the listen resources,
      so that a release never runs over the resources of the next cycle. The release waits for the workers
      while it holds this lock, so nothing that runs on a worker may take it. }
    class var FLifecycleLock: TCriticalSection;
    { Guards only the port and host a cycle takes, and is never
      held while waiting, so that a refused Listen fails at once even while a
      stop is still releasing. }
    class var FAddressLock: TCriticalSection;

    class procedure SetPort(const AValue: Integer); static;
    class procedure SetHost(const AValue: string); static;
    class function GetPort: Integer; static;
    class function GetHost: string; static;
    class function GetDefaultPort: Integer; static;
    class function GetDefaultHost: string; static;

    class procedure InternalListen;
    class procedure InternalStopListen;
    class procedure OpenListenResources;
    class procedure CloseListenResources;
    class procedure ReleaseListenResources;
    class procedure EnterListenCycle;
    class procedure ReadAddress(out APort: Integer; out AHost: string);
    class procedure LeaveListenCycle;
    class function CreateListenSocket(const APort: Integer; const AHost: string): TSocket; static;
    class procedure InternalListenLoop; static;
    class procedure PostReadConnection(AContext: TIocpConnectionContext); static;
  public
    class property Host: string read GetHost write SetHost;
    class property Port: Integer read GetPort write SetPort;
    class procedure Listen; overload; override;
    class procedure Listen(const APort: Integer; const AHost: string = '0.0.0.0'; const ACallbackListen: Horse.Proc.TProc = nil; const ACallbackStopListen: Horse.Proc.TProc = nil); reintroduce; overload; static;
    class procedure Listen(const APort: Integer; const ACallbackListen: Horse.Proc.TProc; const ACallbackStopListen: Horse.Proc.TProc = nil); reintroduce; overload; static;
    class procedure Listen(const AHost: string; const ACallbackListen: Horse.Proc.TProc = nil; const ACallbackStopListen: Horse.Proc.TProc = nil); reintroduce; overload; static;
    class procedure Listen(const ACallbackListen: Horse.Proc.TProc; const ACallbackStopListen: Horse.Proc.TProc = nil); reintroduce; overload; static;
    class procedure ListenWithConfig(const APort: Integer; const AConfig: THorseCrossSocketConfig); override;
    class function GetActivePort: Integer; override;
    class procedure StopListen; override;
    class procedure StopListenGraceful(const ATimeoutMS: Integer = 5000); override;
    class function IsRunning: Boolean;
    { Connection contexts held by the registry, pending accepts
      included. Lets tests check that closed connections leave it. }
    class function ConnectionCount: Integer; static;

    class constructor CreateClass;
    class destructor DestroyClass;
  end;

  THorseProvider = class(THorseProviderIOCP);

  TWorkItemData = record
    Req: THorseRequest;
    Res: THorseResponse;
    RawRes: TIocpRawResponse;
    {$IFNDEF FPC}
      WebRequest: TInterfacedWebRequest;
    {$ENDIF}
  end;

  PWorkItemData = ^TWorkItemData;

  function QueueUserWorkItem(Func: Pointer; Context: Pointer; Flags: ULONG): BOOL; stdcall; external kernel32 name 'QueueUserWorkItem';

const
  WT_EXECUTEDEFAULT = $00000000;
  SO_UPDATE_ACCEPT_CONTEXT = $700B;

{$ENDIF}

implementation

{$IFNDEF FPC}
  {$IF CompilerVersion < 31.0}
    function GetTickCount64: UInt64; stdcall; external 'kernel32.dll' name 'GetTickCount64';
  {$IFEND}
{$ENDIF}

{$IFDEF MSWINDOWS}

var
  fnAcceptEx: TAcceptEx = nil;
  fnGetAcceptExSockaddrs: TGetAcceptExSockaddrs = nil;

const
  { The value winsock2.h gives SO_EXCLUSIVEADDRUSE, declared
    here so that the provider does not depend on the WinSock2 unit of each
    compiler declaring it. On Windows, SO_REUSEADDR lets a second socket bind
    a port that another one is already listening on. }
  IOCP_SO_EXCLUSIVEADDRUSE = Integer(not SO_REUSEADDR);

  LISTEN_PORT_IN_USE = 'Não foi possível escutar na porta %s: ela já está em uso por outro processo. ' +
    'Encerre o outro processo ou configure outra porta. (código %s)';
  LISTEN_PORT_DENIED = 'Não foi possível escutar na porta %s: o Windows não permite o uso dela, porque está ' +
    'reservada pelo sistema ou em uso exclusivo por outro processo. Configure outra porta. (código %s)';
  LISTEN_FAILED = 'Não foi possível escutar na porta %s. (código %s)';
  LISTEN_SOCKET_FAILED = 'Não foi possível criar o socket de escuta da porta %s. (código %s)';
  LISTEN_ALREADY_RUNNING = 'O servidor já está escutando na porta %s. Pare o servidor antes de escutar de novo.';

{ <host>:<port>, or the port alone when every interface is
  listened on. }
function ListenAddress(const AHost: string; const APort: Integer): string;
begin
  if (AHost = '') or (AHost = '0.0.0.0') then
    Result := IntToStr(APort)
  else
    Result := AHost + ':' + IntToStr(APort);
end;

function ListenErrorCode(const ACode: Integer): string;
begin
  Result := Format('%d: %s', [ACode, SysErrorMessage(ACode)]);
end;

function ListenError(const AMessage, AAddress: string; const ACode: Integer): Exception;
begin
  Result := Exception.Create(Format(AMessage, [AAddress, ListenErrorCode(ACode)]));
end;

function BindError(const AAddress: string; const ACode: Integer): Exception;
begin
  case ACode of
    WSAEADDRINUSE:
      Result := ListenError(LISTEN_PORT_IN_USE, AAddress, ACode);
    WSAEACCES:
      Result := ListenError(LISTEN_PORT_DENIED, AAddress, ACode);
  else
    Result := ListenError(LISTEN_FAILED, AAddress, ACode);
  end;
end;

function GetWSAExtensionPointer(ASocket: TSocket; const AGUID: TGUID; out APointer: Pointer): Boolean;
var
  dwBytes: DWORD;
  LGuid: TGUID;
begin
  LGuid := AGUID;
  APointer := nil;
  Result := WSAIoctl(ASocket, SIO_GET_EXTENSION_FUNCTION_POINTER, @LGuid, SizeOf(LGuid),
    @APointer, SizeOf(APointer), {$IFDEF FPC}@{$ENDIF}dwBytes, nil, nil) <> SOCKET_ERROR;
end;

{ THorseHttpParser }

class function THorseHttpParser.FindByte(const ABuffer: TBytes; AStart, AEnd: Integer; AByte: Byte): Integer;
var
  I: Integer;
begin
  for I := AStart to AEnd - 1 do
    if ABuffer[I] = AByte then
      Exit(I);
  Result := -1;
end;

class function THorseHttpParser.FindCRLF(const ABuffer: TBytes; AStart, AEnd: Integer): Integer;
var
  I: Integer;
begin
  for I := AStart to AEnd - 2 do
    if (ABuffer[I] = 13) and (ABuffer[I + 1] = 10) then
      Exit(I);
  Result := -1;
end;

class function THorseHttpParser.CompareBytesCI(const ABuffer: TBytes; AStart, ALen: Integer; const AStr: string): Boolean;
var
  I: Integer;
  B: Byte;
begin
  if ALen <> Length(AStr) then Exit(False);
  for I := 0 to ALen - 1 do
  begin
    B := ABuffer[AStart + I];
    if (B >= 65) and (B <= 90) then B := B + 32;
    if Char(B) <> LowerCase(AStr[I + 1]){$IFNDEF FPC}[1]{$ENDIF} then
      Exit(False);
  end;
  Result := True;
end;

class function THorseHttpParser.GetMethodString(const ABuffer: TBytes; AStart, ALen: Integer): string;
begin
  SetString(Result, PAnsiChar(@ABuffer[AStart]), ALen);
end;

class function THorseHttpParser.TryParseRequest(
  const ABuffer: TBytes; 
  ALength: Integer;
  out AMethod: string;
  out APath: string;
  out AQuery: string;
  out AVersion: string;
  out AHeaders: THeaderSegments;
  out ABodyOffset: Integer;
  out AContentLength: Int64;
  out AIsChunked: Boolean
): Boolean;
var
  LHeaderEnd, LLineStart, LLineEnd, LSpace1, LSpace2, LColon, I: Integer;
  LMethodLen, LPathLen, LVersionLen: Integer;
  LRawPath, LRawQuery: string;
  LHasContentLength: Boolean;
begin
  Result := False;
  ABodyOffset := -1;
  AContentLength := 0;
  AIsChunked := False;
  AHeaders := nil;

  // Encontra o fim dos cabeçalhos (\r\n\r\n)
  LHeaderEnd := -1;
  for I := 0 to ALength - 4 do
  begin
    if (ABuffer[I] = 13) and (ABuffer[I + 1] = 10) and (ABuffer[I + 2] = 13) and (ABuffer[I + 3] = 10) then
    begin
      LHeaderEnd := I;
      ABodyOffset := I + 4;
      Break;
    end;
  end;

  if LHeaderEnd = -1 then
    Exit;

  // 1. Parse da Request Line
  LLineEnd := FindCRLF(ABuffer, 0, LHeaderEnd);
  if LLineEnd = -1 then
    Exit;

  LSpace1 := FindByte(ABuffer, 0, LLineEnd, 32);
  if LSpace1 = -1 then
    Exit;

  LSpace2 := FindByte(ABuffer, LSpace1 + 1, LLineEnd, 32);
  if LSpace2 = -1 then
    Exit;

  LMethodLen := LSpace1;
  LPathLen := LSpace2 - LSpace1 - 1;
  LVersionLen := LLineEnd - LSpace2 - 1;

  AMethod := GetMethodString(ABuffer, 0, LMethodLen);
  LRawPath := GetMethodString(ABuffer, LSpace1 + 1, LPathLen);
  AVersion := GetMethodString(ABuffer, LSpace2 + 1, LVersionLen);

  // Divide Path e Query String
  I := Pos('?', LRawPath);
  if I > 0 then
  begin
    APath := Copy(LRawPath, 1, I - 1);
    AQuery := Copy(LRawPath, I + 1, Length(LRawPath));
  end
  else
  begin
    APath := LRawPath;
    AQuery := '';
  end;

  // 2. Parse dos Headers
  LLineStart := LLineEnd + 2;
  LHasContentLength := False;

  while LLineStart < LHeaderEnd do
  begin
    LLineEnd := FindCRLF(ABuffer, LLineStart, LHeaderEnd);
    if LLineEnd = -1 then
      LLineEnd := LHeaderEnd;

    LColon := FindByte(ABuffer, LLineStart, LLineEnd, 58); // ':'
    if LColon <> -1 then
    begin
      SetLength(AHeaders, Length(AHeaders) + 1);
      AHeaders[High(AHeaders)].KeyStart := LLineStart;
      AHeaders[High(AHeaders)].KeyLen := LColon - LLineStart;
      
      // Trim espaços após os dois pontos
      I := LColon + 1;
      while (I < LLineEnd) and (ABuffer[I] = 32) do
        Inc(I);
      
      AHeaders[High(AHeaders)].ValueStart := I;
      AHeaders[High(AHeaders)].ValueLen := LLineEnd - I;

      // Verifica se é Content-Length
      if CompareBytesCI(ABuffer, AHeaders[High(AHeaders)].KeyStart, AHeaders[High(AHeaders)].KeyLen, 'content-length') then
      begin
        LRawQuery := GetMethodString(ABuffer, AHeaders[High(AHeaders)].ValueStart, AHeaders[High(AHeaders)].ValueLen);
        TryStrToInt64(LRawQuery, AContentLength);
        LHasContentLength := True;
      end
      { Fix G (re-derived onto merged 2026-07-17, upstream-PR candidate) —
        Transfer-Encoding: chunked request body (no Content-Length; framed by
        chunk-size lines, terminated by a zero-size chunk). TCrossHttpClient sends
        multipart uploads this way; merged IOCP only knew Content-Length, so it
        dispatched with an empty body and left the chunk bytes to poison the next
        keep-alive request (test 13 cascade on the pooling client). }
      else if CompareBytesCI(ABuffer, AHeaders[High(AHeaders)].KeyStart, AHeaders[High(AHeaders)].KeyLen, 'transfer-encoding') then
      begin
        LRawQuery := GetMethodString(ABuffer, AHeaders[High(AHeaders)].ValueStart, AHeaders[High(AHeaders)].ValueLen);
        if Pos('chunked', LowerCase(LRawQuery)) > 0 then
          AIsChunked := True;
      end;
    end;

    LLineStart := LLineEnd + 2;
  end;

  Result := True;
end;

class function THorseHttpParser.ScanChunkedBody(var ABuffer: TBytes;
  ALength, ABodyOffset: Integer; ACompact: Boolean;
  out ADecodedLength: Int64): Boolean;
var
  LSrc, LDst, LLineEnd, I, LDigit: Integer;
  LChunkSize: Int64;
  LB: Byte;
begin
  Result := False;
  ADecodedLength := 0;
  LSrc := ABodyOffset;
  LDst := ABodyOffset;

  while True do
  begin
    { chunk-size line: hex digits, optional ';extensions', terminated by CRLF }
    LLineEnd := FindCRLF(ABuffer, LSrc, ALength);
    if LLineEnd = -1 then
      Exit;   { size line not complete yet }

    LChunkSize := 0;
    I := LSrc;
    while I < LLineEnd do
    begin
      LB := ABuffer[I];
      if (LB >= 48) and (LB <= 57) then        { '0'..'9' }
        LDigit := LB - 48
      else if (LB >= 97) and (LB <= 102) then  { 'a'..'f' }
        LDigit := LB - 87
      else if (LB >= 65) and (LB <= 70) then   { 'A'..'F' }
        LDigit := LB - 55
      else
        Break;                                 { ';' extension or garbage }
      LChunkSize := (LChunkSize * 16) + LDigit;
      if LChunkSize > $7FFFFFFF then Exit;     { insane size — treat as incomplete }
      Inc(I);
    end;

    if I = LSrc then
      Exit;        { no hex digit at all — malformed }

    LSrc := LLineEnd + 2;

    if LChunkSize = 0 then
    begin
      { zero-size chunk: optional trailer header lines, then a final CRLF }
      while True do
      begin
        LLineEnd := FindCRLF(ABuffer, LSrc, ALength);
        if LLineEnd = -1 then Exit;   { trailer section not complete yet }
        if LLineEnd = LSrc then       { empty line — end of chunked body }
        begin
          ADecodedLength := LDst - ABodyOffset;
          Result := True;
          Exit;
        end;
        LSrc := LLineEnd + 2;         { skip trailer header line }
      end;
    end;

    { chunk data plus its trailing CRLF must be fully present }
    if LSrc + LChunkSize + 2 > ALength then Exit;
    if ACompact and (LDst <> LSrc) then
      Move(ABuffer[LSrc], ABuffer[LDst], LChunkSize);
    LDst := LDst + Integer(LChunkSize);
    LSrc := LSrc + Integer(LChunkSize) + 2;
  end;
end;

class function THorseHttpParser.TryDecodeChunkedBody(var ABuffer: TBytes;
  var ALength: Integer; ABodyOffset: Integer;
  out ADecodedLength: Int64): Boolean;
begin
  { pass 1 — scan only: verify the terminating zero-size chunk has arrived.
    No mutation happens, so an incomplete body can safely be re-scanned
    after the next read completion delivers more bytes. }
  Result := ScanChunkedBody(ABuffer, ALength, ABodyOffset, False, ADecodedLength);
  if not Result then
    Exit;

  { pass 2 — compact the chunk data in place over the chunk framing.
    LDst only ever trails LSrc, so the forward Move is safe. }
  ScanChunkedBody(ABuffer, ALength, ABodyOffset, True, ADecodedLength);
  ALength := ABodyOffset + Integer(ADecodedLength);
end;

{ TIocpReadOnlyBytesStream }

constructor TIocpReadOnlyBytesStream.Create(const ABytes: TBytes; AOffset, ALen: Integer);
begin
  inherited Create;
  SetPointer(Pointer(PByte(ABytes) + AOffset), ALen);
end;

{ TIocpRawRequest }

constructor TIocpRawRequest.Create(
  const ABuffer: TBytes;
  ABufferLength: Integer;
  const AMethod, APath, AQuery, AVersion: string;
  AHeaders: THeaderSegments;
  ABodyOffset: Integer;
  AContentLength: Int64;
  ABodyStream: TStream;
  const ATempFileName: string;
  const AClientIP: string;
  AClientPort: Integer
);
begin
  inherited Create;
  SetLength(FBuffer, ABufferLength);
  if ABufferLength > 0 then
    Move(ABuffer[0], FBuffer[0], ABufferLength);
  FMethod := AMethod;
  FPath := APath;
  FQuery := AQuery;
  FVersion := AVersion;
  FHeaders := AHeaders;
  FBodyOffset := ABodyOffset;
  FContentLength := AContentLength;
  FBodyStream := ABodyStream;
  FTempFileName := ATempFileName;
  FClientIP := AClientIP;
  FClientPort := AClientPort;
  FResolvedHeaders := TDictionary<string, string>.Create;
end;

destructor TIocpRawRequest.Destroy;
begin
  FResolvedHeaders.Free;
  if Assigned(FBodyStream) then
    FBodyStream.Free;
  if (FTempFileName <> '') and {$IFNDEF FPC}System.{$ENDIF}SysUtils.FileExists(FTempFileName) then
    {$IFNDEF FPC}System.{$ENDIF}SysUtils.DeleteFile(FTempFileName);
  inherited;
end;

procedure TIocpRawRequest.EnsureBodyStream;
begin
  if not Assigned(FBodyStream) then
  begin
    if (FBodyOffset >= 0) and (FContentLength > 0) then
      FBodyStream := TIocpReadOnlyBytesStream.Create(FBuffer, FBodyOffset, FContentLength)
    else
      FBodyStream := TIocpReadOnlyBytesStream.Create(nil, 0, 0);
  end;
end;

function TIocpRawRequest.ResolveHeader(const AName: string): string;
var
  I: Integer;
  Seg: THeaderSegment;
  LLowerName: string;
begin
  LLowerName := LowerCase(AName);
  if FResolvedHeaders.TryGetValue(LLowerName, Result) then
    Exit;

  for I := 0 to Length(FHeaders) - 1 do
  begin
    Seg := FHeaders[I];
    if THorseHttpParser.CompareBytesCI(FBuffer, Seg.KeyStart, Seg.KeyLen, LLowerName) then
    begin
      Result := Trim(TEncoding.UTF8.GetString(FBuffer, Seg.ValueStart, Seg.ValueLen));
      FResolvedHeaders.Add(LLowerName, Result);
      Exit;
    end;
  end;

  Result := '';
  FResolvedHeaders.Add(LLowerName, '');
end;

function TIocpRawRequest.GetMethod: string;
begin
  Result := FMethod;
end;

function TIocpRawRequest.GetProtocolVersion: string;
begin
  Result := FVersion;
end;

function TIocpRawRequest.GetURL: string;
begin
  if FQuery <> '' then
    Result := FPath + '?' + FQuery
  else
    Result := FPath;
end;

function TIocpRawRequest.GetPathInfo: string;
begin
  Result := FPath;
end;

function TIocpRawRequest.GetQueryString: string;
begin
  Result := FQuery;
end;

function TIocpRawRequest.GetHost: string;
begin
  Result := ResolveHeader('host');
end;

function TIocpRawRequest.GetRemoteAddr: string;
begin
  Result := FClientIP;
end;

function TIocpRawRequest.GetServerPort: Integer;
begin
  Result := THorseProviderIOCP.Port;
end;

function TIocpRawRequest.GetContentType: string;
begin
  Result := ResolveHeader('content-type');
end;

function TIocpRawRequest.GetContent: string;
var
  LBytes: TBytes;
begin
  EnsureBodyStream;
  if FBodyStream.Size = 0 then
    Exit('');
  SetLength(LBytes, FBodyStream.Size);
  FBodyStream.Position := 0;
  FBodyStream.ReadBuffer(LBytes[0], FBodyStream.Size);
  Result := TEncoding.UTF8.GetString(LBytes);
end;

{$IFDEF FPC}
function TIocpRawRequest.GetContentLength: Integer;
begin
  Result := FContentLength;
end;
{$ELSE}
  {$IF CompilerVersion >= 32.0}
  function TIocpRawRequest.GetContentLength: Int64;
  begin
    Result := FContentLength;
  end;
  {$ELSE}
  function TIocpRawRequest.GetContentLength: Integer;
  begin
    Result := FContentLength;
  end;
  {$ENDIF}
{$ENDIF}

function TIocpRawRequest.GetFieldByName(const AName: string): string;
begin
  Result := ResolveHeader(AName);
end;

procedure TIocpRawRequest.PopulateHeaders(ADest: TStrings);
var
  I: Integer;
  Seg: THeaderSegment;
  K, V: AnsiString;
begin
  for I := 0 to Length(FHeaders) - 1 do
  begin
    Seg := FHeaders[I];
    SetString(K, PAnsiChar(@FBuffer[Seg.KeyStart]), Seg.KeyLen);
    SetString(V, PAnsiChar(@FBuffer[Seg.ValueStart]), Seg.ValueLen);
    ADest.Add(string(Trim(K)) + ADest.NameValueSeparator + string(Trim(V)));
  end;
end;

procedure TIocpRawRequest.PopulateQueryFields(ADest: TStrings);
var
  LQuery: string;
  I, LStart, LLen, LEqPos: Integer;
  LName, LValue: string;
begin
  LQuery := GetQueryString;
  if LQuery = '' then Exit;
  if LQuery.StartsWith('?') then
    LQuery := LQuery.Substring(1);

  LStart := 1;
  LLen := Length(LQuery);
  for I := 1 to LLen do
  begin
    if (LQuery[I] = '&') or (I = LLen) then
    begin
      LEqPos := Pos('=', LQuery, LStart);
      if (LEqPos > 0) and (LEqPos < I) then
      begin
        LName := Copy(LQuery, LStart, LEqPos - LStart);
        LValue := Copy(LQuery, LEqPos + 1, I - LEqPos - 1);
        ADest.Add(LName + '=' + LValue);
      end;
      LStart := I + 1;
    end;
  end;
end;

procedure TIocpRawRequest.PopulateContentFields(ADest: TStrings);
var
  LBody: string;
  I, LStart, LLen, LEqPos: Integer;
  LName, LValue: string;
begin
  if not SameText(Copy(GetContentType, 1,
    Length('application/x-www-form-urlencoded')),
    'application/x-www-form-urlencoded') then
    Exit;

  LBody := GetContent;
  if LBody = '' then
    Exit;

  LStart := 1;
  LLen := Length(LBody);
  while LStart <= LLen do
  begin
    I := LStart;
    LEqPos := 0;
    while (I <= LLen) and (LBody[I] <> '&') do
    begin
      if (LBody[I] = '=') and (LEqPos = 0) then
        LEqPos := I;
      Inc(I);
    end;
    if LEqPos > 0 then
    begin
      LName := DecodeParam(Copy(LBody, LStart, LEqPos - LStart));
      LValue := DecodeParam(Copy(LBody, LEqPos + 1, I - LEqPos - 1));
      ADest.Add(LName + '=' + LValue);
    end;
    LStart := I + 1;
  end;
end;

procedure TIocpRawRequest.PopulateCookieFields(ADest: TStrings);
var
  LCookies: string;
  I, LStart, LLen, LEqPos: Integer;
  LName, LValue, LPart: string;
begin
  LCookies := GetFieldByName('Cookie');
  if LCookies = '' then
    Exit;

  LStart := 1;
  LLen := Length(LCookies);
  for I := 1 to LLen do
  begin
    if (LCookies[I] = ';') or (I = LLen) then
    begin
      { #11 (2026-07-17, upstream-PR candidate) — the FINAL segment (I = LLen,
        no trailing ';') must INCLUDE position I, so its length is I-LStart+1.
        The old unconditional `I - LStart` was correct only for the ';'-delimited
        case (which excludes the ';'); on the last cookie it dropped the final
        character (test 11: `session=abc123` -> `abc12`). A trailing ';' still
        takes the exclude path and yields an empty segment (skipped by Pos). }
      if LCookies[I] = ';' then
        LPart := Copy(LCookies, LStart, I - LStart).Trim
      else
        LPart := Copy(LCookies, LStart, I - LStart + 1).Trim;
      LEqPos := Pos('=', LPart);
      if LEqPos > 0 then
      begin
        LName := Copy(LPart, 1, LEqPos - 1).Trim;
        LValue := Copy(LPart, LEqPos + 1, Length(LPart) - LEqPos).Trim;
        ADest.Add(LName + '=' + LValue);
      end;
      LStart := I + 1;
    end;
  end;
end;

function TIocpRawRequest.ReadBody(var Buffer; Count: Integer): Integer;
begin
  EnsureBodyStream;
  Result := FBodyStream.Read(Buffer, Count);
end;

function TIocpRawRequest.GetBody: TStream;
begin
  EnsureBodyStream;
  Result := FBodyStream;
end;

{ TIocpRawResponse }

constructor TIocpRawResponse.Create(AContext: TIocpConnectionContext; AIsKeepAlive: Boolean);
begin
  inherited Create;
  FContext := AContext;
  FHeaders := TDictionary<string, string>.Create;
  FHeadersSent := False;
  FIsKeepAlive := AIsKeepAlive;
  FStatusCode := 200;
  FStatusReason := 'OK';
end;

destructor TIocpRawResponse.Destroy;
begin
  FHeaders.Free;
  inherited;
end;

procedure TIocpRawResponse.SetCustomHeader(const AName, AValue: string);
begin
  FHeaders.AddOrSetValue(AName, AValue);
end;

function TIocpRawResponse.PrepareHeaders: TBytes;
var
  LBuilder: TStringBuilder;
  LPair: TPair<string, string>;
  LHeaderStr: string;
  LRepeatIdx: Integer;  { REPEATHDR-1 }
begin
  LBuilder := TStringBuilder.Create;
  try
    LBuilder.Append('HTTP/1.1 ').Append(FStatusCode).Append(' ').Append(FStatusReason).Append(#13#10);
    
    if not FHeaders.ContainsKey('Content-Type') then
      LBuilder.Append('Content-Type: text/plain; charset=utf-8'#13#10);
      
    if not FHeaders.ContainsKey('Date') then
      LBuilder.Append('Date: ').Append(FormatDateTime('ddd, dd mmm yyyy hh:nn:ss" GMT"', {$IFNDEF FPC}System.{$ENDIF}SysUtils.Now)).Append(#13#10);

    if not FHeaders.ContainsKey('Server') then
      LBuilder.Append('Server: Horse IOCP Server/1.0'#13#10);

    if FIsKeepAlive then
      LBuilder.Append('Connection: keep-alive'#13#10)
    else
      LBuilder.Append('Connection: close'#13#10);

    for LPair in FHeaders do
      LBuilder.Append(LPair.Key).Append(': ').Append(LPair.Value).Append(#13#10);

    { REPEATHDR-1 — emit duplicate-preserving headers (Set-Cookie) verbatim,
      one wire line each, bypassing the FHeaders dict that would collapse them. }
    if FRepeatHeaders <> nil then
      for LRepeatIdx := 0 to FRepeatHeaders.Count - 1 do
        LBuilder.Append(FRepeatHeaders.Names[LRepeatIdx]).Append(': ')
          .Append(FRepeatHeaders.ValueFromIndex[LRepeatIdx]).Append(#13#10);

    LBuilder.Append(#13#10);
    LHeaderStr := LBuilder.ToString;
  finally
    LBuilder.Free;
  end;

  Result := TEncoding.UTF8.GetBytes(LHeaderStr);
end;

{ The socket is blocking, so send and WSASend usually take every
  byte offered; the API still allows a partial count, so every caller loops
  through SendAll. }
function IocpWinsockSend(ASocket: TSocket; const ABuffer; ALength: Integer): Integer;
begin
  Result := send(ASocket, ABuffer, ALength, 0);
end;

function IocpWinsockGatherSend(ASocket: TSocket; const AHeaderBytes, ABodyBytes: TBytes): Integer;
var
  LBufs: array[0..1] of {$IFDEF FPC}WSABUF{$ELSE}TWSABUF{$ENDIF};
  LBufCount: DWORD;
  LBytesSent: DWORD;
  LFlags: DWORD;
begin
  LBufCount := 0;

  if Length(AHeaderBytes) > 0 then
  begin
    LBufs[LBufCount].buf := PAnsiChar(@AHeaderBytes[0]);
    LBufs[LBufCount].len := Length(AHeaderBytes);
    Inc(LBufCount);
  end;

  if Length(ABodyBytes) > 0 then
  begin
    LBufs[LBufCount].buf := PAnsiChar(@ABodyBytes[0]);
    LBufs[LBufCount].len := Length(ABodyBytes);
    Inc(LBufCount);
  end;

  if LBufCount = 0 then
    Exit(0);

  LFlags := 0;
  LBytesSent := 0;
  if WSASend(ASocket, @LBufs[0], LBufCount, LBytesSent, LFlags, nil, nil) = SOCKET_ERROR then
    Result := SOCKET_ERROR
  else
    Result := Integer(LBytesSent);
end;

{ Sends AData[AOffset..AOffset + ACount - 1] until every byte is
  out. On a failure the connection is abandoned and the result is False. }
function TIocpRawResponse.SendAll(const AData: TBytes; AOffset, ACount: Integer): Boolean;
var
  LSocket: TSocket;
  LSent: Integer;
begin
  while (not FDeliveryFailed) and (ACount > 0) do
  begin
    LSocket := FContext.Socket;
    if LSocket = INVALID_SOCKET then
      LSent := SOCKET_ERROR
    else
      LSent := SendFunction(LSocket, AData[AOffset], ACount);
    if LSent <= 0 then
      AbandonConnection
    else
    begin
      Inc(AOffset, LSent);
      Dec(ACount, LSent);
    end;
  end;
  Result := not FDeliveryFailed;
end;

procedure TIocpRawResponse.WriteV(const AHeaderBytes, ABodyBytes: TBytes);
var
  LSocket: TSocket;
  LSent: Integer;
  LHeaderLength: Integer;
begin
  FHeadersSent := True;
  if FDeliveryFailed then
    Exit;

  LSocket := FContext.Socket;
  if LSocket = INVALID_SOCKET then
    LSent := SOCKET_ERROR
  else
    LSent := GatherSendFunction(LSocket, AHeaderBytes, ABodyBytes);
  if LSent < 0 then
  begin
    AbandonConnection;
    Exit;
  end;

  { A partial gather send leaves the rest of the header, the body or both. }
  LHeaderLength := Length(AHeaderBytes);
  if LSent < LHeaderLength then
  begin
    if SendAll(AHeaderBytes, LSent, LHeaderLength - LSent) then
      SendAll(ABodyBytes, 0, Length(ABodyBytes));
  end
  else
    SendAll(ABodyBytes, LSent - LHeaderLength, Length(ABodyBytes) - (LSent - LHeaderLength));
end;

procedure TIocpRawResponse.SendHeaders;
var
  LHeaderBytes: TBytes;
begin
  if FHeadersSent then
    Exit;
  LHeaderBytes := PrepareHeaders;
  FHeadersSent := True;
  SendAll(LHeaderBytes, 0, Length(LHeaderBytes));
end;

procedure TIocpRawResponse.SendStreamResponse(AStream: TStream; AHeadersList: {$IFDEF FPC}TStrings{$ELSE}TDictionary<string, string>{$ENDIF});
var
  LStreamSize: Int64;
  LChunkBuf: TBytes{$IFDEF FPC} = nil{$ENDIF};
  LReadCount: Integer;
  LPair: TPair<string, string>;
begin
  if AHeadersList <> nil then
  begin
    {$IFDEF FPC}
    for LReadCount := 0 to AHeadersList.Count - 1 do
      FHeaders.AddOrSetValue(AHeadersList.Names[LReadCount], AHeadersList.ValueFromIndex[LReadCount]);
    {$ELSE}
    for LPair in AHeadersList do
      FHeaders.AddOrSetValue(LPair.Key, LPair.Value);
    {$ENDIF}
  end;

  { An empty stream still needs Content-Length: 0, or a keep-alive
    client cannot tell where the response ends. A length or a transfer coding
    the handler set is kept, and 204/304 carry no Content-Length (RFC 9110). }
  LStreamSize := AStream.Size - AStream.Position;
  if StatusForbidsContentLength then
    RemoveHeader('Content-Length')
  else if not (HasHeader('Content-Length') or HasHeader('Transfer-Encoding')) then
    FHeaders.AddOrSetValue('Content-Length', IntToStr(LStreamSize));

  SendHeaders;

  SetLength(LChunkBuf, 16384);
  while True do
  begin
    LReadCount := AStream.Read(LChunkBuf[0], Length(LChunkBuf));
    if LReadCount <= 0 then
      Break;
    if not SendAll(LChunkBuf, 0, LReadCount) then
      Break;
  end;
  FinalizeResponse;
end;

function TIocpRawResponse.HasHeader(const AName: string): Boolean;
var
  LKey: string;
begin
  for LKey in FHeaders.Keys do
    if SameText(LKey, AName) then
      Exit(True);
  Result := False;
end;

procedure TIocpRawResponse.RemoveHeader(const AName: string);
var
  LKey: string;
begin
  for LKey in FHeaders.Keys.ToArray do
    if SameText(LKey, AName) then
      FHeaders.Remove(LKey);
end;

function TIocpRawResponse.StatusForbidsContentLength: Boolean;
begin
  Result := (FStatusCode = 204) or (FStatusCode = 304);
end;

function TIocpRawResponse.HasPendingBody(const ARes: THorseResponse): Boolean;
begin
  { The same sources SendResponse reads; on FPC the router's Send fills the
    adapter's ContentStream, which ARes.ContentStream does not return there. }
  Result := (ARes.ContentStream <> nil) or (Length(ARes.BodyBytes) > 0) or (ARes.BodyText <> '') or
    ((ARes.RawWebResponse <> nil) and
     ((TInterfacedWebResponse(ARes.RawWebResponse).ContentStream <> nil) or
      (TInterfacedWebResponse(ARes.RawWebResponse).Content <> '')));
end;

{ A connection is always closed through the registry: it removes
  the context, closes the socket once and releases the registry's reference,
  while the work item keeps its own until it ends. }
procedure TIocpRawResponse.CloseConnection;
begin
  THorseProviderIOCP.FRegistry.Close(FContext);
end;

procedure TIocpRawResponse.AbandonConnection;
begin
  FDeliveryFailed := True;
  CloseConnection;
end;

procedure TIocpRawResponse.FinalizeResponse;
begin
  if FDeliveryFailed then
    Exit;
  if FIsKeepAlive then
  begin
    FContext.BytesReceived := 0;
    FContext.Processing := False;
    THorseProviderIOCP.PostReadConnection(FContext);
  end
  else
    CloseConnection;
end;

procedure TIocpRawResponse.SendResponse(const ARes: THorseResponse);
var
  LBodyBytes: TBytes;
  LHeaderBytes: TBytes;
  LPair: TPair<string, string>;
  LHeadersList: {$IFDEF FPC}TStrings{$ELSE}TDictionary<string, string>{$ENDIF};
  {$IFDEF FPC}
  LStatusCode: Integer;
  {$ENDIF}
  { REPEATHDR-1 / test-28 — iterate the response adapter's own CustomHeaders. }
  LAdapterHeaders: TStrings;
  LAdapterIdx: Integer;
begin
  { SendStream already put the response on the wire. A body that
    shows up afterwards (the error response the router builds when the handler
    raises after streaming) would land after a delimited response on a reusable
    connection, so the connection is closed instead. }
  if FHeadersSent then
  begin
    if HasPendingBody(ARes) then
      AbandonConnection
    else
      FinalizeResponse;
    Exit;
  end;

  FStatusCode := ARes.Status;
  { REPEATHDR-1 — borrow the ordered dup-preserving store for PrepareHeaders. }
  FRepeatHeaders := ARes.RepeatHeaders;
  
  if FStatusCode = 200 then
    FStatusReason := 'OK'
  else if FStatusCode = 204 then
    FStatusReason := 'No Content'
  else if FStatusCode = 404 then
    FStatusReason := 'Not Found'
  else if FStatusCode = 500 then
    FStatusReason := 'Internal Server Error'
  else
    FStatusReason := 'HTTP Response';

  { REPEATHDR-1 — copy the shadow CustomHeaders into FHeaders, but SKIP
    Set-Cookie: the dict would collapse repeats, and every Set-Cookie is emitted
    verbatim from FRepeatHeaders in PrepareHeaders instead (test 10). }
  LHeadersList := ARes.CustomHeaders;
  if LHeadersList <> nil then
  begin
    {$IFDEF FPC}
    for LStatusCode := 0 to LHeadersList.Count - 1 do
      if not SameText(LHeadersList.Names[LStatusCode], 'Set-Cookie') then
        FHeaders.AddOrSetValue(LHeadersList.Names[LStatusCode], LHeadersList.ValueFromIndex[LStatusCode]);
    {$ELSE}
    for LPair in LHeadersList do
      if not SameText(LPair.Key, 'Set-Cookie') then
        FHeaders.AddOrSetValue(LPair.Key, LPair.Value);
    {$ENDIF}
  end;

  { REPEATHDR-1 / test-28 — headers set via Res.RawWebResponse.SetCustomHeader
    land on the adapter's own CustomHeaders (inherited TWebResponse store), NOT
    the shadow FCustomHeaders read above. On IOCP FWebResponse is nil, so the
    two stores are disjoint — emit the UNION. (Reading the adapter INSTEAD of the
    shadow was the reverted Fix B: it dropped every Res.AddHeader'd header.)
    Set-Cookie is skipped here too — it flows through FRepeatHeaders. }
  if ARes.RawWebResponse <> nil then
  begin
    LAdapterHeaders := TInterfacedWebResponse(ARes.RawWebResponse).CustomHeaders;
    if LAdapterHeaders <> nil then
      for LAdapterIdx := 0 to LAdapterHeaders.Count - 1 do
        if not SameText(LAdapterHeaders.Names[LAdapterIdx], 'Set-Cookie') then
          FHeaders.AddOrSetValue(LAdapterHeaders.Names[LAdapterIdx],
            LAdapterHeaders.ValueFromIndex[LAdapterIdx]);
  end;

  { Fix A (re-derived onto merged 2026-07-17) — honour ARes.CSContentType set via
    Res.ContentType(...). Merged IOCP only populates FHeaders from CustomHeaders,
    so Res.ContentType was dropped and every response defaulted to text/plain
    (test 23). Upstream-PR candidate. }
  if (ARes.CSContentType <> '') and not FHeaders.ContainsKey('Content-Type') then
    FHeaders.AddOrSetValue('Content-Type', ARes.CSContentType);

  if ARes.ContentStream <> nil then
  begin
    SendStreamResponse(ARes.ContentStream, ARes.CustomHeaders);
    Exit;
  end
  else if (ARes.RawWebResponse <> nil) and (TInterfacedWebResponse(ARes.RawWebResponse).ContentStream <> nil) then
  begin
    SendStreamResponse(TInterfacedWebResponse(ARes.RawWebResponse).ContentStream, ARes.CustomHeaders);
    Exit;
  end;

  if Length(ARes.BodyBytes) > 0 then
    LBodyBytes := ARes.BodyBytes
  else if ARes.BodyText <> '' then
    LBodyBytes := TEncoding.UTF8.GetBytes(ARes.BodyText)
  else if (ARes.RawWebResponse <> nil) and (TInterfacedWebResponse(ARes.RawWebResponse).Content <> '') then
    LBodyBytes := TEncoding.UTF8.GetBytes(TInterfacedWebResponse(ARes.RawWebResponse).Content);

  { The length is the body's, whatever the handler set, and
    204/304 carry none (RFC 9110). }
  RemoveHeader('Content-Length');
  if not StatusForbidsContentLength then
    FHeaders.AddOrSetValue('Content-Length', IntToStr(Length(LBodyBytes)));

  LHeaderBytes := PrepareHeaders;
  WriteV(LHeaderBytes, LBodyBytes);
  FinalizeResponse;
end;

{ TIocpConnectionContext }

constructor TIocpConnectionContext.Create(ASocket: TSocket);
begin
  inherited Create;
  Socket := ASocket;
  ReadOverlapped.OpType := ioRead;
  ReadOverlapped.Socket := ASocket;
  ReadOverlapped.Context := Self;
  WriteOverlapped.OpType := ioWrite;
  WriteOverlapped.Socket := ASocket;
  WriteOverlapped.Context := Self;
  AcceptOverlapped.OpType := ioAccept;
  AcceptOverlapped.Socket := ASocket;
  AcceptOverlapped.Context := Self;
  SetLength(Buffer, 8192);
  BytesReceived := 0;
  BodyOffset := -1;
  ContentLength := 0;
  IsKeepAlive := True;
  Processing := False;
  Closed := 0;
  RefCount := 1;
  LastActive := GetTickCount64;
  Accepted := False;
end;

destructor TIocpConnectionContext.Destroy;
begin
  if Socket <> INVALID_SOCKET then
  begin
    closesocket(Socket);
    Socket := INVALID_SOCKET;
  end;
  inherited;
end;

procedure TIocpConnectionContext.AddRef;
begin
  InterlockedIncrement(RefCount);
end;

procedure TIocpConnectionContext.Release;
begin
  if InterlockedDecrement(RefCount) = 0 then
    Free;
end;

{ TIocpConnectionRegistry }

constructor TIocpConnectionRegistry.Create;
begin
  inherited Create;
  FConnections := TList<TIocpConnectionContext>.Create;
  FSync := TCriticalSection.Create;
  FPendingIO := 0;
end;

procedure TIocpConnectionRegistry.BeginIO(AContext: TIocpConnectionContext);
begin
  AContext.AddRef;
  InterlockedIncrement(FPendingIO);
end;

procedure TIocpConnectionRegistry.EndIO(AContext: TIocpConnectionContext);
begin
  InterlockedDecrement(FPendingIO);
  AContext.Release;
end;

function TIocpConnectionRegistry.HasPendingIO: Boolean;
begin
  Result := InterlockedCompareExchange(FPendingIO, 0, 0) <> 0;
end;

destructor TIocpConnectionRegistry.Destroy;
begin
  CloseAll;
  FConnections.Free;
  FSync.Free;
  inherited;
end;

procedure TIocpConnectionRegistry.Add(AContext: TIocpConnectionContext);
begin
  FSync.Enter;
  try
    FConnections.Add(AContext);
  finally
    FSync.Leave;
  end;
end;

procedure TIocpConnectionRegistry.Close(AContext: TIocpConnectionContext);
var
  LRemoved: Boolean;
  LSocketToClose: TSocket;
begin
  if AContext = nil then
    Exit;

  if InterlockedExchange(AContext.Closed, 1) <> 0 then
    Exit;

  FSync.Enter;
  try
    LRemoved := FConnections.Remove(AContext) >= 0;
  finally
    FSync.Leave;
  end;

  LSocketToClose := AContext.Socket;
  AContext.Socket := INVALID_SOCKET;
  if LSocketToClose <> INVALID_SOCKET then
    closesocket(LSocketToClose);

  { The initial reference belongs to the registry and may only be released
    when this registry actually removed the context. }
  if LRemoved then
    AContext.Release;
end;

procedure TIocpConnectionRegistry.CloseAll;
var
  I: Integer;
  LContexts: TList<TIocpConnectionContext>;
begin
  LContexts := TList<TIocpConnectionContext>.Create;
  try
    FSync.Enter;
    try
      for I := 0 to FConnections.Count - 1 do
      begin
        FConnections[I].AddRef;
        LContexts.Add(FConnections[I]);
      end;
    finally
      FSync.Leave;
    end;

    for I := 0 to LContexts.Count - 1 do
    begin
      Close(LContexts[I]);
      LContexts[I].Release;
    end;
  finally
    LContexts.Free;
  end;
end;

function TIocpConnectionRegistry.Count: Integer;
begin
  FSync.Enter;
  try
    Result := FConnections.Count;
  finally
    FSync.Leave;
  end;
end;

procedure TIocpConnectionRegistry.CollectExpired(
  AExpired: TList<TIocpConnectionContext>; const ANow: Int64);
var
  I: Integer;
  LTimeout: Integer;
  LContext: TIocpConnectionContext;
begin
  LTimeout := THorseProviderAbstract.ReadTimeout;
  if LTimeout <= 0 then
    LTimeout := 60000;

  FSync.Enter;
  try
    for I := FConnections.Count - 1 downto 0 do
    begin
      LContext := FConnections[I];
      if (not LContext.Accepted) or LContext.Processing then
        Continue;
      if ANow - LContext.LastActive > LTimeout then
      begin
        { Keep the context alive after leaving the registry lock. }
        LContext.AddRef;
        AExpired.Add(LContext);
      end;
    end;
  finally
    FSync.Leave;
  end;
end;

{ Callback de processamento no Windows Thread Pool }

function IocpWorkItemCallback(LPParameter: Pointer): DWORD; stdcall;
var
  LData: PWorkItemData;
  LContext: TIocpConnectionContext;
begin
  Result := 0;
  LData := PWorkItemData(LPParameter);
  if (LData.Req <> nil) and (LData.RawRes <> nil) and (LData.RawRes.FContext <> nil) then
  begin
    LData.Req.Services.Add(THorseWebSocketUpgrader,
      THorseWebSocketSocketUpgrader.Create(
        LData.RawRes.FContext.Socket,
        LData.Req.WebSocketKey,
        LData.RawRes.FContext.ClientIP,
        LData.RawRes.FContext.ClientPort
      ), True);
  end;
  try
    try
      THorseProviderIOCP.Execute(LData.Req, LData.Res);
      LData.RawRes.SendResponse(LData.Res);
    except
      on E: Exception do
      begin
        if E.InheritsFrom(EHorseCallbackInterrupted) then
        begin
          LData.RawRes.SendResponse(LData.Res);
        end
        else if LData.RawRes.FHeadersSent then
          { A 500 cannot follow headers already sent. }
          LData.RawRes.AbandonConnection
        else
        begin
          LData.Res.Status(500).Send(E.Message);
          LData.RawRes.SendResponse(LData.Res);
        end;
      end;
    end;
  finally
    if LData.RawRes <> nil then
      LContext := LData.RawRes.FContext
    else
      LContext := nil;

    LData.Req.Free;
    LData.Res.Free;
    {$IFNDEF FPC}
    LData.WebRequest.Free;
    {$ENDIF}
    Dispose(LData);

    if LContext <> nil then
      LContext.Release;
  end;
end;

{ THorseIocpWorker }

constructor THorseIocpWorker.Create(AListenSocket: TSocket; AIocpHandle: THandle;
  ARegistry: TIocpConnectionRegistry; AChecksTimeouts: Boolean);
begin
  inherited Create(False);
  FListenSocket := AListenSocket;
  FIocpHandle := AIocpHandle;
  FRegistry := ARegistry;
  FChecksTimeouts := AChecksTimeouts;
  FRunning := True;
  FreeOnTerminate := False;
end;

destructor THorseIocpWorker.Destroy;
begin
  inherited;
end;

procedure THorseIocpWorker.TerminateWorker;
begin
  FRunning := False;
end;

procedure THorseIocpWorker.CloseConnection(AContext: TIocpConnectionContext);
begin
  FRegistry.Close(AContext);
end;

procedure THorseIocpWorker.CheckTimeouts;
var
  LNow: Int64;
  I: Integer;
  LContext: TIocpConnectionContext;
  LExpired: TList<TIocpConnectionContext>;
begin
  LNow := GetTickCount64;
  LExpired := TList<TIocpConnectionContext>.Create;
  try
    FRegistry.CollectExpired(LExpired, LNow);

    for I := 0 to LExpired.Count - 1 do
    begin
      LContext := LExpired[I];
      try
        CloseConnection(LContext);
      finally
        LContext.Release;
      end;
    end;
  finally
    LExpired.Free;
  end;
end;

procedure THorseIocpWorker.PostAccept;
var
  LAcceptSocket: TSocket;
  LContext: TIocpConnectionContext;
  dwBytes: DWORD;
begin
  LAcceptSocket := socket(AF_INET, SOCK_STREAM, IPPROTO_TCP);
  if LAcceptSocket = INVALID_SOCKET then
    Exit;

  LContext := TIocpConnectionContext.Create(LAcceptSocket);
  FRegistry.Add(LContext);

  // Inicia AcceptEx assíncrono
  FRegistry.BeginIO(LContext);
  if not fnAcceptEx(FListenSocket, LAcceptSocket, @LContext.AcceptOverlapped.Buffer[0],
    0, SizeOf(TSockAddrIn) + 16, SizeOf(TSockAddrIn) + 16, dwBytes, @LContext.AcceptOverlapped.Overlapped) then
  begin
    if WSAGetLastError <> WSA_IO_PENDING then
    begin
      FRegistry.EndIO(LContext);
      CloseConnection(LContext);
    end;
  end;
end;

procedure THorseIocpWorker.PostRead(AContext: TIocpConnectionContext);
begin
  THorseProviderIOCP.PostReadConnection(AContext);
end;

procedure THorseIocpWorker.ProcessClientRead(AContext: TIocpConnectionContext; ABytesTransferred: DWORD);
const
  { #16 — transport-level body cap. The header section is bounded separately
    (16 KB, parse-incomplete branch below); finer per-route body limits are the
    RequestGuard middleware's job. Generous so real uploads never trip it. }
  IOCP_MAX_BODY_SIZE = 16 * 1024 * 1024;
var
  LMethod, LPath, LQuery, LVersion: string;
  LHeaders: THeaderSegments;
  LBodyOffset, LNewLen: Integer;
  LContentLength, LMaxBodySize: Int64;
  LIsChunked: Boolean;
  LIsKeepAlive: Boolean;
  LConnectionHeader: string;
  LRawReq: TIocpRawRequest;
  LRawRes: TIocpRawResponse;
  LReq: THorseRequest;
  LRes: THorseResponse;
  LData: PWorkItemData;
  LWebRequest: TInterfacedWebRequest;
  LWebResponse: TInterfacedWebResponse;
begin
  AContext.LastActive := GetTickCount64;

  // Copia dados recebidos para o buffer de acumulação da conexão
  LNewLen := AContext.BytesReceived + Integer(ABytesTransferred);

  if LNewLen > Length(AContext.Buffer) then
    SetLength(AContext.Buffer, LNewLen * 2);

  Move(AContext.ReadOverlapped.Buffer[0], AContext.Buffer[AContext.BytesReceived], ABytesTransferred);
  AContext.BytesReceived := LNewLen;

  // Tenta parsear a requisição
  if THorseHttpParser.TryParseRequest(AContext.Buffer, AContext.BytesReceived,
    LMethod, LPath, LQuery, LVersion, LHeaders, LBodyOffset, LContentLength, LIsChunked) then
  begin
    { #16 (2026-07-17, upstream-PR candidate) — headers parsed OK; a large body is
      now legitimate. The old `(not Processing) and (LNewLen > 16384)` guard above
      counted accumulated BODY bytes and closed the connection mid-upload on any
      body > 16 KB (test 16). Bound the body by an explicit cap instead. }
    LMaxBodySize := THorseProviderAbstract.MaxBodySize;
    if LMaxBodySize <= 0 then
      LMaxBodySize := IOCP_MAX_BODY_SIZE;
    if LContentLength > LMaxBodySize then
    begin
      CloseConnection(AContext);
      Exit;
    end;

    { Fix G (re-derived onto merged 2026-07-17) — Transfer-Encoding: chunked
      request body (e.g. TCrossHttpClient multipart uploads). Wait for the
      terminating zero-size chunk, then de-chunk in place so the request sees a
      contiguous body with a known length. Without this the chunk bytes were
      mistaken for the start of the next request, poisoning the pooling client's
      keep-alive connection (test 13 timeout cascade on HorseIndyTestClient). }
    if LIsChunked then
    begin
      if not THorseHttpParser.TryDecodeChunkedBody(AContext.Buffer,
        AContext.BytesReceived, LBodyOffset, LContentLength) then
      begin
        PostRead(AContext);
        Exit;
      end;
    end
    // Se a requisição tem corpo (Content-Length > 0), aguarda o corpo inteiro.
    else if (LContentLength > 0) and (AContext.BytesReceived < LBodyOffset + LContentLength) then
    begin
      { #13 (2026-07-17) — re-arm HERE and return; ProcessClientRead is now the
        SOLE owner of re-arming. Previously the caller Execute() ALSO did
        `if not Processing then PostRead`, so an incomplete body left TWO overlapped
        WSARecv on the same buffer; when the close path later freed the context, the
        second completion dereferenced freed memory → worker crash / heap corruption
        → the keep-alive all-timeout cascade that wedged the server across runs.
        Owning the re-arm here also makes the CloseConnection paths safe: on close we
        simply do NOT PostRead, and Execute() no longer touches the (possibly freed)
        context afterwards. }
      PostRead(AContext);
      Exit;
    end;

    AContext.Processing := True;
    
    LRawReq := TIocpRawRequest.Create(
      AContext.Buffer,
      AContext.BytesReceived,
      LMethod,
      LPath,
      LQuery,
      LVersion,
      LHeaders,
      LBodyOffset,
      LContentLength,
      nil,
      '',
      AContext.ClientIP,
      AContext.ClientPort
    );
      
    LConnectionHeader := LRawReq.GetFieldByName('connection');
    LIsKeepAlive := not SameText(LConnectionHeader, 'close') and
      (SameText(LVersion, 'HTTP/1.1') or SameText(LConnectionHeader, 'keep-alive'));
    LRawRes := TIocpRawResponse.Create(AContext, LIsKeepAlive);

    New(LData);
    LData.RawRes := LRawRes;

    LWebRequest := TInterfacedWebRequest.Create(LRawReq);
    LWebResponse := TInterfacedWebResponse.Create(LRawRes);

    {$IFDEF FPC}
    LReq := THorseRequest.Create(LWebRequest);
    LRes := THorseResponse.Create(LWebResponse);
    LData.Req := LReq;
    LData.Res := LRes;
    {$ELSE}
    LReq := THorseRequest.Create(LWebRequest);
    LRes := THorseResponse.Create(nil);
    LRes.SetCSRawWebResponse(LWebResponse);
    
    LData.Req := LReq;
    LData.Res := LRes;
    LData.WebRequest := LWebRequest;
    {$ENDIF}

    // Incrementa a referência do contexto antes de enfileirar no pool
    InterlockedIncrement(AContext.RefCount);

    // Despacha para o pool de threads assíncronas do Windows nativo
    if not QueueUserWorkItem(@IocpWorkItemCallback, LData, WT_EXECUTEDEFAULT) then
    begin
      InterlockedDecrement(AContext.RefCount);
      LReq.Free;
      LRes.Free;
      {$IFNDEF FPC}
      LWebRequest.Free;
      {$ENDIF}
      Dispose(LData);
      CloseConnection(AContext);
    end;
  end
  else
  begin
    { Header-size DoS cap — only while the header section is still incomplete
      (TryParseRequest failed). Previously the equivalent guard ran BEFORE the
      parse with a `not Processing` condition, so it also counted accumulated
      BODY bytes and closed >16 KB uploads (#16). Here it can only see an
      unfinished header block, which is what it was meant to bound. }
    if LNewLen > 16384 then
      CloseConnection(AContext)
    else
      { Headers still incomplete and within budget — re-arm for the rest
        (sole-owner re-arm; see #13 note above). }
      PostRead(AContext);
  end;
end;

procedure THorseIocpWorker.ProcessClientWrite(AContext: TIocpConnectionContext; ABytesTransferred: DWORD);
begin
  AContext.LastActive := GetTickCount64;
end;

procedure THorseIocpWorker.Execute;
var
  dwBytes: DWORD;
  dwKey: ULONG_PTR;
  pOverlap: POverlapped;
  LContext: TIocpConnectionContext;
  LOverlap: PIocpOverlapped;
  LOpType: TIocpOpType;
  LResult: BOOL;
  LCurrentTime, LLastTimeoutCheck: Int64;
  LOptVal: Integer;
  { Fix C (re-derived onto merged 2026-07-17) — peer-address extraction }
  LLocalAddr, LRemoteAddr: PSockAddr;
  LLocalLen, LRemoteLen: Integer;
begin
  LLastTimeoutCheck := GetTickCount64;

  while FRunning or FRegistry.HasPendingIO do
  begin
    pOverlap := nil;
    LResult := GetQueuedCompletionStatus(FIocpHandle, dwBytes, dwKey, pOverlap, 500);

    if pOverlap <> nil then
    begin
      LOverlap := PIocpOverlapped(pOverlap);
      LContext := TIocpConnectionContext(LOverlap.Context);
      LOpType := LOverlap.OpType;
      try
        if LOpType = ioAccept then
        begin
          if not LResult then
          begin
            CloseConnection(LContext);
            if FRunning then
              PostAccept;
            Continue;
          end;

          LContext.Accepted := True;
          LContext.LastActive := GetTickCount64;

          // Atualiza o contexto do soquete aceito com as propriedades do soquete de escuta
          setsockopt(LOverlap.Socket, SOL_SOCKET, SO_UPDATE_ACCEPT_CONTEXT, PAnsiChar(@FListenSocket), SizeOf(FListenSocket));
        
        // Desativa Algoritmo de Nagle (TCP_NODELAY) para latência ultra-baixa em APIs
        LOptVal := 1;
        setsockopt(LOverlap.Socket, IPPROTO_TCP, TCP_NODELAY, PAnsiChar(@LOptVal), SizeOf(LOptVal));
        
        // Ativa TCP Keep-Alive em nível de SO para evitar soquetes órfãos/zumbis
        LOptVal := 1;
        setsockopt(LOverlap.Socket, SOL_SOCKET, SO_KEEPALIVE, PAnsiChar(@LOptVal), SizeOf(LOptVal));

        { Fix C (re-derived onto merged 2026-07-17) — extract the remote IP from
          the AcceptEx output buffer into LContext.ClientIP. Merged IOCP resolves
          fnGetAcceptExSockaddrs but never calls it, so RemoteAddr was always
          empty (test 25). Upstream-PR candidate. }
        LLocalAddr := nil;
        LRemoteAddr := nil;
        LLocalLen := 0;
        LRemoteLen := 0;
        fnGetAcceptExSockaddrs(
          @LContext.AcceptOverlapped.Buffer[0],
          0,
          SizeOf(TSockAddrIn) + 16,
          SizeOf(TSockAddrIn) + 16,
          LLocalAddr, LLocalLen,
          LRemoteAddr, LRemoteLen);
        if LRemoteAddr <> nil then
          LContext.ClientIP := string(inet_ntoa(PSockAddrIn(LRemoteAddr)^.sin_addr));

          // Associa o soquete do cliente aceito ao Completion Port
          if CreateIoCompletionPort(LOverlap.Socket, FIocpHandle, ULONG_PTR(LContext), 0) = 0 then
            CloseConnection(LContext)
          else
            // Dispara a leitura inicial assíncrona usando WSARecv
            PostRead(LContext);

          // Mantém ao menos um AcceptEx pendente por worker.
          if FRunning then
            PostAccept;
        end
        else if LOpType = ioRead then
        begin
          if (dwBytes = 0) or (not LResult) then
          begin
            CloseConnection(LContext);
          end
          else
          begin
            { ProcessClientRead is the sole owner of re-arming (#13): it PostReads
              itself when more of the request is still to come, and deliberately does
              NOT when it dispatched or closed the connection. Do not re-arm here — the
              old duplicate PostRead double-posted WSARecv and raced the close/free. }
            ProcessClientRead(LContext, dwBytes);
          end;
        end
        else if LOpType = ioWrite then
        begin
          if (dwBytes = 0) or (not LResult) then
            CloseConnection(LContext)
          else
            ProcessClientWrite(LContext, dwBytes);
        end;
      finally
        { Every overlapped AcceptEx/WSARecv owns one reference until its
          completion packet has been fully consumed. }
        if LOpType in [ioAccept, ioRead] then
          FRegistry.EndIO(LContext);
      end;
    end;

    LCurrentTime := GetTickCount64;
    if FChecksTimeouts and (LCurrentTime - LLastTimeoutCheck > 1000) then
    begin
      CheckTimeouts;
      LLastTimeoutCheck := LCurrentTime;
    end;
  end;
end;

{ THorseProviderIOCP }

class constructor THorseProviderIOCP.CreateClass;
begin
  FPort := GetDefaultPort;
  FHost := GetDefaultHost;
  FWorkers := TObjectList<THorseIocpWorker>.Create(True);
  FRegistry := TIocpConnectionRegistry.Create;
  FRunning := False;
  FListenSocket := INVALID_SOCKET;
  FIocpHandle := 0;
  FWinsockStarted := False;
  FListenCycle := 0;
  FStopSignal := TEvent.Create(nil, True, False, '');
  FLifecycleLock := TCriticalSection.Create;
  FAddressLock := TCriticalSection.Create;
end;

class destructor THorseProviderIOCP.DestroyClass;
var
  LDeadline: UInt64;
begin
  if FRunning then
    InternalStopListen;
  FWorkers.Free;
  FRegistry.CloseAll;
  FRegistry.Free;
  { A Listen thread still ending its cycle uses the signal and the lock; when
    it does not end in time, they are left to the process exit. }
  LDeadline := GetTickCount64 + 5000;
  while (FListenCycle <> 0) and (GetTickCount64 < LDeadline) do
    Sleep(10);
  if FListenCycle = 0 then
  begin
    FStopSignal.Free;
    FLifecycleLock.Free;
    FAddressLock.Free;
  end;
end;

class procedure THorseProviderIOCP.SetPort(const AValue: Integer);
begin
  FPort := AValue;
end;

class procedure THorseProviderIOCP.SetHost(const AValue: string);
begin
  FHost := AValue;
end;

{ Without the lifecycle lock: under FPC every request reads
  the port on the worker, and under Delphi a request that asks for it reads it
  on the thread pool; a release holds the lock while it waits for the workers. }
class function THorseProviderIOCP.GetPort: Integer;
begin
  Result := FPort;
end;

class function THorseProviderIOCP.GetHost: string;
begin
  Result := FHost;
end;

class function THorseProviderIOCP.GetDefaultPort: Integer;
begin
  Result := 9000;
end;

class function THorseProviderIOCP.GetDefaultHost: string;
begin
  Result := '0.0.0.0';
end;

class function THorseProviderIOCP.CreateListenSocket(const APort: Integer; const AHost: string): TSocket;
{ The port is held exclusively, and every failure reads its
  error code before closesocket can overwrite it. }
var
  LAddr: TSockAddrIn;
  LAddress: string;
  LCode: Integer;
  LOpt: Integer;
begin
  LAddress := ListenAddress(AHost, APort);

  Result := WSASocket(AF_INET, SOCK_STREAM, IPPROTO_TCP, nil, 0, WSA_FLAG_OVERLAPPED);
  if Result = INVALID_SOCKET then
    raise ListenError(LISTEN_SOCKET_FAILED, LAddress, WSAGetLastError);

  LOpt := 1;
  if setsockopt(Result, SOL_SOCKET, IOCP_SO_EXCLUSIVEADDRUSE, PAnsiChar(@LOpt), SizeOf(LOpt)) = SOCKET_ERROR then
  begin
    LCode := WSAGetLastError;
    closesocket(Result);
    raise ListenError(LISTEN_SOCKET_FAILED, LAddress, LCode);
  end;

  FillChar(LAddr, SizeOf(LAddr), 0);
  LAddr.sin_family := AF_INET;
  LAddr.sin_port := htons(APort);
  if (AHost = '') or (AHost = '0.0.0.0') then
    LAddr.sin_addr.S_addr := INADDR_ANY
  else
    LAddr.sin_addr.S_addr := inet_addr(PAnsiChar(AnsiString(AHost)));

  if bind(Result, PSockAddr(@LAddr)^, SizeOf(LAddr)) = SOCKET_ERROR then
  begin
    LCode := WSAGetLastError;
    closesocket(Result);
    raise BindError(LAddress, LCode);
  end;

  {$IF DEFINED(FPC)}
  if WinSock2.listen(Result, SOMAXCONN) = SOCKET_ERROR then
  {$ELSE}
  if Winapi.WinSock2.listen(Result, SOMAXCONN) = SOCKET_ERROR then
  {$ENDIF}
  begin
    LCode := WSAGetLastError;
    closesocket(Result);
    raise ListenError(LISTEN_FAILED, LAddress, LCode);
  end;
end;

class function THorseProviderIOCP.GetActivePort: Integer;
begin
  Result := FPort;
end;

class procedure THorseProviderIOCP.InternalListen;
begin
  TriggerBeforeListen;
  FLifecycleLock.Enter;
  try
    OpenListenResources;
  finally
    FLifecycleLock.Leave;
  end;
end;

class procedure THorseProviderIOCP.OpenListenResources;
const
  GuidAcceptEx: TGUID = '{B5367DF1-CBAC-11CF-95CA-00805F48A192}';
  GuidGetAcceptExSockaddrs: TGUID = '{B5367DF2-CBAC-11CF-95CA-00805F48A192}';
var
  LCPUCount, I: Integer;
  LWorker: THorseIocpWorker;
  LPtr: Pointer;
  LWsaData: TWSAData;
  LCode: Integer;
begin
  FStopSignal.ResetEvent;

  LCode := WSAStartup(MakeWord(2, 2), LWsaData);
  if LCode <> 0 then
    raise ListenError(LISTEN_SOCKET_FAILED, ListenAddress(FHost, FPort), LCode);
  FWinsockStarted := True;

  { A failure from here on releases what was opened and
    balances WSAStartup, so that the next Listen finds the port free. }
  try
    FListenSocket := CreateListenSocket(FPort, FHost);

    // Obtém ponteiros das extensões do Winsock
    if GetWSAExtensionPointer(FListenSocket, GuidAcceptEx, LPtr) then
      fnAcceptEx := LPtr
    else
      raise Exception.Create('Falha ao obter funcao AcceptEx.');

    if GetWSAExtensionPointer(FListenSocket, GuidGetAcceptExSockaddrs, LPtr) then
      fnGetAcceptExSockaddrs := LPtr
    else
      raise Exception.Create('Falha ao obter funcao GetAcceptExSockaddrs.');

    // Cria Completion Port associando o Listen Socket
    FIocpHandle := CreateIoCompletionPort(FListenSocket, 0, 0, 0);
    if FIocpHandle = 0 then
      raise Exception.Create('Falha ao criar o Completion Port.');

    FRunning := True;
    LCPUCount := CPUCount;

    // Cria os workers
    for I := 1 to LCPUCount do
    begin
      LWorker := THorseIocpWorker.Create(FListenSocket, FIocpHandle,
        FRegistry, I = 1);
      FWorkers.Add(LWorker);

      // Inicia os primeiros aceites assíncronos no worker
      LWorker.PostAccept;
    end;
  except
    CloseListenResources;
    raise;
  end;
end;

{ The stop events run here, before StopListen returns: THorseInstance leaves the
  port registry right after it, and events fired later by the Listen thread no
  longer found the instance. The Listen thread is signalled once they are over. }
class procedure THorseProviderIOCP.InternalStopListen;
var
  LWasRunning: Boolean;
begin
  LWasRunning := False;
  TriggerBeforeStop;
  try
    FLifecycleLock.Enter;
    try
      LWasRunning := FRunning;
      CloseListenResources;
    finally
      FLifecycleLock.Leave;
    end;
    if LWasRunning then
      DoOnStopListen;
  finally
    FStopSignal.SetEvent;
  end;
end;

{ The release a failed listen callback runs, under the lock, signalling the
  Listen thread when it is over. }
class procedure THorseProviderIOCP.ReleaseListenResources;
begin
  FLifecycleLock.Enter;
  try
    CloseListenResources;
    FStopSignal.SetEvent;
  finally
    FLifecycleLock.Leave;
  end;
end;

class procedure THorseProviderIOCP.CloseListenResources;
var
  I: Integer;
begin
  FRunning := False;

  for I := 0 to FWorkers.Count - 1 do
    FWorkers[I].TerminateWorker;

  if FListenSocket <> INVALID_SOCKET then
  begin
    closesocket(FListenSocket);
    FListenSocket := INVALID_SOCKET;
  end;

  { Closing every registered socket cancels pending AcceptEx/WSARecv calls.
    Workers remain alive until all resulting completion packets have released
    their operation references. }
  FRegistry.CloseAll;
  FWorkers.Clear;

  if FIocpHandle <> 0 then
  begin
    CloseHandle(FIocpHandle);
    FIocpHandle := 0;
  end;

  if FWinsockStarted then
  begin
    FWinsockStarted := False;
    WSACleanup;
  end;
end;

{ The callbacks are the ones set on OnListen and OnStopListen;
  the Listen overloads that take callbacks set them first. A listen callback
  that raises takes the server down with it, as a failed InternalListen does.
  The wait ends when the release is over, so that the cycle the caller leaves
  never has a server, or a release, still running behind it. }
class procedure THorseProviderIOCP.InternalListenLoop;
begin
  InternalListen;
  try
    DoOnListen;
  except
    ReleaseListenResources;
    raise;
  end;
  FStopSignal.WaitFor(INFINITE);
end;

class procedure THorseProviderIOCP.PostReadConnection(AContext: TIocpConnectionContext);
var
  LWSABuf: {$IFDEF FPC}WSABUF{$ELSE}TWSABUF{$ENDIF};
  dwFlags, dwBytes: DWORD;
begin
  if InterlockedCompareExchange(AContext.Closed, 0, 0) <> 0 then
    Exit;

  FillChar(AContext.ReadOverlapped.Overlapped, SizeOf(OVERLAPPED), 0);
  LWSABuf.len := 16384;
  LWSABuf.buf := PAnsiChar(@AContext.ReadOverlapped.Buffer[0]);
  dwFlags := 0;
  dwBytes := 0;
  
  FRegistry.BeginIO(AContext);
  if WSARecv(AContext.Socket, @LWSABuf, 1, dwBytes, dwFlags, @AContext.ReadOverlapped.Overlapped, nil) = SOCKET_ERROR then
  begin
    if WSAGetLastError() <> WSA_IO_PENDING then
    begin
      FRegistry.EndIO(AContext);
      FRegistry.Close(AContext);
    end;
  end;
end;

{ A Listen while another cycle is up, or still starting or
  stopping, is refused before it changes the port, the host or the callbacks,
  so that the server already listening keeps running untouched. }
class procedure THorseProviderIOCP.EnterListenCycle;
var
  LAddress: string;
begin
  if InterlockedCompareExchange(FListenCycle, 1, 0) <> 0 then
  begin
    FAddressLock.Enter;
    try
      LAddress := ListenAddress(FHost, FPort);
    finally
      FAddressLock.Leave;
    end;
    raise Exception.Create(Format(LISTEN_ALREADY_RUNNING, [LAddress]));
  end;
end;

{ The port and host under the address lock, for the Listen
  overloads that keep one of them. }
class procedure THorseProviderIOCP.ReadAddress(out APort: Integer; out AHost: string);
begin
  FAddressLock.Enter;
  try
    APort := FPort;
    AHost := FHost;
  finally
    FAddressLock.Leave;
  end;
end;

class procedure THorseProviderIOCP.LeaveListenCycle;
begin
  InterlockedExchange(FListenCycle, 0);
end;

class procedure THorseProviderIOCP.Listen;
begin
  EnterListenCycle;
  try
    InternalListenLoop;
  finally
    LeaveListenCycle;
  end;
end;

{ The overloads that take callbacks always set them, nil
  included, as HttpSys and Console do, so that a repeated Listen never runs the
  callbacks of the previous one. }
class procedure THorseProviderIOCP.Listen(const APort: Integer; const AHost: string; const ACallbackListen: Horse.Proc.TProc; const ACallbackStopListen: Horse.Proc.TProc);
begin
  EnterListenCycle;
  try
    FAddressLock.Enter;
    try
      FPort := APort;
      FHost := AHost;
    finally
      FAddressLock.Leave;
    end;
    SetOnListen(ACallbackListen);
    SetOnStopListen(ACallbackStopListen);
    InternalListenLoop;
  finally
    LeaveListenCycle;
  end;
end;

class procedure THorseProviderIOCP.Listen(const APort: Integer; const ACallbackListen: Horse.Proc.TProc; const ACallbackStopListen: Horse.Proc.TProc);
var
  LPort: Integer;
  LHost: string;
begin
  ReadAddress(LPort, LHost);
  Listen(APort, LHost, ACallbackListen, ACallbackStopListen);
end;

class procedure THorseProviderIOCP.Listen(const AHost: string; const ACallbackListen: Horse.Proc.TProc; const ACallbackStopListen: Horse.Proc.TProc);
var
  LPort: Integer;
  LHost: string;
begin
  ReadAddress(LPort, LHost);
  Listen(LPort, AHost, ACallbackListen, ACallbackStopListen);
end;

class procedure THorseProviderIOCP.Listen(const ACallbackListen: Horse.Proc.TProc; const ACallbackStopListen: Horse.Proc.TProc);
var
  LPort: Integer;
  LHost: string;
begin
  ReadAddress(LPort, LHost);
  Listen(LPort, LHost, ACallbackListen, ACallbackStopListen);
end;

{ Takes no callbacks, so it keeps OnListen and OnStopListen,
  as HttpSys does. }
class procedure THorseProviderIOCP.ListenWithConfig(const APort: Integer; const AConfig: THorseCrossSocketConfig);
begin
  ValidateNoUnsupportedTls(AConfig, 'IOCP');
  EnterListenCycle;
  try
    FAddressLock.Enter;
    try
      FPort := APort;
    finally
      FAddressLock.Leave;
    end;
    InternalListenLoop;
  finally
    LeaveListenCycle;
  end;
end;

class procedure THorseProviderIOCP.StopListen;
begin
  InternalStopListen;
end;

class procedure THorseProviderIOCP.StopListenGraceful(const ATimeoutMS: Integer);
var
  LStartedAt: UInt64;
begin
  THorseCore.SetIsShuttingDown(True);
  try
    LStartedAt := GetTickCount64;
    while (GetDrainActiveRequests > 0) and
          (GetTickCount64 - LStartedAt < UInt64(ATimeoutMS)) do
      Sleep(10);
    InternalStopListen;
  finally
    THorseCore.SetIsShuttingDown(False);
  end;
end;

class function THorseProviderIOCP.IsRunning: Boolean;
begin
  Result := FRunning;
end;

class function THorseProviderIOCP.ConnectionCount: Integer;
begin
  Result := FRegistry.Count;
end;

{ TIocpStreamWriter }

type
  TIocpStreamWriter = class(THorseStreamWriterBase)
  private
    FRawRes: TIocpRawResponse;
    procedure SendFully(const AData: TBytes; ALen: Integer);
  protected
    procedure SendRawHeaders; override;
    procedure WriteRawBytes(const ABytes: TBytes); override;
  public
    constructor Create(const AResponse: THorseResponse); override;
    function IsConnected: Boolean; override;
  end;

constructor TIocpStreamWriter.Create(const AResponse: THorseResponse);
var
  LRawWebResponse: TObject;
begin
  inherited Create(AResponse);
  LRawWebResponse := AResponse.RawWebResponse;
  if Assigned(LRawWebResponse) and (LRawWebResponse is TInterfacedWebResponse) then
    FRawRes := TInterfacedWebResponse(LRawWebResponse).RawRes as TIocpRawResponse;
end;

procedure TIocpStreamWriter.SendFully(const AData: TBytes; ALen: Integer);
begin
  { IOCP-STREAM-SENDFULL-1 — a single blocking send() may return a
    partial count (test 36). The response's SendAll loops until every byte is out;
    on a failure it closes the connection and IsConnected reports False. }
  if not Assigned(FRawRes) then
    Exit;
  FRawRes.SendAll(AData, 0, ALen);
end;

procedure TIocpStreamWriter.SendRawHeaders;
var
  LHeaderBytes: TBytes;
  LHeadersList: {$IFDEF FPC}TStrings{$ELSE}TDictionary<string, string>{$ENDIF};
  LPair: TPair<string, string>;
  {$IFDEF FPC}
  I: Integer;
  {$ENDIF}
begin
  if not Assigned(FRawRes) then Exit;

  LHeadersList := FResponse.CustomHeaders;
  if LHeadersList <> nil then
  begin
    {$IFDEF FPC}
    for I := 0 to LHeadersList.Count - 1 do
      FRawRes.FHeaders.AddOrSetValue(LHeadersList.Names[I], LHeadersList.ValueFromIndex[I]);
    {$ELSE}
    for LPair in LHeadersList do
      FRawRes.FHeaders.AddOrSetValue(LPair.Key, LPair.Value);
    {$ENDIF}
  end;

  { Fix A (streaming, re-derived onto merged 2026-07-17) — honour the
    Res.ContentType(...) the handler set before SendStream. Like the non-stream
    SendResponse path, SendRawHeaders only copies CustomHeaders and never reads
    the CSContentType shadow, so a streamed response defaulted to text/plain
    (test 34). Transfer-Encoding: chunked flows separately (base writer). }
  if (FResponse.CSContentType <> '') and not FRawRes.FHeaders.ContainsKey('Content-Type') then
    FRawRes.FHeaders.AddOrSetValue('Content-Type', FResponse.CSContentType);

  FRawRes.FStatusCode := FResponse.Status;
  if FRawRes.FStatusCode = 200 then
    FRawRes.FStatusReason := 'OK'
  else if FRawRes.FStatusCode = 204 then
    FRawRes.FStatusReason := 'No Content'
  else if FRawRes.FStatusCode = 404 then
    FRawRes.FStatusReason := 'Not Found'
  else if FRawRes.FStatusCode = 500 then
    FRawRes.FStatusReason := 'Internal Server Error'
  else
    FRawRes.FStatusReason := 'HTTP Response';

  LHeaderBytes := FRawRes.PrepareHeaders;
  FRawRes.FHeadersSent := True;
  SendFully(LHeaderBytes, Length(LHeaderBytes));
end;

procedure TIocpStreamWriter.WriteRawBytes(const ABytes: TBytes);
begin
  if Length(ABytes) = 0 then
    Exit;
  SendFully(ABytes, Length(ABytes));
end;

function TIocpStreamWriter.IsConnected: Boolean;
begin
  Result := Assigned(FRawRes) and (not FRawRes.FDeliveryFailed) and
    (FRawRes.FContext.Socket <> INVALID_SOCKET);
end;

function IocpStreamWriterFactory(const AResponse: THorseResponse): IHorseStreamWriter;
begin
  Result := TIocpStreamWriter.Create(AResponse);
end;

initialization
  TIocpRawResponse.SendFunction := IocpWinsockSend;
  TIocpRawResponse.GatherSendFunction := IocpWinsockGatherSend;
  THorseResponse.RegisterStreamWriterFactory(IocpStreamWriterFactory);
{$ENDIF}

end.
