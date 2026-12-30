program EpollFramingCheck;

{$MODE DELPHI}{$H+}
{$IFOPT R-}{$FATAL Range checking must be enabled}{$ENDIF}
{$IFOPT Q-}{$FATAL Overflow checking must be enabled}{$ENDIF}

{ Regression tests for GHSA-q998-mg6f-xv5w (CWE-444): the epoll provider
  framed request bodies by searching the raw header bytes for the strings
  'content-length' and 'transfer-encoding', so either one hidden in the
  request line (URL/query) or inside another header's value was taken as
  the framing. These tests call the framing helpers directly on crafted
  requests, without opening a server. }

uses
  SysUtils,
  Horse.Provider.Epoll;

type
  TTestProc = procedure;

const
  CRLF = #13#10;

var
  Checks, Groups, Failures: Integer;

procedure Check(Condition: Boolean; const MessageText: string);
begin
  Inc(Checks);
  if not Condition then
    raise Exception.Create(MessageText);
end;

procedure RunTest(const Name: string; TestProc: TTestProc);
begin
  Inc(Groups);
  try
    TestProc;
    Writeln('PASS ', Name);
  except
    on E: Exception do
    begin
      Inc(Failures);
      Writeln('FAIL ', Name, ': ', E.ClassName, ': ', E.Message);
    end;
  end;
end;

function Buf(const S: AnsiString): TBytes;
var
  I: Integer;
begin
  Result := nil;
  SetLength(Result, Length(S));
  for I := 1 to Length(S) do
    Result[I - 1] := Byte(S[I]);
end;

{ Calls the framing helpers on a raw request and checks the outcome.
  The request must end with CRLFCRLF; the body offset is the 0-based
  index right after it. }
procedure CheckFraming(const Name, Raw: AnsiString; ExpectedCL: Int64; ExpectedChunked, ExpectedInvalid: Boolean);
var
  LBuf: TBytes;
  LBodyOffset: Integer;
  LCL: Int64;
  LInvalid: Boolean;
  LOk: Boolean;
  LEnd: Integer;
begin
  LBuf := Buf(Raw);
  LBodyOffset := -1;
  LCL := 0;
  LInvalid := False;
  LOk := FastFindHeaderEndAndContentLength(LBuf, Length(LBuf), LBodyOffset, LCL, LInvalid);
  Check(LInvalid = ExpectedInvalid, Name + ': invalid flag');
  if ExpectedInvalid then
  begin
    Check(not LOk, Name + ': invalid framing must return False');
    Exit;
  end;
  Check(LOk, Name + ': headers must parse');
  Check(LCL = ExpectedCL, Name + ': Content-Length');
  Check(FastIsChunked(LBuf, LBodyOffset) = ExpectedChunked, Name + ': chunked flag');
  LEnd := Pos(CRLF + CRLF, Raw);
  Check(LEnd > 0, Name + ': test request must end with CRLFCRLF');
  Check(LBodyOffset = LEnd + 3, Name + ': body offset');
end;

procedure TestContentLengthNormal;
begin
  CheckFraming('POST with Content-Length: 5',
    'POST /x HTTP/1.1' + CRLF + 'Host: a' + CRLF + 'Content-Length: 5' + CRLF + CRLF + 'hello',
    5, False, False);
  CheckFraming('lowercase content-length',
    'POST /x HTTP/1.1' + CRLF + 'Host: a' + CRLF + 'content-length: 5' + CRLF + CRLF + 'hello',
    5, False, False);
  CheckFraming('spaces around the value',
    'POST /x HTTP/1.1' + CRLF + 'Host: a' + CRLF + 'Content-Length:   5  ' + CRLF + CRLF + 'hello',
    5, False, False);
  CheckFraming('Content-Length: 0',
    'POST /x HTTP/1.1' + CRLF + 'Host: a' + CRLF + 'Content-Length: 0' + CRLF + CRLF,
    0, False, False);
  CheckFraming('no Content-Length',
    'GET /x HTTP/1.1' + CRLF + 'Host: a' + CRLF + CRLF,
    0, False, False);
end;

procedure TestContentLengthInRequestLine;
begin
  { GHSA-q998-mg6f-xv5w: the old scan took the 5 from the URL as the body
    size, so the request was dispatched with a truncated body and the
    leftover bytes poisoned the next keep-alive request. }
  CheckFraming('content-length in the URL path',
    'GET /content-length:5 HTTP/1.1' + CRLF + 'Host: a' + CRLF + CRLF,
    0, False, False);
  CheckFraming('content-length in the query string',
    'GET /x?content-length:5 HTTP/1.1' + CRLF + 'Host: a' + CRLF + CRLF,
    0, False, False);
  CheckFraming('content-length in the URL, real header present',
    'POST /content-length:99/x HTTP/1.1' + CRLF + 'Host: a' + CRLF + 'Content-Length: 5' + CRLF + CRLF + 'hello',
    5, False, False);
end;

procedure TestContentLengthInHeaderValue;
begin
  CheckFraming('content-length inside another header value',
    'POST /x HTTP/1.1' + CRLF + 'X-Foo: content-length: 99' + CRLF + CRLF,
    0, False, False);
  CheckFraming('content-length in a header value, real header present',
    'POST /x HTTP/1.1' + CRLF + 'X-Foo: content-length: 99' + CRLF + 'Content-Length: 5' + CRLF + CRLF + 'hello',
    5, False, False);
  CheckFraming('Content-Length-X must not match',
    'POST /x HTTP/1.1' + CRLF + 'Content-Length-X: 5' + CRLF + CRLF,
    0, False, False);
end;

procedure TestContentLengthDuplicates;
begin
  CheckFraming('duplicate Content-Length, same value',
    'POST /x HTTP/1.1' + CRLF + 'Content-Length: 5' + CRLF + 'Content-Length: 5' + CRLF + CRLF + 'hello',
    0, False, True);
  CheckFraming('duplicate Content-Length, different values',
    'POST /x HTTP/1.1' + CRLF + 'Content-Length: 5' + CRLF + 'Content-Length: 6' + CRLF + CRLF + 'hello',
    0, False, True);
end;

procedure TestContentLengthInvalid;
begin
  CheckFraming('non-numeric value',
    'POST /x HTTP/1.1' + CRLF + 'Content-Length: abc' + CRLF + CRLF,
    0, False, True);
  CheckFraming('trailing garbage after the digits',
    'POST /x HTTP/1.1' + CRLF + 'Content-Length: 5abc' + CRLF + CRLF,
    0, False, True);
  CheckFraming('empty value',
    'POST /x HTTP/1.1' + CRLF + 'Content-Length: ' + CRLF + CRLF,
    0, False, True);
  CheckFraming('negative value',
    'POST /x HTTP/1.1' + CRLF + 'Content-Length: -5' + CRLF + CRLF,
    0, False, True);
  CheckFraming('two values separated by a comma',
    'POST /x HTTP/1.1' + CRLF + 'Content-Length: 5, 5' + CRLF + CRLF,
    0, False, True);
  CheckFraming('value overflows Int64',
    'POST /x HTTP/1.1' + CRLF + 'Content-Length: 99999999999999999999' + CRLF + CRLF,
    0, False, True);
end;

procedure TestChunked;
begin
  CheckFraming('Transfer-Encoding: chunked',
    'POST /x HTTP/1.1' + CRLF + 'Host: a' + CRLF + 'Transfer-Encoding: chunked' + CRLF + CRLF,
    0, True, False);
  { GHSA-q998-mg6f-xv5w: the old scan switched to chunked framing on the
    URL alone. }
  CheckFraming('transfer-encoding in the URL path',
    'GET /transfer-encoding: chunked HTTP/1.1' + CRLF + 'Host: a' + CRLF + CRLF,
    0, False, False);
  CheckFraming('transfer-encoding inside another header value',
    'POST /x HTTP/1.1' + CRLF + 'X-Foo: transfer-encoding: chunked' + CRLF + CRLF,
    0, False, False);
  CheckFraming('chunked among transfer codings',
    'POST /x HTTP/1.1' + CRLF + 'Transfer-Encoding: gzip, chunked' + CRLF + CRLF,
    0, True, False);
  CheckFraming('chunked2 is not chunked',
    'POST /x HTTP/1.1' + CRLF + 'Transfer-Encoding: chunked2' + CRLF + CRLF,
    0, False, False);
  CheckFraming('xchunked is not chunked',
    'POST /x HTTP/1.1' + CRLF + 'Transfer-Encoding: xchunked' + CRLF + CRLF,
    0, False, False);
  CheckFraming('uppercase Transfer-Encoding: CHUNKED',
    'POST /x HTTP/1.1' + CRLF + 'Transfer-Encoding: CHUNKED' + CRLF + CRLF,
    0, True, False);
  CheckFraming('Transfer-Encoding: gzip only',
    'POST /x HTTP/1.1' + CRLF + 'Transfer-Encoding: gzip' + CRLF + CRLF,
    0, False, False);
  CheckFraming('Transfer-Encoding: chunked with Content-Length',
    'POST /x HTTP/1.1' + CRLF + 'Transfer-Encoding: chunked' + CRLF + 'Content-Length: 5' + CRLF + CRLF,
    0, False, True);
end;

procedure TestIncompleteHeaders;
var
  LBuf: TBytes;
  LBodyOffset: Integer;
  LCL: Int64;
  LInvalid: Boolean;
begin
  LBuf := Buf('POST /x HTTP/1.1' + CRLF + 'Host: a' + CRLF + 'Content-Length: 5' + CRLF);
  LBodyOffset := -1;
  LCL := 0;
  LInvalid := False;
  Check(not FastFindHeaderEndAndContentLength(LBuf, Length(LBuf), LBodyOffset, LCL, LInvalid),
    'incomplete headers must return False');
  Check(not LInvalid, 'incomplete headers must not be invalid');
  Check(LBodyOffset = -1, 'incomplete headers must leave body offset at -1');
end;

begin
  RunTest('Content-Length normal cases', @TestContentLengthNormal);
  RunTest('Content-Length hidden in the request line', @TestContentLengthInRequestLine);
  RunTest('Content-Length hidden in another header value', @TestContentLengthInHeaderValue);
  RunTest('duplicate Content-Length', @TestContentLengthDuplicates);
  RunTest('malformed Content-Length', @TestContentLengthInvalid);
  RunTest('Transfer-Encoding chunked detection', @TestChunked);
  RunTest('incomplete headers', @TestIncompleteHeaders);
  Writeln('Groups: ', Groups, '; checks: ', Checks, '; failures: ', Failures);
  if Failures <> 0 then
    Halt(1);
end.
