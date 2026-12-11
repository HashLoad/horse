program AcceptKeyCheck;

{ Sec-WebSocket-Accept on FPC.

  The accept value is the Base64 of the SHA-1 digest of the client key plus
  the RFC 6455 GUID. The digest is binary. Decoded as ASCII text before the
  Base64 step, every byte above 127 turns into '?' once a widestring manager
  is installed, and the client rejects the handshake. cwstring is the
  widestring manager of an FPC program on Unix, so it is used here, as in
  the servers that run Horse. }

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cwstring,{$ENDIF}
  Horse.Core.WebSocket;

var
  GFailures: Integer;

procedure Check(const AClientKey, AExpected: string);
var
  LActual: string;
begin
  LActual := THorseWebSocketHandshake.CalculateAcceptKey(AClientKey);
  if LActual <> AExpected then
  begin
    Writeln('CalculateAcceptKey("', AClientKey, '"): expected "', AExpected, '", got "', LActual, '"');
    Inc(GFailures);
  end;
end;

begin
  GFailures := 0;
  // RFC 6455, section 1.3.
  Check('dGhlIHNhbXBsZSBub25jZQ==', 's3pPLMBiTxaQ9kYGzzhZRbK+xOo=');
  // The key of RFC 6455, section 4.1 (nonce 0x01..0x10).
  Check('AQIDBAUGBwgJCgsMDQ4PEA==', 'C/0nmHhBztSRGR1CwL6Tf4ZjwpY=');
  Check('x3JJHMbDL1EzLkh9GBhXDw==', 'HSmrc0sMlYUkAGmm5OPpG2HaGWk=');

  if GFailures > 0 then
  begin
    Writeln(GFailures, ' accept key check(s) failed.');
    Halt(1);
  end;
  Writeln('Accept key checks passed.');
end.
