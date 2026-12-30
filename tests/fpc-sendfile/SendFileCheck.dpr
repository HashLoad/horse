program SendFileCheck;

{$MODE DELPHI}{$H+}

uses
  cthreads, SysUtils, Horse, Horse.Core.Cookie;

procedure Mark(Req: THorseRequest; Res: THorseResponse; Next: TNextProc);
begin
  Res.AddHeader('X-Global', '1');
  Next;
end;

procedure SendIt(Req: THorseRequest; Res: THorseResponse; Next: TNextProc);
begin
  Res.SendFile(ParamStr(3), 'application/x-test');
end;

procedure CheckMaxAge;
var
  Cookie: THorseCookie;
begin
  Cookie := THorseCookie.Create('a', 'b');
  try
    if Cookie.State.HasExpires then
      Halt(2);
    Cookie.MaxAge(0);
    if (not Cookie.State.HasExpires) or (Cookie.State.Expires > Now - 2) then
      Halt(3);
    Cookie.MaxAge(864000);
    if Abs(Cookie.State.Expires - Now - 10) > 1 then
      Halt(4);
  finally
    Cookie.Free;
  end;
end;

begin
  CheckMaxAge;
  if ParamStr(2) = 'radix' then
    THorse.UseRadixRouter;
  THorse.Use(Mark);
  THorse.Get('/file', SendIt);
  THorse.Listen(StrToInt(ParamStr(1)));
end.
