program RouteMiddlewareStopCheck;

{$MODE DELPHI}{$H+}

uses
  cthreads, SysUtils,
  Horse, Horse.Core.Router.Contract, Horse.Core.RouterTree,
  Horse.Core.Router.Radix, Horse.Callback, Horse.Commons, Horse.Proc,
  Horse.Request, Horse.Response;

var
  Trace: string;
  Total, Failures: Integer;

procedure Pass(Req: THorseRequest; Res: THorseResponse; Next: TNextProc);
begin
  Trace := Trace + 'P';
  Next;
end;

procedure Deny(Req: THorseRequest; Res: THorseResponse; Next: TNextProc);
begin
  Trace := Trace + 'D';
  Res.Status(THTTPStatus.Unauthorized).Send('denied');
end;

procedure Handler(Req: THorseRequest; Res: THorseResponse; Next: TNextProc);
begin
  Trace := Trace + 'H';
  Res.Send('handler');
end;

// AChain: one letter per route middleware, P = calls Next, D = does not.
procedure RunCase(AUseRadix: Boolean; const AChain, ARoute, AUrl: string;
  AMethod: TMethodType; const AMethodName, AExpectedTrace: string);
var
  Router: IHorseRouter;
  Req: THorseRequest;
  Res: THorseResponse;
  I, ExpectedStatus: Integer;
  ExpectedBody, LabelText: string;
begin
  Inc(Total);
  if AUseRadix then
    LabelText := 'Radix'
  else
    LabelText := 'Tree';
  LabelText := Format('%s %s %s chain=[%s]', [LabelText, AMethodName, ARoute, AChain]);

  if Pos('D', AChain) > 0 then
  begin
    ExpectedStatus := 401;
    ExpectedBody := 'denied';
  end
  else
  begin
    ExpectedStatus := 200;
    ExpectedBody := 'handler';
  end;

  if AUseRadix then
    Router := THorseRadixRouter.Create
  else
    Router := THorseRouterTree.Create;
  Req := THorseRequest.Create(nil);
  Res := THorseResponse.Create(nil);
  try
    Trace := '';
    for I := 1 to Length(AChain) do
      if AChain[I] = 'D' then
        Router.RegisterRouteMiddleware(AMethod, ARoute, Pointer(@Deny))
      else
        Router.RegisterRouteMiddleware(AMethod, ARoute, Pointer(@Pass));
    Router.RegisterRoute(AMethod, ARoute, Pointer(@Handler));
    Req.Populate(AMethodName, AMethod, AUrl, '', '');
    Router.Execute(Req, Res);

    if (Trace = AExpectedTrace) and (Res.Status = ExpectedStatus) and
      (Res.BodyText = ExpectedBody) then
      Writeln('PASS ', LabelText)
    else
    begin
      Inc(Failures);
      Writeln('FAIL ', LabelText, ': trace=', Trace, ' expected=', AExpectedTrace,
        ' status=', Res.Status, ' body=', Res.BodyText);
    end;
  finally
    Res.Free;
    Req.Free;
    Router := nil;
  end;
end;

procedure RunRoute(AUseRadix: Boolean; const ARoute, AUrl: string;
  AMethod: TMethodType; const AMethodName: string);
begin
  RunCase(AUseRadix, '', ARoute, AUrl, AMethod, AMethodName, 'H');
  RunCase(AUseRadix, 'P', ARoute, AUrl, AMethod, AMethodName, 'PH');
  RunCase(AUseRadix, 'PP', ARoute, AUrl, AMethod, AMethodName, 'PPH');
  RunCase(AUseRadix, 'D', ARoute, AUrl, AMethod, AMethodName, 'D');
  RunCase(AUseRadix, 'DP', ARoute, AUrl, AMethod, AMethodName, 'D');
  RunCase(AUseRadix, 'PD', ARoute, AUrl, AMethod, AMethodName, 'PD');
end;

var
  UseRadix: Boolean;
begin
  for UseRadix := False to True do
  begin
    RunRoute(UseRadix, '/secret', '/secret', mtGet, 'GET');
    RunRoute(UseRadix, '/secret/:id', '/secret/7', mtDelete, 'DELETE');
  end;
  Writeln('Total: ', Total, '; passed: ', Total - Failures, '; failed: ', Failures);
  if Failures <> 0 then
    Halt(1);
end.
