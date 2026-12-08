unit Tests.Horse.Core.Group.FPC;

{$IF DEFINED(FPC)}
  {$MODE DELPHI}{$H+}
{$ENDIF}

// Cross-compiler (Delphi + FPC/Lazarus) test for IHorseCoreGroup<T>.Query.
//
// Issue #634: Lazarus 4.8 raised E2003 "identifier idents no member 'Query'"
// on any Group().Query(...) call because IHorseCoreGroup<T> had no Query method.
//
// This file uses only plain unit-scope procedures (no anonymous methods) and
// no live-server infrastructure, so it compiles under both DCC64 and FPC.
// On FPC, THorseCallbackRequestResponse is a plain procedure type, so
// GroupQueryCallback can be passed directly without a cast.

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TTestHorseCoreGroupFPC = class(TObject)
  public
    [Test]
    procedure TestGroupQueryCompilesAndRegisters;
    [Test]
    procedure TestGroupQueryRouteIsExecuted;
  end;

implementation

uses
  Horse,
  Horse.Core,
  Horse.Commons,
  Horse.Request,
  Horse.Response;

var
  GGroupQueryCalled: Boolean;

// Two-parameter signature: matches THorseCallbackRequestResponse on both
// Delphi (reference to procedure) and FPC (plain procedure type).
procedure GroupQueryCallback(AReq: THorseRequest; ARes: THorseResponse);
begin
  GGroupQueryCalled := True;
  ARes.Send('fpc-query-ok');
end;

// ------------------------------------------------------------
// Tests
// ------------------------------------------------------------

procedure TTestHorseCoreGroupFPC.TestGroupQueryCompilesAndRegisters;
begin
  // If this method body compiles, Group.Query exists on IHorseCoreGroup<T>.
  // Issue #634: on FPC this raised E2003 "identifier idents no member 'Query'".
  // If we reach the Assert, registration also succeeded without raising.
  THorse.Group.Prefix('/fpc-grp-compile').Query('/check', GroupQueryCallback);
  Assert.Pass('Group.Query compiled and registered without error (issue #634)');
end;

procedure TTestHorseCoreGroupFPC.TestGroupQueryRouteIsExecuted;
var
  LRequest: THorseRequest;
  LResponse: THorseResponse;
  LExecuted: Boolean;
begin
  GGroupQueryCalled := False;

  // Register the route via Group.Query — the exact call that failed on FPC (#634).
  THorse.Group.Prefix('/fpc-grp-exec').Query('/route', GroupQueryCallback);

  LRequest := THorseRequest.Create(nil);
  LResponse := THorseResponse.Create(nil);
  try
    // Populate a QUERY request for the path that was just registered.
    LRequest.Populate('QUERY', mtQuery, '/fpc-grp-exec/route', '', '');

    // Execute via the global Horse router (the same router Group.Query registers into).
    LExecuted := THorse.GetRoutes.Execute(LRequest, LResponse);

    Assert.IsTrue(LExecuted,
      'Router.Execute must return True for a path registered via Group.Query');
    Assert.IsTrue(GGroupQueryCalled,
      'Callback must be invoked when the QUERY route is matched via Group.Query');
  finally
    LResponse.Free;
    LRequest.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TTestHorseCoreGroupFPC);

end.
