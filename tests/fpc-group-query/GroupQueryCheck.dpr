program GroupQueryCheck;

{$IF DEFINED(FPC)}
  {$MODE DELPHI}{$H+}
{$ENDIF}

// Regression check for issue #634:
// THorse.Group().Query(path, callback) raised
//   E2003 "identifier idents no member 'Query'"
// on Lazarus 4.8 / FPC because IHorseCoreGroup<T> had no Query method.
//
// Compile-time IS the test.  If the fix is missing, FPC emits E2003 on the
// two Group.Query lines and the build fails.  Compilation succeeding + "PASSED"
// printed at runtime is a green result.

uses
  Horse,
  Horse.Commons;

var
  GCalled: Boolean;

procedure QueryCallback(AReq: THorseRequest; ARes: THorseResponse);
begin
  GCalled := True;
end;

begin
  WriteLn('GroupQueryCheck: Group.Query compile-time regression (issue #634)');

  // ---- These two lines are the only assertions that matter. ----
  // Without the fix: E2003 "identifier idents no member 'Query'"
  // With the fix:    compiles and registers cleanly.
  THorse.Group.Prefix('/grp1').Query('/a', QueryCallback);
  THorse.Group.Prefix('/grp2').Query('/b', QueryCallback);
  // --------------------------------------------------------------

  WriteLn('PASSED');
end.
