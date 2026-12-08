unit Tests.Horse.Core.Group;

interface

uses
  DUnitX.TestFramework, System.Classes, SysUtils, Horse, RESTRequest4D,
  System.Net.HttpClient, System.Net.URLClient,
  Tests.CleanupHelper;

type
  [TestFixture]
  TTestHorseCoreGroup = class(TObject)
  public
    [Setup]
    procedure Setup;

    [TearDownFixture]
    procedure TearDownFixture;

    [Test]
    procedure TestGroupRouteEndFluency;

    [Test]
    procedure TestGroupQueryRegistrationDoesNotRaise;

    [Test]
    procedure TestGroupQueryRouteResponds;
  end;

implementation

procedure TestDoDeleteApi(Req: THorseRequest; Res: THorseResponse);
begin
  Res.Send('delete1');
end;

procedure TestDoGetApi(Req: THorseRequest; Res: THorseResponse);
begin
  Res.Send('get2');
end;

procedure TestDoPostApi(Req: THorseRequest; Res: THorseResponse);
begin
  Res.Send('post2');
end;

procedure TestDoPutApi(Req: THorseRequest; Res: THorseResponse);
begin
  Res.Send('put3');
end;

procedure TestDoQueryApi(Req: THorseRequest; Res: THorseResponse);
begin
  Res.Send('query1');
end;

procedure TTestHorseCoreGroup.Setup;
begin
  try
    if THorse.IsRunning then
      ClearGlobalState;
  except
  end;

  if not THorse.IsRunning then
  begin
    TThread.CreateAnonymousThread(
      procedure
      begin
        THorse.Group.Prefix('/api')
          .Delete('/test1/:id', TestDoDeleteApi)
          .Route('/test2')
            .Get(TestDoGetApi)
            .Post(TestDoPostApi)
          .&End
          .Put('/teste3', TestDoPutApi)
          .Query('/query-test', TestDoQueryApi);

        THorse.Listen(9099);
      end).Start;
    Sleep(500);
  end;
end;

procedure TTestHorseCoreGroup.TearDownFixture;
begin
  try
    ClearGlobalState;
  except
  end;
end;

procedure TTestHorseCoreGroup.TestGroupRouteEndFluency;
var
  LResponse: IResponse;
begin
  // 1. Validar DELETE /api/test1/:id
  LResponse := TRequest.New.BaseURL('http://localhost:9099/api/test1/123').Delete;
  Assert.AreEqual(200, LResponse.StatusCode);
  Assert.AreEqual('delete1', LResponse.Content.Trim);

  // 2. Validar GET /api/test2 (dentro do Route)
  LResponse := TRequest.New.BaseURL('http://localhost:9099/api/test2').Get;
  Assert.AreEqual(200, LResponse.StatusCode);
  Assert.AreEqual('get2', LResponse.Content.Trim);

  // 3. Validar POST /api/test2 (dentro do Route)
  LResponse := TRequest.New.BaseURL('http://localhost:9099/api/test2').Post;
  Assert.AreEqual(200, LResponse.StatusCode);
  Assert.AreEqual('post2', LResponse.Content.Trim);

  // 4. Validar PUT /api/teste3 (apos o &End do Route no mesmo grupo)
  // Sob o bug atual, esta rota falhara com 404 Not Found porque o prefixo /api foi perdido
  LResponse := TRequest.New.BaseURL('http://localhost:9099/api/teste3').Put;
  Assert.AreEqual(200, LResponse.StatusCode, 'A rota /api/teste3 nao foi localizada sob o prefixo correto.');
  Assert.AreEqual('put3', LResponse.Content.Trim);
end;

procedure TTestHorseCoreGroup.TestGroupQueryRegistrationDoesNotRaise;
begin
  // If this test compiles and runs, Group.Query exists on IHorseCoreGroup<T>.
  // Issue #634: on Lazarus 4.8 this caused E2003 "identifier idents no member 'Query'".
  // The route was registered in Setup — reaching here means registration succeeded.
  Assert.IsTrue(THorse.IsRunning, 'Server must be running after Setup registered the Query route via Group');
end;

procedure TTestHorseCoreGroup.TestGroupQueryRouteResponds;
var
  LClient: THTTPClient;
  LResponse: IHTTPResponse;
begin
  LClient := THTTPClient.Create;
  try
    LResponse := LClient.Execute(
      LClient.GetRequest('QUERY', 'http://localhost:9099/api/query-test'));
    Assert.AreEqual(200, LResponse.StatusCode,
      'GET /api/query-test responded with wrong status');
    Assert.AreEqual('query1', LResponse.ContentAsString.Trim,
      'GET /api/query-test responded with wrong body');
  finally
    LClient.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TTestHorseCoreGroup);

end.
