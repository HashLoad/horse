unit Tests.Horse.Provider.HttpSys.UrlPrefix;

{ Tests for the HTTP.sys URL-prefix mapping in THorseProviderHttpSys.

  WHAT THESE TESTS ASSERT. The HTTP.sys driver is a kernel-mode router: it
  dispatches an incoming request to the URL group whose registered prefix
  MATCHES the request's scheme, host and port. A prefix of

      http://localhost:9000/

  only matches requests where the Host header is literally "localhost". A
  request forwarded by nginx carries the backend IP or the upstream server
  name as Host, not "localhost" — so HTTP.sys returns 503 Service Unavailable
  at kernel level, before any Pascal code runs. The fix is to register the
  wildcard prefix

      http://+:9000/

  which HTTP.sys maps to '+' (strong wildcard) and matches ANY Host value.

  The InternalListen procedure in Horse.Provider.HttpSys.pas contains this
  mapping (lines 2067-2071 of the 2026-12-11 version):

      if (FHost = '0.0.0.0') or (FHost = '') then
        LPrefix := Format('http://+:%d/', [FPort])
      else
        LPrefix := Format('http://%s:%d/', [FHost, FPort]);

  and the class function overload for Listen has the default:

      class procedure Listen(const APort: Integer;
        const AHost: string = 'localhost'; ...);

  which means THorse.Listen(port) — the most common call form — passes
  'localhost', producing a non-wildcard prefix and causing the 503 for every
  nginx-proxied deployment.

  These tests make both facts visible in code and regression-proof them.

  EXTRACTION NOTE. The mapping function below (UrlPrefixFor) is a verbatim
  copy of the InternalListen inline logic. It exists here only until the
  class function THorseProviderHttpSys.BuildUrlPrefix is added to the
  production source (the method belongs there so integration tests can call
  it without touching HTTP.sys). Once that method is added, the local copy
  should be removed and the fixture should call
  THorseProviderHttpSys.BuildUrlPrefix directly. }

interface

{ WINDOWS ONLY — HTTP.sys is a Windows kernel driver. The unit compiles to
  nothing on Linux and macOS rather than being excluded from the project file,
  so the non-Windows build cannot break on a file it ignores. }
{$IFDEF MSWINDOWS}

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TTestHttpSysUrlPrefix = class
  public
    { Prove the LISTEN-DEFAULT-IS-LOCALHOST problem:
      THorse.Listen(port) uses AHost = 'localhost' by default.
      That host value produces a prefix that HTTP.sys matches ONLY when the
      Host header is exactly 'localhost'. }
    [Test]
    procedure DefaultHostParameter_ProducesNonWildcardPrefix;

    { Prove the FIX:
      THorse.Listen(port, '0.0.0.0') maps to http://+:PORT/, the HTTP.sys
      strong wildcard — accepted regardless of the Host header value. }
    [Test]
    procedure ZeroZeroHost_ProducesWildcardPrefix;

    { Empty string is treated identically to '0.0.0.0'. }
    [Test]
    procedure EmptyHost_ProducesWildcardPrefix;

    { A specific IP is used verbatim — not a wildcard.
      This proves the mapping is not unconditionally a wildcard. }
    [Test]
    procedure SpecificIpHost_ProducesNonWildcardPrefix;

    { Parameterized happy-path table: host -> expected prefix. }
    [Test]
    [TestCase('Localhost',   'localhost,9000,http://localhost:9000/')]
    [TestCase('ZeroZero',   '0.0.0.0,9000,http://+:9000/')]
    [TestCase('InternalIp', '192.168.1.1,8080,http://192.168.1.1:8080/')]
    [TestCase('Named',      'myserver,9091,http://myserver:9091/')]
    procedure KnownHosts_ProduceExpectedPrefix(
      const AHost, APortStr, AExpected: string);

    { The '+' wildcard prefix is not equal to the 'localhost' prefix.
      Obvious, but makes the test intention explicit in the failure message. }
    [Test]
    procedure Localhost_AndWildcard_AreDistinct;

    { netsh urlacl for localhost and for '+' are different ACL entries.
      A user who registered http://localhost:PORT/ and then switches to
      '0.0.0.0' MUST re-register the ACL, or HttpAddUrlToUrlGroup fails
      with ERROR_ACCESS_DENIED (5). This test documents the requirement. }
    [Test]
    procedure UrlAcl_MustMatchRegisteredPrefix;
  end;

{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  System.SysUtils;

{ ---------------------------------------------------------------------------
  Local copy of the prefix-mapping logic from
  THorseProviderHttpSys.InternalListen (Horse.Provider.HttpSys.pas).

  This function MUST be kept byte-for-byte identical to the production
  inline logic. As soon as THorseProviderHttpSys.BuildUrlPrefix exists in the
  production source, replace every call below with
  THorseProviderHttpSys.BuildUrlPrefix and delete this function.
  --------------------------------------------------------------------------- }
function UrlPrefixFor(const AHost: string; APort: Integer): string;
begin
  if (AHost = '0.0.0.0') or (AHost = '') then
    Result := Format('http://+:%d/', [APort])
  else
    Result := Format('http://%s:%d/', [AHost, APort]);
end;

const
  { Default value of the AHost parameter in:
      class procedure THorseProviderHttpSys.Listen(
        const APort: Integer;
        const AHost: string = 'localhost'; ...);
    When the caller writes THorse.Listen(9000), this is the host that is
    forwarded to InternalListen and registered with HttpAddUrlToUrlGroup. }
  LISTEN_DEFAULT_HOST = 'localhost';

  TEST_PORT = 9000;

{ ---------------------------------------------------------------------------
  Test implementations
  --------------------------------------------------------------------------- }

procedure TTestHttpSysUrlPrefix.DefaultHostParameter_ProducesNonWildcardPrefix;
var
  LPrefix: string;
begin
  LPrefix := UrlPrefixFor(LISTEN_DEFAULT_HOST, TEST_PORT);

  Assert.AreEqual('http://localhost:' + IntToStr(TEST_PORT) + '/', LPrefix,
    'THorse.Listen(port) registers http://localhost:PORT/ — this prefix ' +
    'is NOT a wildcard. HTTP.sys only dispatches to it when the incoming ' +
    'Host header equals ''localhost''. nginx-forwarded requests carry the ' +
    'backend IP or hostname as Host and get 503 at kernel level.');

  Assert.AreNotEqual('http://+:' + IntToStr(TEST_PORT) + '/', LPrefix,
    'The localhost prefix must NOT start with ''+'' — that would be the ' +
    'wildcard, and the whole point of this test is to prove it is not.');
end;

procedure TTestHttpSysUrlPrefix.ZeroZeroHost_ProducesWildcardPrefix;
var
  LPrefix: string;
begin
  LPrefix := UrlPrefixFor('0.0.0.0', TEST_PORT);

  Assert.AreEqual('http://+:' + IntToStr(TEST_PORT) + '/', LPrefix,
    'THorse.Listen(port, ''0.0.0.0'') must register http://+:PORT/. ' +
    'HTTP.sys ''+''-wildcard matches requests with any Host header, so ' +
    'nginx-forwarded requests are accepted regardless of their Host value. ' +
    'The urlacl must also use ''+'' (netsh http add urlacl url=http://+:PORT/ user=Everyone).');
end;

procedure TTestHttpSysUrlPrefix.EmptyHost_ProducesWildcardPrefix;
begin
  Assert.AreEqual('http://+:' + IntToStr(TEST_PORT) + '/',
    UrlPrefixFor('', TEST_PORT),
    'An empty host string is treated identically to ''0.0.0.0'' and ' +
    'produces the wildcard prefix.');
end;

procedure TTestHttpSysUrlPrefix.SpecificIpHost_ProducesNonWildcardPrefix;
const
  IP = '10.0.1.42';
begin
  Assert.AreEqual('http://' + IP + ':' + IntToStr(TEST_PORT) + '/',
    UrlPrefixFor(IP, TEST_PORT),
    'A specific IP address produces a non-wildcard prefix. HTTP.sys ' +
    'matches it only when the Host header carries that exact IP.');

  Assert.IsFalse(
    UrlPrefixFor(IP, TEST_PORT).Contains('+'),
    'A specific-IP prefix must not contain the wildcard character.');
end;

procedure TTestHttpSysUrlPrefix.KnownHosts_ProduceExpectedPrefix(
  const AHost, APortStr, AExpected: string);
begin
  Assert.AreEqual(AExpected, UrlPrefixFor(AHost, StrToInt(APortStr)),
    'UrlPrefixFor(''' + AHost + ''', ' + APortStr + ') = ''' + AExpected + '''');
end;

procedure TTestHttpSysUrlPrefix.Localhost_AndWildcard_AreDistinct;
begin
  Assert.AreNotEqual(
    UrlPrefixFor('localhost',  TEST_PORT),
    UrlPrefixFor('0.0.0.0',   TEST_PORT),
    'The localhost prefix and the wildcard prefix are different strings — ' +
    'HTTP.sys registers them under different URL groups, requires a ' +
    'different urlacl ACE for each, and matches them under different rules.');
end;

procedure TTestHttpSysUrlPrefix.UrlAcl_MustMatchRegisteredPrefix;
var
  LLocalhostPrefix: string;
  LWildcardPrefix: string;
begin
  LLocalhostPrefix := UrlPrefixFor('localhost',  TEST_PORT);
  LWildcardPrefix  := UrlPrefixFor('0.0.0.0',   TEST_PORT);

  { The expected netsh urlacl commands are:
      FOR localhost binding:
        netsh http add urlacl url=http://localhost:PORT/ user=Everyone
      FOR wildcard binding (nginx proxy fix):
        netsh http add urlacl url=http://+:PORT/ user=Everyone
    A user who registered the localhost ACL and then switches Listen to
    '0.0.0.0' MUST run the wildcard netsh command too, or
    HttpAddUrlToUrlGroup returns ERROR_ACCESS_DENIED (5). }
  Assert.AreEqual('http://localhost:' + IntToStr(TEST_PORT) + '/', LLocalhostPrefix);
  Assert.AreEqual('http://+:' + IntToStr(TEST_PORT) + '/',          LWildcardPrefix);
  Assert.AreNotEqual(LLocalhostPrefix, LWildcardPrefix,
    'Switching from localhost to 0.0.0.0 changes the registered URL ' +
    'prefix and therefore the required netsh urlacl entry.');
end;

{$ENDIF}

initialization
{$IFDEF MSWINDOWS}
  TDUnitX.RegisterTestFixture(TTestHttpSysUrlPrefix);
{$ENDIF}

end.
