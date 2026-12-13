# FPC WebSocket accept key regression

`AcceptKeyCheck.dpr` checks `THorseWebSocketHandshake.CalculateAcceptKey` on
FPC against known `Sec-WebSocket-Key` / `Sec-WebSocket-Accept` pairs, the
example of RFC 6455 section 1.3 among them.

The accept value is the Base64 of the SHA-1 digest of the client key plus the
RFC 6455 GUID. The digest is binary. It used to be decoded as ASCII text before
the Base64 step, and once a widestring manager is installed (`cwstring`, which
the check uses on Unix, as the servers do) every byte above 127 turned into
`?`. The client then rejects the handshake.

Run from the repository root:

```text
sh tests/fpc-websocket-accept/run-websocket-accept-test.sh
```

Against the previous `src/Horse.Core.WebSocket.pas`, all three checks fail; the
RFC example comes back as `P3pPLD9iTxY/P0YGPzhZRT8/Pz8=`.
