# Changelog — freitasjca/horse fork

Fork-local changes not yet merged into [HashLoad/horse](https://github.com/HashLoad/horse),
or merged but not yet released in a tagged version.

## Pending upstream PR

### fix: SSE on Indy — set Transfer-Encoding: chunked to prevent Content-Length: 0

**Commit:** `1643415` · **Upstream PR:** [HashLoad/horse#642](https://github.com/HashLoad/horse/pull/642) (OPEN)  
**File:** `src/Horse.Response.pas`

`THorseWebBrokerStreamWriter.SendRawHeaders` was setting `ContentLength := 0` on the
Indy `ResponseInfo` before calling `WriteHeader`. Indy emits `Content-Length: 0` for any
explicitly-set zero value, so HTTP clients (curl, browsers, `EventSource`) read exactly
0 bytes and close the connection before any SSE events arrive.

Two cooperating changes:

1. Remove `text/event-stream` from the `FUseChunked` exclusion — SSE on HTTP/1.1 must
   use chunked transfer so each event is flushed incrementally.
2. In `SendRawHeaders` (Indy path), replace the `ContentLength := 0` block with
   `FResponseInfo.TransferEncoding := 'chunked'` when `FUseChunked` is true. Indy's
   `WriteHeader` skips `Content-Length` auto-calculation when `TransferEncoding ≠ ''`.

Validated: [horse-sse](https://github.com/freitasjca/horse-sse) Indy live-curl gate —
4 `data:` lines in 2 s, Delphi 12 Win64 (2026-12-05).
CrossSocket, nghttp2, mORMot, and fphttpserver are unaffected.

---

## Merged upstream — unreleased (on master, not yet tagged)

### fix: never select chunked framing for an HTTP/3 request

**Upstream PR:** [HashLoad/horse#641](https://github.com/HashLoad/horse/pull/641) · merged 2026-12-03 · upstream/master `16a7af2`

HTTP/3 responses must not use `Transfer-Encoding: chunked` (RFC 9114 §4.2).
`FUseChunked` now also excludes `HTTP/3` in addition to `HTTP/2`.

### fix: Delphi-POSIX WebSocket WaitReadable uses `__FD_SET` / `Posix.SysSelect`

**Upstream PR:** [HashLoad/horse#630](https://github.com/HashLoad/horse/pull/630) · merged 2026-12-02 · upstream/master `f01cace`

`WinApi.WinSock2.FD_SET` is a type on Delphi, not a macro; switched to the POSIX
`__FD_SET` function via `Posix.SysSelect` for the Linux/macOS WebSocket path.

### fix(core): generic 500 body on the no-/failed-OnError fallbacks (no E.Message leak)

**Upstream PR:** [HashLoad/horse#631](https://github.com/HashLoad/horse/pull/631) · merged 2026-12-02 · upstream/master `d7575e7`

Uncaught exceptions escaped with `E.Message` in the HTTP body when no `OnError` handler
was registered, or when the `OnError` handler itself raised. All five call sites now emit
a generic `500 Internal Server Error` body.
