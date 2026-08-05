# Networking Library and Provider Design

## 1. Scope

This document defines tulam's networking library contract. It is subordinate to
[LanguageReference.md](LanguageReference.md), [EffectDesign.md](EffectDesign.md),
[ConcurrencyDesign.md](ConcurrencyDesign.md), and
[TargetDesign.md](TargetDesign.md). It introduces no networking keywords and no
project phase order.

Networking is expressed through ordinary:

- algebraic effects for external operations;
- classes/opaque types for resources and protocol state;
- effectful functions for convenience APIs;
- target handlers for POSIX, managed, browser, container, and test providers;
- structured tasks/channels for concurrency;
- `repr`/`Transfer` only when a value crosses target boundaries.

## 2. Principles

1. Exported signatures state network, time, randomness, failure, and
   cancellation effects.
2. Socket and protocol handles have explicit lifetime and ownership.
3. Streaming does not hide effects inside a supposedly pure list.
4. TLS verification is secure by default.
5. HTTP/WebSocket APIs are layered over lower-level capabilities but may use a
   native provider directly when contracts match.
6. Mock handlers implement the same effects as production handlers.
7. Target planning may move a networking region only when handles, effects, and
   transfers permit it.

## 3. Core Value Types

Portable protocol data is ordinary immutable data:

```tulam
type IpVersion = IPv4 + IPv6;
type IpAddr = IpAddr * version:IpVersion * bytes:Bytes;
type SocketAddr = SocketAddr * address:IpAddr * port:UInt16;

type Header = Header * name:String * value:String;
type HttpMethod = Get + Post + Put + Delete + Patch + Head + Options;
type HttpRequest = HttpRequest
    * method:HttpMethod
    * url:String
    * headers:List(Header)
    * body:Bytes;
type HttpResponse = HttpResponse
    * status:Int
    * headers:List(Header)
    * body:Bytes;
```

`Bytes` has target representations suitable for zero-copy native buffers,
managed arrays, browser buffers, and transfer protocols. Its semantic value is
independent of those layouts.

Handles are nominal opaque resources, not serializable values:

```tulam
opaque type Socket;
opaque type Listener;
opaque type UdpSocket;
opaque type TlsStream;
opaque type ServerHandle;
opaque type WebSocketConnection;
```

The concurrency implementation should eventually index handles by a resource
scope so they cannot escape cleanup. Until scope-indexed types land, handlers
must still guarantee deterministic close on cancellation and exceptional exit.

## 4. Effect Layers

### 4.1 Network transport

```tulam
effect Net = {
    function resolve(host:String) : List(IpAddr);
    function reverseLookup(address:IpAddr) : Maybe(String);

    function tcpConnect(address:SocketAddr) : Socket;
    function tcpListen(address:SocketAddr, backlog:Int) : Listener;
    function tcpAccept(listener:Listener) : Socket;
    function tcpSend(socket:Socket, bytes:Bytes) : Int;
    function tcpReceive(socket:Socket, maximum:Int) : Bytes;
    function tcpClose(socket:Socket) : Unit;
    function listenerClose(listener:Listener) : Unit;

    function udpBind(address:SocketAddr) : UdpSocket;
    function udpSend(socket:UdpSocket, bytes:Bytes, to:SocketAddr) : Int;
    function udpReceive(socket:UdpSocket, maximum:Int)
        : Pair(Bytes,SocketAddr);
    function udpClose(socket:UdpSocket) : Unit
};
```

Failures are reported through a declared `NetworkError` effect/result contract,
not sentinel empty buffers. End-of-stream is a distinct result from timeout,
cancellation, protocol failure, and peer reset.

### 4.2 TLS

```tulam
effect TLS = {
    function tlsClient(socket:Socket, serverName:String, config:TlsConfig)
        : TlsStream;
    function tlsSend(stream:TlsStream, bytes:Bytes) : Int;
    function tlsReceive(stream:TlsStream, maximum:Int) : Bytes;
    function tlsClose(stream:TlsStream) : Unit
};
```

`TlsConfig` defaults to certificate-chain and hostname verification. Disabling
verification requires an explicit unsafe configuration value/capability and is
visible in deployment audit metadata.

### 4.3 HTTP client

```tulam
effect Http = {
    function send(request:HttpRequest) : HttpResponse
};
```

The minimal effect makes mock handlers and provider substitution simple. A
provider may implement it through `Net` + `TLS`, a managed HTTP stack, browser
fetch, or a remote service. Its target implementation must preserve redirects,
timeouts, cancellation, decompression, size limits, and error semantics promised
by the canonical request policy.

### 4.4 HTTP server

```tulam
effect HttpServer = {
    function listen(address:SocketAddr, config:ServerConfig) : ServerHandle;
    function accept(server:ServerHandle) : HttpRequest;
    function respond(server:ServerHandle, response:HttpResponse) : Unit;
    function closeServer(server:ServerHandle) : Unit
};
```

Production handlers use structured task scopes. Each accepted request has a
bounded body, deadline/cancellation context, and cleanup scope.

### 4.5 WebSocket

```tulam
type WebSocketMessage =
    TextMessage * text:String
  + BinaryMessage * bytes:Bytes
  + Ping * bytes:Bytes
  + Pong * bytes:Bytes
  + Close * code:Int * reason:String;

effect WebSocket = {
    function connectWebSocket(url:String, headers:List(Header))
        : WebSocketConnection;
    function sendWebSocket(connection:WebSocketConnection,
        message:WebSocketMessage) : Unit;
    function receiveWebSocket(connection:WebSocketConnection)
        : WebSocketMessage;
    function closeWebSocket(connection:WebSocketConnection,
        code:Int, reason:String) : Unit
};
```

## 5. Effectful Convenience APIs

Convenience functions expose effects in their result type rather than using
`requires` (which is reserved for structure evidence):

```tulam
function tcpConnectHost(host:String, port:UInt16)
    : Eff { net:Net, error:NetworkError } Socket = action {
    addresses <- resolve(host);
    match addresses
    | Cons(address, _) -> tcpConnect(SocketAddr(address, port))
    | Nil -> networkFailure(DnsNotFound(host))
};

function httpGet(url:String)
    : Eff { http:Http } HttpResponse =
    send(HttpRequest(Get, url, {}, emptyBytes()));

function sendText(connection:WebSocketConnection, text:String)
    : Eff { websocket:WebSocket } Unit =
    sendWebSocket(connection, TextMessage(text));
```

An exported function may add `requires Codec(a)` or another algebra constraint
in addition to its effect row. Evidence requirements and effects remain
separate.

## 6. Streaming

A network stream is an effectful pull interface. It must not claim to be a pure,
already-materialized `Stream(a)` while performing reads during traversal.

```tulam
type StreamStep(a,s) =
    StreamEnd
  + StreamValue * value:a * state:s;

class ByteStream(state:Bytes) = {
    function next(self:Self)
        : Eff { net:Net, error:NetworkError } Maybe(Bytes) = ...;
    function close(self:Self)
        : Eff { net:Net } Unit = ...
};
```

The concrete class above is illustrative; the standard library may provide a
general effect-row-polymorphic pull stream after row parameters have canonical
surface syntax. Until then, effect-specific stream classes/functions keep the
contract honest.

Backpressure is pull-based by default. Push/server pipelines use bounded
channels so producer rate, buffer limits, cancellation, and close behavior are
explicit.

## 7. Handler and Target Providers

Canonical effects are declared once. Providers supply target handlers:

```tulam
target native {
    handler PosixNet : Net = { ... };
    handler NativeTLS : TLS = { ... };
    handler NativeHttp : Http = { ... };
};

target browser {
    handler BrowserHttp : Http = { ... };
    handler BrowserWebSocket : WebSocket = { ... };
};
```

The body may use intrinsics or foreign functions registered by the provider.
Stage-R refers to stable operation IDs; target planning chooses the handler; the
backend lowers the selected implementation. There is no shared stringly typed
intrinsic dispatch contract in source code.

Likely providers include:

| Profile family | Net | TLS | HTTP | WebSocket |
|----------------|-----|-----|------|-----------|
| native POSIX/Windows | sockets | platform/OpenSSL adapter | native client | native protocol/library |
| .NET | `System.Net.Sockets` | `SslStream` | `HttpClient` | `ClientWebSocket` |
| JavaScript/browser | usually unavailable | browser-owned | `fetch` | browser WebSocket |
| Node/JS runtime | Node sockets | Node TLS | fetch/client | Node WebSocket |
| isolated/remote | forwarded or local | policy selected | forwarded or local | proxy/provider |
| test | deterministic mock | deterministic mock | request table | scripted messages |

A browser target without raw sockets can still run code whose inferred region
requires only `Http` and for which `Handles(browser,Http)` exists.

## 8. Mocking and Determinism

Mock handlers are ordinary handlers with explicit state:

```tulam
handler MockHttp(responses:ResponseTable) : Http = {
    function send(request) = lookupResponse(responses, request)
};

function fetchUser(id:Int) : Eff { http:Http } User = ...;

value observed = handle fetchUser(42) with MockHttp(fixtures);
```

Mocks should record requests, enforce expected order when requested, support
scripted partial reads/errors/cancellation, and fail on unused mandatory
expectations. Property tests can generate packet fragmentation and response
ordering without real network access.

## 9. Errors, Time, and Cancellation

Networking APIs distinguish:

- name-resolution failure;
- connection refusal/reset;
- timeout/deadline;
- cancellation;
- TLS verification/protocol failure;
- HTTP protocol/status policy failure;
- message/response size limit;
- malformed data;
- resource exhaustion;
- target/provider unavailability.

Timeouts depend on `Clock`; randomized retry/jitter depends on `Random`; neither
is hidden in `Net`. Retry is a library policy constrained by idempotency and
observed effects. Target fallback cannot replay a request after bytes may have
been sent unless an explicit recovery policy permits it.

## 10. Resource and Ownership Rules

1. Close operations are idempotent at the semantic boundary or report a typed
   already-closed state consistently.
2. Handlers close owned resources when scope exits by success, failure, or
   cancellation.
3. Foreign handles use target ownership metadata, not Perceus assumptions.
4. A handle cannot be serialized/transferred unless an explicit proxy/transfer
   instance defines that behavior.
5. Receive buffers may use target-native repr internally but expose immutable
   `Bytes` or a scoped borrowed-buffer type.
6. Callback/delegate captures follow normal closure ownership and effect rules.

## 11. Security and Deployment

Deployment metadata can deny network effects, restrict destination hosts/ports,
require TLS, select trust stores, cap request/body sizes, and restrict target
providers. This is package/deployment policy, not ad hoc source annotations.

Isolated targets declare whether networking occurs inside the target, is
forwarded through the host, or is denied. The target plan records the choice and
its effect/transfer boundaries.

## 12. Implementation Checklist

This ordering is local to the networking subsystem; the project roadmap remains
[ImplementationPlan.md](ImplementationPlan.md).

1. Finalize portable address, byte, error, timeout, and request/response types.
2. Implement deterministic mock `Net` and `Http` handlers first.
3. Implement native `Net` with strict resource cleanup and cancellation tests.
4. Add native TLS verification and negative certificate/hostname tests.
5. Add HTTP client limits, redirects, decompression, and streaming bodies.
6. Add target providers for managed/browser environments as those backends land.
7. Add structured HTTP server tasks and bounded streaming channels.
8. Add WebSocket protocol state, ping/pong, close, fragmentation, and limits.
9. Add isolated/remote forwarding with explicit proxy semantics.
10. Add fuzzing for parsers/protocol state and differential provider tests.

## 13. Acceptance Tests

- mock and production handlers satisfy the same effect contracts;
- DNS and connection failures remain distinct;
- partial send/receive and fragmentation are handled correctly;
- cancellation closes every owned handle;
- TLS rejects invalid chains and hostnames by default;
- HTTP enforces body/header/time/redirect limits;
- effectful streams provide backpressure and do not hide reads;
- browser planning rejects raw `Net` regions but accepts supported `Http` regions;
- remote fallback does not duplicate observed requests;
- LLVM native behavior satisfies portable observations; any future promoted
  provider must pass the same contract;
- long-running server/client stress tests have bounded memory and handles.
