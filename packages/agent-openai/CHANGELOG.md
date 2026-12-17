# Changelog for `agent-openai`

## Unreleased

- Send the `instructions` of GPT-6.2 and later models as a developer message
  leading `input`, as Codex sends its base instructions. These models append
  the top-level field after `input`, bill it uncached on every request and do
  not carry it over with `previous_response_id`. `Agent.OpenAI.Turn` moves
  them on the request that starts a chain and leaves them out of its
  continuations with the same instructions; changed instructions and stored
  continuations keep the field. The HTTP client moves them on every complete
  request. Earlier models are unchanged.

- Add `Agent.OpenAI.Turn.sendTurnWithEvents`, which streams provisional output
  and resets the observer before every physical submission.

- Allow native conversation recovery to load an authoritative durable transcript
  with `ConversationRecovery.loadReplay`, including pending input exactly once.
  This also enables account failover for stored continuations. History-loader
  exceptions propagate without replaying model or host effects.

- Add `Agent.OpenAI.Conversation` to resume native lifecycle hooks across
  connection replacement and account failover, preserving response wrappers,
  replay history and iteration limits. Host-effect failures propagate without
  replaying successful responses.

- Replace the retained-resource request worker with `ResourceScope` ownership
  and caller-thread requests. Add `acquireTurnConnection` and native scoped
  acquisition while preserving the callback-based connection interfaces.

- Add `Agent.OpenAI.Turn` for complete model responses with automatic waiting,
  bounded retries, rejected-socket replacement, transcript replay and shared
  turn attribution. The HTTP client now uses `Agent.Turn` from `agent-core`
  for the same retry policy, including temporary Codex capacity limits.

- Name the conversation on WebSocket handshakes, as the official client
  does. `withCodexWsCredentialForSession` sends `session-id`, `thread-id`
  and `x-client-request-id` (`buildCodexWsSessionHeaders`) with the prompt
  cache key. The backend derives prompt-cache affinity from `session-id`:
  without it, every socket got a random cache key, so a conversation that
  reconnects and replays its history started uncached.
- Attribute Codex requests the way the official client does. Every HTTP
  request and WebSocket frame now carries `originator`, `session-id`,
  `thread-id`, `x-client-request-id`, `x-codex-window-id`, and an
  `x-codex-turn-metadata` record (also mirrored in `client_metadata`) with a
  turn identifier that is shared by tool continuations, retries, reconnects,
  and inline compaction, and rotated per logical turn. Compaction requests
  are labelled `request_kind: compaction`; the context-window number advances
  after a committed compaction. See `Agent.OpenAI.RequestIdentity` and
  `Agent.OpenAI.TurnState`.
- Classify `upstream_connection_error` as temporary provider unavailability,
  allowing automatic retries after partial output without weakening the
  replay guard for admitted asynchronous tool calls.
- Retry Codex overload and service-unavailable failures after partial model
  output instead of ending the turn as `replay_unsafe`. Visible text is kept
  behind a restart boundary; hidden activity is discarded.
- Surface dropped Codex WebSocket frames as loop warnings, including the
  decode error and a truncated payload, instead of swallowing them.
- Remove the deprecated `Agent.OpenAI.Responses.Types`,
  `Agent.OpenAI.Responses.Codec`, and `Agent.OpenAI.ResponseMerge`
  compatibility modules. Import their `Agent.Responses.*` counterparts
  instead.
- Add `Agent.OpenAI.LoopBackend`: map `TurnInput` / `TurnOutput` onto the
  Responses WebSocket transport, including `function_call` and
  `custom_tool_call` (Codex `apply_patch`).
- Remove embedded OAuth client identifiers. Login and token refresh now receive
  the public client id from application runtime configuration.
- Replace the streaming event discriminator/property bag with typed lifecycle,
  output-item, and error constructors plus a lossless fallback for other and
  future events. The WebSocket receiver now decodes each frame once and
  pattern-matches on `ResponseStreamEvent`.
- Move provider credentials, common errors, tool dispatch,
  JSON tool-argument parsing, and the reusable WebSocket session pump to
  `agent-core`; move Grok transcript trimming to `agent-xai`. `agent-openai`
  now contains only OpenAI wire, auth, and transport concerns.
- Isolate successful HTTP/SSE response-body decoding and failed-response
  normalization in `Agent.OpenAI.Http`.
- Add `createCodexMessageWithProviderAt` so the REST client can POST to any
  OpenAI-compatible Responses base URL, and `staticBearerProvider` for a
  brokerless service API key. Empty `accountId` credentials omit the
  ChatGPT-only `chatgpt-account-id` header. Successful JSON bodies are
  accepted in addition to SSE `response.completed` streams.
- Replace the package-specific request/response hierarchy with one lossless,
  wire-aligned OpenAI Responses API model shared by REST and WebSocket
  transports. Unknown object fields and union discriminators round-trip.
- Retry transient overload/server responses centrally for non-streaming
  WebSocket requests, while leaving dead-socket recovery to reconnect callers.
- Classify `service_unavailable_error` as a typed retryable provider failure.
- Normalize HTTP-200 `status: failed` responses into typed errors and retry
  transient overload/server failures with bounded exponential backoff.
- Add a small `TokenProvider` boundary shared by credential sources, plus
  provider-based REST and WebSocket entry points.
- Share account-failure classification and retry orchestration between REST
  and WebSocket transports, including replay-safe in-band WebSocket failover.
- Redact bearer and lease tokens from `Credential` debug output and guard local
  authentication recovery against repeated refresh-token rotation.
- Add opt-in WebSocket `context_management` with a server-side compaction
  threshold for long-running Responses conversations.
- Bound the WebSocket inbound frame queue and log per-response stream stats.
- Move noisy WebSocket request payload send logs to debug level.
- Added a typed `PreviousResponseNotFound` error classification for missing
  `previous_response_id` failures.
- Added client-initiated WebSocket pings in `withCodexWs`.
- Add STM-scoped WebSocket request ownership and poison reusable sessions when
  an in-flight response is cancelled or exits without a terminal event,
  preventing abandoned frames from leaking into the next request.

## 0.1.0.0 — 2026-04-23

Initial release:

- `Agent.OpenAI.Responses.Types` — request/response types, tool definitions, computer-use actions.
- `Agent.OpenAI.Error` — `ApiError` / `ErrorType` and classification helpers.
- `Agent.OpenAI.Auth` — in-memory multi-account pool with round-robin, cooldown, JWT exp parsing, and a pure HTTP OAuth refresh. Persistence is a plain callback.
- `Agent.OpenAI.Client` — REST client with SSE parsing and rate-limit failover.
- `Agent.OpenAI.WebSocketClient` — WebSocket send/receive for streaming responses.
- `Agent.OpenAI.ToolDSL` — minimal `PropertySchema` builder for function-tool parameters.
