# llm-protocol

CLOS **turns + typed parts** for [cl-stack](https://github.com/egao1980/cl-stack). `generate` / `stream-generate` (chat-style) and `respond` / `stream-respond` (Responses-style items). OpenAI HTTP is a **separate** backend repo.

**Adapter, not core.** Do **not** add this to `blackboard-protocol` `:depends-on`. Demiurge **consumes** this; it does not define it.

| System | Role |
|--------|------|
| `llm-protocol` (`stack-llm`) | GFs, parts, turns, items, `embed`, tokens/context, mock, provider catalog |
| [`llm-protocol-openai`](https://github.com/egao1980/llm-protocol-openai) (`stack-llm-openai`) | `chat/completions` + `/responses` + `/embeddings` |
| [`llm-protocol-anthropic`](https://github.com/egao1980/llm-protocol-anthropic) (`stack-llm-anthropic`) | Messages API (official / vLLM / llama-server) |
| `llm-protocol/capability` | `:llm` catalogue + `complete` → `generate` + `embed` |
| `llm-protocol/schema` | `schema-protocol` + `schema-protocol-json` → `llm-response-output` |
| `llm-protocol/router` | `llm-router-backend` + CLOS policies (fallback / budget / latency) |
| `llm-protocol/telemetry` | GenAI semconv spans around `generate` / `respond` / `embed` |
| `llm-protocol/http` | Dual-typed transport errors for HTTP backends (0.11.0) |

MCP sampling (`create-message` → `generate`) is [`ai-agent-protocol/mcp`](https://github.com/egao1980/ai-agent-protocol) — **not** here.

Brief: [`llm.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/llm.md) ([#195](https://github.com/egao1980/cl-stack/issues/195)).

```lisp
(asdf:load-system "llm-protocol")
(let ((b (stack-llm:make-mock-llm-backend)))
  (stack-llm:llm-response-text (stack-llm:generate b "hi")))
;; ⇒ "echo: hi"
(stack-llm:llm-response-text (stack-llm:respond b "hi"))
;; ⇒ "echo: hi"  ; mock: items→turns then generate
```

```lisp
(stack-llm:generate b (list (stack-llm:system-turn "be brief")
                            (stack-llm:user-turn "ping"))
                    :settings (stack-llm:make-llm-settings :temperature 0)
                    :tools (list (stack-llm:make-llm-tool :name "sum")))
```

Role on the **turn**; type on the **part**. Parts coerced from wire blocks: an image takes `media_type`, `mediaType` or MCP's `mimeType`. An `audio` block (MCP) or `input_audio` (OpenAI) becomes an `llm-audio-part` (`media-type`, base64 `data`, `url`; 0.8.0), no longer an empty text part. A backend that cannot send audio signals an error for it. Responses grain is `llm-item` (`llm-message-item`, `llm-function-call-item`, …). `turns->items` / `items->turns` convert. Tools are descriptors, not executors.

**Tokens / context** (0.3.0, core, still dep-free). `count-tokens` default is `ceiling(length / 4)` for strings; turns count `turn-text` plus every non-text part (tool calls count name + arguments, tool results their content, thinking its text; 0.7.1); parts use text; sequences sum. Exact tokenizers belong in backends. `context-window` takes the first window of: the model info passed in, the catalog's `llm-model-info` for the model, `backend-model-info` (0.8.0), then the provider-wide default. An entry without a window never hides a later one. `backend-model-info backend id` is the backend hook. Its default looks the id up in `list-models` and keeps the listing for `*model-info-cache-ttl*` seconds (300; `nil` = until `clear-model-info-cache`, 0 = no cache), so a lookup is no longer one request per call. `fit-turns` drops the oldest non-system turns until the budget fits and keeps every `:system` turn. Policy is an integer token budget or `token-fit-policy` (`:reserve` subtracted from the window).

```lisp
(stack-llm:count-tokens b "abcd") ; ⇒ 1
(stack-llm:fit-turns (list (stack-llm:system-turn "sys")
                           (stack-llm:user-turn "old")
                           (stack-llm:user-turn "new"))
                     b :policy 2)
```

**Provider catalog** (0.2.1) is name → `llm-backend`. Not LiteLLM. Not `make-llm-catalogue` (that is capability `:llm` ops). Register `llm-model-info` for `context-window` and prices (`input-price` / `output-price` are **USD per 1M tokens**; backends may store per-token figures if they document it — the router treats them as per-1M). Routing and spend ceilings are `llm-protocol/router`.

```lisp
(let ((cat (stack-llm:make-in-memory-provider-catalog)))
  (stack-llm:register-provider cat "mock" (stack-llm:make-mock-llm-backend))
  (multiple-value-bind (b model)
      (stack-llm:resolve-backend cat "mock")
    (declare (ignore model))
    (stack-llm:llm-response-text (stack-llm:generate b "hi"))))
```

Refs: `"anthropic:claude"` / `"anthropic"` / `:vllm` / `("openai" "gpt-4o")`. An `llm-backend` is identity. Missing name → `llm-unknown-provider` (`use-value`). Nil `*llm-catalog*` → `llm-missing-backend` (`use-value`).

Lookup **what a backend can do** is `capability-protocol`, not a second flag object:

```lisp
(asdf:load-system "llm-protocol/capability")
(let ((cat (stack-llm:make-llm-catalogue (stack-llm:make-mock-llm-backend))))
  (stack-capability:capability-supported-p cat :llm-tools)      ; T
  (stack-capability:capability-supported-p cat :llm-responses)  ; T (mock)
  (stack-capability:capability-supported-p cat :llm-vision)     ; NIL
  (stack-capability:capability-supported-p cat :llm-embeddings)) ; T (mock)
```

`embed` takes a string or sequence of strings → `llm-embed-result`. `embed-query` returns the first float vector.

```lisp
(let ((b (stack-llm:make-mock-llm-backend)))
  (stack-llm:embed-query b "hi" :dimensions 8))
```

Structured output is `schema-protocol` (`defschema`) + `schema-protocol-json` (JSON Schema emit). Not a PydanticAI `Agent`:

```lisp
(asdf:load-system "llm-protocol/schema")
(stack-schema:defschema city ()
  (name string)
  (country string))
(let ((r (stack-llm:generate b "Oslo" :output 'city)))
  (slot-value (stack-llm:llm-response-output r) 'name))
```

When `:output` is set and parse fails, GENERATE applies `*structured-output-repair*` (default `:repair`) — this is **not** HTTP `retry`:

1. **retry-with-repair-prompt** — one extra GENERATE that includes the raw completion and a schema hint
2. **relaxed parse** — first JSON object/array in mixed text or markdown fences (`` ``` `` / `` ```json ``)
3. **text fallback** — leave `llm-response-output` NIL; do not signal

`:signal` (or bind `*structured-output-repair*` to `nil`) restores `llm-output-error` + `ignore-output` / `use-value`. Per-call override: `:output-repair` or `llm-settings-output-repair`. Mock advertises `(backend-supports-p backend :structured-output)`.

```lisp
(let ((stack-llm:*structured-output-repair* :relaxed))
  (stack-llm:generate b "city" :output 'city))
;; markdown-fenced or prose-wrapped JSON parses without a second GENERATE
```

Content: `llm-response-content` / `llm-response-parts` (blocks), `llm-response-text` (text parts only), `llm-response-thinking` (reasoning).

**Retry by failure class.** `llm-retry-class` sorts a failure: `:rate-limit` (429), `:overloaded` (503 / 529), `:transient` (408 / 409 / other 5xx), `:context-overflow`, or NIL (auth, bad request). A `retry-policy` (default `*retry-policy*`: 5 attempts, 2 s doubling, 30 s cap) says which classes to retry; `retry-delay` honours the provider's `Retry-After` (`llm-http-error-retry-after`) and waits twice as long on `:overloaded` (`make-retry-policy :overloaded-factor`, default 2; 1 gives plain exponential backoff, 0.8.0). `call-with-retry-policy` / `with-retry-policy` run a call under it (injectable `:sleep`). `llm-context-overflow` is never retried as is — backends signal it when `context-overflow-text-p` matches the error body, and the caller compacts first.

**Typed provider errors (0.7.0).** Handlers bind on type: `llm-rate-limited` (429), `llm-overloaded` (503 / 529, or any 5xx that says "overloaded"), `llm-auth-error` (401 / 403) and `llm-not-found` (404) are `llm-http-error`s that also carry `llm-error-provider` / `-url` / `-model`. `make-llm-http-error` is the one status → type mapping backends call (it makes the condition; the backend signals it), with `llm-http-error-class` as its pure half; overflow wording only counts on 400 / 413. `parse-retry-after` reads a `Retry-After` header (seconds or an IMF-fixdate; anything else → NIL, never signals). `llm-transport-error` (`kind` one of `+transport-error-kinds+`, `cause` the original condition) is for requests that got no HTTP answer: retry class `:transient`, except `:canceled`. `transport-error-kind-for` maps an http-protocol condition onto a kind by class name, so llm-protocol stays dependency-free. Auth and not-found are never retried. `make-retry-policy :jitter J` (default 0) turns a backoff delay D into D × (1 − J × R), R from `*retry-random-state*`; a `Retry-After` delay is never jittered.

**Error causes (0.9.0).** Every `llm-error` has a `cause` slot (`:cause` initarg, `llm-error-cause` reader, default NIL): the backend condition it translates. When set, the report ends in ` (cause: …)` unless it already shows it. Backends signal the protocol classes with `:cause` (`make-llm-http-error` takes `:cause` too) instead of defining subclasses to carry it, so callers read the cause with one reader for every backend. `llm-output-error-cause` and `llm-transport-error-cause` read the same slot.

**HTTP transport errors (`llm-protocol/http`, 0.11.0).** For HTTP backends; depends on http-protocol, so core stays dependency-free. `call-with-transport-errors thunk :provider :url :redact` (macro `with-transport-errors`) turns a transport failure inside THUNK into an `llm-transport-error` that is also the cause's http-protocol type: a timeout is `llm-transport-timeout-error`, so both `llm-transport-error` and `http-timeout-error` handlers match. Other errors and `llm-error`s pass through as they are. `without-transport-errors` (`call-without-transport-errors`) shields the caller's own `on-part`. `:redact` scrubs the message (an API key, say).

```lisp
(asdf:load-system "llm-protocol/http")
(stack-llm:with-transport-errors (:provider "openai" :url base)
  (http:request :post url ...))
```

**Truncated streams.** A streamed response that closes without a terminal signal (no finish reason, end sentinel or completed event) is not a success: backends call `signal-incomplete-response`, which signals `llm-incomplete-response` (an `llm-http-error`, retryable, class `:transient`) carrying the partial response (`llm-incomplete-response-partial`, finish reason `:incomplete`). Restarts: `use-partial-response` (helper `invoke-use-partial-response`) returns the partial response; `use-value` substitutes one; an outer `retry` re-runs the call.

**Finish reasons (0.12.0).** `llm-finish-reason` (exported): `:stop` `:length` `:tool-use` `:content-filter` `:compaction` `:refusal` (the provider declined) `:pause-turn` (a server tool loop paused; send the turn back) `:incomplete`.

**Streams and retries (0.10.0).** Once a streaming call has passed a part to `on-part`, nothing retries it on its own: `auto-retry` / `with-auto-retry` and `call-with-retry-policy` decline, so the caller never gets the same parts twice. Failures before the first part retry as before. The `retry` restart is still there; invoking it yourself re-runs the call and its parts.

**Retry follow-ups (0.12.1).** `auto-retry` / `with-auto-retry` also retry an `llm-transport-error` (connect, reset, TLS, timeout); `:canceled` is never retried. The router does not fall back to the next candidate on a `:canceled` transport error. `*retry-random-state*` starts as NIL and is seeded at the first jittered draw, so processes started from one saved image draw different jitter.

**Review fixes (0.13.0).** `with-auto-retry` runs on `call-with-retry-policy` with `*retry-policy*`: at most `max-attempts` tries, backoff or `Retry-After` between them; the `auto-retry` handler is bounded the same way. Waits go through `*retry-sleep-function*` (default `sleep`). With `:output`, a tool-call response is returned as is (no parse, no repair request); a repair result carries the usage of both requests. `fit-turns` drops an assistant turn together with the `:tool` turns after it, never opens the kept turns with a `:tool` turn, and always keeps the newest `:user` turn; image and audio parts count `*image-part-tokens*` / `*audio-part-tokens*`. The router falls back from inside the signal (`handler-bind`), so a candidate's restarts (`use-partial-response`, `use-value`) reach the caller. `llm-model-info` has `cache-read-price` / `cache-write-price` (USD per 1M; NIL = input price); `llm-usage-cost` prices input, output and cached prompt tokens, and the budget ledger and telemetry cost use it.

**Helpers for backends (0.14.0).** For provider backends and adapters that decode JSON themselves: `as-list` (JSON array / list / NIL / scalar → list), `coerce-tool-call-part` (chat `tool_calls` entry, flat hash or plist → `llm-tool-call-part`), `coerce-role` (`"assistant"`, `:system`, … → turn role; `"function"` → `:tool`, unknown → `:user`), `content-text` (string, text part, `{type:text}` item or a list of them → text). `invoke-outer-retry` is for a backend's own `retry` restart body: it re-runs the call through the outer `retry` and, unlike `invoke-retry`, signals `llm-error` when none is active. Type and role strings from outside are matched against existing keywords and never interned. The old `%`-names stay for one release.

**The `retry` restart** that `with-llm-restarts` and `call-with-retry-policy` establish is `llm-protocol:retry` (exported since 0.8.0), next to the standard `use-value`. A handler can name it directly (`(invoke-restart 'stack-llm:retry)`), and a package that `:use`s llm-protocol gets the same symbol, not a restart of its own name. `invoke-retry` is the helper.

```lisp
(stack-llm:with-retry-policy (:policy (stack-llm:make-retry-policy :max-attempts 3))
  (stack-llm:generate b "hi"))
```

**Tokens anchored on usage.** `llm-usage` carries `cache-read-tokens` / `cache-write-tokens`; `llm-usage-prompt-tokens` is the whole measured prompt. `compaction-part-p` marks a provider-side compaction summary (Anthropic `compaction` block) and `compaction-part-text` reads it. `(anchored-token-count backend turns :usage u :anchor-count n)` counts the first N turns (the prompt U measured plus its reply) as measured and estimates only the turns after them — far closer than the chars/4 heuristic over the whole history.

**Router** (`llm-protocol/router`). `llm-router-backend` implements the full GF surface by delegating through a `routing-policy`. Policies are CLOS — wrap to compose (`budget-policy` around `fallback-chain-policy`). `fallback-chain-policy` advances on `llm-error` subtypes and retryable `llm-http-error` (429 / 5xx / 408 / 409) — try the next backend, do not add a second same-backend retry loop. `budget-policy` accounts `llm-usage` per scope string against an `llm-budget` (token + cost ceilings). Over ceiling → `llm-budget-exceeded` with restarts `continue-anyway`, `use-cheaper-model`, `abort`. `least-latency-policy` picks the lowest EWMA.

Streaming fallback (0.10.0): `stream-generate` / `stream-respond` move to the next candidate on their own only while the failed attempt has passed no part to `on-part`. After a part, the router signals the error with a `use-next-backend` restart (helper `invoke-use-next-backend`) when a next candidate exists. The caller already has this attempt's parts and decides: invoke it to run the request on the next backend (its parts follow), or let the error through.

```lisp
(handler-bind ((stack-llm:llm-error
                 (lambda (c)
                   (clear-display)                ; drop the partial answer
                   (stack-llm:invoke-use-next-backend c))))
  (stack-llm:stream-generate router "hi" :on-part #'show-part))
```

```lisp
(asdf:load-system "llm-protocol/router")
(let* ((a (stack-llm:make-mock-llm-backend :prefix "a: "))
       (b (stack-llm:make-mock-llm-backend :prefix "b: "))
       (policy (stack-llm:make-budget-policy
                :inner (stack-llm:make-fallback-chain-policy :candidates (list a b))
                :budget (stack-llm:make-llm-budget :max-tokens 10000)))
       (r (stack-llm:make-llm-router-backend :policy policy :candidates (list a b))))
  (stack-llm:llm-response-text (stack-llm:generate r "hi")))
```

**Telemetry** (`llm-protocol/telemetry`). Optional — core stays dep-free. `:around` methods wrap `generate` / `stream-generate` / `respond` / `stream-respond` / `embed` with `telemetry-protocol:with-span` + `instrument-gen-ai-span`. Safe against the no-op default backend. Cost is USD from `llm-usage` × `llm-model-info` `input-price` / `output-price` (USD per 1M; catalog `:models` fills gaps). Token usage (`gen_ai.client.token.usage`) is recorded once per model call, by the innermost span (0.4.0): a span whose call went through another LLM span (default `stream-respond`, a `stream-generate` built on `generate`, the router) keeps its attributes but records no metric. Router spans have operation name `route` and `llm.router.candidate` (class name of the candidate that answered).

```lisp
(asdf:load-system "llm-protocol/telemetry")
(stack-telemetry:use-recording-telemetry)
(stack-llm:generate (stack-llm:make-mock-llm-backend) "hi")
(stack-telemetry:recorded-spans stack-telemetry:*telemetry-backend*)
```

**Provider compaction.** `(server-compact backend turns :instructions s :tools ts)` → `(values new-turns compacted-p response)`: the system turns, then the provider's summary part (Anthropic: compaction on demand). Probe `(backend-supports-p b :compaction)`; client lookup is the `:llm-compaction` capability (`make-llm-catalogue`). No summary → the turns back and NIL. A router compacts on its first native candidate. `generate` / `stream-generate` on a backend without native compaction get `portable-turns`: a summary that opens the conversation becomes a `:system` turn (`+portable-summary-prefix+`); a threshold summary, whose turns are still there, is dropped.

**Part state.** `(part-state part)` → a storable plist (`:type` first, no hash tables); `part-from-state` reads it back, `turn-state` / `state-turn` for turns. Thinking signatures and backend parts (methods on `part-state` / `state-part`) survive, so journals replay exactly; an unknown `:type` reads back as NIL. `make-mock-llm-backend :compactor (lambda (turns &key instructions))` compacts natively in tests.

## License

MIT — see [LICENSE](LICENSE).
