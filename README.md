# blackboard-wire

MCP / A2A / AG-UI adapters over [`blackboard-protocol`](https://github.com/egao1980/blackboard-protocol) for [cl-stack](https://github.com/egao1980/cl-stack). Keeps the board dep-free: this repo projects catalogue operations and KSAR runs onto the wire protocols.

| System | Role |
|--------|------|
| `blackboard-wire` (`stack-blackboard-wire`) | Shared `wire-error` + run a thunk / `invoke-operation` inside a KSAR |
| `blackboard-wire/mcp` | Catalogue operations → MCP tools; `tools/call` → `invoke-operation` on the agenda |
| `blackboard-wire/a2a` | Board run → A2A task; KSAR status → `TaskStatus`; sections → artifacts |
| `blackboard-wire/ag-ui` | KSAR start/finish → `STEP_*` / `RUN_*`; watched writes → `STATE_DELTA` |

```lisp
(asdf:load-system "blackboard-wire/mcp")
(asdf:load-system "blackboard-wire/a2a")
(asdf:load-system "blackboard-wire/ag-ui")
```

## Core

`run-in-ksar` enqueues a handler and drains the scheduler so workspace serialisation and the agenda apply. `invoke-operation-in-ksar` is the same path for a capability op. Missing tools signal `wire-unknown-tool` (`use-value` / `skip`). HITL pause is `wire-input-required` (non-error `signal`); durable wait is A6.

## MCP

`catalogue-tools` / `make-mcp-server-from-catalogue` turn each registered capability operation into a tool named `capability/operation`. Op params become `inputSchema` (object, `additionalProperties` true). `schema-protocol-json` is used when already loaded; otherwise properties are empty objects. `call-catalogue-tool` and `tools/call` run `invoke-operation` inside a KSAR.

## A2A

`board-run-as-a2a-task` writes an optional trigger section (typically `:task`), drains, and returns an `a2a-task`. `ksar-status-to-a2a` maps `:pending` → `:submitted`, `:running` → `:working`, `:completed` / `:failed` / `:input-required` (A2A keywords). Section values become `a2a-artifact`s.

## AG-UI

`run-board-as-ag-ui-events` emits `RUN_STARTED`, `STEP_STARTED` / `STEP_FINISHED` around each KSAR, `STATE_DELTA` when a watched section changes (JSON Patch `{op, path, value}`), then `RUN_FINISHED`. Events are built with `ag-ui-protocol` constructors so they inherit `(:key-style :camel)`.

## License

MIT — see [LICENSE](LICENSE).
