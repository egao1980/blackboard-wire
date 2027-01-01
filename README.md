# blackboard-wire

MCP / A2A / AG-UI adapters over [`blackboard-protocol`](https://github.com/egao1980/blackboard-protocol) for [cl-stack](https://github.com/egao1980/cl-stack). Keeps the board dep-free: this repo projects catalogue operations and KSAR runs onto the wire protocols.

| System | Role |
|--------|------|
| `blackboard-wire` (`stack-blackboard-wire`) | Shared `wire-error` + run a thunk / `invoke-operation` inside a KSAR |
| `blackboard-wire/mcp` | Catalogue operations → MCP tools; `tools/call` → `invoke-operation` on the agenda. The sections of a board as a tool, and a remote board that uses it (0.2.0) |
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

## A board shared with another process (0.2.0)

One process owns the board and serves its sections as one MCP tool. Another process has a stand-in for the board: the section operations of `blackboard-protocol` work on it as on a local one.

```lisp
;; the owner
(mcp-protocol:register-tool
 server
 (blackboard-wire/mcp:section-tool
  board
  :decide (lambda (operation key)            ; :list :read :write :remove
            (cond ((eq operation :list) :permit)
                  ((member key '(:plan :tasks)) :permit)))))

;; another process; CLIENT is an mcp-client over stdio, HTTP, ...
(let ((board (blackboard-wire/mcp:make-remote-blackboard client)))
  (blackboard-protocol:write-section board :plan "ship it")
  (blackboard-protocol:update-sections board '((:write :tasks (1 2)) (:remove :plan)))
  (blackboard-protocol:read-section board :tasks))          ; → (1 2)
```

### The gate

`:decide` is called with the operation and the section key for every request, before the board is touched, in the thread of the call and outside the board's lock.

- **Only the value `:permit` lets a request through.** No function, an error in the function, or any other value refuses, `T` and `:ask` included. An error is a `warning` on the owner's side.
- **An update is all or nothing.** Each change is decided, and one refusal refuses the update.
- **A list needs `:permit` for `(:list nil)`** and then has only the keys whose `:read` is permitted.
- **A refusal names the operations and keys the client sent, and nothing else.** It is the same whether the section is bound or not. The board's own gates (section-write interceptors) are reported the same way: their message, the old value and other keys stay with the owner.
- **No keyword is made for a refused request.** A key that is no keyword yet comes to `:decide` as an uninterned symbol of that name: compare with `eq` or look at `symbol-name`, and do not expect `keywordp`.
- The function gets no value. What depends on the value belongs in a section-write interceptor of the board, where local writes pass it too.
- Who asks is not an argument: make one tool for each member, or read `mcp-protocol:*mcp-session*` in the function. It may ask a person with `mcp-protocol:request-elicitation`.

### The tool

`(section-tool host &key decide (name "sections"))` → an `mcp-tool` for a blackboard or a workspace. `(call-section-tool host arguments &key decide update)` does one request and ignores arguments it does not know: for a tool of your own, such as one with a `space` argument.

- `:update` (0.3.0) does a permitted write, removal or update, with the board and the changes: `((:write :plan "x") (:remove :tasks))`. The default is `update-sections`. A `section-write-refused` out of it is a refusal.
- `(section-key-name key)`, `(section-value-text value)` and `(parse-section-value text)` (0.3.0) are the spellings below, for a tool with more ops than these.

| `op` | Arguments | `structuredContent` |
|------|-----------|---------------------|
| `list` | | `{"keys": ["collab/tasks", "plan"]}` |
| `read` | `key` | `{"key": "plan", "value": "\"ship it\""}`; without `value`: not bound |
| `write` | `key`, `value` | `{"ok": true}` |
| `remove` | `key` | `{"ok": true}` |
| `update` | `changes`: `[{"op": "write", "key": …, "value": …}, {"op": "remove", "key": …}]` | `{"ok": true}` |
| refused | | `isError`, `{"refused": [{"op": "write", "key": "plan"}]}` |

- **Key:** the keyword's name in lower case, without the colon. One key has one spelling; a keyword with lower-case letters or a space in its name is not listed and cannot be reached.
- **Value:** the text of one S-expression: numbers, characters, strings, keywords, `T`, `NIL`, lists and vectors. It is read without evaluation (`sexp-protocol:safe-read-sexp`). Another symbol, a hash table or an object does not cross (`wire-value-error`).
- A write fires the owner's watchers. The owner runs the scheduler.

### The remote board

`(make-remote-blackboard client &key (tool-name "sections") arguments timeout)`. `:arguments` is a plist sent with each call, `'("space" "home")`.

- **Work, one call each:** `read-section`, `section-bound-p`, `list-sections`, `write-section`, `remove-section`, and `update-sections` with a list of changes (blackboard-protocol 0.7.0, the same on a local board).
- **Signal `wire-unsupported`:** `update-sections` with a function, `:merge-fn`, section-write interceptors, watchers, workspaces, the agenda and the scheduler.
- **Refused:** a write, a removal or an update signals `blackboard-protocol:section-write-refused` with the refused changes, as on a local board. A read or a list signals `wire-refused` (`wire-refused-requests`).
- **Restarts:** `retry` and `use-value`. Another answer of the owner is a `wire-error`; a lost connection is the transport's condition.
- A read and a later write are two calls: another process may write in between.

Demo with two processes: [cl-stack-demos `harness/blackboard-remote`](https://github.com/egao1980/cl-stack-demos/tree/main/harness/blackboard-remote).

## A2A

`board-run-as-a2a-task` writes an optional trigger section (typically `:task`), drains, and returns an `a2a-task`. `ksar-status-to-a2a` maps `:pending` → `:submitted`, `:running` → `:working`, `:completed` / `:failed` / `:input-required` (A2A keywords). Section values become `a2a-artifact`s.

## AG-UI

`run-board-as-ag-ui-events` emits `RUN_STARTED`, `STEP_STARTED` / `STEP_FINISHED` around each KSAR, `STATE_DELTA` when a watched section changes (JSON Patch `{op, path, value}`), then `RUN_FINISHED`. Events are built with `ag-ui-protocol` constructors so they inherit `(:key-style :camel)`.

## License

MIT — see [LICENSE](LICENSE).
