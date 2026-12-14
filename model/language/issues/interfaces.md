# Interfaces

Holes against model/language/interfaces.md. Paths are under runtime/.
MCP-specific entries are in model/runtime/issues/mcp.md. Entries marked
[read, survey] come from one read-only pass over the code and have not been
re-checked.

## Rulings needed

- **IFACE-1, IFACE-2 and IFACE-20..23 (every interface calls the same
  function) are proposed.**
- **IFACE-17 (argument checks on every command interface) is
  proposed.** The resolver does not apply argument checks off the CLI
  until it is ruled. Open with it: a failed check is bad-request; a
  supplied `IFile` that does not exist is bad-request; a default file that
  does not exist is a call failure.
- **A float's JSON Schema omits its non-finite form.** [read 2026-12-08]
  The writer writes non-finite floats as "nan", "inf" and "-inf", and the
  reader takes those and any spelling Rust's float parser accepts, quoted
  numbers too, but json_help.rs gives `Real`, `F32` and `F64` as
  `{"type":"number"}`, so an MCP `outputSchema` refuses a NaN result.
  IFACE-25 follows once IFACE-9 rules the non-finite form; the reader's
  extra spellings may be narrowed then.

## Media types (IFACE-19)

- **An action's output ignores its handler's `@mime`.** [read 2026-12-08]
  IFACE-19 delivers a `@mime` value as its bytes, but an action's entries
  (`mlcp_`, `mlcr_`) are synthesized without signatures, so their media
  type is whatever inference leaves, not the handler's return docstring or
  alias. `@encoding` takes an action's return from the handler's written
  signature (CodeGenerator/Nexus.hs `inheritOutputOrigins`); `@mime` should
  take it from the same place, once it is ruled that an action's output is
  delivered as its handler's return says.

## Commands (IFACE-3, IFACE-16)

- **The working directory a relative path resolves against is unstated
  for a router-started daemon.** [speculative] IFACE-3 resolves against
  the server's working directory; what that is for a daemon the router
  starts (DAEMON-12) is not specified.
- **`@stdin` off the CLI reads end of input.** [reproduced, 0.109.0;
  read since] Gap at IFACE-16; not blocking (user, 2026-10-12). A served
  process's fd 0 is now `/dev/null` (DAEMON-15), so a call that opens
  `@stdin` reads nothing rather than the server's own stdin or a hang;
  whether such a call should be refused instead is IFACE-16's question.
- **A remote caller names any server path to read or write.** [read]
  Gap in model/runtime/network.md: IFACE-3 rules that a file path names
  the server's file, and MCP now serves `IFile`, `IStream` and `OStream`
  arguments (morloc-nexus/src/json_help.rs `command_to_tool_shape`), so an
  `OStream` argument lets a caller write wherever the server can. NET-1's
  credential is the only gate; nothing states what it grants or whether a
  server may confine paths.
- **`daemon -h` and `mcp -h` list only the MCP-servable commands.**
  [read] morloc-nexus/src/serve_help.rs:17,34 lists `servable_commands`,
  which leaves out a command returning a file handle; the daemon serves
  it.

## Arguments (IFACE-4, IFACE-17)

- **The daemon skips `check.path`.** [read] Violates IFACE-17. A daemon
  argument is read by `call_arg_packet` (morloc-runtime/src/cli.rs) with no
  checks; only the CLI applies them (morloc-nexus/src/dispatch.rs
  `preprocess_cli_value`).
- **The socket protocol is unspecified.** Gap in model/runtime/network.md:
  NET-4..NET-7 cover the transport, but nothing states the LP request and
  response (methods, fields, `media`, packet mode, error kinds).
- **An `IFile` given as JSON skips the existence check.** [read] Violates
  IFACE-17. morloc-nexus/src/dispatch.rs `check_ifile_arg` (:835-869)
  walks `Value`, `Many` and `Group` arguments but skips `ArgValue::Json`;
  a test asserts a JSON `"-"` passes (:2079). IFACE-17 makes a JSON `"-"` a path named `-`; whether
  the pool then opens that file or standard input is unchecked.
- **Internal argument errors are classed bad-request.** [read]
  morloc-runtime/src/daemon_ffi/dispatch.rs `dispatch_request`: any `call_arg_packet` error,
  SHM exhaustion included, answers 400 (IFACE-10).

## Output (IFACE-9)

- **Non-finite floats.** [read, survey] Lists, records and tables write
  the strings `"nan"`/`"inf"`/`"-inf"` (one table,
  morloc-runtime-types/src/json_text.rs `NONFINITE`) where the advertised
  schema says `number`. Needs a ruling (IFACE-9, WIRE-9 leave it open).
- **Readers of non-finite floats accept different spellings.** [read]
  Every reader matches the `NONFINITE` tokens through
  `json_text::parse_nonfinite`, but around it: the JSON value reader
  (morloc-runtime/src/json.rs `parse_float`, `parse_f32`) also takes any
  spelling `f64::from_str` takes (`NaN`, `Infinity`, `+inf`, any case,
  quoted or bare); delimited cells (delimited.rs `float`) and table JSON
  (arrow_ffi.rs `nonfinite`) take only the tokens; argv and a whole
  file or stdin value (morloc-manifest cli_value.rs
  `maybe_float_special_to_json`) also take one leading backslash
  (`\-inf`), which an `@form list` cell (cli.rs `cell_json`) refuses.
  What counts as a float there differs too: `cell_json` and header
  detection look through nested optionals (cli.rs `is_float_schema`),
  argv and whole values through one (`is_float_scalar`). Rule with the
  spelling above.

## Failure (IFACE-10)

- **A wrong method on a daemon path is 404, not 405.** [read, survey]
  morloc-runtime/src/http_ffi.rs `http_to_daemon_request` answers any
  unmatched method and path "Unknown HTTP endpoint"; the MCP server and the
  front end answer 405 with `Allow`.
- **A call ended by another call's pool recovery is classed internal.**
  [read] When a pool crash starts recovery, the pools are killed under the
  calls still running on them, which fail as internal errors ("pool
  died"); only a shutdown remaps them to recovering
  (morloc-runtime/src/daemon_ffi/dispatch.rs `dispatch`, `POOLS_STOPPED`). The
  caller cannot tell its call is retryable. Daemon and MCP alike. A call
  admitted while another call is checking for a dead pool, before that
  check closes the request gate, fails the same way.

## Discovery (IFACE-11)

- **Daemon `/discover` and front-end `/discover/<module>` differ.**
  [read, survey] The front end serves `--json-help` (mcp.rs:2093-2099). The
  daemon (morloc-runtime/src/manifest_ffi.rs:2368-2583,
  `manifest_to_discovery_json`) publishes the
  concrete, language-hinted schemas that json_help.rs:621-625 says must
  not be published, only the first description line, CLI-syntax defaults,
  no argument keys, no streaming flag, no groups, no default or
  required-ness for an unrolled `data` argument (`populate_arg` copies
  neither), and `renders` without the `@render`/`@with` distinction.
  `--json-help` gives every action `mime: null`. The front end serves
  `--json-help` as its `/discover/<module>`, whose `required` is the CLI's:
  a `stdin: true` positional shows `required: false` although `/call`
  requires it (IFACE-3; morloc-manifest `call_args::required_off_cli`).
  It also names every record argument by its key, though `/call` takes
  that key only for a record the CLI takes whole (`group_option` set).

## Limits (IFACE-12)

- **Concurrent calls to one streaming command may clash.** [speculative]
  "@stdout already open in this nexus" (morloc-runtime/src/stream/stdio.rs
  `open_stdio_in`).

## Front end and its children (IFACE-2, IFACE-20, IFACE-23)

- **The front end drops the `action` field of a successful call.** [read,
  reproduced 2026-10-13] A daemon's HTTP reply is
  `{"status":"ok","action":"raw","result":...}`; the front end's `/call`
  rebuilds the envelope as `{"status":"ok","result":...}`
  (morloc-nexus/src/mcp.rs `frontend_call_api`), so a caller cannot see
  which output action ran. Violates IFACE-23 and IFACE-2.
- **The router starts a child daemon from whatever `morloc-nexus` it
  finds.** [read] `find_morloc_nexus` (morloc-runtime/src/router_ffi.rs:
  373-430) searches `$MORLOC_NEXUS`, `$MORLOC_HOME/bin`, `$PATH`,
  `~/.local/bin`, never the front end's own binary, and children start
  lazily and after each crash. A child of another build can ignore request
  fields the front end relies on, or run another build's code. Violates
  IFACE-20.
- **The front end's tool list goes stale against a rebuilt manifest.**
  [read] `tools/list` comes from shapes cached at startup (`mcp_by_name`);
  a child started later reads the current manifest. A call names its
  arguments, so it is refused (unknown or missing argument) rather than
  misbound, but the advertised tools are wrong until the front end
  restarts. ART-5 compares only the morloc version string. Violates
  IFACE-11.
## Eval (IFACE-13)

- **Eval request bodies are read differently.** [read] The front end's
  `/eval` (morloc-nexus/src/mcp.rs:2514-2521 `frontend_eval_api`) accepts
  `expr`, `expression` or a bare string; the daemon's
  (morloc-runtime/src/http_ffi.rs:368) accepts only `expr`.
- **Eval results have two shapes.** [read, survey] Daemon `/eval` returns
  parsed JSON (`"result":2`); front-end `/eval` a string (`"result":"2"`:
  `frontend_eval` returns a `String`, mcp.rs:2338, wrapped at :2528). The
  front end's MCP `eval` success (mcp.rs:2675) lacks `isError: false`.
