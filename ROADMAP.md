# Roadmap

Planned features, kept out of `AGENTS.md` so they don't read as a to-do list. Nothing here is
scheduled: the open fixes in `AGENTS.md` come first, and an item here starts only when the owner
asks for it.

## MCP run tools

`hh200 --mcp-stdio` has `validate_script`, and `pause`/`resume`/`stop` for a run started elsewhere
(CLI or dashboard, through `Hh200.Control`). Next, after the one-concurrent-run fix in `AGENTS.md`:

- `run_script` (path or inline script, returns a run id), confined to `HH200_SCRIPT_ROOT` like
  dashboard runs.
- `get_run` (status, timing, pass/fail, a summary of captured requests) and `list_runs`. Runs from
  the CLI and the dashboard are both in the database.
- Refuse runs with `duration > 0` or `nvu > 1` unless the caller explicitly allows them, and warn in
  the tool description: such runs repeat every request, including side effects such as sending
  email (see below).
- The database-level redaction test below belongs with `get_run`.
- `translate_curl` comes after these.

## Resend email and the curl front end

`hh200 --curl` runs a curl snippet without a shell (`src/Hh200/Curl.hs`), and `.hhs` has `[Vars]`,
`file,`/`base64-file,` values and external variables (`--var`, `HH200_VAR_*`).
`examples/resend_email.hhs` sends one email through Resend. What's left:

- **Load runs repeat side effects.** Running `resend_email.hhs` with `--duration` or `nvu > 1`
  sends one email per iteration. Refuse or confirm runs against known side-effecting hosts, or
  document it prominently. An `Idempotency-Key` header limits duplicates on retry.
- **An opt-in live Resend test**, run only when `HH200_VAR_RESEND_API_KEY` is set, sending to
  Resend's test recipient. No CI test may call `api.resend.com`.
- **Verify the Resend facts `examples/resend_email.hhs` relies on**, against current docs: success
  is `200` with `{"id": "..."}`; errors are JSON with `statusCode`, `name`, `message`; rate limiting
  is `429` at about 2 requests/s; attachments total about 40 MB after base64.
- **curl front-end gaps:** `--data* @FILE` is refused (map it onto a `file,` value), `-F` should map
  onto `[MultipartFormData]`. Keep the rule that nothing outside the subset reaches a shell.
- **A database-level redaction test:** `redactHeader` (`Execution.hs`) is unit-tested in
  `ExecutionSpec`, but no test reads a captured run back from SQLite to show `Authorization` stored
  as `[REDACTED]`. `ForegroundRunSpec` already reads runs back and is a good place for it.
- **Memory:** `rqBody` (`Types.hs`) is a `String`, so a multi-megabyte attachment costs tens of MB
  per in-flight request. Switching bodies to `Text` is a separate refactor.

## Asserting that a response contains a captured value

`[Asserts]` can compare a captured value with one place in a response (`>jsonpath "$.items[0].id"
== UPDATE_ID`), but can't ask whether a list contains it. `examples/circle_propagation.hhs` needs
that to check that an update reached a feed: with several virtual users posting to one circle,
`items[0]` may be another user's update. Options:

- A BEL operator such as `contains` (in `bel-expr`, so a new pinned commit).
- Templates inside an assert's jsonpath, so `>jsonpath "$.items[?(@.id == {{UPDATE_ID}})]" exists`
  works. `[Asserts]` lines aren't rendered today.

Measuring how long an update takes to propagate (fan-out on read vs on write) also needs a way to
retry a request until an assert passes or a deadline passes.
