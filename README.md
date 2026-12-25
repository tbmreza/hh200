# hh200 lang

[![CI](https://github.com/tbmreza/hh200/actions/workflows/ci.yml/badge.svg)](https://github.com/tbmreza/hh200/actions/workflows/ci.yml)

hh200 is distributed as a single binary, e.g. `npm install -g @mauikut/hh200`.

### Installing on Arch Linux

hh200 has a pacman repository on GitHub Releases (x86_64). Add it to `/etc/pacman.conf`:

```ini
[hh200]
SigLevel = Optional TrustAll
Server = https://github.com/tbmreza/hh200/releases/download/pacman
```

Then install it and check that it runs:

```sh
sudo pacman -Sy hh200
hh200 --version
```

`sudo pacman -Syu` picks up new releases. `sudo pacman -R hh200` uninstalls it.

The packages aren't signed yet, so `SigLevel = Optional TrustAll` tells pacman not to check signatures
for this repository. The package holds the same binary as the npm package and the release tarball.
Like the npm install, hh200 keeps its SQLite database in `~/.local/share/hh200/` (`$XDG_DATA_HOME/hh200`),
created on first run; set `HH200_SQLITE` to put it somewhere else. `pacman -R` leaves that directory
alone.

Without pacman, `curl -fsSL https://raw.githubusercontent.com/tbmreza/hh200/main/install.sh | sh`
installs the latest release tarball into `~/.local/bin`.

#### Nightly builds

Every push to `main` that passes the tests is published to the `nightly` release, with its own
pacman repository and package, `hh200-nightly` (it replaces `hh200`):

```ini
[hh200-nightly]
SigLevel = Optional TrustAll
Server = https://github.com/tbmreza/hh200/releases/download/nightly
```

```sh
sudo pacman -Sy hh200-nightly
hh200 --version   # 0.0.1 (caf194b18f3a): the commit it was built from
```

The package version ends in the same hash (`0.0.1.r142.gcaf194b18f3a`), and
`https://github.com/tbmreza/hh200/releases/download/nightly/nightly.txt` names the commit of the
current nightly, so a script can tell whether the installed build is behind. `sudo pacman -Sy
hh200-nightly` installs whatever the repository holds, even after a force-push lowers the version.
Without pacman, `HH200_VERSION=nightly` makes `install.sh` fetch the nightly tarball.

```
+--------------------------------------------------+
| haskell-stack managed binary                     |
|                                                  |
|  +------------------------------+                |
|  |                              |                |
|  |   +--------------------+     |                |
|  |   |     DSL Grammar    |     |                |
|  |   +--------------------+     |                |
|  |            |                 |                |
|  |            v                 |                |
|  |  +------------------------+  |                |
|  |  | Concurrent HTTP Client |  |                |
|  |  +------------------------+  |                |
|  +---------------+--------------+                |
|                  |                               |
|                  +------------> [sqlite]         |
|                                    ^             |
|  +------------------------------+  |             |
|  |   Dashboard Server (Scotty)  |--+             |
|  +------------------------------+                |
+--------------------------------------------------+
```

- **DSL Grammar** defines the language HTTP server test designers can use to express test cases.
- **Concurrent HTTP Client** that's capable of generating large HTTP request load safely in _single_ machine (Sidenote is that distributed load generation warrants a version 2).
- **Dashboard Server** with familiar JavaScript.

## Contributing
The project is in ideation phase (Update late 2025: slowly transitioning to a hazily more committal phase; expect target release date sooner rather than later!).
`DRAFT.md` is where I stash my thoughts. `hh200/` works if you want to play with what I got so far.

```yaml
# stack.yaml

snapshot:
  url: https://raw.githubusercontent.com/commercialhaskell/stackage-snapshots/master/lts/24/26.yaml
```

## Adapting curl's Test Suite

hh200 borrows HTTP conformance tests from [curl](https://github.com/curl/curl)'s
test suite to exercise two observable behaviors: the request bytes hh200 sends,
and how hh200 parses/handles a server response. Tests are vendored verbatim and
replayed byte-for-byte by a purpose-built responder in ocapi.

### Layout

```
test/curl/
  UPSTREAM          pinned tag + commit + license attribution
  COPYING           curl's copyright/permission notice (kept intact)
  MANIFEST          test numbers to vendor (one per line)
  skiplist.txt      excluded tests: one "NNN <reason>" per line
  data/             selected tests/data/testNNN, copied verbatim
scripts/
  sync-curl-tests.sh   refresh data/ from the pinned upstream tag
  curl-tests.sh        build hh200+ocapi, start the replay server, run the curl suite
```

### How it works

1. **Parser** (`hh200/test/CurlTest/`, a test-support library): parses curl's
   pseudo-XML `<testcase>` files into a reduced model — `<info><keywords>`,
   `<reply><data>`, `<client><server>/<features>/<command>`, and
   `<verify><protocol>/<errorcode>` — and implements the HTTP-relevant
   preprocessor macros (`%TESTNUMBER`, `%HOSTIP`, `%HTTPPORT`, `%CR`/`%SP`/…,
   and the `crlf` line-ending attribute).

2. **Replay** (`experiments/ocapi/src/replay.rs`): a raw TCP responder started
   with `ocapi serve --replay-dir … --replay-port …` that replays the rendered
   `<reply>` bytes byte-for-byte (so empty, malformed, and split responses
   survive) and records the request it received to
   `<replay-dir>/requests/<N>.txt`.

3. **Translator** (`CurlTest.Translate`): reduces the supported `<command>`
   subset (URL, method via `-X`/`-T -`/`-d`, body via `-d`/`--data-binary`/
   `<stdin>`) to an hh200 request, and derives the expected outcome from the
   reply status and `<errorcode>`.

4. **Test cases** (`CurlSpec`): each vendored test becomes one tasty case named
   `curl.testNNNN <keywords>` (`curl/testNNNN` in the plan). It runs the
   translated script against the replay server, checks the outcome (status
   assertion / HTTP error), and compares the recorded request to
   `<verify><protocol>`.

The request comparison is *normalized*: method, request-target, and body are
compared exactly (after macro expansion); headers are limited to
`Host`/`Content-Type`/`Content-Length` plus any `-H` the test sets. Headers
hh200 adds that curl would not (e.g. a `Content-Type: text/plain` on a text body)
are surfaced as non-fatal findings rather than failures.

### Scope and skip list

Only single-request HTTP tests are in scope. Everything else — non-HTTP servers
(FTP/SMTP/IMAP/…), TLS/auth backends, proxies, cookie jars, redirects (`-L`),
and curl-only flags — is recorded in `skiplist.txt` (manual exclusions) or
auto-skipped by the parser (unsupported `<server>`/`<features>`/`<command>`).

### Running

```
stack test --test-arguments "--pattern CurlTest"  # the curl test parser/translator, no server needed
make curl-tests          # build hh200+ocapi, start the replay server, run the curl suite
make sync-curl-tests     # refresh vendored data from the pinned upstream tag
npx @modelcontextprotocol/inspector "$(stack exec -- which hh200)" --mcp-stdio
```

## Features
The following defining features sum up hh200 in trade-off terms.

#### 1. Fail fast (compromising test percentage)
Well-functioning system-under-test is the only thing that should matter; we're dodging the need for skipping cases in test scripts.

#### 2. An embedded expression language (compromising binary size)
hh200 comes integrated with the BEL expression evaluator, used for `{{ ... }}` interpolation,
`[Captures]` and `[Asserts]`. Regex, random and time helpers are planned but not wired in yet; see
`hh200/src/Hh200/hhs-grammar.md`.

Scripts take variables from outside (`--var NAME=VALUE`, `HH200_VAR_NAME`) and can read local files
into a request (`[Vars]` with `file,` and `base64-file,`), so secrets and attachments stay out of the
script itself.

#### 3. curl snippets, without a shell
`hh200 --curl send.sh` runs a pasted curl command, such as
`IMG=$(base64 -w 0 photo.png)` followed by a `curl ... --data-binary @- <<EOF` heredoc. hh200 reads
a fixed subset of bash: `NAME=...` assignments, `$(base64 -w 0 PATH)`, one `curl` command, `\`
continuations and a heredoc. It never runs a shell, and refuses anything else with a line and
column. `hh200 --curl send.sh --emit-hhs` prints the equivalent `.hhs`.

#### 4. A checked fetch for a pipe
`-o PATH` (`-` for stdout) runs the script once and writes the last response body, byte for byte,
but only after every request passed its checks. It stands in for curl in an install one-liner:

```sh
hh200 -o - -C 'GET https://example.com/install.sh' | sh
```

An unexpected status, a failed assert or a body cut short (a dropped connection) writes nothing
and exits 1, so the shell never runs a partial script. Redirects are followed. A fetch records no
run in the database unless `--record` is given. `--nvu` and `--duration` can't be combined with it.

## HTTPS
`https://` URLs work out of the box: hh200 verifies the server's certificate and host name against
the system CA store. A failed check stops the run with the reason, e.g.
`TLS: handshake failed: certificate has unknown CA`.

For a server whose certificate the system doesn't trust, such as a dev server with its own CA:

```sh
hh200 --cacert dev-ca.pem flow.hhs   # also trust this CA; certificates are still verified
hh200 --insecure flow.hhs            # skip verification entirely
```

- `--cacert PATH` takes a PEM file (one or more certificates) or a directory of them, adds them to
  the system store, and can be repeated. Host names are still checked. A path with no certificates
  is an error before anything is sent.
- `--insecure` keeps the connection encrypted but accepts any certificate, so anyone in the path can
  impersonate the server. hh200 prints a warning on every such run. Prefer `--cacert`.

Both apply to `--curl` runs too. Runs started from the dashboard always verify against the system
store. TLS 1.2 servers must support the Extended Main Secret extension (RFC 7627); older servers
fail with `peer does not support Extended Main Secret`.

## Instruction for coding agents
Paste this into `AGENTS.md` or `CLAUDE.md` to have a coding agent use hh200 for its one-off API
requests. It needs a build with `--call -`, which `v0.1.0` doesn't have. It is guidance, which an
agent can forget. To enforce it, add a deny rule or hook for `curl` in the agent's settings, and
leave a way through for the fallback cases below.

`````md
## HTTP requests from the shell: use hh200

For one-off requests to an HTTP API, run `hh200` instead of curl, wget or a Python/Node one-liner.
This is not about code you write, CI scripts, package managers, `git`, `gh` or your web-fetch tool.

Write the request in a quoted heredoc, so the shell leaves `$`, quotes and apostrophes alone.
`--call -` reads the script from stdin and prints the last response body. It records nothing.

```sh
# Headers, query, JSON body, accepted statuses: in this order
hh200 --call - <<'EOF'
POST http://localhost:9999/items
Accept: application/json
[Query]
dry_run: true
{ "title": "don't forget", "qty": 2 }
HTTP 200 201
EOF

# Form fields
hh200 --call - <<'EOF'
POST http://localhost:9999/login
[Form]
user: ann
pass: s3cret
EOF

# Any other one-line body goes between backticks
hh200 --call - <<'EOF'
PUT http://localhost:9999/items/5/tags
`["a", "b"]`
EOF

# Shell values: HH200_VAR_NAME for secrets, --var for the rest; both are {{NAME}} in the script
HH200_VAR_TOKEN="$TOKEN" hh200 --var "ID=$ID" --call - <<'EOF'
GET http://localhost:9999/items/{{ID}}
Authorization: Bearer {{TOKEN}}
EOF

# Capture a value, use it in the next request, check the last response
hh200 --call - <<'EOF'
POST http://localhost:9999/login
{ "user": "ann" }
HTTP 200
[Captures]
TOKEN: {{jsonpath "$.token"}}

GET http://localhost:9999/items/5
Authorization: Bearer {{TOKEN}}
HTTP 200
Content-Type: application/json
[Asserts]
>jsonpath "$.id" == 5
>header "X-Request-Id" not exists
{ "name": "milk" }
EOF
```

- Exit 0: every request passed its checks.
- Exit 2: the script doesn't compile, and nothing was sent. Show me the error word for word, then fix
  the script and run it again.
- Exit 1: a request or a check failed. stdout is empty; stderr says what came back, with the start of
  the response body. Report it.
- Only status 200 passes unless an `HTTP` line lists others: `HTTP 200 201 404`. For a request that
  creates or changes data, list every success status you expect.
- A failure can come after the server acted. Before repeating a request that changes data, check
  whether it took effect.
- stderr shows the first 20 lines or 1,000 characters of a body. To get an error body whole, list its
  status, as in `HTTP 200 404`.
- A literal `{{` is written `\{{`.
- A response may take 30 seconds to start. To allow more, or less, add `[Configs]` with
  `timeout: 120s` below the headers: it limits the whole response.
- If the response is a stream of server-sent events that doesn't end, add `events: 3` under
  `[Configs]` to stop after three. All must arrive within `timeout`, or 30 seconds without one.
- To see response headers, add `--verbose`: they go to stderr.
- Redirects are followed. To get the redirect itself, expect it: `HTTP 302`.
- `$NAME` in the script is plain text. Use `{{NAME}}`, and make sure the variable isn't empty.
- `{{NAME}}` from `--var` is a string: `{ "n": {{N}} }` sends `"5"`. Write a number in the script.
- `[Captures]` and `[Asserts]` need an `HTTP` line above them. Asserts take `==`, `!=`, `<=`, `>=`,
  `header "X" exists` and `header "X" not exists`. To check a header's value, write `Name: value`
  right after the `HTTP` line. A final `{ ... }` must be contained in the response JSON.
- This is not Hurl: write `HTTP 200`, not `HTTP/1.1 200` or `HTTP *`, and `{{ }}` around captures.
- URLs start with `http://`, `https://` or a `{{NAME}}` that does. Write a space as `%20`.
- `[Query]`, `[Form]` and `[MultipartFormData]` names and values are written as they are
  (`user[name]: ann b`): hh200 encodes them. `avatar: file,photo.png` uploads a file.

Use curl instead, and say why, when:

- hh200 isn't installed or won't start there (a container, CI, an ssh host)
- you need to watch a stream live: hh200 prints it once enough events arrived and the checks passed
- the script still doesn't parse after one fix; show the script, without secrets, and the error

A failed check or an unexpected status is a result to report, not a reason to switch to curl.
`````

## See also

<details>
<summary>
hurl https://github.com/Orange-OpenSource/hurl
</summary>
Requests in "simple plain text format". You could invoke hurl HTTP client
binary from your favorite general purpose language to achieve, for example,
parallel execution of hurl scripts.
</details>

<details>
<summary>
httpie https://github.com/httpie/cli
</summary>
"Make CLI interaction with web services as human-friendly as possible".
httpie resonates with people who have worked with curl or wget and find
their flags and quote escapes unpleasant.
</details>

<details>
<summary>
grafana/k6 https://github.com/grafana/k6
</summary>
Load testing engine providing JavaScript programming interface. To fully
live the term "load testing" (say, 6-digit number of virtual users), it can
act as the runner in an orchestrated, distributed load testing grid to
generate the traffic.
</details>

## LR grammar

hh200 grammar builds on [hurl's](https://hurl.dev/docs/grammar.html), which we're going to just trust to be consistent with
its parser implementation (a [handwritten](https://github.com/Orange-OpenSource/hurl/blob/master/packages/hurl_core/src/parser/primitives.rs) recursive descent parser).

### Syntax decision notes
URL fragments agree with https://hurl.dev/docs/hurl-file.html#special-characters-in-strings


### Development dependencies
- shelltestrunner (https://github.com/simonmichael/shelltestrunner latest github release: 1.11)

#### Database seeding

The root `package.json` is both the npm package manifest (see `releases/README.md`) and the db development setup: `npm install` in the repository installs the seeding tools, which are `devDependencies` and so never reach users of the published package.

### Package Build
Notable aspects:
- Uses `bel-expr` expression language
- Bundles with Language Server Protocol (`lsp`) for IDE support
```
stack build --ghc-options="-O2"
./package-release.sh <version string>  # ./package-release.sh v0.1.0

```

### Development
Developing a rule in the grammar is an activity of conservatively editing `src/L.x` and `src/P.y` at the following sites.

```haskell
-- src/L.x
tokens :-
    ...

data Token =
    ...
  deriving (Eq, Show)
```
```haskell
-- src/P.y
%token
    ...  { ... }

rule : ...
```
```sh
stack purge  # rm -rf .stack-work
HH200_SQLITE=$HOME/gh/hh200/live/prisma/app.db stack run -- --call 'POST http://localhost:9999/api/echo \n {"k":9}'
ghciwatch --command "stack repl" --watch . --error-file errors.err --clear  # fast feedback loop!
```
## Experiments
### Ocapi
Ocapi argument line is `L1: passive impossibility; L2: witness; T: active identifiability`

## ADR

Decided architecture records, split by component. Items still open are listed
under [For review](#for-review).

### Ocapi
| Decision                     | Context / trade-off                                                      | Evidence                      |
|---|---|---|
| TUI live verdict             | Simple streaming/batching once core is done.                             |                               |

### hh200
| Decision                                   | Context / trade-off                                                        | Evidence                                                 |
|---|---|---|
| Haskell + Stack build                      | Implementation language; against a pinned Stackage LTS.   | `package.yaml`, `hh200/stack.yaml`                       |
| Single-binary distribution                 | Ships as one binary, `npm install -g @mauikut/hh200`.                      | README, `releases/`, `package.json`                      |
| Alex lexer + Happy parser                  | Lexer/parser specs for the main language grammar.     | `src/L.x`, `src/P.y`                                     |
| BEL embedded expression engine             | `bel-expr` evaluates `{{ }}`, captures and asserts; regex/random/time helpers are planned. Compromises binary size. | `package.yaml`, `src/Hh200/Types.hs`                     |
| Grammar derived from hurl's                | Ecosystem story.                  | `src/P.y`, README "LR grammar"                           |
| Shared `http-client` Manager               | One Manager threaded as a Reader for connection reuse.                     | `src/Hh200/Http.hs`, `src/Hh200/Execution.hs`            |
| `ProcM = MaybeT (RWST Manager Log Env IO)` | Reader=manager, Writer=log, State=env; `MaybeT` short-circuits on failure. | `src/Hh200/Execution.hs`                                 |
| Fail fast, no skip                         | Failing fast, dodging skip-cases; compromises test percentage.             | `src/Hh200/Execution.hs`, README                         |
| Courier worker pool (`forkIO`)             | One courier per virtual user runs the whole Script.                        | `src/Hh200/TokenBucketWorkerPool.hs`, `src/Hh200/Cli.hs` |
| Unix Domain Socket control channel         | Pause/resume/stop via `/tmp/uds_socket`.                                   | `src/Hh200/Cli.hs`, `src/Hh200/Dashboard.hs`             |
| SQLite persistence (`sqlite-simple`)       | Runs in SQLite; `HH200_SQLITE` or XDG data dir.                            | `src/Hh200/Database.hs`                                  |
| Scotty dashboard                           | Serves a SvelteKit SPA from `min/` with a JSON API.                        | `src/Hh200/Dashboard.hs`                                 |
| Questions                                  | `/` lists the `.hhs.md` documents under `HH200_SCRIPT_ROOT` with their latest answers; `/question?path=` shows, runs and answers one. | `src/Hh200/Questions.hs`   |
| SSE stream                                 | Hardcoded placeholder: `/api/sse` streams a static JSON blob; live run events are not wired.                                          | `src/Hh200/Dashboard.hs`                                 |
| LSP server (stdio default, TCP debug)      | Launched via `hh200 lsp` (stdio) or `hh200 lsp --tcp PORT`. Advertises `textDocumentSync` (Full), diagnostics, range formatting, definition and references. Hover, completion and document symbols aren't implemented. | `src/Hh200/LanguageServer.hs`, `src/Hh200/Scanner.hs`, `src/Hh200/Cli.hs` |
| JSON structural subset assertion           | Response body asserted as `⊆`, not exact equality.                         | `src/Hh200/Execution.hs` `jsonSubset`                    |
| Case-insensitive header keys               | Header maps keyed by `CaseInsensitive.CI ByteString`.                      | `src/Hh200/Execution.hs`                                 |
| Runtime host info collection               | hostname/os/arch/uptime gathered for debugging leads.                      | `src/Hh200/Scanner.hs`                                   |
| Single-machine load (distributed = v2)     | Distributed load generation deferred to a future version 2.                | README diagram                                           |
| Script and file path policy                | Dashboard runs only read scripts, and files those scripts name (`file,`/`base64-file,`), under `HH200_SCRIPT_ROOT`, checked after `canonicalizePath`. The CLI isn't confined. | `src/Hh200/Runner.hs`, `src/Hh200/Inputs.hs`             |

### For review

Open design decisions for the Run screen (start-a-run-from-the-server) vertical slice.

| Decision (open) | Recommended default | Trade-off |
|---|---|---|
| Launch mechanism | In-process `forkIO` of couriers, reusing `courier` + a shared `TVar RunState` | Lifecycle/leak risk inside the server vs. subprocess isolation (a subprocess must poll SQLite for status). |
| Rate-limit source & precedence | `--rate` flag + optional script-header key; precedence `env > flag > header > default (unlimited)` | No rate limit exists today, so the plan endpoint returns "unknown" until this lands. |
| Concurrent runs | One at a time; `409` if a run is already `running` | Prevents parallel load tests but matches the single `RunState` model. |
| Run name uniqueness | Non-unique; auto-generate when blank | Possible display ambiguity vs. blocking re-runs. |
