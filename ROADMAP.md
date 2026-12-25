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
  `ReportSpec`, but no test reads a captured run back from SQLite to show `Authorization` stored
  as `[REDACTED]`. `ForegroundRunSpec` already reads runs back and is a good place for it.
- **Memory:** `rqBody` (`Types.hs`) is a `String`, so a multi-megabyte attachment costs tens of MB
  per in-flight request. Switching bodies to `Text` is a separate refactor.

## Fetching a body for a pipe (`hh200 … | sh`)

`hh200 -o - -C 'GET URL' | sh` stands in for `curl -fsSL URL | sh` (`fetchBody` in `Runner.hs`,
`FetchBodySpec`): the body is read whole and written only when every check passed, and nothing is
recorded. What's left is the curl front end:

- **curl flags with meaning:** `--curl` ignores `-f`, `-L`, `-s`, `-S` (`ignoredFlags` in
  `Curl.hs`). hh200 always follows redirects and always fails on an unexpected status. Decide
  whether a snippet without `-L` should stop at a redirect, and without `-f` should accept any
  status.
- **`-o` inside a snippet:** `curl -o FILE URL` in a `--curl` snippet should set the CLI's `-o`.

## One-off requests: hh200 where you would type curl

Goal: a standing instruction to a coding agent (Claude Code, opencode) that replaces curl with
hh200. Its purpose is to put our language and its compiler errors in front of us every day, in a
tool we already use. The README has the instruction ("Instruction for coding agents"); it uses
`hh200 --call -` with the script in a heredoc.

There is no `hh200 curl ARGS` command and no fallback exit code: both would route around the compiler.
A request `.hhs` can't express is a gap to report, and closing it means extending the language.

### The rule for flags

**What is sent, and what counts as success, is written in the script. Flags control only how hh200
runs it and what it prints.** Test for a new flag: if it would change the bytes of a request, which
requests are made, or whether a response passes, it belongs in the grammar.

- **No flag, ever, for:** method, headers, body, query, cookies, auth, redirects, accepted statuses,
  request timeouts, compression.
- **New flags have a long, readable name and no short form.**
- **Planned:** `--quiet` (errors only).
- **Existing and fine:** `--call`, `--verbose`, `--record`, `--output`, `--version`, `--var` (an input to the script),
  `--nvu` and `--duration` (how often it runs).
- **Also fine:** `--insecure` and `--cacert` say whom this machine trusts, not what is sent.
  `--insecure` lost its short form, `-k`, which was curl's spelling.

`--curl` reads curl's flags as a foreign source format, for moving a snippet to `.hhs` with
`--emit-hhs`. The standing instruction doesn't use it, and it gets no new flags for this goal.

### Compiler errors

Landed (`src/Hh200/Diagnose.hs`, `DiagnoseSpec`): the CLI, MCP `validate_script`, the language server
and the dashboard's run plan word a failure the same way, with a hint for common mistakes, and the
CLI exits with 2 when a script doesn't compile. When daily use turns up a message that didn't help,
add the script to `DiagnoseSpec` with the message it should have had.

### Running a one-off

Landed (`runOnce` in `Runner.hs`, `Report.hs`, `FetchBodySpec`, `e2e.test`): `--call -` reads stdin;
`--call` prints the last body only if every check passed, sends only the script's headers, and
records nothing without `--record`; a failed check says what came back. `http-client` still adds
`Accept-Encoding: gzip`. Without an `HTTP` line, 200 is the only status that passes, by choice.

### Gaps in the language

What an everyday curl command needs and `.hhs` can't say yet:

| Need | curl | `.hhs` today | Proposal |
|---|---|---|---|
| Accept any status | the default | `HTTP *` is a lexical error | `HTTP *` |
| Basic auth | `-u me:pw` | encode it by hand | `[BasicAuth]` `me: pw`, as in hurl |

Headers (repeated too), JSON and text bodies, `[Query]`, `[Form]`, `[MultipartFormData]`,
`[Cookies]` and a body read from a file (`[Vars]` with `file,PATH`) are already covered. So is a
redirect itself: a script that expects one (`HTTP 302`) doesn't follow it. Response headers are
output, so `--verbose` shows them. `[Configs]` `timeout: 60s` gives up on (or waits longer for) a
response, and `\{{` is a literal `{{`. `events: 3` reads that many server-sent events from a stream
that may never end. What's left for curl is watching a stream live: `--call` prints a body only once
it is whole and checked. Asserts can't look inside events yet.

Next is `HTTP *`, then whatever daily use turns up first. `--quiet` doesn't exist yet either.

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

## 10k concurrent connections per process

Target: one `hh200` process holds **10,000** HTTP connections open at once (one per virtual user)
to **one** target `ip:port` from **one** source address, on Linux, native Windows and WSL2, without
OS tuning except where the table below says a platform can't. `http-client` speaks HTTP/1.1 only, so
open connections = requests in flight. Going above 10k per process is a separate goal, picked once
the benchmark reports per-VU memory. "Scaling out" below covers going past one process.

10k is the largest round number that fits the tightest default limit on Linux and native Windows
with headroom. WSL2 in mirrored networking mode can't reach it against one target (see the table).

### Limits by platform

(m) measured on a WSL2 dev machine, Dec 2026; (d) documented OS default; (e) estimate that the
benchmark must replace.

| | Linux | Native Windows | WSL2 |
|---|---|---|---|
| Ephemeral ports, per source address | 28,232 (d), counted per destination | 16,384 (d), one pool shared by all destinations and every other app | NAT mode: Linux's range, then Windows' NAT (e). Mirrored mode: a 4,096-port slice of Windows' range (m); widening it risks collisions with Windows |
| Connection tracking | only with `nf_conntrack` loaded (Docker, firewalls): `nf_conntrack_max`, 64k–256k (d) | none for plain outbound (e) | 262,144 (m), plus the Windows stack in mirrored mode (unknown) |
| Handshake CPU | limits ramp-up speed, not the count: low thousands of TLS handshakes/s per core (e) | same | same |
| Memory per connection | a few KB of kernel memory per idle socket (e), plus hh200's: see WSL2 | not yet measured | hh200: ~58 KB live heap and 110–180 KB RSS per VU (m, up to 4,000 connections), so 1.1–1.8 GB at 10k (e). The VM gets half of host RAM by default (6 GB on the dev machine (m)) |
| File descriptors / handles | soft limit often 1,024 (d) | bounded by memory | 1,048,576 on the dev machine (m) |
| GHC I/O manager | epoll | the default manager may block an OS thread per waiting socket call (unverified); WinIO (`+RTS --io-manager=native`) doesn't | epoll |

What 10k means on each platform:

- **Linux:** out of the box once `RLIMIT_NOFILE` is raised (item 4 below).
- **Native Windows:** out of the box if the I/O manager row checks out. The 16k pool is shared with
  everything else on the machine, so the pre-flight check must read what's free, not the range.
- **WSL2:** NAT mode like Linux. Mirrored mode: 4k per target. 10k needs three target addresses,
  or `networkingMode=nat` in `.wslconfig`. The pre-flight check says so; hh200 doesn't change WSL
  settings.

### Work, in order

1. **Measure first.** `bench/Connections.hs` runs the `hh200` binary at `nvu = N` against a
   local warp server and reports time-to-all-connected, requests/s, peak RSS and live heap (total
   and per VU), cores busy and GC share:
   `stack bench --ba "--hh200 $(stack path --local-install-root)/bin/hh200"`. Every step below
   should move a number it prints. Linux and WSL2 only (`/proc`, `RLIMIT_NOFILE`); native Windows
   comes with item 2. First results, WSL2 mirrored, 20 cores, 6 GB, 20 s runs (Dec 2026):

   | VUs | all connected after | req/s | peak RSS | live heap per VU | cores busy | GC share |
   |---:|---:|---:|---:|---:|---:|---:|
   | 1 | 0.05 s | 180 | 67 MB | | 0.1 | 4% |
   | 1,000 | 0.42 s | 4,976 | 229 MB | 57 KB | 3.2 | 10% |
   | 4,000 | 0.97 s | 4,587 | 488 MB | 61 KB | 3.5 | 22% |
   | 10,000 | never (4,094 open) | 3,481 | 964 MB | | | |

   - **Ports bind first on mirrored WSL2**, as the table predicted: 10k VUs never got past 4,094
     open connections.
   - **Memory at 10k isn't measured yet.** The 10,000 row holds only 4,094 connections; its other
     VUs were failing to connect, so its 964 MB isn't the cost of 10k connections (and it has no
     per-VU figure). The 1,000 and 4,000 rows suggest 1.1–1.8 GB, which would fit. Rerun it where
     10k connections open (Linux, or `networkingMode=nat`).
     What the 58 KB of live heap per VU is hasn't been looked at (thread stacks,
     `http-client` buffers, the per-iteration `Env`, item 7).
   - **Throughput stops at ~5k req/s, whatever the VU count**, with 3.5 of 20 cores busy and GC
     under a quarter of that, so something serializes. Suspects: the capture path (one shared
     `TQueue` and sequence `TVar` for every request, one SQLite writer; item 6), and the
     benchmark's own server (not ruled out; no other load tool was at hand). Next: a switch that
     turns capture off, to A/B it. One VU tops out at ~200 req/s because `courier` sleeps 4 ms
     after every iteration.
2. **Native Windows builds and runs.** CI is Ubuntu-only and nothing checks a Windows build. Add a
   `windows-latest` job. Known risk: `Control.hs` uses `AF_UNIX` sockets (Windows has them since
   Windows 10 1803; check that the `network` package supports them there, or use a named pipe).
   Then settle the I/O manager row; if it binds, link Windows builds with
   `-with-rtsopts=--io-manager=native`.
3. **Pre-flight check.** Before a run, compute the per-target connection budget on the current OS:
   port range (`/proc/sys/net/ipv4/ip_local_port_range`; on Windows
   `netsh int ipv4 show dynamicport tcp`, minus ports in use) times the number of source
   addresses, and the fd limit. Detect WSL mirrored mode. Warn when `nvu` exceeds about 80% of the
   budget, and name the fix in the warning.
4. **Open files** (Linux, WSL2): raise the soft `RLIMIT_NOFILE` to the hard limit at startup.
5. **Ramp-up on the CLI.** Dashboard runs stagger VUs (`rampUp`); `runForeground` starts all of
   them at once, so 10k VUs send 10k SYNs and TLS handshakes in one burst. Add `--ramp-up`.
6. **Capture under load.** Every request goes into one unbounded `TQueue` with up to 64 KB of each
   body, drained by one SQLite writer (batched in transactions). At 3k requests/s that's up to
   ~400 MB/s of bodies. If the writer falls behind, memory grows without bound. Bound the queue,
   and in load runs record bodies only for failures and a sample.
7. **Per-VU memory.** Bodies as `String` (`rqBody`, see the Resend section) and the per-iteration
   `Env` are the likely costs; the benchmark will tell.
8. **`--source-addr`** (repeatable): VU *i* binds its manager's sockets to address *i mod n*,
   round-robin, which multiplies the per-target port budget by *n*. Linux and native Windows. On
   mirrored WSL2 the addresses have to exist on the Windows host.

Done: VUs share one TLS context (`Http.managerFactory`). Before that, each VU's manager parsed its
own copy of the system CA store: 1,000 VUs took 13.7 s and 1.47 GB live before sending a request.
Now that takes 0.3 s and 2 MB.

## Request-count and arrival-rate runs

Requirements usually come as "N requests in T", which is about throughput, not connections (see the
guide below). Today hh200 can't express that directly:

- **`--requests N`**: stop after N requests across all VUs. Today a run stops on `--duration`, or
  after one pass per VU.
- **`--rate R`** (requests/s, open model): send at R whatever the response time, with `--nvu` as
  the cap on concurrency. Today VUs are closed-loop: each sends its next request when the last one
  returns, so throughput is `nvu / latency`, and it drops when the server slows down, which hides
  the slowdown a load test is looking for. `TokenBucketWorkerPool` has a token bucket, but runs
  don't use it (`runRateLimit` is always 0).
- **Report** the achieved rate against the requested one, and count requests that went out late
  because all `nvu` connections were busy.

## Scaling out past one process

For targets one process can't hold: several `hh200` processes, on one machine or several.

- **`--start-at TIME`** so processes start together. NTP-synced clocks are enough at
  one-second granularity.
- **`hh200 merge a.db b.db ...`**: each process writes its own SQLite file; merge them into one run
  for one report.
- **`--shard i/n`**: each process takes its share of `--rate`, `--requests` and `--nvu`.

Several processes on one machine and one source address share that address's port budget, so they
add CPU and memory, not ports. Give each its own `--source-addr`.

## Guide: sizing a load requirement

How to turn a business requirement into hh200 settings. Flags marked *(planned)* come from the
sections above; the rest works today. Move this to user docs once those land.

### 1. Restate the requirement as a rate

"A million parallel requests in under 5 minutes" can mean three things. Ask which:

- **Volume:** 1M requests done within 5 minutes. That's a sustained rate: 1,000,000 / 300 s ≈
  **3,334 requests/s**. Almost always what's meant.
- **Peak:** a burst ("everyone opens the app at 9:00"). Ask for the peak requests per second, not
  a total.
- **Truly simultaneous:** 1M requests in flight at the same instant, which over HTTP/1.1 means 1M
  open connections. Rare as a real need; see step 4.

### 2. Get concurrency from Little's law

Connections needed = rate × response time. At 3,334 requests/s:

| Response time | Connections |
|---|---|
| 50 ms | 167 |
| 200 ms | 667 |
| 1 s | 3,334 |
| 3 s | 10,000 |

Size by the slow end (p99), because slow responses hold connections longest. So the volume reading
fits in one process, well under 10k connections, unless responses take over 3 s, by which point the
target has failed the test anyway. No tricks needed for connections. Throughput is the tighter
limit today: one process topped out at ~5k req/s in the benchmark (item 1 above), so 3.4k req/s
fits with little margin. Until that ceiling moves, quote two processes.

Today (closed model): `hh200 script.hhs --nvu 1000 --duration 300`. Each VU repeats the script, so
requests = iterations × requests per script. Check the run's request count reached 1M; if not, raise
`--nvu`. Limits until the planned flags land: the run can't stop at exactly 1M (`--requests`
*(planned)*), and the rate drops if the server slows down (`--rate` *(planned)*). Keep body capture
in mind: 1M captured requests is 1M rows, and up to 64 GB if every body is 64 KB.

### 3. When one process isn't enough, in order of cost

1. **One target, more connections than its port budget:** more source addresses (`--source-addr`
   *(planned)*), or more target addresses. If the target sits behind several IPs or load balancers,
   split the VUs across them (one script or one process per address: round-robin by hand).
2. **More than 10k per process:** more processes, each with its own source address.
3. **More than one machine holds:** one process per machine, each with a share of the rate,
   started together and merged afterwards (`--start-at`, `--shard`, `merge` *(planned)*).

### 4. The truly simultaneous reading

1M open connections at 10k per process is 100 processes, spread over enough machines and source
addresses that ports and memory fit. Say so in the quote. Also:

- The target has to accept 1M connections. It's usually the first thing to break, and that may be
  the finding.
- A CDN or load balancer in front may rate-limit it or treat it as an attack. Get written
  permission from whoever runs the target and its hosting provider before running it.
- HTTP/2 would carry ~100 streams per connection and cut the connections ~100×, but `http-client`
  doesn't speak it.

### 5. Watch the generator, not just the target

If the load machine's CPU is saturated, the response times measure hh200, not the target. Keep it
under ~70%, and heed the pre-flight warnings. Run the generator near the target (same region or
network), so the latency you measure is the server's and not the internet's.
