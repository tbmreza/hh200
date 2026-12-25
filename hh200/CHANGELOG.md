# Changelog for `hh200`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## Unreleased

### Added

- `[Load]` (`users`, `within`) and `[Specs]` (`failed == 0`, `p95 <= 1s`) above the first request make a
  script a load test with a verdict: passed (exit 0), failed (1), or inconclusive (3) when hh200 or its
  machine, not the target, went wrong.
- A file named `.hhs.md` is a document: Markdown with the script in its `hhs` code blocks. Links in a quote,
  such as `[at the same time](#within)`, say which lines stand for which words, and the report shows both.
- `agreed: 10s by Dana at 2026-12-25 08:36` below a `[Load]` or `[Specs]` line records who accepted it.
- `hh200 browse` opens on Questions: every `.hhs.md` document under `HH200_SCRIPT_ROOT`, with the answer of
  its latest run. A question's page shows how each phrase was tested and who agreed, runs it, and has the
  answer as a page to download. Runs from the command line and the dashboard both count.
- A checkbox on a question's page agrees to a difference: it writes `agreed: 10s at` and the time below the
  line in the document, and unticking deletes that line. Another number of seconds can be tried
  first; ticking writes it as `within`. A document that changed meanwhile is left alone.
- The dashboard runs `[Load]` scripts, and each such run keeps its verdict.
- Each recorded run keeps a copy of its script; `/api/runs/:id` returns it as `script`.

### Changed

- `hh200 browse` listens on 127.0.0.1 only. It used to answer anyone on the network, with no login.
  It also refuses requests that other websites send through your browser.
- A script that doesn't compile is reported with its file, line and column, the source line, and a
  hint for common mistakes, instead of a list of parser tokens. `hh200` then exits with 2, and
  nothing was sent; a failed request or check still exits with 1. `--curl` snippets do the same.
- `HTTP 2000` and `HTTP 200 OK` are compile errors. The first used to be sent and then fail; the
  second expected an empty header named `OK`.
- A script that expects a redirect (`HTTP 302`) gets the redirect itself. It used to be followed
  first, so such a check could never pass.
- A header or field whose name starts with `http`, such as `http-referer: https://a.example`, is no
  longer read as a second request.
- Requests go out as the script says in more cases. Before:
  - `[MultipartFormData]` was always sent as a `POST`, and with two `Content-Type` headers if the
    script had one. The script's type now gets the boundary.
  - `post http://...` was sent with a lowercase method.
  - `[Cookies]` and a `Cookie` header went out as two headers.
  - A 302 turned any method into a `GET`, so a redirected `PUT` passed without updating anything.
    Now only a `POST` changes.
  - A fenced body with only `{{NAME}}` lost its last line break.
- These are compile errors, as only one part was sent or checked: two bodies in one request (`[Form]`
  with a JSON body, say), and a section given twice.
- `--curl` reads `-dVALUE` as a `POST` and `$'...'` escapes, and joins the lines that `-d @-` reads, as
  curl does. `--emit-hhs` refuses a header `.hhs` can't hold, such as `options`.
- `note:` with nothing after the colon is an empty value; it was a compile error without a trailing space.
- `[Form]`, `[Query]` and `[MultipartFormData]` take names such as `user.name`, `filter[a]`, `$top` and
  `options`. Only spaces, `=`, `{` and `}` can't be in one. In any section, an unsupported name gets an error that says what is
  wrong with it, and a hint.
- `[Configs]` `events: 3` reads that many server-sent events, then closes the connection and runs the
  checks, so a stream that never ends can be tested. It asks for no compression, unless the script
  sets `Accept-Encoding`.
- `[Configs]` `timeout: 60s` limits how long a whole response may take. Any other `[Configs]` entry
  is a compile error; they used to be ignored.
- `\{{` is a literal `{{` in a body, header or section value. In those, except a JSON body, two
  backslashes before a template now mean one, and one means the escape.
- `--curl` accepts a literal `{{` in a body or header.
- `--verbose` shows each request and response, status and headers, on stderr.
- `--insecure` has no short form anymore (it was `-k`).
- `--call` prints the last response body, as `--output -` does, and no longer records the run;
  `--record` does. `--call -` reads the script from stdin. With `--nvu` or `--duration`, `--call`
  is a recorded load run as before.
- A failed check says what came back and what was expected, with the start of the response body,
  instead of printing Haskell values and the script's request.
- A request without a body has no `Content-Type` (it was `text/plain`), and one sent by `--call` or
  `--output` has no `x-hh-vu`.
- A `[Captures]` or `[Vars]` entry that is exactly one `{{ }}` template keeps the value's JSON
  type. `ID: {{jsonpath "$.id"}}` on `{"id": 5}` binds the number `5`, so `>jsonpath "$.id" == ID`
  passes; before, it bound the string `"5"` and the assert failed. As a result:
  - `{"id": {{ID}}}` in a JSON body sends `5`, not `"5"`; a captured object or array is spliced as
    JSON, not as a quoted string.
  - A capture of a missing value is `null`, not the string `"null"`.
  - An assert comparing a numeric capture with a string, like `ID == "5"`, now fails.

  An entry with text around its template, like `TOK: Bearer {{...}}`, is still a string, and a
  number still appears as `5` in a URL, header or query.
- An `[Asserts]` line that isn't one whole expression (`>jsonpath "$.id" > 100`, a misspelled
  `jsnpath`) is a parse error, a name nothing binds stops the request, and a line passes only if
  its value is `true`. All of these used to pass.
- `null` in an expected JSON body matches only `null`, not any value.
- Double quotes around a request header, query, form or cookie value are sent, not stripped.

### Fixed

- An invalid URL, or a missing `[MultipartFormData]` file, exited 1 without a message.
- A URL with a query was recorded with two question marks (`/a??q=1`).
- `[Query]` on a URL that has a query sent `?a=1?b=2`; it sends `?a=1&b=2`.
- A repeated query, form or header name sent one glued value (`tag=ab`); each line is sent.
- A space in a URL cut it short and sent the rest as an empty header; it is a parse error.
- Non-ASCII arguments, variables and scripts were sent corrupted, or not read, without a UTF-8 locale.
- `Authorization`, cookies and other credential headers followed a redirect to another host.

## 0.1.0.0 - YYYY-MM-DD
