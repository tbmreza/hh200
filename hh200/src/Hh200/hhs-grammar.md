# hh200 grammar (`.hhs`)

An hh200 script is a sequence of *call items*; each describes an HTTP request
and, optionally, the response to expect.

```
script    := [load] call_item (newline+ call_item)*
call_item := [name | deps "then" name] request [response]
request   := [method] url newline [headers] [squares] [body] newline
response  := ["HTTP" codes newline] [headers] [squares] [body] newline
```

- `method` is `GET POST PUT DELETE PATCH OPTIONS HEAD TRACE CONNECT`
  (case-insensitive), default `GET`.
- `url` starts with `http`, or, after a method, with a `{{ }}` template,
  so one script can target several hosts: `GET {{BASE}}/api/feed`. The
  template must render to the start of a URL, scheme included. Without a
  method, a line starting with `{` is a body.
- `codes` is a list of expected status codes, three digits each; default `200`.
  The reason phrase isn't written: `HTTP 404`, not `HTTP 404 Not Found`.
- `url` ends at the first space: write one as `%20`. `[Query]` entries are added
  to a query the URL already has.
- `headers` are `Key: value` lines. A repeated name in the headers, `[Query]`,
  `[Form]` or `[MultipartFormData]` is sent once per line, in order. Double
  quotes are part of the value (`If-None-Match: "abc"`), except around a
  `[Vars]`, `[Captures]` or `[Configs]` value or an expected response header,
  where one pair only delimits it (expect a quoted one with `ETag: ""abc""`). A
  name repeated in `[Vars]` or `[Captures]` takes its last value.
- A name in `[Query]`, `[Form]` or `[MultipartFormData]` can be anything without spaces, `=`, `{` and `}`
  that doesn't start with `[`, `#`, `"`, a backtick, `>` or `\`: `user.name`,
  `filter[a]`, `$top`. It is percent-encoded, except in `[MultipartFormData]`, where
  only a `"` is (`%22`). In other sections and in headers,
  names are letters, digits, `-` and `_`, and method names and section names
  are reserved.
- Each section is written once per item, and a request has one body: `[Form]`,
  `[MultipartFormData]` or `body`.
- A response `body` is a subset of the JSON to expect; `null` matches only
  `null`.
- Redirects are followed, unless `codes` names one (301, 302, 303, 307, 308):
  then the response is the redirect itself, so `HTTP 302` with `Location: /new`
  checks where it points. The method stays the same, except that a 303, or a 302
  after a `POST`, is followed with a `GET`. A followed one to another host goes without `Authorization`,
  `Cookie` and the other credential headers (names ending in `api-key`,
  `-token`, `-secret`).
- `body` is a JSON `{ ... }` object, or text: see [Text bodies](#text-bodies).
- Request `squares`: `[Configs] [Query] [Form]|[FormParams]
  [MultipartFormData] [Cookies] [Vars]`.
- Response `squares`: `[Captures] [Asserts]`.
- `[Configs]` takes `timeout: 60s` (or `500ms`, `2m`): how long the whole
  response may take, redirects and body included. Without it, only the
  start of the response is limited, to 30 s.
- `[Configs]` also takes `events: 3`, for a stream of server-sent events that
  may never end: the response is complete after 3 events, and hh200 closes the
  connection. The checks then run, and the body is those events. Fewer before
  the stream ends or the `timeout` (30 s if not set) is a failure. Comments and
  events without `data` don't count. The body isn't JSON, so `jsonpath` doesn't
  read it.

`hh200 --call SCRIPT` takes the script itself, or `-` to read it from stdin. It
prints the last response body if every check passed, and records nothing
without `--record`. A request without a body is sent without a `Content-Type`.

A script that doesn't compile sends nothing: hh200 prints where it stopped and
a hint, and exits with 2. A failed request or check exits with 1.

## Load runs

`[Load]`, above the first request, makes the script a load test that ends with
a verdict:

```hhs
[Load]
users: 1200
within: 10s

[Specs]
failed == 0
p95 <= 1s

POST http://localhost:8080/orders
{ "item": "mug" }
HTTP 201
```

- `users` each run the script once, from the first request to the last.
- `within` spreads their starts evenly over that time. Without it, or with
  `0s`, everyone starts at the same instant.
- `[Specs]` is what the whole run must meet, one per line:
  - `failed <= 5`, `failed <= 1%` or `failed == 0`: users whose script failed.
    Without such a line, `failed == 0` applies.
  - `p95 <= 1s` (`p1` to `p99`, `<=` or `<`): response times over all requests,
    from sending one to the end of its response. A request without a response
    counts as slower than any limit.

The verdict is printed on stdout and sets the exit status:

- `passed` (0): every spec holds.
- `failed` (1): a spec doesn't.
- `inconclusive` (3): hh200's own side went wrong, so the run says nothing about
  the target: a user started more than 100 ms late, this machine ran out of
  files or ports, a request couldn't be made (an unbound variable, say), or the
  run was stopped. Only wrong answers, enough of them to break the `failed`
  spec, still make such a run `failed`.

An `agreed` line records that someone accepted the line above it, `users`,
`within` or a spec: `agreed: 10s by Dana at 2026-12-25 08:36:14 +07:00`. It
repeats the value, so that when the line changes, the report says that the new
value isn't agreed. The name, the time of day and the offset may be left out.
The dashboard writes these lines too, without a name, when you tick a line as
agreed, and deletes them when you untick it. Agreements never change the verdict.

`--nvu`, `--duration` and `--output` can't be combined with `[Load]`. Neither can
other numbers in the dashboard's New run form: use 1 user, no duration and no
ramp-up, and the script's own load applies.

## Documents

A file whose name ends in `.hhs.md` is Markdown with the script in its `hhs`
code blocks, beside the words of whoever asked for the test:

~~~markdown
# Does checkout hold up on payday?

> It has to [work](#failed,p95) for [1,200 users](#users) [at the same time](#within).

```hhs
[Load]
users: 1200
within: 10s
agreed: 10s by Dana at 2026-12-25 08:36

[Specs]
p95 <= 1s

POST http://localhost:8080/orders
{ "item": "mug" }
```
~~~

- The `hhs` blocks, from top to bottom, are one script. Everything else is left
  out, other code blocks too. A `hhs` block starts at the left margin and is
  followed by an empty line. If the script has a fenced text body, open and
  close the block with four backticks.
- In a block quote, a link to `#users`, `#within`, `#failed` or a percentile such
  as `#p95` says which lines stand for the linked words; put commas between
  several names. A link to anything else starting with `#` is an error.
- The report ends with the question, phrase by phrase, and says which lines
  aren't agreed. A line needs no agreement if it has the number the phrase says,
  or takes nothing away: `within: 0s` and `failed == 0`. Lines that no phrase
  links to are listed as added.

## Text bodies

A body that isn't JSON is written between backticks, and sent byte for byte.
On one line, the text between the backticks is the body, with no newline:

```hhs
POST http://localhost:8080/login
Content-Type: application/x-www-form-urlencoded
`user=ann&pass={{PASS}}`
```

Over several lines, the lines between two ```` ``` ```` fence lines are the
body, each with its own line ending, so this body is `"data on stdin\n"`:

````hhs
PUT http://localhost:8080/upload
```
data on stdin
```
HTTP 200
````

Inside, `#` and `{` are text, and blank lines are kept. The fences stand alone
on their lines (trailing spaces aside); an opening fence with text after it,
or one with no closing fence, is an error. A one-line body can't hold a
backtick, and a fenced body always ends with a line ending.

`{{NAME}}` in a text body is replaced by the value's text (anything but a
string by its JSON). The default `Content-Type` is `text/plain`, unless the
text starts with `{` or `[`: then it is filled in like a JSON body and sent
as `application/json`. Set `Content-Type` to send it as something else.

A line of words under a request, without backticks, doesn't parse: before
text bodies, `data on stdin` was read as three empty headers.

## Literal braces

`\{{` is a literal `{{`, in a body and in the values of headers and sections:

```hhs
POST http://localhost:8080/templates
{ "text": "Dear \{{customer}}, from {{SENDER}}" }
```

sends `Dear {{customer}}, from ` and the value of `SENDER`. A lone `}}` needs
nothing. For a backslash right before a template, write two: `C:\\{{DIR}}`. In a
URL, write `%7B%7B`. An expected response body has no templates, so `{{` is
already literal there.

## Item names

A call item can be named with a quoted string, on the line above its request
or on the same line. `"a" "b" then "c"` names the item `c` and says it depends
on `a` and `b`:

```hhs
"post_update"
POST http://localhost:8080/api/updates
{ "body": "hello" }
HTTP 201
[Captures]
UPDATE_ID: {{jsonpath "$.id"}}

"post_update" then "read_feed"
GET http://localhost:8080/api/feed
HTTP 200
```

Items run in file order, so a dependency must name an earlier item, and each
name may be used once; otherwise the script doesn't parse. Names label the
item in error messages.

## Variables

`{{NAME}}` in a URL, header, request square, or body is replaced by the value
bound to `NAME`. Names are bound by:

- `--var NAME=VALUE` on the command line (repeatable), and environment
  variables named `HH200_VAR_NAME`, bound as `NAME`. `--var` wins.
- `[Vars]` in a request, evaluated just before that request is sent.
- `[Captures]` in an earlier response.

A request that uses a bare `{{NAME}}` that nothing bound is not sent: hh200
names the variable and exits non-zero. In a JSON body, a value inside a string
is escaped as string content; outside a string it is inserted as JSON. A body
that is a single template, such as `{{BODY}}`, is that value: a string as its
text (so `--var 'BODY={"a":1}'` sends the object), anything else as JSON. Its
default `Content-Type` is `application/json` if the result is JSON, else
`text/plain`.

### `[Vars]`

Each entry is rendered with the variables bound before the block, so it can use
external variables and earlier captures, but not another entry of the same
block. Two value forms read files:

- `file,PATH` binds the file's text (it must be UTF-8).
- `base64-file,PATH` binds the base64 of the file's bytes, e.g. for an email
  attachment.

Relative paths resolve against the script's directory (the working directory
for `--call` snippets). Dashboard runs only read files under
`HH200_SCRIPT_ROOT`.

```hhs
POST https://api.resend.com/emails
Authorization: Bearer {{RESEND_API_KEY}}
Content-Type: application/json
[Vars]
IMG_BASE64: base64-file,photo.png
{
  "from": "sender@example.com",
  "to": ["recipient@example.com"],
  "subject": "Email with local image",
  "attachments": [ { "filename": "photo.png", "content": "{{IMG_BASE64}}" } ]
}
HTTP 200
```

## curl snippets

`hh200 --curl FILE` (or `-` for stdin) runs a curl command instead of a
`.hhs` script, without a shell. `--emit-hhs` prints the `.hhs` equivalent,
with a body that isn't a JSON object written as a [text body](#text-bodies).
The accepted subset:

- `NAME=value` and `export NAME=value` on their own lines, before the curl
  command. `NAME=$(base64 -w 0 PATH)` (also `-w0`, `-i PATH`, `< PATH`)
  becomes `[Vars]` `NAME: base64-file,PATH`.
- One `curl` command, with `\` line continuations, `'...'` and `"..."`
  quoting, and `$NAME` / `${NAME}`, which become `{{NAME}}`.
- Flags: the URL, `-X`, `-H`, `-d` / `--data` / `--data-raw` /
  `--data-binary` / `--json`, and `--url`. `-s -S -v -L -f -i` are ignored.
- `--data-binary @-` with a heredoc (`<<EOF`, `<<-EOF`, `<<'EOF'`).

Pipes, `;`, `&&`, other command substitutions, redirections and other
flags are refused with a line and column.

## Expressions (BEL)

Used in `{{ ... }}` interpolation, `[Captures]` values, and `[Asserts]` lines.

### Operators (highest binding first)

| Power | Operators | Assoc |
|---|---|---|
| 20 | `*` `/` | left |
| 10 | `+` `-` | left |
| 5  | `==` `!=` `<=` `>=` | left |

Prefix: `-` (negate), `debug`, `jsonpath`. Postfix: `copy`.
Special: `header "X" exists`, `header "X" not exists`.

### Literals

numbers, `"strings"`, `true`, `false`, `null`, identifiers. (JSON arrays
and objects are values produced by `jsonpath` and captures, not literals.)

### Asserts

An `[Asserts]` line is `>` and one expression, and passes only if its value is
`true` (or, for a line ending in `copy`, isn't `false`). A line that isn't one
whole expression, such as `>jsonpath "$.id" > 100`, is a parse error. A name
that nothing binds stops the item before it is sent, like a `{{NAME}}`.

### Built-ins

- `jsonpath "$.x"` — first JSONPath match in the response body, else `null`.
- `debug <expr>` — print and mark the assertion passed.
- `<expr> copy` — copy the result to the clipboard.
- `header "X" exists` / `not exists` — response-header presence.

### Planned (not yet wired into the evaluator)

- `today()`, `year()`, `dayOfMonth()` — calendar date helpers.
- `timestamp()`, `duration()`, `dateIso()` — time helpers.
- `randInt(lo, hi)` — random integer in range.
- `size(s)`, `matches(s, re)` — string length and regex match.
- `loremChars(n)` — filler text of `n` characters.

## Examples

```hhs
GET http://httpbin.org/anything
HTTP 200
```

```hhs
GET http://127.0.0.1:9999/api/echo
Accept: application/json
X-Custom-Header: my-value
HTTP 200
```

```hhs
POST http://localhost:8080/echo
{
  "foo": "bar",
  "baz": 123
}
HTTP 200
[Captures]
TOK: Bearer ey{{100 * 24}}
[Asserts]
>debug TOK
```
