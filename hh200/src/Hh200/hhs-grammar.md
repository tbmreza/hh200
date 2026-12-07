# hh200 grammar (`.hhs`)

An hh200 script is a sequence of *call items*; each describes an HTTP request
and, optionally, the response to expect.

```
script    := call_item (newline+ call_item)*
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
- `codes` is a list of expected status codes; default `200`.
- `headers` are `Key: value` lines.
- `body` is a JSON `{ ... }` object.
- Request `squares`: `[Configs] [Query] [Form]|[FormParams]
  [MultipartFormData] [Cookies] [Vars]`.
- Response `squares`: `[Captures] [Asserts]`.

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
`.hhs` script, without a shell. `--emit-hhs` prints the `.hhs` equivalent.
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

numbers, `"strings"`, `true`, `false`, identifiers. (`null`, JSON arrays,
and objects are values produced by `jsonpath` and captures, not literals.)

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
