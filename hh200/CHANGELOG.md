# Changelog for `hh200`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## Unreleased

### Changed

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

- `[Query]` on a URL that has a query sent `?a=1?b=2`; it sends `?a=1&b=2`.
- A repeated query, form or header name sent one glued value (`tag=ab`); each line is sent.
- A space in a URL cut it short and sent the rest as an empty header; it is a parse error.
- Non-ASCII arguments, variables and scripts were sent corrupted, or not read, without a UTF-8 locale.
- `Authorization`, cookies and other credential headers followed a redirect to another host.

## 0.1.0.0 - YYYY-MM-DD
