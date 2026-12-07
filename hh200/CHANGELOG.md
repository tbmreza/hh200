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

## 0.1.0.0 - YYYY-MM-DD
