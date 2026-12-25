# TLS test fixtures

Used by `test/TlsSpec.hs`. Test-only: never trust
`ca.pem` outside the test suite. Its private key was deleted after signing, so
it can't sign anything else.

- `ca.pem`: a self-signed test CA.
- `server.pem` / `server.key`: issued by `ca.pem` for `localhost` and `127.0.0.1`.
- `wrong-host.pem` / `wrong-host.key`: issued by `ca.pem` for `other.test` only.
  Served on `127.0.0.1`, it must fail hostname verification even with
  `--cacert ca.pem`.
- `expired.pem` / `expired.key`: like `server.pem`, but it ran out on 1 January 2021.

The others are valid from 2020 until 2126. To add or replace one, make a new CA and
sign every leaf certificate again: `openssl req -x509 ...` for the CA, then
`openssl x509 -req ... -extfile` with `subjectAltName`, and `-not_before` and
`-not_after` for the dates (OpenSSL 3.4 or later). Then delete the CA's key.
