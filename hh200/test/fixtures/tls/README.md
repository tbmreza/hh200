# TLS test fixtures

Used by the `tls` tests in `test/ExecutionRunSpec.hs`. Test-only: never trust
`ca.pem` outside the test suite. Its private key was deleted after signing, so
it can't sign anything else.

- `ca.pem`: a self-signed test CA.
- `server.pem` / `server.key`: issued by `ca.pem` for `localhost` and `127.0.0.1`.
- `other.pem` / `other.key`: issued by `ca.pem` for `other.test` only. Served on
  `127.0.0.1`, it must fail hostname verification even with `--cacert ca.pem`.

All valid for 100 years (until 2126). To regenerate, make a new CA and sign both
leaf certificates with the same SANs (`openssl req -x509 ...`, then
`openssl x509 -req ... -extfile` with `subjectAltName`).
