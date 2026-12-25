# Does checkout hold up on payday?

> "It has to [work](#failed,p95) for [1,200 users](#users) [at the same time](#within)."
> (Dana)

Payday traffic comes from a push notification, not a countdown, so we read "at
the same time" as 1,200 people arriving within 10 seconds. Dana named no response
time; one second is our idea of "work".

```hhs
[Load]
users: 1200
within: 10s
agreed: 10s by Dana at 2026-12-25 08:36 +07:00

[Specs]
failed == 0
p95 <= 1s
```

Each user places one order:

```hhs
POST http://localhost:8080/echo
{ "item": "mug" }
```

Run it with `hh200 examples/payday_checkout.hhs.md`. It exits with 0 (passed), 1
(failed) or 3 (inconclusive).
