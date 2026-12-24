---
status: accepted
---

# Run the personal Reader on their own computer

Run Rill for one Reader on a Mac they own, with PostgreSQL beside it, and open
it from their other devices through Tailscale Serve. This is the default way to
read with Rill. Posit Connect Cloud stays as the demonstration of a hosted
deployment, and [ADR 0001](0001-hosted-rill-runtime-and-identity.md) still
governs a beta for invited Readers.

One Reader gains little from hosting. It needs an app host, Neon, Auth0, and a
GitHub Actions schedule to agree on one database, a schema version, and a set of
secrets. The schedule was the weakest part. Its last 60 runs, up to November
26, 2026, succeeded 38 times. Runs meant to be hourly started about seven hours
apart, and GitHub then disabled the schedule for inactivity.

`RILL_IDENTITY_MODE=tailscale` admits browsers on the computer itself and
requests that Serve attributes to one account. It is a gate in front of one
Library, not an identity that owns one, so the login name is never stored as a
Reader's identity.

## Considered options

- **`local` mode behind Serve.** It trusts everyone who can reach the port,
  including people the tailnet is shared with and tagged devices.
- **The container image.** It needs Docker running and sign-in through
  oauth2-proxy, which repeats what Tailscale already does.
- **A local app with Neon.** Every action still crosses the internet, and
  reading stops when either side is down.

## Consequences

- Reading and polling need the computer awake. A desktop that stays on suits
  this better than a laptop.
- Backups are the Reader's job. The service saves a daily dump, on the same disk
  until something copies it elsewhere.
- There is one Reader. Inviting someone else means using a hosted deployment.
- Two apps must never share one database, because each start interrupts the
  other's Agent Runs. Move a Library; don't run it in both places.
