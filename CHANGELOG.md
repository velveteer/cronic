# Changelog

All notable changes to `cronic` are documented here. The format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and the project
adheres to the [PVP](https://pvp.haskell.org).

## 0.1.0.0 - 2026-12-20

Initial release.

- `cron` parses and validates a cron expression at compile time from a
  type-level `Symbol`, producing a `System.Cron.Types.CronSchedule`. The
  grammar and field bounds match the `cron` package, modulo integer overflow
  and the reduction-depth ceiling described in the README.
- Rejected expressions become type errors that name the offending field and
  the reason, with no Template Haskell and no runtime parsing.
- `Cronic.Indexed` carries the parsed schedule in the type, so downstream
  constraints can inspect the schedule a value came from.
