<h1 align="center">
  <img src="https://raw.githubusercontent.com/velveteer/cronic/main/logo.svg" alt="" width="82"><br>
  cronic
</h1>

<p align="center">A type-level crontab for Haskell.</p>

<p align="center">
<a href="https://github.com/velveteer/cronic/actions">
  <img src="https://img.shields.io/github/actions/workflow/status/velveteer/cronic/ci.yml?branch=main&style=for-the-badge" alt="CI badge" />
</a>
<a href="https://hackage.haskell.org/package/cronic">
  <img src="https://img.shields.io/hackage/v/cronic?label=hackage&style=for-the-badge" alt="Hackage badge" />
</a>
</p>

```haskell
{-# LANGUAGE DataKinds, RequiredTypeArguments #-}
import Cronic

nightly :: CronSchedule
nightly = cron "0 3 * * *"
```

Get the expression wrong and the program does not compile:

```haskell
nightly = cron "99 * * * *"
```

```
• cronic: invalid cron expression "99 * * * *"
    in the minute field: 99 is out of range (0-59)
```

## API

* `cron "0 3 * * *"` is a `CronSchedule`, or a type error.
* `cronOf @"0 3 * * *"` is the same, via type application.
* `isValidCron "0 3 * * *"` is a compile-time `Bool`.
* `cronI "*/5 * * * *"` is a `Cron (SchedOf "*/5 * * * *")`.
* `parseCronAtRuntime` is the escape hatch for runtime strings.

The result is `cron`'s own `CronSchedule`, so `scheduleMatches` and
`nextMatch` work unchanged.

`Cronic.Indexed` keeps the schedule in the type, so you can write constraints over it:

```haskell
everyFiveMin :: Cron (SchedOf "*/5 * * * *")
everyFiveMin = cronI "*/5 * * * *"
```

## Gotchas

Matches `cron`, quirks included:

* exactly one space between fields, so `0  3 * * *` is rejected.
* steppings must fall within the field's own range, so `*/90` minutes is
  rejected.
* day of week is `0-7`, where both `0` and `7` are Sunday.
* the only aliases are `@yearly`, `@monthly`, `@weekly`, `@daily`, `@hourly`.

Sole divergence: `cron` parses at `Int` and wraps on overflow, so a huge number
can wrap into range. cronic parses at `Natural` and rejects it.

### Long expressions

Parsing spends GHC's `-freduction-depth`, 200 by default, so two ceilings
apply: about 195 characters overall, and 38 comma-separated terms in one field.
Past either, GHC reports `Reduction stack overflow` rather than a cron error.
Only the minute field has the 60 values to reach the second on its own. Raise
the ceiling where it bites:

```haskell
{-# OPTIONS_GHC -freduction-depth=0 #-}
```

### `SchedOf` in a signature

An index is a phantom position, so GHC never reduces the type family there and
`Cron (SchedOf "0 25 * * *")` is accepted with the 25 unreported. The check
rides on `ValidCron`, which `cron`, `cronOf` and `cronI` all carry. Write
`(ValidCron str) => Cron (SchedOf str)` to get it in a signature of your own.

## Tests

```
cabal build all && cabal test all
```

The type-error goldens pin GHC 9.14.2's rendering and are off by default:

```
cabal build all -fgolden && cabal test cronic-golden -fgolden
```

The differential corpus under `test/Corpus` is generated and committed.
Regenerate it after changing the generator:

```
cabal run cronic-gen-corpus -fgen-corpus
```
