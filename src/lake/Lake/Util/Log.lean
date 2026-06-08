/-
Copyright (c) 2021 Mac Malone. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Mac Malone
-/
module

prelude
public import Lean.Data.Json
public import Lake.Util.Error
public import Lake.Util.EStateT
public import Lean.Message
public import Lake.Util.Lift
import Init.Data.String.TakeDrop
import Init.Data.String.Modify
import Lake.Util.IO

open Lean

namespace Lake

public inductive Verbosity
| quiet
| normal
| verbose
deriving Repr, DecidableEq, Ord

public instance : LT Verbosity := ltOfOrd
public instance : LE Verbosity := leOfOrd
public instance : Min Verbosity := minOfLe
public instance : Max Verbosity := maxOfLe

public instance : Inhabited Verbosity := ⟨.normal⟩

/-- Whether to ANSI escape codes. -/
public inductive AnsiMode
/--
Automatically determine whether to use ANSI escape codes
based on whether the stream written to is a terminal.
-/
| auto
/-- Use ANSI escape codes. -/
| ansi
/-- Do not use ANSI escape codes. -/
| noAnsi
deriving Repr

/-- Returns whether to ANSI escape codes with the stream `out`. -/
public def AnsiMode.isEnabled (out : IO.FS.Stream) : AnsiMode → BaseIO Bool
| .auto => out.isTty
| .ansi => pure true
| .noAnsi => pure false

/--
A logger's configuration.
-/
public structure LogConfig where
  /-- The minimum log level to fail the build. -/
  failLv : LogLevel := .error
  /-- The minimum log level to output to `out`. -/
  outLv : LogLevel := .info
  /-- The stream to write logs to. -/
  out : IO.FS.Stream := IO.stderr
  /-- Whether to use ANSI escape codes for formatting. -/
  ansiMode : AnsiMode := .auto
  deriving Inhabited

namespace LogConfig

/--
The `LogConfig` for a quiet build.
Only logs of at least level `error` are outputted.
-/
def quiet : LogConfig where
  outLv := .error

/--
The `LogConfig` for a verbose build.
All logs are outputted.
-/
def verbose : LogConfig where
  outLv := .trace

end LogConfig

/-- A monad equipped with a log function and a maximum log level. -/
public class MonadLog (m : Type u → Type v) where
  log (e : LogEntry) : m PUnit
  maxLv : m LogLevel

export MonadLog (log maxLv)

namespace MonadLog

@[inline] def logLv (lv : LogLevel) (msg : MessageData) : [MonadLog m] → m PUnit
| _ => log {lv, msg}

@[inline] def logTrace (msg : MessageData) [MonadLog m] : m PUnit := logLv .trace msg
@[inline] def logInfo (msg : MessageData) [MonadLog m] : m PUnit := logLv .info msg
@[inline] def logWarning (msg : MessageData) [MonadLog m] : m PUnit := logLv .warning msg
@[inline] def logError (msg : MessageData) [MonadLog m] : m PUnit := logLv .error msg

@[inline] def logVerbose [Monad m] [MonadLog m] (msg : MessageData) (verbose := true) : m PUnit := do
  if verbose && (← maxLv) ≥ .verbose then logInfo msg

end MonadLog

/-- A transformer for monads equipped with a log function. -/
public abbrev MonadLogT (m : Type u → Type v) (n : Type v → Type w) :=
  ReaderT (LogEntry → m PUnit) n

/-- A monad transformer that adds a log to the state. -/
public abbrev ELogT (m : Type u → Type v) :=
  EStateT Log.Pos Log m

namespace ELogT

@[inline] public def run (self : ELogT m α) (s : Log := {}) : m (EResult Log.Pos Log α) :=
  EStateT.run self s

@[inline] public def run? [Pure m] (self : ELogT m α) (s : Log := {}) : m (Option α × Log) :=
  toProd <$> self.run s

public instance [Monad m] : MonadLog (ELogT m) where
  log e := modify (·.push e)
  maxLv := (·.maxLv) <$> get

@[inline] public def replayLog [Monad n] [MonadLog n] (self : ELogT m α) : m (n α) :=
  return fun s => do
    let r ← self.run s
    r.log.replay
    r.toExcept

end ELogT

/--
The main Lake logging monad.
Encapsulates a `Log` in its state and can also perform `BaseIO`.
-/
public abbrev LogIO := ELogT BaseIO

namespace LogIO

public instance : MonadLift IO LogIO := ⟨MonadError.runIO⟩

/--
Runs a `LogIO` action in `BaseIO` using the specified log configuration.

Returns `none` if the action fails or if an entry of at least `LogConfig.failLv` has been logged.
On failure, all logs will be printed, ignoring the  `LogConfig.outLv` setting.
-/
@[inline] public def toBaseIO
  (self : LogIO α) (cfg : LogConfig := {})
: BaseIO (Option α) := do
  let (a?, log) ← self.run? {}
  let failed := a?.isNone ∨ cfg.failLv ≤ log.maxLv
  let outLv := if failed then .trace else cfg.outLv
  let logger ← cfg.out.getLogger outLv cfg.ansiMode
  log.replay (logger := logger)
  return if failed  then none else a?

-- deprecated 2024-05-18, reversed 2024-10-18
public abbrev captureLog := @ELogT.run?

end LogIO

/--
A monad equipped with a log function and the ability to perform I/O.
Unlike `LogIO`, log entries are not retained by the monad but instead eagerly
passed to the log function.
-/
public abbrev LoggerIO := MonadLogT BaseIO (EIO Unit)

namespace LoggerIO

public instance : MonadError LoggerIO := ⟨MonadLog.error⟩
public instance : MonadLift IO LoggerIO := ⟨MonadError.runIO⟩
public instance : MonadLift LogIO LoggerIO := ⟨ELogT.replayLog⟩

/--
Runs a `LoggerIO` action in `BaseIO` using the specified log configuration.

Does not support `LogConfig.failLv`.
-/
@[inline] public def toBaseIO
  (self : LoggerIO α) (cfg : LogConfig := {})
: BaseIO (Option α) := do (·.toOption) <$> (self.run (← cfg.getLogger)).toBaseIO

/-- Runs a `LoggerIO` action in `BaseIO` and returns the produced log. -/
public def captureLog (self : LoggerIO α) : BaseIO (Option α × Log) := do
  let ref ← IO.mkRef ({} : Log)
  let e ← self.run ⟨fun e => ref.atomicModify (·.push e)⟩ |>.toBaseIO
  return (e.toOption, ← ref.get)

-- For parity with `LogIO.run?`
@[inherit_doc captureLog] public abbrev run? := @captureLog

-- For parity with `LogIO.run?'`
@[inline] public def run?'
  (self : LoggerIO α) (logger : LogEntry → BaseIO PUnit := fun _ => pure ())
: BaseIO (Option α) := do
  (·.toOption) <$> (self.run ⟨logger⟩).toBaseIO

end LoggerIO
