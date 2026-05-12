import Lean.CompactedRegion

open Lean

/-!
End-to-end CLI tests of `lean --incr-(header-)save` and `--incr-load`:

* the header-only path saves a snapshot whose embedded commands are truncated, then loads it on a
  file with a matching header but different commands (verifies flag parsing, snapshot write, and
  `.deps` sidecar generation/consumption — the path the elab/elab_fail piles rely on);

* the full-snapshot path saves a snapshot containing a `#eval` and loads it on an identical
  source, asserting the `#eval` re-runs on save but is reused (does *not* re-print) on load —
  i.e. `Language.Lean.process`'s unchanged-syntax fast path actually fires.
-/
unsafe def main : IO Unit := do
  let baseArgs : Array String := #[
    "-DprintMessageEndPos=true", "-Dlinter.all=false", "-DElab.inServer=true"]

  -- # Header-only path
  do
    let snap : System.FilePath := "./_tmp_incr_cli_header.snap"
    let deps : System.FilePath := ⟨snap.toString ++ ".deps"⟩
    let srcA : System.FilePath := "./_tmp_incr_cli_header_a.lean"
    let srcB : System.FilePath := "./_tmp_incr_cli_header_b.lean"

    -- Both files have no imports → headers match → the snapshot saved during `srcA`'s run is
    -- reusable for `srcB`'s run. Use distinct command content to also catch regressions where
    -- saved command-elaboration state would leak into the loader.
    IO.FS.writeFile srcA "def x : Nat := 1\n"
    IO.FS.writeFile srcB "def y : Nat := 42\n"

    let saveOut ← IO.Process.output {
      cmd  := "lean"
      args := baseArgs ++ #[s!"--incr-header-save={snap}", srcA.toString]
    }
    unless saveOut.exitCode = 0 do
      throw <| IO.userError
        s!"`--incr-header-save` failed (exit {saveOut.exitCode}):\n\
          stdout:\n{saveOut.stdout}\nstderr:\n{saveOut.stderr}"
    unless (← snap.pathExists) do
      throw <| IO.userError s!"snapshot file not created at '{snap}'"
    unless (← deps.pathExists) do
      throw <| IO.userError s!"sidecar file not created at '{deps}'"

    let loadOut ← IO.Process.output {
      cmd  := "lean"
      args := baseArgs ++ #[s!"--incr-load={snap}", srcB.toString]
    }
    unless loadOut.exitCode = 0 do
      throw <| IO.userError
        s!"`--incr-load` failed (exit {loadOut.exitCode}):\n\
          stdout:\n{loadOut.stdout}\nstderr:\n{loadOut.stderr}"

    IO.FS.removeFile snap
    IO.FS.removeFile deps
    IO.FS.removeFile srcA
    IO.FS.removeFile srcB

  -- # Full-snapshot path: command-level reuse
  do
    let snap : System.FilePath := "./_tmp_incr_cli_full.snap"
    let deps : System.FilePath := ⟨snap.toString ++ ".deps"⟩
    let src  : System.FilePath := "./_tmp_incr_cli_full_src.lean"

    -- Probe re-elaboration via `IO.eprintln`: with `stderrAsMessages=false` the captured-output
    -- replay path is bypassed (`withIsolatedStreams` doesn't capture stderr), so the marker
    -- only appears on actual `#eval` execution, not when the saved snapshot is reused.
    IO.FS.writeFile src "#eval IO.eprintln \"elaborated\"\n"
    let fullArgs := baseArgs ++ #["-DstderrAsMessages=false"]

    let saveOut ← IO.Process.output {
      cmd  := "lean"
      args := fullArgs ++ #[s!"--incr-save={snap}", src.toString]
    }
    unless saveOut.exitCode = 0 do
      throw <| IO.userError
        s!"`--incr-save` failed (exit {saveOut.exitCode}):\n\
          stdout:\n{saveOut.stdout}\nstderr:\n{saveOut.stderr}"
    unless (saveOut.stderr.splitOn "elaborated").length > 1 do
      throw <| IO.userError
        s!"save run should print `elaborated` to stderr (sanity check); got:\n\
          stdout:\n{saveOut.stdout}\nstderr:\n{saveOut.stderr}"

    let loadOut ← IO.Process.output {
      cmd  := "lean"
      args := fullArgs ++ #[s!"--incr-load={snap}", src.toString]
    }
    unless loadOut.exitCode = 0 do
      throw <| IO.userError
        s!"`--incr-load` failed (exit {loadOut.exitCode}):\n\
          stdout:\n{loadOut.stdout}\nstderr:\n{loadOut.stderr}"
    if (loadOut.stderr.splitOn "elaborated").length > 1 then
      throw <| IO.userError
        s!"`--incr-load` should reuse the saved `#eval` (no re-elaboration), but `elaborated` \
          was re-emitted on stderr:\n{loadOut.stderr}"

    IO.FS.removeFile snap
    IO.FS.removeFile deps
    IO.FS.removeFile src
