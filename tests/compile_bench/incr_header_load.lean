/-!
Bench: time `lean --incr-load=…` reusing a pre-saved snapshot whose header is `import Lean`.
The snapshot is pre-created by `.before.sh` so that the measurement only covers loading,
not the cost of producing the snapshot.
-/

unsafe def main : IO Unit := do
  let src  : System.FilePath := "_tmp_incr_header_load_src.lean"
  let snap : System.FilePath := "_tmp_incr_header_load.snap"

  let out ← IO.Process.output {
    cmd  := "lean"
    args := #[s!"--incr-load={snap}", src.toString]
  }
  unless out.exitCode = 0 do
    throw <| IO.userError
      s!"`--incr-load` failed (exit {out.exitCode}):\n\
        stdout:\n{out.stdout}\nstderr:\n{out.stderr}"
