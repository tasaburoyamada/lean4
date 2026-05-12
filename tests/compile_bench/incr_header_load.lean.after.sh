#!/usr/bin/env bash
# Clean up the snapshot and source created in `.before.sh`.
set -e
rm -f _tmp_incr_header_load_src.lean
rm -f _tmp_incr_header_load.snap _tmp_incr_header_load.snap.deps
