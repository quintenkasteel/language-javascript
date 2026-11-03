#!/usr/bin/env bash
# Round-trip a corpus of JavaScript files through the parser and printer.
#
# Every file is parsed (module goal, falling back to script), re-rendered on
# its own and "detached" (spliced after an unrelated prefix, as a code
# generator embedding it in an IIFE would), and both renders must equal the
# source byte-for-byte; each render is also checked with `node --check`.
# This runs the "Corpus round-trip" spec of the test suite with the extra
# files appended (see test/Integration/Language/Javascript/Parser/CorpusRoundTrip.hs).
#
# Usage: scripts/corpus-roundtrip.sh PATH...   (files or directories, searched
#        recursively for *.js / *.mjs / *.cjs)
#   CABAL=stack  to run through stack instead of cabal.
set -euo pipefail
cd "$(dirname "$0")/.."

corpus=""
for p in "$@"; do corpus="${corpus:+$corpus:}$(realpath "$p")"; done
export LJS_CORPUS="$corpus"
export LJS_NODE_CHECK=1
command -v node >/dev/null || { echo "node not found on PATH" >&2; exit 2; }

# No spaces: stack --ta and cabal --test-options split on whitespace.
match='--match=round-trip:'
if [ "${CABAL:-cabal}" = stack ]; then
  exec stack test language-javascript:test:testsuite --ta "$match"
else
  exec cabal test testsuite --test-options="$match"
fi
