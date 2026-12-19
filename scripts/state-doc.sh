#!/usr/bin/env bash
# state-doc.sh: the tables of STATE.md, from the description.
#
#   scripts/state-doc.sh           rewrite the generated part of STATE.md
#   scripts/state-doc.sh --check   fail if it is stale (`spago test` checks it too)
#
# The generated parts lie between marker lines; the rest is by hand.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
DOC="$ROOT/STATE.md"
( cd "$ROOT" && spago build >/dev/null 2>&1 ) || { echo "state-doc: build failed"; exit 1; }
NEW="$(mktemp)"; trap 'rm -f "$NEW"' EXIT
node --input-type=module -e "
  import { readFileSync } from 'node:fs';
  import { document as stateDocument } from '$ROOT/output/Bosun.Protocol.State/index.js';
  import { document as routerDocument } from '$ROOT/output/Bosun.Protocol.ServeState/index.js';
  let text = readFileSync('$DOC', 'utf8');
  // Each generated part lies between its own pair of marker lines.
  const fill = (open, close, body) => {
    const from = text.indexOf(open), to = text.indexOf(close);
    if (from < 0 || to < from) { console.error('state-doc: markers not found in STATE.md: ' + open); process.exit(1); }
    text = text.slice(0, from + open.length) + '\n\n' + body + '\n\n' + text.slice(to);
  };
  fill('<!-- generated: scripts/state-doc.sh -->', '<!-- end generated -->', stateDocument);
  fill('<!-- generated router: scripts/state-doc.sh -->', '<!-- end generated router -->', routerDocument);
  process.stdout.write(text);" > "$NEW"
if [ "${1:-}" = "--check" ]; then
  cmp -s "$NEW" "$DOC" && echo "state-doc: STATE.md is current" || { echo "state-doc: STATE.md is stale; run scripts/state-doc.sh"; exit 1; }
else
  cp "$NEW" "$DOC"; echo "state-doc: wrote STATE.md"
fi
