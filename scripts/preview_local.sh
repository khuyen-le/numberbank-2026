#!/bin/bash
# Build the data page with ManyNumbers data from this computer and open it
# locally, without uploading anything. The build goes to _preview/ (gitignored),
# never _site/, so it can't be published by accident.
#
# Usage, from the repo root:
#   bash scripts/preview_local.sh [folder ...]
#     default: all of MN_data -- every site folder, real ones and the
#     simulated TESTSITE* ones from MN_data/simulate_test_subjects/
#   bash scripts/preview_local.sh MN_data/LADLAB      # one site only
set -e
[ $# -eq 0 ] && set -- MN_data
dirs=$(printf '%s,' "$@" | sed 's/,$//')
NUMBERBANK_MN_DIR="$dirs" quarto render data.qmd --output-dir _preview
echo "Serving http://localhost:8766/data.html (Ctrl-C to stop)"
cd _preview && python3 -m http.server 8766
