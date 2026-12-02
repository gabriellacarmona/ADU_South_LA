#!/bin/bash
# Rebuild the discussion report from the full report, knit it, compare it with the full
# report, password-protect it, and push to GitHub (run from this folder).
# Usage: ./publish.sh "commit message" [path to the full project folder]
#   The full project folder (adu_permit_LA) defaults to the folder above this one.
#   The passphrase is read from .report_password (gitignored) or $ADU_REPORT_PW.
#   Set SRC_COMMIT to the full report's commit to record it in the build manifest.
set -e
PROJECT_DIR="${2:-..}"
PW="${ADU_REPORT_PW:-$(cat .report_password 2>/dev/null || true)}"
if [ -z "$PW" ]; then echo "No passphrase: put it in .report_password or set ADU_REPORT_PW"; exit 1; fi

Rscript build_discussion_rmd.R "$PROJECT_DIR" "South LA" ${SRC_COMMIT:+"$SRC_COMMIT"}
Rscript render_report.R "$PROJECT_DIR"
# stops here, before anything is published, if any number differs from the full report
Rscript compare_with_full_report.R "$PROJECT_DIR/adu_permit_pipeline.html"

# encrypt: visitors to the Pages link must enter the passphrase (staticrypt: npm i -g staticrypt)
staticrypt south_la_discussion.html -d docs --password "$PW" --remember 30 \
  --template-title "UCLA LPPI ADU Study (South LA)"
mv -f docs/south_la_discussion.html docs/index.html

git add -A
git commit -m "${1:-Update South LA discussion report}"
git push
echo "Pushed. The password-protected site updates within a minute or two."
