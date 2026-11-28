#!/usr/bin/env bash
#
# Convert every HTML file under the current directory to XHTML with
# HTML Tidy.  TIDY must be the tidy-html5 program, given by full path:
# a `tidy' found on PATH may be something else.

if [ -z "${TIDY:-}" ] || [ ! -x "$TIDY" ]; then
    echo "Error: set TIDY to the tidy-html5 program (e.g. \$(brew --prefix tidy-html5)/bin/tidy)" >&2
    exit 1
fi

find . -iname '*.html' -print0 | while IFS= read -r -d '' f
do
  echo "Tidy $f..."
  # Tidy exits 1 for warnings only; 2 means errors.
  "$TIDY" -q -asxhtml -indent -clean -modify "$f" || [ $? -eq 1 ]
done
