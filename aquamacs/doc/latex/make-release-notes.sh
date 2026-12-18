#!/bin/sh
# Export release-notes-4.0-beta.org to changelog-4.0-beta.tex, the
# 4.0 beta section that changelog.tex includes.  Run from anywhere
# after editing the Org file; commit both files.
#
# EMACS: the Emacs to export with (default: the built Aquamacs).
set -eu
here=$(cd "$(dirname "$0")" && pwd)
EMACS=${EMACS:-"$here/../../../nextstep/Aquamacs.app/Contents/MacOS/Aquamacs"}
"$EMACS" --batch -Q -l ox-latex --eval '
(let ((org-latex-classes
       (quote (("aq-changelog" ""
                ;; Plain bold headings, not \\subsubsection: latex2html
                ;; would put each section on its own help page, and
                ;; the "what'"'"'s new" page would show only links.
                ("\\medskip\\noindent{\\large\\textbf{%s}}\\par" .
                 "\\medskip\\noindent{\\large\\textbf{%s}}\\par")
                ("\\smallskip\\noindent\\textbf{%s}\\par" .
                 "\\smallskip\\noindent\\textbf{%s}\\par")
                ("\\smallskip\\noindent\\textit{%s}\\par" .
                 "\\smallskip\\noindent\\textit{%s}\\par")))))
      (org-latex-default-class "aq-changelog")
      (org-latex-text-markup-alist
       (quote ((bold . "\\textbf{%s}") (code . protectedtexttt)
               (italic . "\\emph{%s}") (strike-through . "\\sout{%s}")
               (underline . "\\uline{%s}") (verbatim . protectedtexttt))))
      (org-export-with-smart-quotes t))
  (with-current-buffer (find-file-noselect "'"$here"'/release-notes-4.0-beta.org")
    (org-export-to-file (quote latex) "'"$here"'/changelog-4.0-beta.tex"
      nil nil nil t)))'
# Drop the generated \label lines: their ids change on every export.
sed -i '' '/^\\label{sec:org[0-9a-f]*}$/d' "$here/changelog-4.0-beta.tex"
echo "Wrote $here/changelog-4.0-beta.tex"
