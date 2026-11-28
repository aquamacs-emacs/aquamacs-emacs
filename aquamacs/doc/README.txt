Instructions on creating Aquamacs HTML Help and the Aquamacs manual

1. Working installations of LaTeX and latex2html are required: MacTeX
for LaTeX, and latex2html from Homebrew (brew install latex2html, which
also installs ghostscript and netpbm; aquamacs/build/install-build-tools
does this).

2. Special fonts are needed:

curl -O http://tug.org/fonts/getnonfreefonts/install-getnonfreefonts
sudo texlua install-getnonfreefonts
sudo getnonfreefonts-sys --all

3. Install HTML Tidy with Homebrew (brew install tidy-html5).  The doc
   build calls it by its full path ($(brew --prefix tidy-html5)/bin/tidy),
   not through PATH.

4. In a configured source tree (after ./build-aquamacs), run from the
top-level directory:

aquamacs/build/build-doc      (or: make aquamacs-docs)

This recreates "aquamacs/doc/Aquamacs Help" (the Aquamacs manual, the
GNU Emacs Manual and the Emacs Lisp Reference, made from the texinfo
sources in doc/, plus the Help Viewer index) and the PDF manuals in
aquamacs/doc/latex.  Then run make install to copy the help book into
the app.  ./build-aquamacs does all of this when AQUAMACS_BUILD_DOCS=yes
is set; release builds set it.

The help book is build output and is not kept in git.


