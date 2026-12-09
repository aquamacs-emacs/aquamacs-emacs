$PDFLATEX='/Library/TeX/texbin/pdflatex';
$PDFTOCAIRO="//usr/local/bin/pdftocairo";
# Aquamacs's navigation icons (copied over latex2html's by the
# Makefile) are 32x32; tell latex2html so it doesn't stretch them.
$iconsizes{$_} = 'WIDTH="32" HEIGHT="32"' for qw(up next previous contents);
1;
