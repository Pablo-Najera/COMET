#!/bin/sh
# Genera el manual en PDF (manual.pdf en la carpeta actual) con Chrome.
# Uso, desde la raíz del repositorio: sh dev-docs/manual/pdf.sh [chrome]
CHROME=${1:-google-chrome}
Rscript -e 'devtools::load_all(quiet = TRUE); manual_standalone("manual.html")'
"$CHROME" --headless=new --no-sandbox --disable-gpu --no-pdf-header-footer --print-to-pdf=manual.pdf "file://$(pwd)/manual.html"
rm -f manual.html
