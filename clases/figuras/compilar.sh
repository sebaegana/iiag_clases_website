#!/bin/sh
# Compila cada figura TikZ (figuras/*.tex excepto estilo.tex) a PDF y SVG.
# Uso: sh compilar.sh [nombre ...]   (sin argumentos compila todas)
cd "$(dirname "$0")" || exit 1
mkdir -p build
if [ $# -gt 0 ]; then lista="$*"; else lista=$(ls fig_*.tex | sed 's/\.tex$//'); fi
for f in $lista; do
  pdflatex -interaction=nonstopmode -halt-on-error -output-directory build "$f.tex" >/dev/null || { echo "ERROR en $f"; exit 1; }
  cp "build/$f.pdf" "$f.pdf"
  pdftocairo -svg "$f.pdf" "$f.svg"
  pdftocairo -png -r 90 -singlefile "$f.pdf" "build/$f"
  echo "ok $f"
done
