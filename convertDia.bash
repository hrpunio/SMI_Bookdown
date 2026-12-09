#!/bin/bash
# Zamianu diagramu dia na 300DPI png
dia --nosplash --filter=cairo-eps --export=$1.eps $1.dia
convert -density 300 $1.eps $1.png
