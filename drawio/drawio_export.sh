#!/usr/bin/env sh

drawio() {
	/Applications/draw.io.app/Contents/MacOS/./draw.io --crop -x -o $2 $1 \;
}

drawio ./gnss_grid.drawio ./gnss_grid.pdf

pdftoppm -singlefile -png -r 300 ./gnss_grid.pdf ./gnss_grid 

