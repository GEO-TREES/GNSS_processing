#!/usr/bin/env sh

drawio() {
	/Applications/draw.io.app/Contents/MacOS/./draw.io --crop -x -o $2 $1 \;
}

drawio ./grid.drawio ./grid.pdf
drawio ./decision_tree_part1.drawio ./decision_tree_part1.pdf
drawio ./decision_tree_parts2-3.drawio ./decision_tree_parts2-3.pdf

pdftoppm -singlefile -png -r 300 ./grid.pdf ./grid 
pdftoppm -singlefile -png -r 300 ./decision_tree_part1.pdf ./decision_tree_part1 
pdftoppm -singlefile -png -r 300 ./decision_tree_parts2-3.pdf ./decision_tree_parts2-3 

