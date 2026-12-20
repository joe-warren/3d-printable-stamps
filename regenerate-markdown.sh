#!/bin/sh
OFILE=svgs/README.md
echo "" > $OFILE
for filename in svgs/*.svg
do
    echo $filename | sed 's/^svgs\/\(.*$\)/![]\(\1\)/'  >> $OFILE
done