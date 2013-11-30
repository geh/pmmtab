#!/bin/bash

HTABPATH="../dist/build/pmmtab/pmmtab"
UNSATPATH="unsat"

for file in `ls ${UNSATPATH}/*.frm`;
do echo $file;${HTABPATH} -f $file $1 $2 $3 $4;
done

