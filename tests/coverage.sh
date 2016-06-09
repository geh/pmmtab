#!/bin/sh

set -x
cd ../src/

rm -rf  pmmab *.o *.hi HTab/*.o HTab/*.hi *.tix ../html
ghc --make -fhpc -fglasgow-exts pmmtab.hs

HTAB=./pmmtab
DATA=../examples/sat

 for i in $DATA/*; do
   $HTAB -t 2
   $HTAB -t 2 --strategy="xxxx"           -f $i
   $HTAB -t 2 --showformula                   -f $i
   $HTAB -t 2 -v --stats=10                   -f $i
   $HTAB -t 2                            -f $i
   $HTAB -t 2 --sembranch=False      -f $i
   $HTAB -t 2 --strategy="k<|"           -f $i
   $HTAB -t 2 --strategy="|k<"           -f $i
   $HTAB -t 2 -m mod                     -f $i
 done 

DATA=../examples/unsat

 for i in $DATA/*; do
   $HTAB -t 2 --showformula                   -f $i
   $HTAB -t 2 -v --stats=10                   -f $i
   $HTAB -t 2                            -f $i
   $HTAB -t 2 --sembranch=False      -f $i
   $HTAB -t 2 --strategy="k<|"           -f $i
   $HTAB -t 2 --strategy="|k<"           -f $i
   $HTAB -t 2 -m mod                     -f $i
 done 

$HTAB --help
hpc markup pmmtab --destdir=../html

rm -rf pmmtab pmmab.tix mod *.o *.hi HTab/*.o HTab/*.hi out*
