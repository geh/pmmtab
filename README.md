A tableau prover for pure memory logic, forked from HTab.

## Example

The `inf.frm` formula forces an infinite model. By setting the maximum depth to some value (here 255),
we can build a model from a non-saturated open branch and inspect it. The strategy gives higher priority
to the "know" rule (more than "diamond") to merge early:

    pmmtab  -f examples/sat/inf.frm   --show   -p -m model.m  --sembranch=false  --strategy="k<|" -d 255

Then to generate a graph of the model in PDF:

    dot model.m  -Tpdf  -omodel.pdf

This requires the `graphviz` package.


## Authors

* Guillaume Hoffmann
