# Mindfulness Dataset

Data from a study of the relationship between mindfulness and the
microbiome, stored as a phyloseq object. Measurements are from 50
subjects before and after a real and active control mindfulness
intervention. We are interested in changes in subject-level metadata,
stored in the sample_data slot

## Format

An object of class phyloseq.

## Value

A phyloseq object with 307 samples and 55 taxa. Samples are described by
7 variables (potential mediators) in the sample_data slot. There is no
associated phylogenetic tree.

## Examples

``` r
data(mindfulness)
```
