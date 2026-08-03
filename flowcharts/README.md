# Flowcharts & Algorithms

## Proportionality

### With Dirichlet Community Estimates

- For each Dirichlet draw/replicate
  - calculate the proportionality stat (e.g., phi).
  - Permute the CLR values 250x.
    - For each permutation,
      - calculate the stat (phi) and count the number of false discoveries at each candidate cutoff using the standard false discovery procedure. (For phi, that would be the number of pairs whose phi value is less than the cutoff.)
  - Pool all false discoveries from the permutations.
- After draws:
  - Calculate posterior mean and variance of the phi values
  - Use the false discoveries to calculate expected false discoveries and get FDR

### With DivNet Community Estimates

- Do the normal proportionality procedure on the community estimate (main value). This gives phi values for the taxa pairs, and FDR rate for the cutoffs.
- For each replicate:
  - Calculate phi for each pair
- After replicates:
  - Calculate variance in phi values across replicates

## PERMANOVA

### With Dirichlet Community Estimates

PERMANOVA procedure

Given sample distances:

- Calculate total sum of squares
- Calculate within group sum of squares
- Calculate between group sum of squares
- Calculate F-value

For each Dirichlet replicate, do the PERMANOVA procedure described above. Also, for the number of permutations, permute the labels, do PERMANOVA, get the F-value.

We pool the F-values from all permutations from all replicates to get a null distribution, which is used to compare to the posterior mean F-value.

### With DivNet Community Estimates

Currently not available.

## PERMDISP

### With Dirichlet Community Estimates

Similar idea to the previous two.

Run the permdisp procedure on each Dirichlet replicate.

Get the posterior mean and variance for the ordination, centroids, group_distances, F-value.

Get the F-value null distribution across all replicates across all permutations (just like in the others).

Calculate the p-value in a similar way using the posterior mean F-value and the F-null distribution.

## Alpha Diversity

### With Dirichlet Community Estimates

For each Dirichlet replicate, calculate the alpha diversity measure (e.g., Shannon index). Then from each of those calculate the posterior mean and variance of the index.

### With DivNet Community Estimates

Calculate the alpha diversity measure (e.g., Shannon index) on the fitted community.

Then for each replicate, calculate the alpha diveristy measure on the replicate community, and use these to calculate a variance, to be used with the alpha diversity index from the fitted community.

## Beta Diversity

Same procedure for both Dirichlet and DivNet community estimates.
