# Package index

## Datasets

Create a dataset, look inside it, and subset it.

- [`micropraxis()`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis.md)
  : Constructor for micropraxis datasets.
- [`feature_count()`](https://micropraxis.github.io/micropraxis/dev/reference/feature_count.md)
  : Return the number of features an object contains
- [`feature_ids()`](https://micropraxis.github.io/micropraxis/dev/reference/feature_ids.md)
  : Extract feature IDs
- [`sample_count()`](https://micropraxis.github.io/micropraxis/dev/reference/sample_count.md)
  : Return the number of samples an object contains
- [`sample_ids()`](https://micropraxis.github.io/micropraxis/dev/reference/sample_ids.md)
  : Extract sample IDs
- [`select_features()`](https://micropraxis.github.io/micropraxis/dev/reference/select_features.md)
  : Select features
- [`select_samples()`](https://micropraxis.github.io/micropraxis/dev/reference/select_samples.md)
  : Select samples
- [`filter_features()`](https://micropraxis.github.io/micropraxis/dev/reference/filter_features.md)
  : Filter Features
- [`filter_samples()`](https://micropraxis.github.io/micropraxis/dev/reference/filter_samples.md)
  : Filter samples
- [`group_features_by_taxonomy()`](https://micropraxis.github.io/micropraxis/dev/reference/group_features_by_taxonomy.md)
  : Group features by taxonomy
- [`print(`*`<micropraxis>`*`)`](https://micropraxis.github.io/micropraxis/dev/reference/print.md)
  [`print(`*`<micropraxis_dataset_comparison>`*`)`](https://micropraxis.github.io/micropraxis/dev/reference/print.md)
  [`print(`*`<micropraxis_dataset>`*`)`](https://micropraxis.github.io/micropraxis/dev/reference/print.md)
  [`print(`*`<micropraxis_provenance>`*`)`](https://micropraxis.github.io/micropraxis/dev/reference/print.md)
  [`print(`*`<micropraxis_taxonomy_grouping_summary>`*`)`](https://micropraxis.github.io/micropraxis/dev/reference/print.md)
  : Print micropraxis objects

## Descriptive statistics

Describe the reads, features, and sparsity of a dataset.

- [`sample_statistics()`](https://micropraxis.github.io/micropraxis/dev/reference/sample_statistics.md)
  : Describe the counts of each sample
- [`feature_statistics()`](https://micropraxis.github.io/micropraxis/dev/reference/feature_statistics.md)
  : Describe the counts of each feature
- [`group_overview()`](https://micropraxis.github.io/micropraxis/dev/reference/group_overview.md)
  : Describe the counts of each group of samples
- [`group_statistics()`](https://micropraxis.github.io/micropraxis/dev/reference/group_statistics.md)
  : Describe the per-sample metrics within each group of samples
- [`dataset_comparison()`](https://micropraxis.github.io/micropraxis/dev/reference/dataset_comparison.md)
  : Compare a dataset with a subset of it
- [`taxonomy_grouping_summary()`](https://micropraxis.github.io/micropraxis/dev/reference/taxonomy_grouping_summary.md)
  : Summarize what grouping features by taxonomy does

## Zero replacement and transformation

- [`replace_zeros_bayesian_multiplicative()`](https://micropraxis.github.io/micropraxis/dev/reference/replace_zeros_bayesian_multiplicative.md)
  : Bayesian-multiplicative zero replacement
- [`replace_zeros_constant()`](https://micropraxis.github.io/micropraxis/dev/reference/replace_zeros_constant.md)
  : Replace zeros with a constant
- [`replace_zeros_linda()`](https://micropraxis.github.io/micropraxis/dev/reference/replace_zeros_linda.md)
  : Replace zeros using LinDA's imputation method
- [`clr()`](https://micropraxis.github.io/micropraxis/dev/reference/clr.md)
  : CLR transform
- [`winsorize()`](https://micropraxis.github.io/micropraxis/dev/reference/winsorize.md)
  : Apply Winsorization to the data

## Community estimates

Estimate each sample’s composition for diversity with uncertainty.

- [`divnet_community_estimates()`](https://micropraxis.github.io/micropraxis/dev/reference/divnet_community_estimates.md)
  : Generate community estimates using DivNet

## Alpha diversity

- [`shannon()`](https://micropraxis.github.io/micropraxis/dev/reference/shannon.md)
  : Shannon diversity index

## Beta diversity

- [`aitchison_distance()`](https://micropraxis.github.io/micropraxis/dev/reference/aitchison_distance.md)
  : Aitchison distance
- [`pca()`](https://micropraxis.github.io/micropraxis/dev/reference/pca.md)
  : PCA – Principal Component Analysis
- [`permanova()`](https://micropraxis.github.io/micropraxis/dev/reference/permanova.md)
  : PERMANOVA: Permutational Multivariate Analysis of Variance
- [`permdisp()`](https://micropraxis.github.io/micropraxis/dev/reference/permdisp.md)
  : PERMDISP: Test for Homogeneity of Multivariate Groups Dispersions

## Differential abundance

- [`linda()`](https://micropraxis.github.io/micropraxis/dev/reference/linda.md)
  : Linear (Lin) model for differential abundance (DA) analysis

## Proportionality

- [`symmetric_phi()`](https://micropraxis.github.io/micropraxis/dev/reference/symmetric_phi.md)
  : Symmetric phi proportionality

## Results as data frames

Flatten results into data frames for plotting and joining.

- [`as.data.frame(`*`<micropraxis_alpha>`*`)`](https://micropraxis.github.io/micropraxis/dev/reference/as.data.frame.micropraxis_alpha.md)
  [`as.data.frame(`*`<micropraxis_quantified_alpha>`*`)`](https://micropraxis.github.io/micropraxis/dev/reference/as.data.frame.micropraxis_alpha.md)
  : Convert alpha diversity to a data frame
- [`as.data.frame(`*`<micropraxis_dataset_comparison>`*`)`](https://micropraxis.github.io/micropraxis/dev/reference/as.data.frame.micropraxis_dataset_comparison.md)
  : Convert a dataset comparison to a data frame
- [`as.data.frame(`*`<micropraxis_dissimilarity>`*`)`](https://micropraxis.github.io/micropraxis/dev/reference/as.data.frame.micropraxis_dissimilarity.md)
  [`as.data.frame(`*`<micropraxis_quantified_dissimilarity>`*`)`](https://micropraxis.github.io/micropraxis/dev/reference/as.data.frame.micropraxis_dissimilarity.md)
  : Convert dissimilarity to a data frame
- [`as.data.frame(`*`<micropraxis_linda>`*`)`](https://micropraxis.github.io/micropraxis/dev/reference/as.data.frame.micropraxis_linda.md)
  : Convert a linda object to a data frame
- [`as.data.frame(`*`<micropraxis_pca>`*`)`](https://micropraxis.github.io/micropraxis/dev/reference/as.data.frame.micropraxis_pca.md)
  : Convert a PCA result to a data frame
- [`as.data.frame(`*`<micropraxis_proportionality>`*`)`](https://micropraxis.github.io/micropraxis/dev/reference/as.data.frame.micropraxis_proportionality.md)
  : Convert proportionality to a data frame
- [`as.data.frame(`*`<micropraxis_taxonomy_grouping_summary>`*`)`](https://micropraxis.github.io/micropraxis/dev/reference/as.data.frame.micropraxis_taxonomy_grouping_summary.md)
  : Convert a taxonomy grouping summary to a data frame

## Provenance

- [`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md)
  : Extract provenance metadata
- [`read_provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/read_provenance.md)
  : Read the provenance of an object from any version of micropraxis

## Data

- [`moving_pictures`](https://micropraxis.github.io/micropraxis/dev/reference/moving_pictures.md)
  : Moving Pictures Data

## Classes and conditions

- [`micropraxis_classes`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
  [`micropraxis_dataset`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
  [`micropraxis_community_estimates`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
  [`micropraxis_divnet_community_estimates`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
  [`micropraxis_alpha`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
  [`micropraxis_quantified_alpha`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
  [`micropraxis_dissimilarity`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
  [`micropraxis_quantified_dissimilarity`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
  [`micropraxis_pca`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
  [`micropraxis_permanova`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
  [`micropraxis_permdisp`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
  [`micropraxis_linda`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
  [`micropraxis_proportionality`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
  [`micropraxis_dataset_comparison`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
  [`micropraxis_taxonomy_grouping_summary`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
  [`micropraxis_provenance`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
  : Classes of micropraxis objects
- [`micropraxis_conditions`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_conditions.md)
  [`micropraxis_error`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_conditions.md)
  [`micropraxis_argument_error`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_conditions.md)
  [`micropraxis_data_error`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_conditions.md)
  [`micropraxis_state_error`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_conditions.md)
  [`micropraxis_version_error`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_conditions.md)
  [`micropraxis_dispatch_error`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_conditions.md)
  [`micropraxis_internal_error`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_conditions.md)
  [`micropraxis_warning`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_conditions.md)
  [`micropraxis_message`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_conditions.md)
  : Conditions signalled by micropraxis
